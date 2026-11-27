// Rahman Gasimov 251ADB236
// https://github.com/reho30/calc-lab-home
// Compile with: gcc -O2 -Wall -Wextra -std=c17 -o calc calc.c -lm
// Resources used: ChatGPT (GPT-6); conversation history link: https://chatgpt.com/share/6b0992d3-d798-83ed-8270-4b23ee0d39a9

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <math.h>
#include <errno.h>
#include <dirent.h>
#include <sys/stat.h>

#define STUDENT_NAME "Rahman"
#define STUDENT_LAST "Gasimov"
#define STUDENT_ID "251ADB236"

typedef struct {
    long long integer;
    double real;
    int floating;
} Number;

typedef struct {
    const char *line;
    size_t length;
    size_t index;
    size_t offset;
    size_t error;
} Parser;

static void skip_space(Parser *p)
{
    while (p->index < p->length &&
           (p->line[p->index] == ' ' || p->line[p->index] == '\t' ||
            p->line[p->index] == '\r'))
        p->index++;
}

static size_t at(Parser *p)
{
    return p->offset + p->index + 1;
}

static void fail(Parser *p, size_t position)
{
    if (!p->error) p->error = position;
}

static double as_double(Number n)
{
    return n.floating ? n.real : (double)n.integer;
}

static Number make_integer(long long n)
{
    Number v = {n, 0.0, 0};
    return v;
}

static Number make_float(double n)
{
    Number v = {0, n, 1};
    return v;
}

static Number expression(Parser *p);
static Number power(Parser *p);


static Number primary(Parser *p)
{
    skip_space(p);
    if (p->index == p->length) {
        fail(p, at(p));
        return make_integer(0);
    }

    if (p->line[p->index] == '(') {
        p->index++;
        Number v = expression(p);
        if (p->error) return v;
        skip_space(p);
        if (p->index == p->length || p->line[p->index] != ')') {
            fail(p, at(p));
            return v;
        }
        p->index++;
        return v;
    }

    if (!isdigit((unsigned char)p->line[p->index])) {
        fail(p, at(p));
        return make_integer(0);
    }

    size_t start = p->index;
    while (p->index < p->length && isdigit((unsigned char)p->line[p->index]))
        p->index++;
    size_t integer_end = p->index;

    if (p->index < p->length && p->line[p->index] == '.' &&
        p->index + 1 < p->length &&
        isdigit((unsigned char)p->line[p->index + 1])) {
        p->index++;
        while (p->index < p->length && isdigit((unsigned char)p->line[p->index]))
            p->index++;
        
        size_t count = p->index - start;
        char *part = malloc(count + 1);
        if (!part) { fprintf(stderr, "Out of memory\n"); exit(EXIT_FAILURE); }
        memcpy(part, p->line + start, count);
        part[count] = '\0';
        double d = strtod(part, NULL);
        free(part);
        return make_float(d);
    }

    /* Integer conversion is bounded by the token, not the whole line. */
    long long result = 0;
    for (size_t i = start; i < integer_end; i++)
        result = result * 10 + (p->line[i] - '0');
    return make_integer(result);
}

static Number power(Parser *p)
{
    Number left = primary(p);
    if (p->error) return left;
    skip_space(p);
    if (p->index + 1 >= p->length || p->line[p->index] != '*' ||
        p->line[p->index + 1] != '*')
        return left;

    size_t operator_pos = at(p);
    p->index += 2;
    skip_space(p);
    size_t exponent_pos = at(p);
    Number right = power(p);
    if (p->error) return left;

    if (!left.floating && !right.floating) {
        if (right.integer < 0) {
            fail(p, exponent_pos);
            return left;
        }
        long long result = 1;
        long long base = left.integer;
        unsigned long long exp = (unsigned long long)right.integer;
        while (exp) {
            if (exp & 1ULL) result *= base;
            exp >>= 1;
            if (exp) base *= base;
        }
        return make_integer(result);
    }

    double result = pow(as_double(left), as_double(right));
    if (!isfinite(result)) fail(p, operator_pos);
    return make_float(result);
}

/* Each level calls the next tighter precedence level. The loops make +,-,*,/ */
static Number term(Parser *p)
{
    Number left = power(p);
    while (!p->error) {
        skip_space(p);
        if (p->index == p->length) break;
        char op = p->line[p->index];
        if (op != '*' && op != '/') break;
        if (op == '*' && p->index + 1 < p->length && p->line[p->index + 1] == '*')
            break;
        size_t operator_pos = at(p);
        p->index++;
        skip_space(p);
        size_t right_pos = at(p);
        Number right = power(p);
        if (p->error) break;
        if (op == '/' && ((right.floating && right.real == 0.0) ||
                          (!right.floating && right.integer == 0))) {
            fail(p, right_pos);
            break;
        }
        if (left.floating || right.floating) {
            double a = as_double(left), b = as_double(right);
            double result = op == '*' ? a * b : a / b;
            if (!isfinite(result)) { fail(p, operator_pos); break; }
            left = make_float(result);
        } else {
            left = make_integer(op == '*' ? left.integer * right.integer :
                                left.integer / right.integer);
        }
    }
    return left;
}

static Number expression(Parser *p)
{
    Number left = term(p);
    while (!p->error) {
        skip_space(p);
        if (p->index == p->length) break;
        char op = p->line[p->index];
        if (op != '+' && op != '-') break;
        size_t operator_pos = at(p);
        p->index++;
        Number right = term(p);
        if (p->error) break;
        if (left.floating || right.floating) {
            double result = op == '+' ? as_double(left) + as_double(right) :
                                        as_double(left) - as_double(right);
            if (!isfinite(result)) { fail(p, operator_pos); break; }
            left = make_float(result);
        } else {
            left = make_integer(op == '+' ? left.integer + right.integer :
                                            left.integer - right.integer);
        }
    }
    return left;
}

/* A line's missing token is located at its newline, or EOF+1. */
static Number evaluate(const char *line, size_t length, size_t offset, size_t *error)
{
    Parser p = {line, length, 0, offset, 0};
    Number result = expression(&p);
    if (!p.error) {
        skip_space(&p);
        if (p.index != p.length) fail(&p, at(&p));
    }
    *error = p.error;
    return result;
}

/* Read incrementally: doubling the capacity makes large lines linear-time,
   instead of repeatedly copying the entire buffer for each character. */
static int read_line(FILE *in, char **buffer, size_t *capacity,
                     size_t *length, int *has_newline)
{
    *length = 0;
    *has_newline = 0;
    int c;
    while ((c = fgetc(in)) != EOF) {
        if (c == '\n') { *has_newline = 1; break; }
        if (*length + 1 >= *capacity) {
            size_t next = *capacity ? *capacity * 2 : 4096;
            if (next <= *capacity) return -1;
            char *new_buffer = realloc(*buffer, next);
            if (!new_buffer) return -1;
            *buffer = new_buffer;
            *capacity = next;
        }
        (*buffer)[(*length)++] = (char)c;
    }
    if (ferror(in)) return -1;
    if (c == EOF && *length == 0) return 0;
    return 1;
}

static int calculate_file(const char *input, const char *output)
{
    FILE *in = fopen(input, "rb");
    if (!in) { fprintf(stderr, "Cannot open input %s: %s\n", input, strerror(errno)); return 1; }
    FILE *temporary = tmpfile();
    if (!temporary) {
        fprintf(stderr, "Cannot create temporary output: %s\n", strerror(errno));
        fclose(in);
        return 1;
    }

    char *line = NULL;
    size_t capacity = 0, length = 0, offset = 0, first_error = 0;
    int newline = 0, status = 0;
    for (;;) {
        int read_status = read_line(in, &line, &capacity, &length, &newline);
        if (read_status == 0) break;
        if (read_status < 0) { status = 1; break; }
        size_t i = 0;
        while (i < length && (line[i] == ' ' || line[i] == '\t' || line[i] == '\r')) i++;
        if (i < length && line[i] != '#') {
            Number value = evaluate(line, length, offset, &first_error);
            if (first_error) break;
            if (value.floating) {
                if (fprintf(temporary, "%.15g\n", value.real) < 0) { status = 1; break; }
            } else if (fprintf(temporary, "%lld\n", value.integer) < 0) {
                status = 1; break;
            }
        }
        offset += length + (size_t)newline;
    }
    if (fclose(in) != 0) status = 1;
    free(line);
    if (status) {
        fprintf(stderr, "Failed to read or process %s\n", input);
        fclose(temporary);
        return 1;
    }

    FILE *out = fopen(output, "wb");
    if (!out) {
        fprintf(stderr, "Cannot write output %s: %s\n", output, strerror(errno));
        fclose(temporary);
        return 1;
    }
    if (first_error) {
        if (fprintf(out, "ERROR:%zu\n", first_error) < 0) status = 1;
    } else {
        rewind(temporary);
        char block[16384];
        size_t count;
        while ((count = fread(block, 1, sizeof block, temporary)) != 0) {
            if (fwrite(block, 1, count, out) != count) { status = 1; break; }
        }
        if (ferror(temporary)) status = 1;
    }
    if (fclose(out) != 0) status = 1;
    fclose(temporary);
    if (status) fprintf(stderr, "Cannot finish output %s\n", output);
    return status;
}

static char *join_path(const char *dir, const char *file)
{
    size_t a = strlen(dir), b = strlen(file);
    if (a > (size_t)-1 - b - 2) return NULL;
    char *path = malloc(a + b + 2);
    if (!path) return NULL;
    memcpy(path, dir, a);
    path[a] = '/';
    memcpy(path + a + 1, file, b + 1);
    return path;
}

static char *base_name(const char *path)
{
    size_t length = strlen(path);
    while (length > 1 && path[length - 1] == '/') length--;
    size_t start = length;
    while (start && path[start - 1] != '/') start--;
    size_t size = length - start;
    if (size >= 4 && strncmp(path + length - 4, ".txt", 4) == 0) size -= 4;
    char *result = malloc(size + 1);
    if (!result) return NULL;
    memcpy(result, path + start, size);
    result[size] = '\0';
    return result;
}

static char *make_name(const char *base, int folder)
{
    int size;
    if (folder)
        size = snprintf(NULL, 0, "%s_%s_%s", base, STUDENT_NAME, STUDENT_ID);
    else
        size = snprintf(NULL, 0, "%s_%s_%s_%s.txt", base, STUDENT_NAME, STUDENT_LAST, STUDENT_ID);
    if (size < 0) return NULL;
    char *name = malloc((size_t)size + 1);
    if (!name) return NULL;
    if (folder) snprintf(name, (size_t)size + 1, "%s_%s_%s", base, STUDENT_NAME, STUDENT_ID);
    else snprintf(name, (size_t)size + 1, "%s_%s_%s_%s.txt", base, STUDENT_NAME, STUDENT_LAST, STUDENT_ID);
    return name;
}

static int ensure_directory(const char *path)
{
    if (mkdir(path, 0777) == 0) return 0;
    struct stat info;
    if (errno == EEXIST && stat(path, &info) == 0 && S_ISDIR(info.st_mode)) return 0;
    fprintf(stderr, "Cannot create output directory %s: %s\n", path, strerror(errno));
    return 1;
}

static int process_one(const char *input, const char *outdir)
{
    char *base = base_name(input);
    if (!base) { fprintf(stderr, "Out of memory\n"); return 1; }
    char *name = make_name(base, 0);
    free(base);
    if (!name) { fprintf(stderr, "Out of memory\n"); return 1; }
    char *path = join_path(outdir, name);
    free(name);
    if (!path) { fprintf(stderr, "Out of memory\n"); return 1; }
    int status = calculate_file(input, path);
    free(path);
    return status;
}

static int process_directory(const char *directory, const char *outdir)
{
    DIR *dir = opendir(directory);
    if (!dir) { fprintf(stderr, "Cannot open directory %s: %s\n", directory, strerror(errno)); return 1; }
    int status = 0;
    struct dirent *entry;
    while ((entry = readdir(dir)) != NULL) {
        size_t length = strlen(entry->d_name);
        if (length < 4 || strcmp(entry->d_name + length - 4, ".txt") != 0) continue;
        char *path = join_path(directory, entry->d_name);
        if (!path) { status = 1; break; }
        struct stat info;
        if (stat(path, &info) != 0) {
            fprintf(stderr, "Cannot inspect %s: %s\n", path, strerror(errno));
            status = 1;
        } else if (S_ISREG(info.st_mode) && process_one(path, outdir)) status = 1;
        free(path);
        if (status) break;
    }
    if (closedir(dir) != 0) status = 1;
    return status;
}

static void usage(void)
{
    fprintf(stderr, "Usage: calc [-d DIR | --dir DIR] [-o OUTDIR | --output-dir OUTDIR] [input.txt]\n");
}

int main(int argc, char **argv)
{
    const char *directory = NULL, *input = NULL, *outdir = NULL;
    for (int i = 1; i < argc; i++) {
        if (strcmp(argv[i], "-d") == 0 || strcmp(argv[i], "--dir") == 0) {
            if (directory || i + 1 >= argc) { usage(); return 1; }
            directory = argv[++i];
        } else if (strcmp(argv[i], "-o") == 0 || strcmp(argv[i], "--output-dir") == 0) {
            if (outdir || i + 1 >= argc) { usage(); return 1; }
            outdir = argv[++i];
        } else if (argv[i][0] == '-' || input) {
            usage();
            return 1;
        } else input = argv[i];
    }
    if ((directory && input) || (!directory && !input)) { usage(); return 1; }

    char *default_dir = NULL;
    if (!outdir) {
        char *base = base_name(directory ? directory : input);
        if (!base) { fprintf(stderr, "Out of memory\n"); return 1; }
        default_dir = make_name(base, 1);
        free(base);
        if (!default_dir) { fprintf(stderr, "Out of memory\n"); return 1; }
        outdir = default_dir;
    }
    
    int status = 0;
    if (directory) {
        DIR *check = opendir(directory);
        if (!check) {
            fprintf(stderr, "Cannot open directory %s: %s\n", directory, strerror(errno));
            status = 1;
        } else closedir(check);
    } else {
        FILE *check = fopen(input, "rb");
        if (!check) {
            fprintf(stderr, "Cannot open input %s: %s\n", input, strerror(errno));
            status = 1;
        } else fclose(check);
    }
    if (!status && !ensure_directory(outdir)) {
        status = directory ? process_directory(directory, outdir) : process_one(input, outdir);
    } else if (!status) status = 1;
    free(default_dir);
    return status;
}
