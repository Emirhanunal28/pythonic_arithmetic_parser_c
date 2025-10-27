// Emirhan Unal 231ADB093
// (optional) https://github.com/Emirhanunal28/pythonic_arithmetic_parser_c
// Compile with: gcc -O2 -Wall -Wextra -std=c17 -o calc calc.c -lm
//
// Notes:
// - Supports +, -, *, /, ** and parentheses (Grade 10-style precedence).
// - Right-associative power: 2**3**2 == 2**(3**2) == 512.
// - Division by zero → ERROR:<pos> (start of divisor).
// - Mismatched parentheses → ERROR:<pos> (problem paren or EOF).
// - Float arithmetic (double). Output: integer if near-integer else %.15g.

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <sys/stat.h>
#include <errno.h>
#include <math.h>

/* ---- Output naming ---- */
static const char *OUT_NAME = "Emirhan";
static const char *OUT_SUR  = "Unal";
static const char *OUT_ID   = "231ADB093";
static const char *OUT_USER = "emirhan";

/* ---- Global error tracking ---- */
static size_t first_error_pos = 0;
static void fail_if_first(size_t pos) {
    if (first_error_pos == 0) first_error_pos = (pos ? pos : 1);
}

/* ---- Input buffer ---- */
typedef struct {
    const char *s;
    size_t len;
    size_t i;
} Src;

static int src_peek(Src *src) { return (src->i < src->len) ? (unsigned char)src->s[src->i] : EOF; }
static int src_getc(Src *src) { return (src->i < src->len) ? (unsigned char)src->s[src->i++] : EOF; }
static size_t pos1(Src *src)  { return (src->i < src->len) ? (src->i + 1) : (src->len + 1); }

/* ---- Tokens ---- */
typedef enum {
    T_NUM, T_PLUS, T_MINUS, T_STAR, T_SLASH, T_POW, T_LP, T_RP, T_EOF, T_INVALID
} TokKind;

typedef struct {
    TokKind kind;
    double fval;        /* number value (double) */
    size_t start_pos;   /* 1-based char position where token starts */
} Tok;

static void skip_ws(Src *src) {
    for (;;) {
        int c = src_peek(src);
        if (c == ' ' || c == '\t' || c == '\r' || c == '\n') src_getc(src);
        else break;
    }
}

static Tok next_token(Src *src) {
    skip_ws(src);
    Tok t; t.kind = T_EOF; t.fval = 0.0; t.start_pos = pos1(src);
    int c = src_peek(src);
    if (c == EOF) return t;

    /* power ** must be checked BEFORE single '*' */
    if (c == '*' && (src->i + 1) < src->len && src->s[src->i + 1] == '*') {
        src->i += 2;
        t.kind = T_POW;
        return t;
    }

    if (c == '+') { src_getc(src); t.kind = T_PLUS; return t; }
    if (c == '-') { src_getc(src); t.kind = T_MINUS; return t; }
    if (c == '*') { src_getc(src); t.kind = T_STAR; return t; }
    if (c == '/') { src_getc(src); t.kind = T_SLASH; return t; }
    if (c == '(') { src_getc(src); t.kind = T_LP;   return t; }
    if (c == ')') { src_getc(src); t.kind = T_RP;   return t; }

    /* number: digits [.] digits ; also .digits */
    if (isdigit(c) || (c == '.' && (src->i + 1) < src->len && isdigit((unsigned char)src->s[src->i + 1]))) {
        size_t st = pos1(src);
        const char *start = &src->s[src->i];
        char *endptr = NULL;
        double v = strtod(start, &endptr);
        if (endptr == start) {
            /* shouldn't happen; treat as invalid char */
            src_getc(src);
            t.kind = T_INVALID;
            return t;
        }
        src->i += (size_t)(endptr - start);
        t.kind = T_NUM; t.fval = v; t.start_pos = st;
        return t;
    }

    /* unknown char */
    src_getc(src);
    t.kind = T_INVALID;
    return t;
}

/* ---- Parser ----
   Grammar (with power):
     expr    := term { ('+'|'-') term }
     term    := power { ('*'|'/') power }
     power   := factor [ '**' power ]     (right-associative)
     factor  := NUMBER | '(' expr ')'
*/
typedef struct { Src *src; Tok cur; } Parser;
static void advance(Parser *p) { p->cur = next_token(p->src); }

static int parse_expr(struct Parser *p, double *out);  /* forward */

static int parse_factor(Parser *p, double *out, size_t *start_pos_out) {
    if (p->cur.kind == T_NUM) {
        if (start_pos_out) *start_pos_out = p->cur.start_pos;
        *out = p->cur.fval;
        advance(p);
        return 1;
    } else if (p->cur.kind == T_LP) {
        size_t open_pos = p->cur.start_pos;
        advance(p);
        double val = 0.0;
        if (!parse_expr(p, &val)) return 0;
        if (p->cur.kind != T_RP) {
            fail_if_first(open_pos);
            return 0;
        }
        advance(p);
        *out = val;
        if (start_pos_out) *start_pos_out = open_pos;
        return 1;
    }
    fail_if_first(p->cur.start_pos);
    return 0;
}

/* power: right-associative base ** exponent */
static int parse_power(Parser *p, double *out) {
    double base = 0.0; size_t dummy = 0;
    if (!parse_factor(p, &base, &dummy)) return 0;

    if (p->cur.kind == T_POW) {
        advance(p);
        double exp = 0.0;
        if (!parse_power(p, &exp)) return 0;  /* right-assoc */
        base = pow(base, exp);
    }
    *out = base;
    return 1;
}

static int parse_term(Parser *p, double *out) {
    double lhs = 0.0;
    if (!parse_power(p, &lhs)) return 0;

    while (p->cur.kind == T_STAR || p->cur.kind == T_SLASH) {
        TokKind op = p->cur.kind;
        advance(p);
        double rhs = 0.0; size_t rhs_pos = p->cur.start_pos; /* start of next factor/power */
        if (!parse_power(p, &rhs)) return 0;
        if (op == T_STAR) {
            lhs *= rhs;
        } else {
            if (fabs(rhs) < 1e-15) { fail_if_first(rhs_pos); return 0; }
            lhs /= rhs;
        }
    }
    *out = lhs;
    return 1;
}

static int parse_expr(Parser *p, double *out) {
    double lhs = 0.0;
    if (!parse_term(p, &lhs)) return 0;

    while (p->cur.kind == T_PLUS || p->cur.kind == T_MINUS) {
        TokKind op = p->cur.kind;
        advance(p);
        double rhs = 0.0;
        if (!parse_term(p, &rhs)) return 0;
        if (op == T_PLUS) lhs += rhs;
        else lhs -= rhs;
    }
    *out = lhs;
    return 1;
}

/* ---- File I/O ---- */
static char *read_file(const char *path, size_t *out_len) {
    FILE *f = fopen(path, "rb");
    if (!f) return NULL;
    fseek(f, 0, SEEK_END);
    long L = ftell(f);
    if (L < 0) { fclose(f); return NULL; }
    rewind(f);
    char *buf = (char*)malloc((size_t)L + 1);
    if (!buf) { fclose(f); return NULL; }
    size_t n = fread(buf, 1, (size_t)L, f);
    buf[n] = '\0';
    fclose(f);
    if (out_len) *out_len = n;
    return buf;
}

static int ensure_dir(const char *path) {
    if (mkdir(path, 0775) == 0) return 1;
    if (errno == EEXIST) return 1;
    return 0;
}

static void base_name(const char *path, char *out, size_t outsz) {
    const char *slash = strrchr(path, '/');
#ifdef _WIN32
    const char *bslash = strrchr(path, '\\');
    if (!slash || (bslash && bslash > slash)) slash = bslash;
#endif
    const char *name = slash ? slash + 1 : path;
    strncpy(out, name, outsz - 1);
    out[outsz - 1] = 0;
    char *dot = strrchr(out, '.');
    if (dot) *dot = 0;
}

static void make_default_outdir(const char *input_path, char *outdir, size_t outsz) {
    char base[256]; base_name(input_path, base, sizeof(base));
    snprintf(outdir, outsz, "%s_%s_%s", base, OUT_USER, OUT_ID);
}

static int process_one_file(const char *in_path, const char *out_dir) {
    size_t len = 0; char *buf = read_file(in_path, &len);
    if (!buf) return 0;

    Src src = { buf, len, 0 };
    Parser P = { &src };
    advance(&P);

    first_error_pos = 0;
    double result = 0.0;
    int ok = parse_expr(&P, &result);
    if (ok && P.cur.kind != T_EOF) { fail_if_first(P.cur.start_pos); ok = 0; }

    char base[256]; base_name(in_path, base, sizeof(base));
    char outpath[512];
    snprintf(outpath, sizeof(outpath), "%s/%s_%s_%s_%s.txt",
             out_dir, base, OUT_NAME, OUT_SUR, OUT_ID);
    ensure_dir(out_dir);

    FILE *fo = fopen(outpath, "wb");
    if (!fo) { free(buf); return 0; }

    if (!ok || first_error_pos) {
        fprintf(fo, "ERROR:%zu\n", first_error_pos ? first_error_pos : (src.len ? src.len : 1));
    } else {
        /* integer-like -> print as integer; else print with %.15g */
        double ri = round(result);
        if (fabs(result - ri) < 1e-12) fprintf(fo, "%.0f\n", ri);
        else fprintf(fo, "%.15g\n", result);
    }

    fclose(fo);
    free(buf);
    return 1;
}

/* ---- CLI ---- */
int main(int argc, char **argv) {
    const char *outdir_arg = NULL, *input_path = NULL;
    for (int i = 1; i < argc; ++i) {
        if ((strcmp(argv[i], "-o") == 0 || strcmp(argv[i], "--output-dir") == 0) && i + 1 < argc)
            outdir_arg = argv[++i];
        else
            input_path = argv[i];
    }
    if (!input_path) {
        fprintf(stderr, "Usage: %s [-o OUTDIR] input.txt\n", argv[0]);
        return 2;
    }

    char outdir[256];
    if (outdir_arg) {
        strncpy(outdir, outdir_arg, sizeof(outdir)-1);
        outdir[sizeof(outdir)-1] = '\0';
    } else {
        make_default_outdir(input_path, outdir, sizeof(outdir));
    }
    ensure_dir(outdir);

    return process_one_file(input_path, outdir) ? 0 : 1;
}




