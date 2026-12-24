#include <math.h>
#include <stdio.h>

// Calls to C functions, which are not translated.

// These are in `args.c`, and the translated version of this file still calls the C ones.
double sum_one(long double a);
double sum_mixed(int a, long double b, double c, const long double d, int e);
double sum_spilled(int a, int b, int c, int d, int e, int f, int g, long double h, int i,
                   long double j);
double sum_variadic(long double a, int n, ...);
double sum_callback(double (*f)(void *data, long double x), void *data, long double x);

static double negate(void *data, long double x) {
    return (double)-x;
}

// Returns the number of results.
int call_extern(double *out, long double x) {
    double *start = out;
    *out++ = sum_one(x);
    *out++ = sum_mixed(1, x + 1, 2.5, -x, 3);
    *out++ = sum_spilled(1, 2, 3, 4, 5, 6, 7, x + 2, 8, x + 3);
    *out++ = sum_variadic(x + 4, 2, x + 5, x * x);
    *out++ = sum_callback(negate, 0, x + 6);
    *out++ = (&sum_one)(x + 7);
    *out++ = lroundl(x + 8);
    *out++ = ilogbl(x + 9);
    *out++ = nexttowardf(1.0f, x + 10);
    return out - start;
}

void print_long_doubles(char *out, unsigned long size, long double x) {
    snprintf(out, size, "%Lf %d %.20Lg %f %d %d %d %La %s", x, 1, -x, 2.5, 3, 4, 5, x / 1024,
             "end");
}

// See #828.
#ifndef M_PIl
#define M_PIl 3.141592653589793238462643383279502884L
#endif
#define _PI_180 (M_PIl / 180.0)
#define _180_PI (180.0 / M_PIl)

void print_issue_828(char *out, unsigned long size) {
    int n = snprintf(out, size, "%LF\n", _PI_180);
    snprintf(out + n, size - n, "%LF\n", _180_PI);
}

// See #1723.
void print_issue_1723(char *out, unsigned long size) {
    long double ld = 3.1415926535897932384626433832795L;
    int n = snprintf(out, size, "long double: %.10Lf\n", ld);
    snprintf(out + n, size - n, "via double: %.10f\n", (double)ld);
}
