#include <stdarg.h>

// Functions with `long double` parameters, which are called by C and by translated functions.
// Each one adds up its arguments, multiplied by their position to detect if they are mixed up.

double sum_one(long double a) {
    a *= 1; // Parameters are mutable.
    return (double)a;
}

double sum_mixed(int a, long double b, double c, const long double d, int e) {
    long double sum = a + 2 * b + 3 * c + 4 * d + 5 * e;
    return (double)sum;
}

// The last `int` before each `long double` is on the stack, so there is padding between them.
double sum_spilled(int a, int b, int c, int d, int e, int f, int g, long double h, int i,
                   long double j) {
    long double sum = a + 2 * b + 3 * c + 4 * d + 5 * e + 6 * f + 7 * g + 8 * h + 9 * i + 10 * j;
    return (double)sum;
}

typedef long double real;

double sum_variadic(real a, int n, ...) {
    va_list ap;
    va_start(ap, n);
    long double sum = a + 2 * n;
    for (int i = 0; i < n; i++)
        sum += (i + 3) * va_arg(ap, real);
    va_end(ap);
    return (double)sum;
}

double sum_knr(a, b)
    int a;
    long double b;
{
    long double sum = a + 2 * b;
    return (double)sum;
}

typedef double callback(void *data, long double x);

double sum_callback(callback *f, void *data, long double x) {
    return f(data, x) + 2 * (double)x;
}
