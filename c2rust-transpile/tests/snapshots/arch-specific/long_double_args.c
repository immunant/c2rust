#include <stdarg.h>

typedef long double real;

int printf(const char *, ...);
long lroundl(long double);
int use_float128(__float128);

double callee(int n, long double x, const real y, __float128 z) {
    x += n;
    return (double)(x * y + z);
}

double knr(x)
    long double x;
{
    return (double)x;
}

double variadic(long double x, ...) {
    return (double)x;
}

typedef double callback(long double);

struct callbacks {
    callback *f;
    double (*g)(int, real, ...);
    double (*knr)();
};

double call(struct callbacks *c, real x) {
    printf("%Lf %f %Lf\n", x, 2.5, 1.5L);
    lroundl(x);
    use_float128(x);
    callee(1, x, 2, 3);
    knr(x);
    variadic(x, x, 1.5);
    callback *f = variadic == 0 ? c->f : knr;
    return f(x) + c->f(x) + c->g(1, x, x) + c->knr(x);
}
