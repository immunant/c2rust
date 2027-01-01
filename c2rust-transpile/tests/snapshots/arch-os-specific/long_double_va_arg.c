#include <stdarg.h>

double read_long_double(int n, ...) {
    va_list args;
    va_start(args, n);
    double x = (double)va_arg(args, long double);
    va_end(args);
    return x;
}

// pattern first seen in curl (mprintf.c)
double read_from_param(int is_long, va_list arglist) {
    if (is_long)
        return (double)va_arg(arglist, long double);
    else
        return va_arg(arglist, double);
}

long double read_from_pointer(va_list *ap) {
    return va_arg(*ap, long double);
}

void skip_long_double(va_list ap) {
    va_arg(ap, long double);
}

// This has a different ABI than `long double`, which is not supported.
double read_float128(va_list ap) {
    return (double)va_arg(ap, __float128);
}
