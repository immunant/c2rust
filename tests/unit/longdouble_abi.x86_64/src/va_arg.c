#include <stdarg.h>

// Split a `long double` into two `double`s that exactly add up to it.
static double *put_long_double(double *out, long double x) {
    *out = (double)x;
    out[1] = (double)(x - *out);
    return out + 2;
}

// Read an argument for each of `types`: `i`nt, `d`ouble, or `L`ong double.
void vread_args(double *out, const char *types, va_list ap) {
    for (; *types; types++) {
        switch (*types) {
        case 'i':
            *out++ = va_arg(ap, int);
            break;
        case 'd':
            *out++ = va_arg(ap, double);
            break;
        case 'L':
            out = put_long_double(out, va_arg(ap, long double));
            break;
        }
    }
}

void read_args(double *out, const char *types, ...) {
    va_list ap;
    va_start(ap, types);
    vread_args(out, types, ap);
    va_end(ap);
}

// `curl` reads its arguments like this.
static double read_as_double(int is_long, va_list arglist) {
    if (is_long)
        return (double)va_arg(arglist, long double);
    else
        return va_arg(arglist, double);
}

double read_long_double_as_double(int is_long, ...) {
    va_list arglist;
    va_start(arglist, is_long);
    double x = read_as_double(is_long, arglist);
    va_end(arglist);
    return x;
}

struct args {
    va_list ap;
};

static double *read_from_pointer(double *out, va_list *ap) {
    return put_long_double(out, va_arg(*ap, long double));
}

// Read (int, long double, long double, long double, int) using other forms of `va_list`s.
void read_other_forms(double *out, ...) {
    struct args args, *p = &args;
    va_list copy;

    va_start(args.ap, out);
    va_copy(copy, args.ap);

    *out++ = va_arg(args.ap, int);
    out = put_long_double(out, va_arg(args.ap, long double));
    out = put_long_double(out, va_arg(p->ap, long double));
    out = read_from_pointer(out, &p->ap);
    *out++ = va_arg(args.ap, int);
    va_end(args.ap);

    // Reading from the original must not have advanced the copy.
    (void)va_arg(copy, int);
    va_arg(copy, long double);
    out = put_long_double(out, va_arg(copy, long double));
    va_end(copy);
}

long double last_long_double;

void store_long_double(int n, ...) {
    va_list ap;
    va_start(ap, n);
    last_long_double = va_arg(ap, long double);
    va_end(ap);
}
