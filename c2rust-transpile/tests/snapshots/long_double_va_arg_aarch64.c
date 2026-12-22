// `long double` is not an x87 number here, so its `va_arg` is not supported.
double read_long_double(__builtin_va_list ap) {
    return (double)__builtin_va_arg(ap, long double);
}

int after(void) {
    return 1;
}
