// These functions are only meant to be called in C,
// as they depend on the memory layout of `long double`.

void copy_long_double_arg(long double x, unsigned char *x87) {
    __builtin_memcpy(x87, &x, 10);
}

void binary128_to_x87(const unsigned char *binary128, unsigned char *x87) {
    __float128 x;
    __builtin_memcpy(&x, binary128, 16);
    copy_long_double_arg((long double)x, x87);
}
