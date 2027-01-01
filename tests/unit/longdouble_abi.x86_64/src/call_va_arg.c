// Call variadic functions with `long double`s and return how many results are wrong.

#define COUNT 1000

typedef void read_args_fn(double *out, const char *types, ...);
typedef double read_long_double_as_double_fn(int is_long, ...);
typedef void read_other_forms_fn(double *out, ...);
typedef void store_long_double_fn(int n, ...);

// `HI(k) + LO` is exact as a `long double`, and rounds to `HI(k)` as a `double`.
#define HI(k) ((k) + 1024.0)
#define LO (1.0 / (1LL << 50))
#define LD(k) ((long double)HI(k) + LO)

static int count_wrong(const double *actual, const double *expected, int n) {
    int wrong = 0;
    for (int i = 0; i < n; i++)
        wrong += actual[i] != expected[i];
    return wrong;
}

int check_read_args(read_args_fn *read_args) {
    int wrong = 0;
    for (int k = 0; k < COUNT; k++) {
        double out[32];

        // The `long double`s are on the stack even though there are registers left.
        double mixed[] = {k, HI(k), LO, 0.5, HI(k + 1), LO, k + 1};
        read_args(out, "iLdLi", k, LD(k), 0.5, LD(k + 1), k + 1);
        wrong += count_wrong(out, mixed, 7);

        // The fifth `int` is on the stack, so there is padding before the `long double`,
        // and the last `int` directly follows it.
        double spilled_ints[] = {1, 2, 3, 4, 5, HI(k), LO, 6, HI(-k), LO};
        read_args(out, "iiiiiLiL", 1, 2, 3, 4, 5, LD(k), 6, LD(-k));
        wrong += count_wrong(out, spilled_ints, 10);

        // Same for the ninth `double`.
        double spilled_doubles[] = {1, 2, 3, 4, 5, 6, 7, 8, 9, HI(k), LO, 10, 11, HI(k), LO};
        read_args(out, "dddddddddLdiL", 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, LD(k), 10.0,
                  11, LD(k));
        wrong += count_wrong(out, spilled_doubles, 15);
    }
    return wrong;
}

int check_read_long_double_as_double(read_long_double_as_double_fn *read) {
    int wrong = 0;
    for (int k = 0; k < COUNT; k++) {
        wrong += read(1, LD(k)) != HI(k);
        wrong += read(0, HI(k)) != HI(k);
    }
    return wrong;
}

int check_read_other_forms(read_other_forms_fn *read_other_forms) {
    int wrong = 0;
    for (int k = 0; k < COUNT; k++) {
        double out[10];
        double expected[] = {k, HI(k), LO, HI(k + 1), LO, HI(k + 2), LO, 7, HI(k + 1), LO};
        read_other_forms(out, k, LD(k), LD(k + 1), LD(k + 2), 7);
        wrong += count_wrong(out, expected, 10);
    }
    return wrong;
}

// These functions are only meant to be called in C,
// as they depend on the memory layout of `long double`.

void call_with_bytes(store_long_double_fn *f, const unsigned char *x87) {
    long double x;
    __builtin_memcpy(&x, x87, 10);
    f(0, x);
}

void x87_to_binary128(const unsigned char *x87, unsigned char *binary128) {
    long double x;
    __builtin_memcpy(&x, x87, 10);
    __float128 y = x;
    __builtin_memcpy(binary128, &y, 16);
}
