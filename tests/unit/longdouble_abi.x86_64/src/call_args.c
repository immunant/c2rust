// Call functions with `long double` parameters and return how many results are wrong.

#define COUNT 500

// `X(k)` has more significant bits than a `double`,
// but few enough that all of the sums are exact in a `long double`.
#define LOW (1.0 / (1LL << 46))
#define X(k) ((k) + 1024.0L + LOW)

struct sum_fns {
    double (*one)(long double);
    double (*mixed)(int, long double, double, long double, int);
    double (*spilled)(int, int, int, int, int, int, int, long double, int, long double);
    double (*variadic)(long double, int, ...);
    double (*knr)();
    double (*callback)(double (*)(void *, long double), void *, long double);
};

static double store(void *data, long double x) {
    *(double *)data = (double)(x - (double)x);
    return (double)x;
}

int check_sums(struct sum_fns *sum) {
    int wrong = 0;
    for (int k = 0; k < COUNT; k++) {
        // Don't pass the same value twice, as a function that looks for its argument in the wrong
        // place could find what an earlier call left there.
        long double x[10];
        for (int i = 0; i < 10; i++)
            x[i] = X(10 * k + i);
        double low = 0;

        wrong += sum->one(x[0]) != (double)x[0];
        wrong += sum->one(-k) != -k;
        wrong += sum->mixed(k, x[1], 0.5, x[2], 7) !=
                 (double)(k + 2 * x[1] + 1.5 + 4 * x[2] + 35);
        wrong += sum->spilled(1, 2, 3, 4, 5, 6, 7, x[3], 8, x[4]) !=
                 (double)(140 + 8 * x[3] + 72 + 10 * x[4]);
        wrong += sum->variadic(x[5], 0) != (double)x[5];
        wrong += sum->variadic(x[6], 3, x[7], -x[6], 1.5L) !=
                 (double)(x[6] + 6 + 3 * x[7] - 4 * x[6] + 7.5);
        wrong += sum->knr(k, x[8]) != (double)(k + 2 * x[8]);
        wrong += sum->callback(store, &low, x[9]) != (double)x[9] + 2 * (double)x[9];
        wrong += low != LOW;
    }
    return wrong;
}
