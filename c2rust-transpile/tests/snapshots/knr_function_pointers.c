struct S {
    int a, b, c;
};

// A function pointer type without a prototype (K&R style).
typedef struct S (*knr_fp)();

struct S get_s(void) {
    struct S s = {1, 2, 3};
    return s;
}

int get_int(void) {
    return 4;
}

int call_knr(void) {
    knr_fp f = (knr_fp)get_s;
    struct S s = f();
    int (*g)() = get_int;
    return s.a + s.b + s.c + g();
}
