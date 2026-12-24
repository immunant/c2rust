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

// A K&R function definition.
int sub(a, b)
int a;
int b;
{
    return a - b;
}

// A K&R function definition with a parameter narrower than `int`.
int narrow(c)
unsigned char c;
{
    return c;
}

int call_knr(void) {
    knr_fp f = (knr_fp)get_s;
    struct S s = f();
    int (*g)() = get_int;
    // An explicit cast of a K&R-defined function.
    int (*h)() = (int (*)())sub;
    // A direct call of a K&R function with a narrow parameter.
    unsigned char c = 5;
    return s.a + s.b + s.c + g() + h(3, 1) + narrow(c);
}
