//! allow_current_block

int irreducible_in_branch(int x, int n) {
    if (x > 0) {
        switch (n) {
        case 0: goto a;
        case 1: goto b;
        default: goto end;
        }
a:
        x = x * 3 + 1;
        if (x > 100)
            return x;
        goto b;
b:
        x = x * 5 + 2;
        if (x > 100)
            return x;
        goto a;
    }
end:
    return -x;
}
