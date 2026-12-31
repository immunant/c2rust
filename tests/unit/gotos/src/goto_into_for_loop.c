//! allow_current_block

// Reduced from jq's `jvp_strtod`.
int goto_into_for_loop(const char *s) {
    int c;
    int nd = 0;
    int value = 0;

    for (; (c = *s) >= '0' && c <= '9'; nd++, s++) {}
    if (c == '.') {
        c = *++s;
        if (!nd) {
            if (c > '0' && c <= '9')
                goto have_dig;
            goto dig_done;
        }
        for (; c >= '0' && c <= '9'; c = *++s) {
have_dig:
            value = value * 10 + (c - '0');
        }
    }
dig_done:
    return value;
}
