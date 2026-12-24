#include "knr_reorg_imports_types.h"

/* A K&R function with a parameter whose type comes from another header. */
static int sub(a, b)
int a;
ul b;
{
    return a - (int)b;
}
