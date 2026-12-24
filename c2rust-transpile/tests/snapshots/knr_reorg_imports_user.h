#include "knr_reorg_imports.h"

/* Taking the address of a K&R function transmutes it, which needs the
 * types of its parameters to be imported into this header's module. */
static void *addr_of_sub(void) {
    return (void *)sub;
}
