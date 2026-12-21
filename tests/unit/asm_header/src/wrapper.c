//! reorganize_definitions, emit_build_files
#include "barrier.h"

int round_trip(int value) {
    compiler_barrier();
    return value;
}
