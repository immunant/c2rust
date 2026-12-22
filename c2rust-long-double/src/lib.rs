//! C ABI support for the x87 80-bit `long double` of the x86-64 System V ABI.
//!
//! C2Rust translates `long double` to `f128::f128`, an IEEE binary128 number,
//! while C passes it as an 80-bit x87 number in a 16-byte, 16-byte aligned
//! stack slot. This crate converts between the two where values cross the ABI.
//!
//! The functions are generic over the binary128 type `T` so that this crate
//! doesn't depend on `f128`, which needs a C compiler and `libquadmath`.
//! `T` must have the size and representation of binary128.

#![no_std]
#![cfg(all(target_arch = "x86_64", target_pointer_width = "64", not(windows)))]

use core::mem::{size_of, transmute_copy};

/// The explicit integer bit of an x87 significand, which binary128 leaves implicit.
const INTEGER_BIT: u64 = 1 << 63;

/// How much wider the binary128 fraction (112 bits) is than the x87 one (63 bits).
const EXTRA_FRACTION_BITS: u32 = 112 - 63;

const EXPONENT_MASK: u16 = 0x7fff;

struct AssertSize<T, const SIZE: usize>(T);

impl<T, const SIZE: usize> AssertSize<T, SIZE> {
    const OK: () = assert!(size_of::<T>() == SIZE, "type has an unexpected size");
}

/// Convert an x87 number to binary128 bits. This is exact.
///
/// Both formats have the same exponent range and bias,
/// so subnormals stay subnormal and only the significand changes.
fn widen(significand: u64, sign_exponent: u16) -> u128 {
    let sign = sign_exponent & !EXPONENT_MASK;
    let mut exponent = sign_exponent & EXPONENT_MASK;
    let mut fraction = u128::from(significand & !INTEGER_BIT) << EXTRA_FRACTION_BITS;
    match (exponent, significand & INTEGER_BIT != 0) {
        // A "pseudo-denormal" has the value it would have with an exponent of 1.
        (0, true) => exponent = 1,
        // The CPU rejects a clear integer bit with any other exponent as an invalid operand.
        (1.., false) => {
            exponent = EXPONENT_MASK;
            fraction = 1 << 111;
        }
        _ => {}
    }
    u128::from(sign | exponent) << 112 | fraction
}

unsafe fn from_bits<T: Copy>(bits: u128) -> T {
    let () = AssertSize::<T, 16>::OK;
    transmute_copy(&bits)
}

/// `__va_list_tag` from the x86-64 System V ABI.
#[repr(C)]
struct VaListTag {
    gp_offset: u32,
    fp_offset: u32,
    overflow_arg_area: *mut u8,
    reg_save_area: *mut u8,
}

/// Read a `long double` from a `va_list`, like `va_arg(ap, long double)`.
///
/// # Safety
///
/// `V` must be the type that `core` uses for a C `va_list` object itself:
/// `VaListImpl` in older toolchains, and `VaList` since that was removed.
/// The next argument must be a `long double`.
/// `T` must be a binary128 type.
pub unsafe fn va_arg<V, T: Copy>(ap: &mut V) -> T {
    let () = AssertSize::<V, { size_of::<VaListTag>() }>::OK;
    let ap = &mut *(ap as *mut V).cast::<VaListTag>();

    // A `long double` is never passed in a register.
    let misalignment = ap.overflow_arg_area as usize % 16;
    let arg = ap.overflow_arg_area.add((16 - misalignment) % 16);
    ap.overflow_arg_area = arg.add(16);

    let significand = arg.cast::<u64>().read();
    let sign_exponent = arg.add(8).cast::<u16>().read();
    from_bits(widen(significand, sign_exponent))
}
