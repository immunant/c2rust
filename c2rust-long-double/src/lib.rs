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

use core::arch::x86_64::__m128i;
use core::mem::{size_of, transmute, transmute_copy};

/// The explicit integer bit of an x87 significand, which binary128 leaves implicit.
const INTEGER_BIT: u64 = 1 << 63;

/// How much wider the binary128 fraction (112 bits) is than the x87 one (63 bits).
const EXTRA_FRACTION_BITS: u32 = 112 - 63;

const EXPONENT_MASK: u16 = 0x7fff;

/// A `long double` in the form that C passes as an argument, named or variadic.
///
/// The ABI passes a `long double` in memory, aligned to 16 bytes. It does the same for a struct
/// with misaligned fields, whereas it would pass 16 bytes of aligned integers in registers.
/// This doesn't work for return values, as C returns a `long double` in an x87 register.
///
/// The alignment comes from a vector instead of `align(16)`, as older toolchains, including
/// `nightly-2023-04-15`, don't align the stack slot for the latter.
#[derive(Clone, Copy)]
#[repr(C)]
pub struct LongDoubleArg([__m128i; 0], MisalignedFields);

#[derive(Clone, Copy)]
#[repr(C, packed)]
struct MisalignedFields(u32, u64, u32);

impl LongDoubleArg {
    /// Convert from binary128, rounding to the nearest x87 number with ties to even.
    ///
    /// # Safety
    ///
    /// `T` must be a binary128 type.
    pub unsafe fn new<T: Copy>(value: T) -> Self {
        let () = AssertSize::<T, 16>::OK;
        let (significand, sign_exponent) = narrow(transmute_copy(&value));
        transmute(u128::from(sign_exponent) << 64 | u128::from(significand))
    }

    /// Convert to binary128, which is exact.
    ///
    /// # Safety
    ///
    /// `T` must be a binary128 type.
    pub unsafe fn get<T: Copy>(self) -> T {
        let bits: u128 = transmute(self);
        from_bits(widen(bits as u64, (bits >> 64) as u16))
    }
}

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

/// Convert binary128 bits to an x87 significand, sign, and exponent.
///
/// This always rounds to nearest with ties to even, regardless of the current rounding mode.
/// NaNs become quiet and keep the upper bits of their payload.
fn narrow(bits: u128) -> (u64, u16) {
    let mut sign_exponent = (bits >> 112) as u16;
    let exponent = sign_exponent & EXPONENT_MASK;
    let fraction = bits & ((1 << 112) - 1);

    let integer_bit = if exponent == 0 { 0 } else { INTEGER_BIT };
    let mut significand = integer_bit | (fraction >> EXTRA_FRACTION_BITS) as u64;

    if exponent == EXPONENT_MASK {
        if fraction != 0 {
            significand |= 1 << 62;
        }
        return (significand, sign_exponent);
    }

    let half = 1 << (EXTRA_FRACTION_BITS - 1);
    let remainder = fraction & ((1 << EXTRA_FRACTION_BITS) - 1);
    if remainder > half || remainder == half && significand & 1 == 1 {
        significand = significand.wrapping_add(1);
        // The significand overflowed, or a subnormal was rounded up to a normal number.
        // The largest numbers correctly become infinity here.
        if significand == 0 || exponent == 0 && significand == INTEGER_BIT {
            significand = INTEGER_BIT;
            sign_exponent += 1;
        }
    }
    (significand, sign_exponent)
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
