//! feature_c_variadic, feature_raw_ref_op

use crate::test_extern_c::extern_c;
use crate::va_arg::{
    rust_last_long_double, rust_read_args, rust_read_long_double_as_double, rust_read_other_forms,
    rust_store_long_double,
};
use std::ffi::{c_char, c_double, c_int, c_uchar};

type ReadArgs = unsafe extern "C" fn(*mut c_double, *const c_char, ...);
type ReadLongDoubleAsDouble = unsafe extern "C" fn(c_int, ...) -> c_double;
type ReadOtherForms = unsafe extern "C" fn(*mut c_double, ...);
type StoreLongDouble = unsafe extern "C" fn(c_int, ...);

extern_c! {
    fn read_args(_: *mut c_double, _: *const c_char, ...);
    fn read_long_double_as_double(_: c_int, ...) -> c_double;
    fn read_other_forms(_: *mut c_double, ...);

    fn check_read_args(_: ReadArgs) -> c_int;
    fn check_read_long_double_as_double(_: ReadLongDoubleAsDouble) -> c_int;
    fn check_read_other_forms(_: ReadOtherForms) -> c_int;

    fn call_with_bytes(_: StoreLongDouble, x87: *const c_uchar);
    fn x87_to_binary128(x87: *const c_uchar, binary128: *mut c_uchar);
}

#[test]
pub fn test_read_args() {
    unsafe {
        assert_eq!(check_read_args(read_args), 0);
        assert_eq!(check_read_args(rust_read_args), 0);
    }
}

#[test]
pub fn test_read_long_double_as_double() {
    unsafe {
        assert_eq!(check_read_long_double_as_double(read_long_double_as_double), 0);
        assert_eq!(check_read_long_double_as_double(rust_read_long_double_as_double), 0);
    }
}

#[test]
pub fn test_read_other_forms() {
    unsafe {
        assert_eq!(check_read_other_forms(read_other_forms), 0);
        assert_eq!(check_read_other_forms(rust_read_other_forms), 0);
    }
}

/// The value read by Rust must be the same as the one C gets by converting to `__float128`.
#[test]
pub fn test_va_arg_is_exact() {
    let significands = [
        0,
        1,
        1 << 62,
        (1 << 63) - 1,
        1 << 63,
        (1 << 63) + 1,
        0xc90f_daa2_2168_c235,
        u64::MAX,
    ];
    let exponents = [0, 1, 0x3ffe, 0x3fff, 0x4000, 0x7ffe, 0x7fff];
    for significand in significands {
        for exponent in exponents {
            for sign in [0, 0x8000] {
                let bytes = |exponent: u16| {
                    let mut x87 = [0; 10];
                    x87[..8].copy_from_slice(&u64::to_le_bytes(significand));
                    x87[8..].copy_from_slice(&u16::to_le_bytes(sign | exponent));
                    x87
                };
                let has_integer_bit = significand >> 63 == 1;
                let is_nan = exponent == 0x7fff && significand << 1 != 0;
                let is_invalid = exponent != 0 && !has_integer_bit;
                // libgcc doesn't handle an exponent of 0 with the integer bit set,
                // which the CPU treats like an exponent of 1.
                let equivalent_exponent = exponent.max(has_integer_bit as u16);

                let x87 = bytes(exponent);
                let mut expected = [0; 16];
                let actual = unsafe {
                    x87_to_binary128(bytes(equivalent_exponent).as_ptr(), expected.as_mut_ptr());
                    call_with_bytes(rust_store_long_double, x87.as_ptr());
                    rust_last_long_double.into_inner()
                };
                if is_nan || is_invalid {
                    let magnitude = u128::from_le_bytes(actual) << 1 >> 1;
                    assert!(magnitude > 0x7fff << 112, "{x87:x?} should be a NaN");
                } else {
                    assert_eq!(actual, expected, "{x87:x?}");
                }
            }
        }
    }
}
