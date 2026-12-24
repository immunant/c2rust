//! feature_c_variadic

use crate::args::{
    rust_sum_callback, rust_sum_knr, rust_sum_mixed, rust_sum_one, rust_sum_spilled,
    rust_sum_variadic,
};
use crate::call_args::{rust_check_sums, sum_fns};
use crate::extern_args::{
    rust_call_extern, rust_print_issue_1723, rust_print_issue_828, rust_print_long_doubles,
};
use crate::test_extern_c::extern_c;
use c2rust_long_double::LongDoubleArg;
use f128::f128;
use std::ffi::{c_char, c_double, c_int, c_uchar, c_ulong, c_void, CStr};

type Callback = unsafe extern "C" fn(*mut c_void, LongDoubleArg) -> c_double;

extern_c! {
    fn sum_one(_: LongDoubleArg) -> c_double;
    fn sum_mixed(_: c_int, _: LongDoubleArg, _: c_double, _: LongDoubleArg, _: c_int) -> c_double;
    fn sum_spilled(
        _: c_int,
        _: c_int,
        _: c_int,
        _: c_int,
        _: c_int,
        _: c_int,
        _: c_int,
        _: LongDoubleArg,
        _: c_int,
        _: LongDoubleArg,
    ) -> c_double;
    fn sum_variadic(_: LongDoubleArg, _: c_int, ...) -> c_double;
    fn sum_knr(_: c_int, _: LongDoubleArg) -> c_double;
    fn sum_callback(_: Option<Callback>, _: *mut c_void, _: LongDoubleArg) -> c_double;

    fn check_sums(_: *mut sum_fns) -> c_int;
    fn call_extern(out: *mut c_double, x: LongDoubleArg) -> c_int;
    fn print_long_doubles(out: *mut c_char, size: c_ulong, x: LongDoubleArg);
    fn print_issue_828(out: *mut c_char, size: c_ulong);
    fn print_issue_1723(out: *mut c_char, size: c_ulong);

    fn copy_long_double_arg(x: LongDoubleArg, x87: *mut c_uchar);
    fn binary128_to_x87(binary128: *const c_uchar, x87: *mut c_uchar);
}

type Knr = unsafe extern "C" fn(c_int, LongDoubleArg) -> c_double;

unsafe fn erase_params(f: Knr) -> Option<unsafe extern "C" fn() -> c_double> {
    std::mem::transmute(f)
}

unsafe fn c_fns() -> sum_fns {
    sum_fns {
        one: Some(sum_one),
        mixed: Some(sum_mixed),
        spilled: Some(sum_spilled),
        variadic: Some(sum_variadic),
        knr: erase_params(sum_knr),
        callback: Some(sum_callback),
    }
}

unsafe fn rust_fns() -> sum_fns {
    sum_fns {
        one: Some(rust_sum_one),
        mixed: Some(rust_sum_mixed),
        spilled: Some(rust_sum_spilled),
        variadic: Some(rust_sum_variadic),
        knr: erase_params(rust_sum_knr),
        callback: Some(rust_sum_callback),
    }
}

#[test]
pub fn test_c_calls_c() {
    unsafe { assert_eq!(check_sums(&mut c_fns()), 0) }
}

#[test]
pub fn test_c_calls_rust() {
    unsafe { assert_eq!(check_sums(&mut rust_fns()), 0) }
}

#[test]
pub fn test_rust_calls_c() {
    unsafe { assert_eq!(rust_check_sums(&mut c_fns()), 0) }
}

#[test]
pub fn test_rust_calls_rust() {
    unsafe { assert_eq!(rust_check_sums(&mut rust_fns()), 0) }
}

#[test]
pub fn test_call_extern() {
    for x in [0.0, 1.0, -1.0, 123456.75, -0.125, 1e15] {
        let mut expected = [0.0; 16];
        let mut actual = [0.0; 16];
        unsafe {
            let x = LongDoubleArg::new(f128::new(x));
            let count = call_extern(expected.as_mut_ptr(), x);
            assert_eq!(rust_call_extern(actual.as_mut_ptr(), x), count);
        }
        assert_eq!(actual, expected);
    }
}

fn read_string(print: impl FnOnce(*mut c_char, c_ulong)) -> String {
    let mut buffer = [0; 256];
    print(buffer.as_mut_ptr(), buffer.len() as c_ulong);
    let string = unsafe { CStr::from_ptr(buffer.as_ptr()) };
    string.to_str().unwrap().to_owned()
}

#[test]
pub fn test_print_long_doubles() {
    let values = [0.0, 1.0, -0.1, 1e300, f64::MIN_POSITIVE, f64::INFINITY, f64::NAN];
    for x in values {
        unsafe {
            let x = LongDoubleArg::new(f128::new(x));
            assert_eq!(
                read_string(|out, size| rust_print_long_doubles(out, size, x)),
                read_string(|out, size| print_long_doubles(out, size, x)),
            );
        }
    }
}

#[test]
pub fn test_issue_828() {
    let expected = "0.017453\n57.295780\n";
    unsafe {
        assert_eq!(read_string(|out, size| print_issue_828(out, size)), expected);
        assert_eq!(read_string(|out, size| rust_print_issue_828(out, size)), expected);
    }
}

#[test]
pub fn test_issue_1723() {
    let expected = "long double: 3.1415926536\nvia double: 3.1415926536\n";
    unsafe {
        assert_eq!(read_string(|out, size| print_issue_1723(out, size)), expected);
        assert_eq!(read_string(|out, size| rust_print_issue_1723(out, size)), expected);
    }
}

fn from_bits(bits: u128) -> f128 {
    unsafe { std::mem::transmute(bits) }
}

/// Check that C receives the same value that it would get from converting a `__float128`,
/// and that this survives a round trip.
fn check_conversion(bits: u128) {
    let mut expected = [0; 10];
    let mut actual = [0; 10];
    let mut round_trip = [0; 10];
    unsafe {
        binary128_to_x87(bits.to_ne_bytes().as_ptr(), expected.as_mut_ptr());
        let arg = LongDoubleArg::new(from_bits(bits));
        copy_long_double_arg(arg, actual.as_mut_ptr());
        let arg = LongDoubleArg::new(arg.get::<f128>());
        copy_long_double_arg(arg, round_trip.as_mut_ptr());
    }
    assert_eq!(actual, expected, "{bits:#034x}");
    assert_eq!(round_trip, expected, "{bits:#034x}");
}

#[test]
pub fn test_conversion_edge_cases() {
    let max_fraction = (1 << 112) - 1;
    // The x87 fraction has 49 fewer bits, so `1 << 48` is halfway between two numbers.
    let fractions = [
        0,
        1,
        (1 << 48) - 1,
        1 << 48,
        (1 << 48) + 1,
        1 << 49,
        (1 << 49) + (1 << 48) - 1,
        (1 << 49) + (1 << 48),
        1 << 111,
        max_fraction - (1 << 48),
        max_fraction - (1 << 48) + 1,
        max_fraction,
    ];
    for exponent in [0, 1, 2, 0x3ffe, 0x3fff, 0x4000, 0x7ffd, 0x7ffe, 0x7fff] {
        for fraction in fractions {
            for sign in [0, 1 << 127] {
                check_conversion(sign | exponent << 112 | fraction);
            }
        }
    }
}

#[test]
pub fn test_conversion_random() {
    // splitmix64
    let mut state = 0u64;
    let mut random = || {
        state = state.wrapping_add(0x9e37_79b9_7f4a_7c15);
        let z = (state ^ state >> 30).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        let z = (z ^ z >> 27).wrapping_mul(0x94d0_49bb_1331_11eb);
        u128::from(z ^ z >> 31)
    };
    for _ in 0..100_000 {
        check_conversion(random() << 64 | random());
    }
}
