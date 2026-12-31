use crate::goto_into_for_loop::rust_goto_into_for_loop;
use std::ffi::{c_char, c_int};

#[link(name = "test")]
unsafe extern "C" {
    fn goto_into_for_loop(_: *const c_char) -> c_int;
}

#[test]
pub fn test_goto_into_for_loop() {
    let cases = [
        (c"", 0),
        (c"12", 0),
        (c".", 0),
        (c".0", 0),
        (c".3", 3),
        (c".345", 345),
        (c"1.", 0),
        (c"1.2", 2),
        (c"12.345x", 345),
    ];
    for (input, expected) in cases {
        unsafe {
            assert_eq!(goto_into_for_loop(input.as_ptr()), expected);
            assert_eq!(rust_goto_into_for_loop(input.as_ptr()), expected);
        }
    }
}
