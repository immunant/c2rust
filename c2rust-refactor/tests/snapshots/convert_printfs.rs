#![allow(unused)]

use ::core::ffi::{c_char, c_int, c_void};

extern "C" {
    // The transpiler emits foreign items without `#[no_mangle]`, because
    // items in an `extern` block are not name-mangled.
    fn printf(__format: *const c_char, ...) -> c_int;
    fn fprintf(stream: *mut c_void, __format: *const c_char, ...) -> c_int;
    static stderr: *mut c_void;
}

fn main() {
    unsafe {
        printf(b"plain\n\0".as_ptr() as *const c_char);
        printf(b"number %d\n\0".as_ptr() as *const c_char, 1);
        fprintf(
            stderr,
            b"error %s\n\0".as_ptr() as *const c_char,
            b"boom\0".as_ptr(),
        );
    }
}
