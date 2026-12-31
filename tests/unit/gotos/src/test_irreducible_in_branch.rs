use crate::irreducible_in_branch::rust_irreducible_in_branch;
use std::ffi::c_int;

#[link(name = "test")]
unsafe extern "C" {
    fn irreducible_in_branch(_: c_int, _: c_int) -> c_int;
}

#[test]
pub fn test_irreducible_in_branch() {
    for x in 0..20 {
        for n in 0..3 {
            unsafe {
                assert_eq!(rust_irreducible_in_branch(x, n), irreducible_in_branch(x, n));
            }
        }
    }
}
