#[test]
pub fn test_asm_in_reorganized_header() {
    assert_eq!(unsafe { crate::wrapper::rust_round_trip(7) }, 7);
}
