/// Declare functions from the C library. The syntax for this depends on the edition.
macro_rules! extern_c {
    ($($item:tt)*) => {
        #[link(name = "test")]
        unsafe extern "C" {
            $($item)*
        }
    };
}
pub(crate) use extern_c;
