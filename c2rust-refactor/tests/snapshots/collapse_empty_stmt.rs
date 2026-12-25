// Test collapsing of macros in statement position that expand to nothing or end in a semicolon.
// For both, rustc adds an empty statement for the semicolon after the invocation.

macro_rules! nothing {
    ($($t:tt)*) => {};
}

macro_rules! semi {
    ($e:expr) => {
        drop($e);
    };
}

macro_rules! nested {
    ($e:expr) => {
        nothing!($e);
        semi!($e);
        nothing!($e);
    };
}

fn only_nothing() {
    nothing!("a");
}

#[rustfmt::skip]
fn semicolon_in_source() {
    nothing!("a");;
    semi!(1);;
}

fn main() {
    nothing!("a");
    nothing!("b");
    semi!(1);
    let x = 2;
    semi!(x);
    nothing!("c");
    nested!(3);
    let f = || {
        nothing!("d");
        2
    };
    semi!(f());
    only_nothing();
    semicolon_in_source();
    nothing!("e");
}
