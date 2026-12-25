unsafe fn f() {}

unsafe trait T {
    unsafe fn method(&self);
}

struct S;

unsafe impl T for S {
    unsafe fn method(&self) {}
}

impl S {
    unsafe fn inherent(&self) {}
}

fn main() {}
