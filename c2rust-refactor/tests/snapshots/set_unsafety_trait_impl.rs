use std::alloc::{GlobalAlloc, Layout, System};

struct A;

unsafe impl GlobalAlloc for A {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        System.alloc(layout)
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        System.dealloc(ptr, layout)
    }
}

struct S;

impl Drop for S {
    fn drop(&mut self) {}
}

trait T {
    fn method(&self);
}

impl T for S {
    fn method(&self) {}
}

fn main() {}
