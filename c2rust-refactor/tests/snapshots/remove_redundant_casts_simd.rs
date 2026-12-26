use std::arch::x86_64::*;

unsafe fn shuffle(a: __m128i) -> __m128i {
    _mm_shuffle_epi32(a, 3 as i32)
}

fn main() {}
