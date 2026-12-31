#![allow(dead_code)]

const LEN: i32 = 2;

struct Buffer<const N: usize>([i32; N]);

fn function_body(x: i32, y: u8) {
    let literal = 4 as usize;
    let redundant = x as i32;
    let double = y as u32 as u64;
    let needed = x as usize;
}

// Anonymous constants have their own typeck results.
fn array_lengths() {
    let literal = [0i32; 4 as usize];
    let double = [0i32; 2u8 as u32 as usize];
    let needed = [0i32; LEN as usize];
    let block = [0i32; {
        let len = 3usize;
        let closure = || len as usize;
        3 as usize
    }];
    let nested = [0i32; [0u8; 4 as usize].len() as usize];
}

fn const_arguments() {
    let argument = Buffer::<{ 4 as usize }>([0; 4]);
}

// Inline constants share the typeck results of the enclosing function.
fn inline_constant() -> usize {
    const { 4usize as usize }
}

// Array lengths in types, and enum discriminants, aren't inside any function body.
static STATIC: [u8; 2 as usize] = [0; 2 as usize];

struct Fields {
    bytes: [u8; 3 as usize],
}

fn signature(bytes: [u8; 5 as usize]) {}

#[repr(i32)]
enum Discriminants {
    A = 1 as i32,
}

fn main() {}
