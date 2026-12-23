fn main() {
    let (mut i, mut j, mut k): (i32, i32, i32);

    i = 0;
    'a: while (i < 10) {
        println!("{}", i);
        i = i + 1;
    }

    j = 0;
    'b: while (j < 10) {
        println!("{}", j);
        j = j + 2;
    }

    k = 0;
    'c: while (k < 10) {
        k += 2;
        println!("{}", k);
        k = k + 1;
    }
}

const LIMIT: i32 = 10;

fn g(_: i32) {}

fn before_other_statements() {
    let mut i: i32;
    i = 0;
    while i < 10 {
        g(i);
        i += 1;
    }
    g(0);
}

fn nested(n: i32, step: i32) {
    let (mut i, mut j): (i32, i32);
    i = 0;
    while i < n - 1 {
        j = i;
        while j <= LIMIT {
            g(j);
            j += step;
        }
        i += 1;
    }
}

fn changing_end(mut n: i32) {
    let mut i: i32;
    i = 0;
    while i < n {
        n -= 1;
        i += 1;
    }
}

fn changing_end_through_pointer(mut n: i32) {
    let p: *mut i32 = &mut n;
    let mut i: i32;
    i = 0;
    while i < n {
        unsafe { *p -= 1 };
        i += 1;
    }
}

unsafe fn changing_end_behind_pointer(n: *mut i32) {
    let mut i: i32;
    i = 0;
    while i < *n {
        *n -= 1;
        i += 1;
    }
}

fn changing_step() {
    let mut step: i32 = 1;
    let mut i: i32;
    i = 0;
    while i < 10 {
        step *= 2;
        i += step;
    }
}

fn step_is_induction_variable() {
    let mut i: i32;
    i = 1;
    while i < 10 {
        i += i;
    }
}

fn continue_before_increment(mut retries: i32) {
    let mut i: i32;
    i = 0;
    while i < 10 {
        if retries > 0 {
            retries -= 1;
            continue;
        }
        i += 1;
    }
}

fn continue_in_inner_loop() {
    let mut i: i32;
    i = 0;
    while i < 10 {
        for j in 0..i {
            if j == 5 {
                continue;
            }
            g(j);
        }
        i += 1;
    }
}

fn float() {
    let mut x: f64;
    x = 0.0;
    while x < 1.0 {
        x += 0.25;
    }
}

fn inside_closure() {
    let count = |mut n: i32| {
        let mut i: i32;
        i = 0;
        while i < n {
            (|| n -= 1)();
            i += 1;
        }
    };
    count(10);
}
