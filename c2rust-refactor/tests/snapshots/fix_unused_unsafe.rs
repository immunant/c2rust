fn main() {
    // Has unsafe operations, shouldn't be modified.
    unsafe {
        let val = 123;
        let ptr = &val as *const i32;
        let _safe_val = *ptr;
    }

    unsafe {
        // Block expr with no comment and no declarations, block should be
        // removed but contents kept.
        unit();
        unit();
    }

    // Variables should stay in the block, or they could shadow the outer ones.
    let x = 5;
    unsafe {
        let x = 99;
        tail_expr(x);
    }
    tail_expr(x);

    unsafe {
        // Same for items, which could also conflict with the outer ones.
        fn unit() {}
        unit();
    }
    unit();

    // Empty block expr should stay a block, empty block statement can be
    // removed entirely.
    let _ = unsafe {};
    unsafe {}

    // Has a comment, shouldn't be removed.
    unsafe {}

    unsafe {
        // Contains a destructor, keep the block to avoid changing drop order.
        let _string = String::from("string");
    }

    // Block expr with no statements, we can remove the block.
    let _ = unsafe { 5 + 5 };

    let _ = unsafe {
        // Comment on the tail expr, keep the block because it's not easy to
        // lift the comment to the outer statement.
        5 + 5
    };

    // Block expr with statements, keep the block.
    let _ = unsafe {
        let _ = 5;
        5 + 5
    };

    unsafe {
        // Contains a comment but no body. In theory we'd like to preserve this,
        // but it's hard to detect the comment since it doesn't have an AST node
        // it's attached to. For now we allow this to be deleted.
    }

    unsafe {
        unsafe {
            // Nested unsafe blocks. Not that hard to handle, but also not a
            // case that we need to cover since c2rust doesn't generate code
            // like this and later refactoring is unlikely to introduce it.
            let y = 99;
        }
    }

    unsafe {
        // Trailing expr in an unsafe block used as a statement, make sure we
        // don't just remove the block since that would turn the statement into
        // an expression.
        // TODO: Why is there extra whitespace between lines of the comment?
        1 + 2
    };
}

fn unit() {}

// The block is the return value, so it can't be turned into a statement.
fn tail_expr(v: i32) -> i32 {
    unsafe { v + 1 }
}

// Same, but there are other statements, so the block should be kept.
fn tail_expr_with_stmts(v: i32) -> i32 {
    unsafe {
        unit();
        v + 1
    }
}

// The value of an inner block, not of the function.
fn inner_tail_expr(v: i32) -> i32 {
    let w = {
        unit();
        unsafe { v + 1 }
    };
    if w > 5 {
        unsafe { w * 2 }
    } else {
        unsafe { w * 3 }
    }
}

// The last statement of the function, but it has no value, so the block can be
// removed.
fn tail_without_value() {
    unsafe {
        unit();
        unit();
    }
}

// No semicolon, but not the last statement of the function.
fn not_tail() -> i32 {
    unsafe { unit() }
    7
}
