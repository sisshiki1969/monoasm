//! `MemPage::last_code_block` is the block the last `finalize` closed.
//!
//! It used to be the last entry of a `Vec` that grew by one entry per page
//! at every `finalize` and was never read past its end. The bytes emitted
//! here are never executed, so the test is the same on every architecture.

use monoasm::{JitMemory, Pos};

#[test]
fn only_the_last_code_block_is_kept() {
    let mut jit = JitMemory::new();
    assert!(jit.last_code_block.is_none());

    for _ in 0..5 {
        jit.emitb(0x90);
    }
    jit.finalize();
    let (start, code_end, end) = jit.last_code_block.unwrap();
    assert_eq!(start, Pos::from(0));
    assert_eq!(code_end - start, 5);
    assert!(end - code_end < 16, "no constants or data were emitted");

    for _ in 0..3 {
        jit.emitb(0x90);
    }
    jit.finalize();
    let (start2, code_end2, end2) = jit.last_code_block.unwrap();
    // The second block starts where the first one ended, data included.
    assert_eq!(start2, end);
    assert_eq!(code_end2 - start2, 3);
    assert!(end2 - code_end2 < 16);

    // `finalize` closes a block on every page, written to or not.
    jit.select_page(1);
    let (start, code_end, end) = jit.last_code_block.unwrap();
    assert_eq!(code_end - start, 0);
    assert_eq!(end - start, 0);
}
