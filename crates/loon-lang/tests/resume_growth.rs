//! A clause that resumes from several branches must not retain anything per
//! resume.
//!
//! Every `[resume ..]` below is the last thing its branch does, so the clause's
//! frame is finished and has to go. If it stays, the frame stack grows by one
//! per request, and each perform to the OUTER handler copies that whole stack
//! into a continuation on the heap: quadratic memory (33 GB in one real run).
//! The outer handler matters: without it each capture stops at the nearest
//! leaked frame and stays small.

use loon_lang::eir::vm::{eval_eir, HeapStats};

/// `n` requests to a clause with body `clause`, each also performing `Mem.get`
/// through a handler further out. Returns the printed sum and the heap stats.
fn run(clause: &str, n: usize) -> (String, HeapStats) {
    let src = format!(
        "[effect Mem [get [] Int]] \
         [effect Ask [num [Int] Int]] \
         [fn with-mem [thunk] [handle [thunk] [Mem.get] [resume 1]]] \
         [fn with-ask [thunk] [handle [thunk] [Ask.num t] {clause}]] \
         [fn work [i acc] \
           [if [<= i 0] acc [recur [- i 1] [+ acc [+ [Mem.get] [Ask.num i]]]]]] \
         [fn main [] \
           [println [with-mem [fn [] [with-ask [fn [] [work {n} 0]]]]]]]"
    );
    let result = eval_eir(&src).expect("runs");
    (result.output.join("\n"), result.heap_stats)
}

/// Doubling the requests must leave the frame stack alone and at most double
/// the heap. Nothing is collected, so bytes allocated are bytes retained.
fn assert_linear(clause: &str, sum: impl Fn(usize) -> usize) {
    let (n1, n2) = (100, 200);
    let (out1, small) = run(clause, n1);
    let (out2, large) = run(clause, n2);
    assert_eq!(out1, sum(n1).to_string(), "{clause}");
    assert_eq!(out2, sum(n2).to_string(), "{clause}");
    assert_eq!(
        small.max_frames, large.max_frames,
        "frames grew with the number of requests: {clause}"
    );
    assert!(
        large.total_bytes <= small.total_bytes * 21 / 10,
        "heap grew faster than linearly, {} -> {} bytes: {clause}",
        small.total_bytes,
        large.total_bytes
    );
}

#[test]
fn one_resume_site_is_linear() {
    // The form that always worked, as the control.
    assert_linear("[resume [if [> t 50] 5 6]]", |n| n + 5 * (n - 50) + 6 * 50);
}

#[test]
fn a_resume_in_each_if_branch_is_linear() {
    assert_linear("[if [> t 50] [resume 5] [resume 6]]", |n| {
        n + 5 * (n - 50) + 6 * 50
    });
}

#[test]
fn resumes_in_nested_branches_are_linear() {
    assert_linear(
        "[if [> t 50] [do [let a 5] [resume a]] \
           [match t 1 [resume 7] _ [if [> t 25] [resume 6] [resume 8]]]]",
        |n| n + 5 * (n - 50) + 6 * 25 + 8 * 24 + 7,
    );
}

#[test]
fn a_branch_that_uses_what_resume_returns_still_does() {
    // Only the last request resumes in the middle of its branch; the 100 has to
    // be added after the rest of the body is done.
    let (out, _) = run("[if [> t 1] [resume 5] [+ 100 [resume 6]]]", 10);
    assert_eq!(out, (10 + 9 * 5 + 6 + 100).to_string());
}
