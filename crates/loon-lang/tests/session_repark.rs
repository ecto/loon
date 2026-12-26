//! A host resumes a raw parked `resume`, and the program parks again.
//!
//! The clause hands `resume` itself to `Host.park`, not a closure around it, so
//! the host calls the continuation directly. The handler has to still be
//! delimited correctly on that second perform: the resumed segment needs a
//! prompt frame of its own, since the `handle` it came from is long gone.

use loon_lang::eir::place::Mode;
use loon_lang::eir::value64::Val;
use loon_lang::eir::vm::{Session, Step};

const EFFECTS: &str = "[effect Slow [fetch [Int] Int]] [effect Host [park [a] Unit]] ";

/// Run `src`, answering every parked request in turn with `answers`. Returns
/// the requests, the output and the final value.
fn drive(src: &str, answers: &[i64]) -> (Vec<String>, Vec<String>, String) {
    let dir = std::env::current_dir().expect("cwd");
    let src = format!("{EFFECTS}{src}");
    let mut session = Session::new(&src, &dir, Mode::Cpu).expect("prepares");
    let mut step = session.start().expect("starts");
    let mut requests = Vec::new();
    for answer in answers {
        let Step::Parked { request } = step else {
            panic!("finished early, after {requests:?}");
        };
        requests.push(session.show(request));
        let k = session.pending().expect("a parked continuation");
        step = session.resume(k, Val::int(*answer)).expect("resumes");
    }
    assert!(matches!(step, Step::Done(_)), "should have finished");
    let value = session.show(session.value());
    (requests, session.take_output(), value)
}

#[test]
fn a_raw_resume_can_park_again() {
    // The performs sit directly in the handled body, so the captured segment
    // holds no frames besides the running one.
    let (requests, out, value) = drive(
        "[fn work [] \
           [let x [Slow.fetch 1]] [IO.println [str \"x \" x]] \
           [let y [Slow.fetch 2]] [IO.println [str \"y \" y]] \
           [let z [Slow.fetch 3]] \
           [+ x [* y z]]] \
         [fn main [] [handle [work] [Slow.fetch i] [do [Host.park resume i] 0]]]",
        &[10, 20, 30],
    );
    assert_eq!(requests, ["1", "2", "3"]);
    assert_eq!(out, ["x 10", "y 20"]);
    assert_eq!(value, "610");
}

#[test]
fn a_raw_resume_that_parks_from_a_nested_call_keeps_its_callers() {
    // The performs sit two calls down, so the captured segment does hold
    // frames. None of them may be mistaken for the prompt: each caller still
    // has work to do after the last answer.
    let (requests, out, value) = drive(
        "[fn inner [n] [let a [Slow.fetch n]] [let b [Slow.fetch [+ n 1]]] [+ a b]] \
         [fn middle [n] [let s [inner n]] [IO.println [str \"middle \" s]] [* s 2]] \
         [fn work [] [let m [middle 1]] [IO.println [str \"work \" m]] [+ m 1]] \
         [fn main [] [handle [work] [Slow.fetch i] [do [Host.park resume i] 0]]]",
        &[10, 20],
    );
    assert_eq!(requests, ["1", "2"]);
    assert_eq!(out, ["middle 30", "work 60"]);
    assert_eq!(value, "61");
}
