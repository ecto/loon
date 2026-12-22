//! `/` is numeric-polymorphic in the checker: `Num a => a → a → Float`.
//! Int / Int and Float / Float both give a Float (true division; `quot`
//! truncates). Mixed operands stay a type error, as for `+ - *`.
//!
//! `int` / `float` accept numbers as well as strings, matching the runtime,
//! so `[/ [float i] [float n]]` is the explicit way to get a fractional
//! result from two Ints.
//!
//! Regression: `/` was typed `Int → Int → Int`, so `[/ 7.0 2.0]` failed to
//! check (`cannot unify Int with Float`) and `[float n]` was rejected for an
//! Int `n`. That left no checked way to divide floats or to promote an Int.

use loon_lang::check::Checker;
use loon_lang::interp::{eval_program, Value};
use loon_lang::parser::parse;

fn errors(src: &str) -> Vec<String> {
    let exprs = parse(src).expect("parse");
    Checker::new()
        .check_program(&exprs)
        .iter()
        .filter(|e| !e.code.is_warning())
        .map(|e| format!("[{}] {}", e.code, e.what))
        .collect()
}

fn checks_and_runs(src: &str) -> Value {
    let errs = errors(src);
    assert!(errs.is_empty(), "{src}: {errs:?}");
    eval_program(&parse(src).unwrap()).expect("eval")
}

#[test]
fn float_division_checks() {
    assert_eq!(checks_and_runs("[/ 7.0 2.0]"), Value::Float(3.5));
}

#[test]
fn int_division_is_true_division() {
    // `/` on two Ints is a Float (see division_semantics.rs); `quot`
    // truncates.
    assert_eq!(checks_and_runs("[/ 7 2]"), Value::Float(3.5));
    assert_eq!(checks_and_runs("[quot 7 2]"), Value::Int(3));
}

#[test]
fn float_division_result_is_float() {
    // The result must unify with Float, not Int.
    assert_eq!(checks_and_runs("[+ 0.5 [/ 1.0 4.0]]"), Value::Float(0.75));
}

#[test]
fn int_division_result_is_float() {
    assert_eq!(checks_and_runs("[+ 0.5 [/ 1 4]]"), Value::Float(0.75));
    let errs = errors("[+ 1 [/ 4 2]]");
    assert!(!errs.is_empty(), "Int / Int is not an Int");
}

#[test]
fn division_in_polymorphic_fn() {
    let src = "[fn half [x] [/ x 2.0]] [half 5.0]";
    assert_eq!(checks_and_runs(src), Value::Float(2.5));
}

#[test]
fn mixed_division_is_a_type_error() {
    assert!(!errors("[/ 7.0 2]").is_empty());
}

#[test]
fn non_numeric_division_is_a_type_error() {
    assert!(!errors(r#"[/ "a" "b"]"#).is_empty());
}

#[test]
fn float_promotes_an_int() {
    let src = "[let n 4] [map [fn [i] [/ [float i] [float n]]] [range 0 4]]";
    assert_eq!(
        checks_and_runs(src),
        Value::Vec(
            [0.0, 0.25, 0.5, 0.75]
                .into_iter()
                .map(Value::Float)
                .collect::<Vec<_>>()
                .into()
        )
    );
}

#[test]
fn int_truncates_a_float() {
    assert_eq!(checks_and_runs("[int 3.9]"), Value::Int(3));
}

#[test]
fn float_and_int_still_parse_strings() {
    assert_eq!(checks_and_runs(r#"[float "2.5"]"#), Value::Float(2.5));
    assert_eq!(checks_and_runs(r#"[int "42"]"#), Value::Int(42));
}
