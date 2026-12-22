//! Division semantics (breaking change, approved by Cam):
//!
//! - `/` is true division and always returns a Float, also for two Ints:
//!   `[/ 7 2]` is 3.5 and `[/ 6 3]` is 2.0. Dividing by zero (0, 0.0 or
//!   -0.0) is an error, like the integer ops: never inf or NaN.
//! - `quot` is truncating integer division (Int → Int → Int): the old
//!   meaning of `/` on Ints. It rounds toward zero, and dividing by zero is
//!   an error.
//! - `rem` is the remainder matching `quot` (sign of the dividend): the same
//!   as `%`.
//! - `mod` is the floored modulo (sign of the divisor): `[mod -1 360]` is 359.
//!
//! Every case must agree between the tree-walking interpreter and the EIR
//! VM, and the checker must type `/` as Float.
//!
//! Regression: `[/ i n]` with Ints from `range` silently truncated to 0 and
//! collapsed a CAD sketch's arc into a degenerate point.

use loon_lang::check::Checker;
use loon_lang::eir::vm::eval_eir;
use loon_lang::interp::builtins::capture_output;
use loon_lang::interp::eval_program;
use loon_lang::parser::parse;

fn interp_out(src: &str) -> Result<String, String> {
    let exprs = parse(src).map_err(|e| e.message.clone())?;
    let (res, out) = capture_output(|| eval_program(&exprs));
    res.map(|_| out.trim_end().to_string())
        .map_err(|e| format!("{e}"))
}

fn eir_out(src: &str) -> Result<String, String> {
    eval_eir(src)
        .map(|r| r.output.join("\n"))
        .map_err(|e| format!("{e}"))
}

/// `[println expr]` must print `want` on both backends.
fn prints(expr: &str, want: &str) {
    let src = format!("[fn main [] [println {expr}]]");
    assert_eq!(interp_out(&src).as_deref(), Ok(want), "interp: {expr}");
    assert_eq!(eir_out(&src).as_deref(), Ok(want), "eir: {expr}");
}

/// `expr` must raise an error mentioning `needle` on both backends.
fn raises(expr: &str, needle: &str) {
    let src = format!("[fn main [] [println {expr}]]");
    for (name, r) in [("interp", interp_out(&src)), ("eir", eir_out(&src))] {
        let e = r.expect_err(&format!("{name}: {expr} must error"));
        assert!(e.contains(needle), "{name}: {expr}: {e}");
    }
}

fn check_errors(src: &str) -> Vec<String> {
    let exprs = parse(src).expect("parse");
    Checker::new()
        .check_program(&exprs)
        .iter()
        .filter(|e| !e.code.is_warning())
        .map(|e| format!("[{}] {}", e.code, e.what))
        .collect()
}

// ── `/` ────────────────────────────────────────────────────────────────

#[test]
fn slash_on_ints_is_true_division() {
    prints("[/ 7 2]", "3.5");
    prints("[/ 1 4]", "0.25");
    prints("[/ -7 2]", "-3.5");
}

#[test]
fn slash_on_ints_returns_float_even_when_exact() {
    // A Float result: adding a Float to it must work on both backends.
    prints("[+ 0.5 [/ 6 3]]", "2.5");
}

#[test]
fn slash_on_floats_unchanged() {
    prints("[/ 7.0 2.0]", "3.5");
}

#[test]
fn slash_by_zero_raises() {
    // A zero divisor is an error for `/` too, Int or Float: in a CAD
    // program an inf or NaN would flow silently into a dimension.
    for e in [
        "[/ 1 0]",
        "[/ -1 0]",
        "[/ 0 0]",
        "[/ 1.0 0.0]",
        "[/ 1.0 -0.0]",
        "[/ 0.0 0.0]",
        "[/ 1 0.0]",
    ] {
        raises(e, "division by zero");
    }
    // A tiny nonzero divisor is fine.
    prints("[/ 1.0 0.001]", "1000");
}

#[test]
fn range_points_on_a_circle_do_not_collapse() {
    // The lymb repro: fractions of a turn from integer indices.
    prints("[map [fn [i] [/ i 4]] [range 0 4]]", "#[0 0.25 0.5 0.75]");
}

// ── quot / rem / mod ───────────────────────────────────────────────────

#[test]
fn quot_truncates_toward_zero() {
    prints("[quot 7 2]", "3");
    prints("[quot -7 2]", "-3");
    prints("[quot 7 -2]", "-3");
}

#[test]
fn rem_has_the_sign_of_the_dividend() {
    prints("[rem 7 2]", "1");
    prints("[rem -7 2]", "-1");
    prints("[rem 7 -2]", "1");
    prints("[% -7 2]", "-1");
}

#[test]
fn mod_has_the_sign_of_the_divisor() {
    prints("[mod 7 2]", "1");
    prints("[mod -7 2]", "1");
    prints("[mod 7 -2]", "-1");
    prints("[mod -1 360]", "359");
    prints("[mod 6 3]", "0");
}

#[test]
fn quot_rem_identity() {
    // a = b*quot(a,b) + rem(a,b), for every sign combination.
    prints(
        "[map [fn [p] [let a [get p 0]] [let b [get p 1]] [= a [+ [* b [quot a b]] [rem a b]]]] #[#[7 2] #[-7 2] #[7 -2] #[-7 -2]]]",
        "#[true true true true]",
    );
}

#[test]
fn integer_ops_by_zero_raise() {
    raises("[quot 5 0]", "division by zero");
    raises("[rem 5 0]", "modulo by zero");
    raises("[% 5 0]", "modulo by zero");
    raises("[quot -5 0]", "division by zero");
    raises("[mod 0 0]", "modulo by zero");
    raises("[mod 5 0]", "modulo by zero");
}

#[test]
fn ops_are_first_class() {
    prints("[map [fn [p] [quot p 2]] #[5 6]]", "#[2 3]");
    prints("[fold #[100 7] 1000 quot]", "1");
}

// ── checker ────────────────────────────────────────────────────────────

#[test]
fn checker_types_slash_as_float() {
    assert!(check_errors("[+ 0.5 [/ 1 4]]").is_empty());
    assert!(check_errors("[+ 0.5 [/ 1.0 4.0]]").is_empty());
    // An Int quotient is no longer an Int.
    assert!(!check_errors("[+ 1 [/ 4 2]]").is_empty());
}

#[test]
fn checker_types_int_ops() {
    assert!(check_errors("[+ 1 [quot 7 2]]").is_empty());
    assert!(check_errors("[+ 1 [rem 7 2]]").is_empty());
    assert!(check_errors("[+ 1 [mod 7 2]]").is_empty());
    assert!(!check_errors("[quot 7.0 2.0]").is_empty());
    assert!(!check_errors("[mod 7.0 2.0]").is_empty());
}

#[test]
fn checker_still_rejects_mixed_and_non_numeric() {
    assert!(!check_errors("[/ 7.0 2]").is_empty());
    assert!(!check_errors(r#"[/ "a" "b"]"#).is_empty());
}

#[test]
fn user_definitions_shadow_the_new_ops() {
    // Programs that already define `mod` / `rem` / `quot` keep their own.
    let src =
        "[fn mod [a b] 42] [fn rem [a] [* a 2]] [fn main [] [println [mod 1 2]] [println [rem 5]]]";
    assert_eq!(interp_out(src).as_deref(), Ok("42\n10"), "interp");
    assert_eq!(eir_out(src).as_deref(), Ok("42\n10"), "eir");
    let local = "[fn main [] [let quot [fn [a b] [+ a b]]] [println [quot 7 2]]]";
    assert_eq!(interp_out(local).as_deref(), Ok("9"), "interp");
    assert_eq!(eir_out(local).as_deref(), Ok("9"), "eir");
}

#[test]
fn user_mod_shadows_in_a_pipe_step() {
    let src = "[fn mod [a b] [+ a b]] [fn main [] [println [pipe 5 [mod 3]]]]";
    assert_eq!(interp_out(src).as_deref(), Ok("8"), "interp");
    assert_eq!(eir_out(src).as_deref(), Ok("8"), "eir");
}
