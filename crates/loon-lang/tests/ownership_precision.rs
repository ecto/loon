//! Use-after-move is reported when a value really may have been consumed on
//! the path that reaches the use, and only then.
//!
//! Regressions (#106): the self-hosted frontend could not pass `loon check`
//! because the ownership pass
//! - walked `if`/`match` arms in sequence, so a move in one arm poisoned the
//!   others;
//! - fell back to `Move` for recursive and forward calls;
//! - treated most read-only builtins (`index-of`, `slice`, `/`, ...) as
//!   consuming their arguments;
//! - checked patterns and loop bindings as if they were calls;
//! - consumed an argument before its sibling arguments were evaluated.
//!
//! The `rejects_*` tests pin that real use-after-move still fails.

use loon_lang::check::ownership::OwnershipChecker;
use loon_lang::check::Checker;
use loon_lang::parser::parse;

fn errors(src: &str) -> Vec<String> {
    let exprs = parse(src).expect("parse");
    let mut checker = Checker::new();
    let type_errors: Vec<String> = checker
        .check_program(&exprs)
        .iter()
        .filter(|e| !e.code.is_warning())
        .map(|e| e.what.clone())
        .collect();
    assert!(type_errors.is_empty(), "type errors: {type_errors:?}");
    OwnershipChecker::with_type_info(&checker.type_of, &checker.subst)
        .with_derived_copy_types(&checker.derived_copy_types)
        .check_program(&checker.expanded_program)
        .iter()
        .map(|e| format!("[{}] {}", e.code, e.what))
        .collect()
}

fn accepts(src: &str) {
    assert_eq!(errors(src), Vec::<String>::new(), "{src}");
}

fn rejects(src: &str, name: &str) {
    let want = format!("[E0300] use of moved value '{name}'");
    let got = errors(src);
    assert!(got.contains(&want), "{src}\nwant {want}, got {got:?}");
}

const TAKE: &str = "[type Box [Box String] [Crate String]] [fn eat [s] [Box s]] ";

#[test]
fn moves_in_different_if_arms_are_independent() {
    accepts(&format!("{TAKE} [fn f [c s] [if c [Box s] [Crate s]]]"));
}

#[test]
fn moves_in_different_match_arms_are_independent() {
    accepts(&format!(
        "{TAKE} [fn f [n s] [match n 0 [Box s] 1 [Crate s] _ [Box s]]]"
    ));
}

#[test]
fn rejects_use_after_a_move_in_either_arm() {
    rejects(
        &format!("{TAKE} [fn f [c s] [if c [eat s] [Box \"\"]] [println s]]"),
        "s",
    );
    rejects(
        &format!("{TAKE} [fn f [c s] [if c [Box \"\"] [eat s]] [println s]]"),
        "s",
    );
    rejects(
        &format!("{TAKE} [fn f [n s] [match n 0 [eat s] _ [Box \"\"]] [println s]]"),
        "s",
    );
}

#[test]
fn rejects_use_after_a_move_in_the_condition() {
    rejects(
        &format!("{TAKE} [fn f [s] [match [eat s] [Box _] [println s] [Crate _] [println \"x\"]]]"),
        "s",
    );
}

#[test]
fn recursive_reader_borrows() {
    accepts(
        "[fn addv [v i acc] [if [>= i [len v]] acc [addv v [+ i 1] [+ acc [nth v i]]]]] \
         [fn main [] [let v #[1 2]] [println [addv v 0 0]] [println [len v]]]",
    );
}

#[test]
fn definition_order_does_not_matter() {
    accepts(
        "[fn main [] [let s \"a\"] [show s] [show s]] \
         [fn show [x] [even x 2]] \
         [fn even [x n] [if [= n 0] [println x] [odd x [- n 1]]]] \
         [fn odd [x n] [even x [- n 1]]]",
    );
}

#[test]
fn rejects_move_through_mutual_recursion() {
    rejects(
        "[fn main [] [let s \"a\"] [even s 2] [println s]] \
         [fn even [x n] [if [= n 0] x [odd x [- n 1]]]] \
         [fn odd [x n] [even x [- n 1]]]",
        "s",
    );
}

#[test]
fn read_only_builtins_borrow() {
    accepts(
        "[fn has [s sub] [>= [index-of s sub] 0]] \
         [fn f [s] [has s \"a\"] [has s \"b\"] [trim s] [slice s 0 1] [println s]]",
    );
}

#[test]
fn a_user_fn_shadows_a_builtin_of_the_same_name() {
    // `take` is also a registry builtin.
    rejects("[fn take [s] s] [fn f [s] [take s] [println s]]", "s");
}

#[test]
fn arguments_are_read_before_the_call_consumes() {
    accepts(&format!(
        "{TAKE} [fn two [s n] [Box s]] [fn f [s] [two s [len s]]]"
    ));
}

#[test]
fn rejects_the_same_value_consumed_twice_in_one_call() {
    rejects("[type P [P String String]] [fn f [s] [P s s]]", "s");
    rejects(
        &format!("{TAKE} [type Q [Q String Box]] [fn f [s] [Q s [eat s]]]"),
        "s",
    );
}

#[test]
fn patterns_and_loop_bindings_are_not_calls() {
    accepts(
        "[type P [P String String]] \
         [fn f [a p] [match p [P a b] [str a b]]] \
         [fn g [a p] [println a] [match p [P a b] [println a]] [println a]] \
         [fn h [a] [loop [k 0 acc a] [if [>= k 2] [len acc] [recur [+ k 1] acc]]] [println a]]",
    );
}

#[test]
fn a_function_parameter_that_shadows_a_fn_is_unknown() {
    // `g` inside `f` is whatever the caller passed, not the reader above.
    rejects("[fn g [x] [println x]] [fn f [g x] [g x] [println x]]", "x");
}

#[test]
fn seeding_a_loop_variable_that_never_escapes_is_a_borrow() {
    accepts(
        "[fn count [xs] [loop [k 0 ys xs] [if [>= k [len ys]] k [recur [+ k 1] ys]]]] \
         [fn f [xs] [count xs] [println [len xs]]]",
    );
}

#[test]
fn rejects_a_value_that_escapes_through_a_loop_variable() {
    // Returned from the loop directly, and after hopping between variables.
    rejects(
        "[fn same [xs] [loop [k 0 ys xs] [if [>= k 3] ys [recur [+ k 1] ys]]]] \
         [fn f [xs] [same xs] [println [len xs]]]",
        "xs",
    );
    rejects(
        "[fn hop [xs] [loop [k 0 ys xs zs #[]] [if [>= k 3] zs [recur [+ k 1] zs ys]]]] \
         [fn f [xs] [hop xs] [println [len xs]]]",
        "xs",
    );
}
