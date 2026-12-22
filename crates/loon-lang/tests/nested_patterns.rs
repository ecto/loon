//! Nested constructor patterns on the EIR VM: sub-patterns both bind and
//! refute, matching the tree-walking interpreter.
//!
//! Regression (#103): EIR lowering tested only the outer constructor's tag
//! and bound only direct symbol fields. `[FDot [FSym eff _ _] fld _]` failed
//! with `unbound symbol 'eff'` (earlier builds silently printed `eff`), and
//! an arm like `[Some [Ok x]]` also matched `[Some [Err e]]`. This broke the
//! self-hosted frontend's lowering pass and every VM-on-VM gate.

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

fn both(src: &str, want: &str) {
    assert_eq!(interp_out(src).as_deref(), Ok(want), "interp");
    assert_eq!(eir_out(src).as_deref(), Ok(want), "eir");
}

#[test]
fn nested_constructor_fields_bind() {
    both(
        r#"
[type F [FSym String i64] [FDot F String]]
[fn name [f]
  [match f
    [FDot [FSym eff _] fld] [str eff "." fld]
    [FSym s _] s]]
[fn main [] [println [name [FDot [FSym "IO" 0] "read"]]]]
"#,
        "IO.read",
    );
}

#[test]
fn nested_constructor_tag_refutes() {
    both(
        r#"
[type R [Good i64] [Bad String]]
[type W [Wrap R]]
[fn f [w]
  [match w
    [Wrap [Good n]] [str "good " n]
    [Wrap [Bad m]] [str "bad " m]]]
[fn main [] [println [f [Wrap [Bad "x"]]]] [println [f [Wrap [Good 7]]]]]
"#,
        "bad x\ngood 7",
    );
}

#[test]
fn nested_literal_refutes() {
    both(
        r#"
[type P [P i64 String]]
[fn f [p]
  [match p
    [P 0 s] [str "zero " s]
    [P n s] [str n " " s]]]
[fn main [] [println [f [P 3 "a"]]] [println [f [P 0 "b"]]]]
"#,
        "3 a\nzero b",
    );
}

#[test]
fn constructor_inside_vector_pattern() {
    both(
        r#"
[type R [Good i64] [Bad String]]
[fn f [v]
  [match v
    #[[Good a] [Good b]] [+ a b]
    #[[Bad m] _] 0
    _ -1]]
[fn main [] [println [f #[[Good 1] [Good 2]]]] [println [f #[[Bad "x"] [Good 2]]]] [println [f #[[Good 1] [Bad "y"]]]]]
"#,
        "3\n0\n-1",
    );
}
