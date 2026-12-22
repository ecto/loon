//! Type names in signatures resolve in the *type* namespace, and bare
//! container field types are generic.
//!
//! Regressions found while reviving the self-hosted frontend gates (#103):
//!
//! - An effect op's return type `Span`, where `[type Span [Span i64 i64]]`
//!   also defines a constructor `Span`, resolved through the value env to
//!   the constructor's type `i64 → i64 → Span`, so performing the op failed
//!   with `cannot unify Span with Int → Int → Span`.
//! - An ADT field declared as bare `Vec` became `Vec` with no element type,
//!   which never unifies with `Vec t`: `cannot unify Vec with Vec t1`.

use loon_lang::check::Checker;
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

#[test]
fn effect_return_type_named_like_its_constructor() {
    // Mirrors src/frontend/reader.oo: the effect is declared before the
    // type, and the op's result is stored in a constructor field.
    let src = r#"
[effect Source [span [i64 i64] Span]]
[type Span [Span i64 i64]]
[type Tok [Tok String Span]]
[fn tok [] [Tok "hi" [Source.span 0 2]]]
[fn main []
  [handle [match [tok] [Tok _ [Span a b]] [- b a]]
    [Source.span a b] [resume [Span a b]]]]
"#;
    assert_eq!(errors(src), Vec::<String>::new());
}

#[test]
fn bare_vec_field_is_generic() {
    let src = r#"
[type Bag [Bag Vec]]
[fn size [b] [match b [Bag xs] [len xs]]]
[fn main [] [+ [size [Bag #[1 2 3]]] [size [Bag #["a"]]]]]
"#;
    assert_eq!(errors(src), Vec::<String>::new());
}

#[test]
fn bare_map_field_is_generic() {
    let src = r#"
[type Env [Env Map]]
[fn lookup [e k] [match e [Env m] [get m k]]]
[fn main [] [lookup [Env {:a 1}] :a]]
"#;
    assert_eq!(errors(src), Vec::<String>::new());
}

#[test]
fn fold_with_a_vector_accumulator_checks() {
    // The function's position picks the form, as it does at runtime (#105);
    // a vector `init` was taken for the collection.
    let step = "[fn step [t s] #[[+ [nth t 0] [len s]]]] ";
    let ok = |main: &str| assert_eq!(errors(&format!("{step}{main}")), Vec::<String>::new());
    ok("[fn main [] [fold #[0] step #[\"a\"]]]");
    ok("[fn main [] [fold #[\"a\"] #[0] step]]");
    let bad = "[fn inc [t n] [conj t [+ n 1]]] [fn main [] [fold #[0] inc #[\"a\"]]]";
    assert!(!errors(bad).is_empty(), "elements are still checked");
}
