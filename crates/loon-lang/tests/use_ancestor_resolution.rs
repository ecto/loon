//! `[use a.b]` resolves against the importing file's directory first, then
//! walks up through its ancestors as far as the project root (the nearest
//! directory holding `pkg.oo` / `pkg.loon` / `.git`). A scene in a
//! subdirectory can then import shared modules from its parent.
//!
//! Regression: `use` only looked under the importer's own directory, so
//! `scenes/arm.oo` could not `[use parts]` when `parts.oo` sat one level up.

use loon_lang::check::Checker;
use loon_lang::interp::{eval_program_with_base_dir, Value};
use loon_lang::parser::parse;
use std::path::PathBuf;

/// A fresh temp tree, removed on drop.
struct Tree(PathBuf);

impl Tree {
    fn new(tag: &str) -> Self {
        static N: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
        let n = N.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let dir =
            std::env::temp_dir().join(format!("loon_use_anc_{tag}_{}_{n}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        Tree(dir)
    }
    fn write(&self, rel: &str, src: &str) -> &Self {
        let p = self.0.join(rel);
        std::fs::create_dir_all(p.parent().unwrap()).unwrap();
        std::fs::write(p, src).unwrap();
        self
    }
    fn dir(&self, rel: &str) -> PathBuf {
        let p = self.0.join(rel);
        std::fs::create_dir_all(&p).unwrap();
        p
    }
}

impl Drop for Tree {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn run_in(dir: &std::path::Path, src: &str) -> Result<Value, String> {
    let exprs = parse(src).expect("parse");
    eval_program_with_base_dir(&exprs, Some(dir)).map_err(|e| format!("{e}"))
}

#[test]
fn subdirectory_scene_imports_from_parent() {
    let t = Tree::new("parent");
    t.write("pkg.oo", "")
        .write("parts.oo", "[pub fn width [] 42]");
    let scenes = t.dir("scenes");
    assert_eq!(
        run_in(&scenes, "[use parts] [parts.width]"),
        Ok(Value::Int(42))
    );
}

#[test]
fn dotted_path_resolves_from_an_ancestor() {
    let t = Tree::new("dotted");
    t.write("pkg.oo", "")
        .write("lib/bolts.oo", "[pub fn m4 [] 4]");
    let deep = t.dir("study/v11");
    assert_eq!(
        run_in(&deep, "[use lib.bolts] [lib.bolts.m4]"),
        Ok(Value::Int(4))
    );
}

#[test]
fn git_dir_marks_the_root() {
    let t = Tree::new("git");
    t.dir(".git");
    t.write("parts.oo", "[pub fn width [] 7]");
    let scenes = t.dir("a/b");
    assert_eq!(
        run_in(&scenes, "[use parts] [parts.width]"),
        Ok(Value::Int(7))
    );
}

#[test]
fn sibling_shadows_ancestor() {
    let t = Tree::new("shadow");
    t.write("pkg.oo", "")
        .write("parts.oo", "[pub fn width [] 1]")
        .write("scenes/parts.oo", "[pub fn width [] 2]");
    let scenes = t.dir("scenes");
    assert_eq!(
        run_in(&scenes, "[use parts] [parts.width]"),
        Ok(Value::Int(2))
    );
}

#[test]
fn walk_stops_at_the_project_root() {
    // `parts.oo` sits *above* the project root, so it must not be found.
    let t = Tree::new("bound");
    t.write("parts.oo", "[pub fn width [] 1]")
        .write("proj/pkg.oo", "");
    let scenes = t.dir("proj/scenes");
    let err = run_in(&scenes, "[use parts] [parts.width]").unwrap_err();
    assert!(err.contains("cannot read module 'parts'"), "{err}");
}

#[test]
fn nested_module_resolves_against_its_own_dir() {
    // parts.oo (at the root) uses bolts.oo next to it; the scene in a
    // subdirectory imports parts. Nested resolution starts at parts' dir.
    let t = Tree::new("nested");
    t.write("pkg.oo", "")
        .write("bolts.oo", "[pub fn m [] 3]")
        .write("parts.oo", "[use bolts] [pub fn width [] [* 2 [bolts.m]]]");
    let scenes = t.dir("scenes");
    assert_eq!(
        run_in(&scenes, "[use parts] [parts.width]"),
        Ok(Value::Int(6))
    );
}

#[test]
fn checker_sees_ancestor_module() {
    let t = Tree::new("check");
    t.write("pkg.oo", "")
        .write("parts.oo", "[pub fn add [a b] [+ a b]]");
    let scenes = t.dir("scenes");
    let exprs = parse("[use parts] [fn main [] [IO.println [parts.add 1 2]]]").unwrap();
    let mut checker = Checker::with_base_dir(&scenes);
    let errors: Vec<String> = checker
        .check_program(&exprs)
        .iter()
        .filter(|e| !e.code.is_warning())
        .map(|e| format!("[{}] {}", e.code, e.what))
        .collect();
    assert!(errors.is_empty(), "{errors:?}");
}
