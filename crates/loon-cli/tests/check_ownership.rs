//! A type-checker *warning* must not switch off the ownership check.
//!
//! Regression (#106): `loon check` and `loon run` ran the ownership pass only
//! when the type checker reported nothing at all, so one advisory warning
//! (W0100, a wildcard arm) hid every use-after-move in the program.

use std::process::Command;

const PROGRAM: &str = r#"
[type T [A i64] [B] [C]]
[fn warns [] [match [A 1] [A _] 1 _ 2]]
[fn eat [s] s]
[fn main [] [let s "a"] [eat s] [println s] [println [warns]]]
"#;

fn loon(cmd: &str) -> (bool, String) {
    let dir = std::env::temp_dir().join(format!("loon-own-{cmd}-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("prog.oo");
    std::fs::write(&file, PROGRAM).unwrap();
    let out = Command::new(env!("CARGO_BIN_EXE_loon"))
        .arg(cmd)
        .arg(&file)
        .output()
        .unwrap();
    std::fs::remove_dir_all(&dir).ok();
    let text = [out.stdout, out.stderr].concat();
    (out.status.success(), String::from_utf8_lossy(&text).into())
}

#[test]
fn warnings_do_not_hide_ownership_errors() {
    for cmd in ["check", "run"] {
        let (ok, text) = loon(cmd);
        assert!(
            text.contains("W0100"),
            "{cmd}: expected the warning: {text}"
        );
        assert!(text.contains("E0300"), "{cmd}: expected E0300: {text}");
        assert!(!ok, "{cmd} must fail: {text}");
    }
}
