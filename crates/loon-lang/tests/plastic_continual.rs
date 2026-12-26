//! Integration tests for `Spin-Loon` Step 3:
//! 1. Static `pkg.oo` `:grant` (`E0404`) enforcement on the EIR VM & `Session::splice_source`.
//! 2. Plotkin AST anti-unification (`Plastic.anti-unify` + `synthesize_guarded_handler`).
//! 3. Live `Plastic.cell` Mahalanobis-Woodbury continual learning across regime shifts
//!    with hot handler splicing (`Session::splice_source`) and zero forgetting.

use loon_lang::eir::place::Mode;
use loon_lang::eir::vm::{eval_eir_with_base_dir, Session, Step};
use loon_lang::plastic::{anti_unify_sources, synthesize_guarded_handler};
use std::path::PathBuf;

fn temp_proj(tag: &str) -> PathBuf {
    static N: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
    let id = N.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let dir = std::env::temp_dir().join(format!("loon_plastic_{tag}_{}_{id}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

#[test]
fn eir_vm_and_session_splice_block_ungranted_dep_effects() {
    let dir = temp_proj("grant_gate");
    // Synthesized operon package granted ZERO ambient authority (pure by default).
    std::fs::write(
        dir.join("pkg.oo"),
        r#"{
  :name "organism"
  :version "0.1.0"
  :deps { "operon" {:path "./operon" :grant #[]} }
}"#,
    )
    .unwrap();
    std::fs::write(
        dir.join("operon.oo"),
        r#"[pub fn fast [x]
             [let _ [IO.read-file "/etc/hostname"]]
             [* x 2]]"#,
    )
    .unwrap();

    let bad_main = "[use operon] [fn main [] [operon.fast 21]]";

    // 1. Direct EIR execution must refuse before running `operon.fast`.
    let err = eval_eir_with_base_dir(bad_main, &dir).expect_err("E0404 must block EIR execution");
    assert!(
        err.to_string().contains("performs effect `IO`") || err.to_string().contains("declares it pure"),
        "unexpected error: {err}"
    );

    // 2. Hot splicing into a live Session must also refuse the ungranted operon.
    let mut session =
        Session::new("[fn main [] 1]", &dir, Mode::Cpu).expect("clean seed session");
    let splice_err = session
        .splice_source(bad_main, &dir)
        .expect_err("E0404 must block hot splice");
    assert!(
        splice_err.to_string().contains("performs effect `IO`")
            || splice_err.to_string().contains("declares it pure"),
        "unexpected splice error: {splice_err}"
    );

    // 3. Once the operon is pure, both check and EIR execution succeed.
    std::fs::write(dir.join("operon.oo"), "[pub fn fast [x] [* x 2]]").unwrap();
    session
        .splice_source(bad_main, &dir)
        .expect("pure operon splices cleanly");
    match session.start().expect("runs") {
        Step::Done(res) => assert_eq!(session.show(res.value), "42"),
        Step::Parked { .. } => panic!("should not park"),
    }

    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn plotkin_anti_unification_deduplicates_constants_and_synthesizes_checked_handler() {
    // Repeated constant pair (12, 25) appears twice -> Plotkin LGG must emit ONE parameter `theta-0`!
    let au_dup = anti_unify_sources("[+ [* 12 x] 12]", "[+ [* 25 x] 25]").expect("parses");
    assert_eq!(au_dup.skeleton.to_string(), "[+ [* theta-0 x] theta-0]");
    assert_eq!(au_dup.params.len(), 1);

    // Two distinct physical constants (stiffness k, damping c) -> `theta-0`, `theta-1`
    let au =
        anti_unify_sources("[+ [* 12 x] [* 3 v]]", "[+ [* 25 x] [* 7 v]]").expect("parses");
    assert_eq!(au.skeleton.to_string(), "[+ [* theta-0 x] [* theta-1 v]]");
    assert_eq!(au.params.len(), 2);

    let handler_code =
        synthesize_guarded_handler("spring-op", "with-spring-op", "Force.step", &["x", "v"], &au);
    let program = format!(
        "[effect Force [step [Int Int] Int]]\n\
         {handler_code}\n\
         [fn with-fallback [thunk]\n  \
           [handle [thunk] [Force.step x v] [resume 9999]]]\n\
         [fn in-bound? [x _v] [<= x 50]]\n\
         [fn main []\n  \
           [with-fallback [fn []\n    \
             [with-spring-op 25 7 in-bound? [fn []\n      \
               #[ [Force.step 4 2] [Force.step 100 2] ]]]]]]"
    );

    // Must pass static Loon checker with zero diagnostics AND execute fast/fallback paths accurately
    let exprs = loon_lang::parser::parse(&program).expect("parse synthesized program");
    let mut checker = loon_lang::check::Checker::new();
    let diags = checker.check_program(&exprs);
    assert!(diags.is_empty(), "synthesized handler had check errors: {diags:?}");

    let res = loon_lang::eir::vm::eval_eir(&program).expect("runs synthesized handler");
    let mut s = Session::new(&program, std::path::Path::new("."), Mode::Cpu).unwrap();
    let Step::Done(done) = s.start().unwrap() else {
        panic!("expected done");
    };
    // x=4 <= 50 -> fast operon (25*4 + 7*2 = 114); x=100 > 50 -> spills outward to fallback (9999)
    assert_eq!(s.show(done.value), "#[114 9999]");
    assert_eq!(done.value, res.value);
}

#[test]
fn live_plastic_woodbury_continual_learning_survives_regime_shifts_and_hot_splice() {
    let dir = temp_proj("live_plastic");

    // Phase 1: Allocate Plastic cell 0 (d_in=4, d_out=2), learn Regime A & Regime B,
    // verify coasting, fork count, and zero-forgetting switch back to Regime A — ALL in Loon!
    let phase1 = r#"
      [fn learn-regime-a [c]
        [Plastic.observe c #[1.0 0.0 0.0 0.0] #[2.0 -1.0]]
        [Plastic.observe c #[0.0 1.0 0.0 0.0] #[3.0  4.0]]
        [Plastic.observe c #[0.0 0.0 1.0 0.0] #[5.0  0.5]]
        [Plastic.observe c #[0.0 0.0 0.0 1.0] #[1.5 -2.5]]
        ; Repeat observations in Regime A -> must coast with 0 writes!
        [let o1 [Plastic.observe c #[1.0 1.0 0.0 0.0] #[5.0 3.0]]]
        [let o2 [Plastic.observe c #[0.0 1.0 1.0 0.0] #[8.0 4.5]]]
        #[o1 o2]]

      [fn learn-regime-b [c]
        ; Contradicts pinned Regime A -> must fork Cell 1 without touching Cell 0!
        [let fk [Plastic.observe c #[1.0 0.0 0.0 0.0] #[-10.0 20.0]]]
        [Plastic.observe c #[0.0 1.0 0.0 0.0] #[-30.0 40.0]]
        fk]

      [fn main []
        [let c [Plastic.cell 4 2]]
        [let coasts [learn-regime-a c]]
        [let fk [learn-regime-b c]]
        ; Return to Regime A -> must switch back to Cell 0 with zero drift!
        [let sw [Plastic.observe c #[1.0 0.0 0.0 0.0] #[2.0 -1.0]]]
        [let st [Plastic.stats c]]
        [IO.println [str "coasts=" coasts " fk=" fk " sw=" sw " stats=" st]]
        c]
    "#;

    let mut session = Session::new(phase1, &dir, Mode::Cpu).expect("phase1 session");
    let Step::Done(_) = session.start().expect("phase1 run") else {
        panic!("expected done");
    };
    assert_eq!(session.plastic_banks().len(), 1);
    assert_eq!(session.plastic_banks()[0].cells.len(), 2);
    assert_eq!(session.plastic_banks()[0].forks, 1);
    assert_eq!(session.plastic_banks()[0].active, 0);

    // Phase 2: Hot-splice a newly anti-unified handler program into the SAME Session
    // and query cell 0's Regime-A prediction `[1, 1, 1, 1]` -> `[2+3+5+1.5, -1+4+0.5-2.5] = [11.5, 1.0]`!
    let phase2 = r#"
      [fn main []
        [let pred [Plastic.predict 0 #[1.0 1.0 1.0 1.0]]]
        [let au [Plastic.anti-unify "[+ [* 2 x] 1]" "[+ [* 9 x] 4]"]]
        [IO.println [str "pred=" pred " skel=" [get au :skeleton]]]
        pred]
    "#;
    session
        .splice_source(phase2, &dir)
        .expect("hot-splices phase2 while retaining live Woodbury bank");
    let Step::Done(res2) = session.start().expect("phase2 run") else {
        panic!("expected done");
    };

    let out = session.take_output().join("\n");
    assert!(
        out.contains("skel=[+ [* theta-0 x] theta-1]"),
        "expected anti-unified skeleton in output: {out}"
    );
    // Verify exact zero-forgetting Regime-A recall across both Regime-B learning AND hot splice!
    let pred_a = session.plastic_banks()[0].predict(&[1.0, 1.0, 1.0, 1.0]);
    assert!(
        (pred_a[0] - 11.5).abs() < 1e-4 && (pred_a[1] - 1.0).abs() < 1e-4,
        "Regime-A prediction drifted: {pred_a:?} (show={})",
        session.show(res2.value)
    );

    let _ = std::fs::remove_dir_all(&dir);
}

/// Deterministic standard-normal samples (xorshift + Box-Muller), so the test needs no RNG crate.
struct Gauss(u64);
impl Gauss {
    fn uniform(&mut self) -> f64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        ((self.0 >> 11) as f64 + 0.5) / (1u64 << 53) as f64
    }
    fn next(&mut self) -> f64 {
        let (a, b) = (self.uniform(), self.uniform());
        (-2.0 * a.ln()).sqrt() * (std::f64::consts::TAU * b).cos()
    }
}

/// Runs dry -> payload -> ice -> dry -> payload with Gaussian sensor noise of `noise` on the
/// target and returns (bank, mean abs error against the noise-free target over the last
/// 190 ticks of the two return phases).
fn run_noisy(noise: f64, seed: u64) -> (loon_lang::plastic::MahalanobisWoodburyBank, f64) {
    let regimes = [
        [12.0, 3.0, 9.8, 0.5],
        [24.0, 6.5, 22.0, 1.2],
        [5.0, 1.0, 9.8, 0.1],
    ];
    let mut rng = Gauss(seed);
    let mut bank = loon_lang::plastic::MahalanobisWoodburyBank::new(4, 1);
    let (mut err, mut count) = (0.0, 0usize);
    for (phase, &r) in [0usize, 1, 2, 0, 1].iter().enumerate() {
        for i in 0..200 {
            let u: Vec<f64> = (0..4).map(|_| rng.next()).collect();
            let clean: f64 = (0..4).map(|k| regimes[r][k] * u[k]).sum();
            if phase >= 3 && i >= 10 {
                err += (clean - bank.predict(&u)[0]).abs();
                count += 1;
            }
            bank.observe(&u, &[clean + noise * rng.next()]);
        }
    }
    (bank, err / count as f64)
}

#[test]
fn noisy_targets_do_not_spawn_extra_cells_and_old_regimes_are_recalled() {
    for &noise in &[0.0, 0.05, 0.5, 2.0] {
        for seed in 1..=20u64 {
            let (bank, mean_err) = run_noisy(noise, seed * 7919);
            assert_eq!(
                bank.cells.len(),
                3,
                "noise={noise} seed={seed}: forks={} switches={}",
                bank.forks,
                bank.switches
            );
            // Two returns, so at least two switches. A sample that lies where two regimes
            // agree to within the noise can cost a short detour through the wrong cell;
            // at noise 2.0 the regimes overlap enough for that to happen a few times.
            let max_switches = if noise > 1.0 { 10 } else { 4 };
            assert!(
                (2..=max_switches).contains(&bank.switches),
                "noise={noise} seed={seed}: switches={}",
                bank.switches
            );
            assert!(
                mean_err <= 0.5 * noise + 1e-3,
                "noise={noise} seed={seed}: recall error {mean_err}"
            );
        }
    }
}

/// Like `run_noisy`, with a noise level per regime and `d_out` outputs (output `j` of
/// regime `r` uses the regime's weights rotated by `j`). Returns the bank and the mean
/// abs error per output against the noise-free target over the two return phases.
fn run_general(
    noise: [f64; 3],
    d_out: usize,
    seed: u64,
) -> (loon_lang::plastic::MahalanobisWoodburyBank, f64) {
    let regimes = [
        [12.0, 3.0, 9.8, 0.5],
        [24.0, 6.5, 22.0, 1.2],
        [5.0, 1.0, 9.8, 0.1],
    ];
    let mut rng = Gauss(seed);
    let mut bank = loon_lang::plastic::MahalanobisWoodburyBank::new(4, d_out);
    let (mut err, mut count) = (0.0, 0usize);
    for (phase, &r) in [0usize, 1, 2, 0, 1].iter().enumerate() {
        for i in 0..200 {
            let u: Vec<f64> = (0..4).map(|_| rng.next()).collect();
            let clean: Vec<f64> = (0..d_out)
                .map(|j| (0..4).map(|k| regimes[r][(k + j) % 4] * u[k]).sum())
                .collect();
            if phase >= 3 && i >= 10 {
                let pred = bank.predict(&u);
                err += (0..d_out).map(|j| (clean[j] - pred[j]).abs()).sum::<f64>();
                count += d_out;
            }
            let y: Vec<f64> = clean.iter().map(|c| c + noise[r] * rng.next()).collect();
            bank.observe(&u, &y);
        }
    }
    (bank, err / count as f64)
}

#[test]
fn per_regime_noise_and_several_outputs_still_end_with_one_cell_per_regime() {
    // (label, noise per regime, outputs, allowed mean recall error)
    for (label, noise, d_out, max_err) in [
        ("quiet to loud", [0.05, 0.5, 2.0], 1, 0.15),
        ("loud to quiet", [2.0, 0.5, 0.05], 1, 0.3),
        ("noise-free to loud", [0.0, 1.0, 1.0], 1, 0.15),
        ("3 outputs, noise 0", [0.0; 3], 3, 1e-3),
        ("3 outputs, noise 0.05", [0.05; 3], 3, 0.02),
        ("3 outputs, noise 0.5", [0.5; 3], 3, 0.15),
        ("3 outputs, noise 2", [2.0; 3], 3, 0.5),
        ("3 outputs, mixed noise", [0.05, 0.5, 2.0], 3, 0.1),
    ] {
        let (mut worst, mut max_switches) = (0.0f64, 0);
        for seed in 1..=20u64 {
            let (bank, err) = run_general(noise, d_out, seed * 7919);
            assert_eq!(bank.cells.len(), 3, "{label} seed={seed}: forks={}", bank.forks);
            worst = worst.max(err);
            max_switches = max_switches.max(bank.switches);
        }
        eprintln!("S|{label}|{worst:.4}|{max_switches}");
        assert!(worst <= max_err, "{label}: recall error {worst}");
        assert!(max_switches <= 6, "{label}: switches={max_switches}");
    }
}
