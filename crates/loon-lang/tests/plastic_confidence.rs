//! `Plastic.confidence`: the active cell's prediction with its sample count, noise
//! estimate, standard errors and input novelty, checked against a direct `f64`
//! ridge-regression computation (normal equations, no recursion).

use loon_lang::eir::place::Mode;
use loon_lang::eir::vm::{Session, Step};
use loon_lang::plastic::MahalanobisWoodburyBank;

const REG: f64 = 1e-6;
const D: usize = 5;

fn lehmer(x: &mut u64) -> f64 {
    *x = (*x * 48271) % 2147483647;
    *x as f64 / 2147483647.0
}

/// 12 uniforms minus 6: mean 0, variance 1.
fn gauss(x: &mut u64) -> f64 {
    (0..12).map(|_| lehmer(x)).sum::<f64>() - 6.0
}

fn stream(n: usize, noise: f64, seed: u64) -> Vec<([f64; D], f64)> {
    let w = [12.0, 3.0, 9.8, 0.5, 2.0];
    let mut x = seed;
    (0..n)
        .map(|_| {
            let mut u = [1.0; D];
            for v in u.iter_mut().take(D - 1) {
                *v = 2.0 * lehmer(&mut x) - 1.0;
            }
            let y = u.iter().zip(&w).map(|(a, b)| a * b).sum::<f64>() + noise * gauss(&mut x);
            (u, y)
        })
        .collect()
}

/// Solve `a x = b` (Gaussian elimination, partial pivoting).
fn solve(mut a: Vec<Vec<f64>>, mut b: Vec<f64>) -> Vec<f64> {
    let n = b.len();
    for i in 0..n {
        let piv = (i..n)
            .max_by(|&p, &q| a[p][i].abs().partial_cmp(&a[q][i].abs()).unwrap())
            .unwrap();
        a.swap(i, piv);
        b.swap(i, piv);
        for r in i + 1..n {
            let f = a[r][i] / a[i][i];
            for c in i..n {
                a[r][c] -= f * a[i][c];
            }
            b[r] -= f * b[i];
        }
    }
    let mut x = vec![0.0; n];
    for i in (0..n).rev() {
        let s: f64 = (i + 1..n).map(|c| a[i][c] * x[c]).sum();
        x[i] = (b[i] - s) / a[i][i];
    }
    x
}

struct Direct {
    pred: f64,
    sigma: f64,
    leverage: f64,
}

/// Ridge regression from the normal equations: `G = reg I + sum u u^T`,
/// `w = G^-1 sum u y`, `sigma^2 = (RSS + reg |w|^2) / (n - d)` (never below the bank's
/// floor `reg * max(4, max y^2)`), leverage `q^T G^-1 q`.
fn direct(data: &[([f64; D], f64)], q: &[f64; D]) -> Direct {
    let mut g = vec![vec![0.0; D]; D];
    let mut xty = vec![0.0; D];
    for i in 0..D {
        g[i][i] = REG;
    }
    for (u, y) in data {
        for i in 0..D {
            xty[i] += u[i] * y;
            for j in 0..D {
                g[i][j] += u[i] * u[j];
            }
        }
    }
    let w = solve(g.clone(), xty);
    let rss: f64 = data
        .iter()
        .map(|(u, y)| {
            let p: f64 = u.iter().zip(&w).map(|(a, b)| a * b).sum();
            (y - p) * (y - p)
        })
        .sum::<f64>()
        + REG * w.iter().map(|v| v * v).sum::<f64>();
    let y_scale_sq = data.iter().map(|(_, y)| y * y).fold(4.0, f64::max);
    let sigma_sq = (rss / (data.len() - D) as f64).max(REG * y_scale_sq);
    let gq = solve(g, q.to_vec());
    Direct {
        pred: q.iter().zip(&w).map(|(a, b)| a * b).sum(),
        sigma: sigma_sq.sqrt(),
        leverage: q.iter().zip(&gq).map(|(a, b)| a * b).sum(),
    }
}

fn close(got: f64, want: f64, rel: f64, what: &str) {
    assert!(
        (got - want).abs() <= rel * want.abs().max(1e-9),
        "{what}: bank {got} vs direct {want}"
    );
}

#[test]
fn confidence_matches_direct_ridge_regression() {
    for (n, noise) in [(40usize, 0.05), (200, 0.05), (200, 0.5), (60, 1.0)] {
        let data = stream(n, noise, 7 + n as u64);
        let mut bank = MahalanobisWoodburyBank::new(D, 1);
        for (u, y) in &data {
            bank.observe(u, &[*y]);
        }
        assert_eq!(bank.cells.len(), 1, "one regime, one cell");
        // A coasted sample (residual below 1.4e-4) is counted in `n` but adds nothing to
        // the residual sum; that is far inside the tolerance used below.
        assert!(bank.coasts <= 2, "almost every sample was assimilated");
        // An input like the ones seen, the centre, and one far outside the cube.
        for q in [[0.3, -0.7, 0.1, 0.9, 1.0], [0.0, 0.0, 0.0, 0.0, 1.0], [4.0, -5.0, 3.0, 6.0, 1.0]] {
            let want = direct(&data, &q);
            let got = bank.confidence(&q);
            let what = format!("n={n} noise={noise} q={q:?}");
            assert_eq!(got.n, n as u64);
            assert_eq!(got.active, 0);
            assert!(got.settled);
            assert_eq!(got.pred, bank.predict(&q));
            close(got.pred[0], want.pred, 1e-6, &format!("pred {what}"));
            close(got.sigma, want.sigma, 1e-5, &format!("sigma {what}"));
            close(got.leverage, want.leverage, 1e-5, &format!("leverage {what}"));
            close(got.fit_stderr, want.sigma * want.leverage.sqrt(), 1e-5, &format!("fit-stderr {what}"));
            close(got.stderr, want.sigma * (1.0 + want.leverage).sqrt(), 1e-5, &format!("stderr {what}"));
            close(got.novelty, (n as f64 * want.leverage).sqrt(), 1e-5, &format!("novelty {what}"));
        }
        // The noise estimate is the sensor's (within sampling error of n - d samples).
        let sigma = bank.confidence(&[0.0, 0.0, 0.0, 0.0, 1.0]).sigma;
        assert!((sigma / noise - 1.0).abs() < 0.35, "sigma {sigma} vs noise {noise}");
    }
}

#[test]
fn novelty_separates_seen_from_unseen_inputs() {
    let data = stream(300, 0.05, 11);
    let mut bank = MahalanobisWoodburyBank::new(D, 1);
    for (u, y) in &data {
        bank.observe(u, &[*y]);
    }
    // Inputs in [-1, 1]^4 plus the constant: uncentered second moment diag(1/3, .., 1),
    // so the squared distance is at most about 3 * 4 + 1 inside the cube.
    let worst_seen = data
        .iter()
        .map(|(u, _)| bank.confidence(u).novelty)
        .fold(0.0, f64::max);
    assert!(worst_seen < 4.0, "seen inputs look novel: {worst_seen}");
    let far = bank.confidence(&[4.0, -5.0, 3.0, 6.0, 1.0]);
    assert!(far.novelty > 10.0, "far input not novel: {}", far.novelty);
    assert!(far.fit_stderr > 5.0 * bank.confidence(&[0.1, 0.1, 0.1, 0.1, 1.0]).fit_stderr);
}

#[test]
fn a_fresh_cell_reports_that_it_knows_nothing() {
    let bank = MahalanobisWoodburyBank::new(D, 1);
    let c = bank.confidence(&[0.5, 0.5, 0.5, 0.5, 1.0]);
    assert_eq!((c.n, c.settled, c.pred[0]), (0, false, 0.0));
    // P = I / reg: leverage |u|^2 / reg.
    close(c.leverage, 2.0 / REG, 1e-12, "leverage");
    assert!(c.stderr > 1.0);
}

#[test]
fn loon_program_reads_the_same_numbers() {
    let src = r#"
[fn feed [c i]
  [if [>= i 60]
    0
    [do
      [let a [- [/ [float [% [* i 37] 101]] 50.0] 1.0]]
      [let b [- [/ [float [% [* i 53] 97]] 48.0] 1.0]]
      [let e [* 0.05 [- [/ [float [% [* i 29] 13]] 6.0] 1.0]]]
      [Plastic.observe c #[a b 1.0] #[[+ [+ [* 3.0 a] [* -2.0 b]] [+ 0.5 e]]]]
      [feed c [+ i 1]]]]]

[fn main []
  [let c [Plastic.cell 3 1]]
  [feed c 0]
  [let k [Plastic.confidence c #[0.25 -0.5 1.0]]]
  [IO.println [str [nth [get k :pred] 0] "|" [get k :n] "|" [get k :sigma] "|" [get k :leverage] "|"
                   [get k :fit-stderr] "|" [get k :stderr] "|" [get k :novelty] "|" [get k :active] "|"
                   [get k :settled]]]]
"#;
    let exprs = loon_lang::parser::parse(src).expect("parses");
    let diags = loon_lang::check::Checker::new().check_program(&exprs);
    assert!(diags.is_empty(), "check errors: {diags:?}");
    let mut session = Session::new(src, &std::env::temp_dir(), Mode::Cpu).expect("session");
    let Step::Done(_) = session.start().expect("runs") else {
        panic!("parked");
    };
    let out = session.take_output();
    let f: Vec<&str> = out[0].split('|').collect();
    let want = session.plastic_banks()[0].confidence(&[0.25, -0.5, 1.0]);
    let num = |i: usize| f[i].parse::<f64>().unwrap_or_else(|_| panic!("bad field {i}: {}", out[0]));
    assert_eq!(num(0), want.pred[0]);
    assert_eq!(num(1), want.n as f64);
    assert_eq!(num(2), want.sigma);
    assert_eq!(num(3), want.leverage);
    assert_eq!(num(4), want.fit_stderr);
    assert_eq!(num(5), want.stderr);
    assert_eq!(num(6), want.novelty);
    assert_eq!(num(7), want.active as f64);
    assert_eq!(f[8], "true");
    assert_eq!(want.n, 60);
    assert!((want.pred[0] - (0.75 + 1.0 + 0.5)).abs() < 0.05, "pred {}", want.pred[0]);
}

#[test]
fn confidence_rejects_a_wrong_shape() {
    let src = "[fn main [] [let c [Plastic.cell 3 1]] [Plastic.confidence c #[1.0 2.0]]]";
    let mut session = Session::new(src, &std::env::temp_dir(), Mode::Cpu).expect("session");
    let err = session.start().err().expect("shape error");
    assert!(err.to_string().contains("expected 3 features"), "{err}");
}
