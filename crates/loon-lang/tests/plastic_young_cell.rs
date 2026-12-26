//! A cell that was left before it settled must not be resumed under a regime it does
//! not fit: it would average two rules and never settle on either.

use loon_lang::plastic::MahalanobisWoodburyBank;

const D: usize = 5;

fn lehmer(x: &mut u64) -> f64 {
    *x = (*x * 48271) % 2147483647;
    *x as f64 / 2147483647.0
}

/// 12 uniforms minus 6: mean 0, variance 1.
fn gauss(x: &mut u64) -> f64 {
    (0..12).map(|_| lehmer(x)).sum::<f64>() - 6.0
}

fn sample(w: &[f64; D], noise: f64, x: &mut u64) -> ([f64; D], f64) {
    let mut u = [1.0; D];
    for v in u.iter_mut().take(D - 1) {
        *v = 2.0 * lehmer(x) - 1.0;
    }
    let y = u.iter().zip(w).map(|(a, b)| a * b).sum::<f64>() + noise * gauss(x);
    (u, y)
}

fn feed(bank: &mut MahalanobisWoodburyBank, w: &[f64; D], n: usize, noise: f64, x: &mut u64) {
    for _ in 0..n {
        let (u, y) = sample(w, noise, x);
        bank.observe(&u, &[y]);
    }
}

/// Mean absolute error of the active cell on fresh noise-free samples of `w`.
fn active_error(bank: &MahalanobisWoodburyBank, w: &[f64; D], x: &mut u64) -> f64 {
    (0..200)
        .map(|_| {
            let (u, y) = sample(w, 0.0, x);
            (bank.predict(&u)[0] - y).abs()
        })
        .sum::<f64>()
        / 200.0
}

fn run(seed: u64) {
    let a = [12.0, 3.0, 9.8, 0.5, 2.0];
    let b = [-4.0, 7.0, 1.0, -6.0, 20.0];
    let c = [5.0, -9.0, -3.0, 8.0, -15.0];
    let noise = 0.1;
    let mut x = seed;
    let mut bank = MahalanobisWoodburyBank::new(D, 1);

    feed(&mut bank, &a, 120, noise, &mut x);
    // Too short for the second cell to settle (warm-up is 4 * D + 8 = 28 samples).
    feed(&mut bank, &b, 12, noise, &mut x);
    feed(&mut bank, &a, 60, noise, &mut x);
    assert_eq!(bank.cells.len(), 2, "seed {seed}: a, and a young b");
    let young_n = bank.cells[1].n;
    assert!(young_n < 28, "seed {seed}: the b cell is still young ({young_n})");

    // A third rule arrives. The young b cell does not fit it and must be left alone.
    feed(&mut bank, &c, 120, noise, &mut x);
    assert_eq!(bank.cells.len(), 3, "seed {seed}: c gets its own cell");
    assert_eq!(bank.active, 2, "seed {seed}");
    assert!(bank.cells[1].n <= young_n + 1, "seed {seed}: b cell was written under c");
    let err_c = active_error(&bank, &c, &mut x);
    assert!(err_c < 0.1, "seed {seed}: c error {err_c}");

    // When b comes back its young cell is picked up again and finishes learning b.
    feed(&mut bank, &b, 120, noise, &mut x);
    assert_eq!(bank.cells.len(), 3, "seed {seed}: no second b cell");
    assert_eq!(bank.active, 1, "seed {seed}");
    let err_b = active_error(&bank, &b, &mut x);
    assert!(err_b < 0.1, "seed {seed}: b error {err_b}");

    // And the first rule is still there.
    feed(&mut bank, &a, 20, noise, &mut x);
    assert_eq!(bank.active, 0, "seed {seed}");
    assert_eq!(bank.cells.len(), 3, "seed {seed}");
    let err_a = active_error(&bank, &a, &mut x);
    assert!(err_a < 0.1, "seed {seed}: a error {err_a}");
}

#[test]
fn a_young_cell_is_not_resumed_under_a_rule_it_does_not_fit() {
    for seed in [1, 2, 3, 4, 5] {
        run(seed);
    }
}
