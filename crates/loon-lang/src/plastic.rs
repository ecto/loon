//! Real-time commutative continual learning primitives for Loon (`Spin-Loon` `Plastic` layer).
//!
//! Combines two order-independent `O(1)`-state online operators:
//! 1. **Discrete Structure — Plotkin AST Anti-Unification (`T_1 join T_2`):**
//!    Walks two Loon [`Expr`] trees in `O(|T|)` time, extracting their least-general
//!    shared Loon skeleton while turning differing constants/subtrees into deduplicated
//!    typed parameter slots `theta-0, theta-1, ...`.
//! 2. **Continuous Parameters — Mahalanobis-Gated Rank-1 Woodbury Nullspace Bank:**
//!    Updates `W_t` in `O(d^2)` per step by recursive least squares, coasts with `0`
//!    weight writes when surprise `0.5 * ||eps||^2 <= tau`, and judges every other residual by
//!    the normalized innovation `z^2 = ||eps||^2 / [sigma_0^2(1 + u^T P u)]`: within
//!    `z2_fork` the active cell learns it; beyond, the bank switches to the archived
//!    sibling that explains the sample, or forks a fresh cell. A contradicted cell is
//!    never written, so a regime it learned is recalled as it was left.

use crate::ast::{Expr, ExprKind};
use crate::syntax::Span;
use std::collections::HashMap;

// ─── 1. Plotkin Least-General Generalization (Anti-Unification) on Loon AST ─

/// A parameter hole extracted where two verified Loon traces differed.
#[derive(Debug, Clone, PartialEq)]
pub struct ExtractedParam {
    pub name: String,
    pub left: String,
    pub right: String,
}

/// Result of anti-unifying two Loon expressions `T_1` and `T_2`.
#[derive(Debug, Clone)]
pub struct AntiUnified {
    pub skeleton: Expr,
    pub params: Vec<ExtractedParam>,
}

/// Compute Plotkin's least-general generalization (`lgg`, `T_1 join T_2`) of two Loon ASTs.
///
/// Identical structure is preserved; differing subtrees `(a, b)` are replaced by a fresh
/// symbol `theta-k`, deduplicated via `(a.to_string(), b.to_string())` so repeated occurrences
/// of the same constant pair share the same parameter variable.
pub fn anti_unify_exprs(e1: &Expr, e2: &Expr) -> AntiUnified {
    let mut subst: HashMap<(String, String), String> = HashMap::new();
    let mut params: Vec<ExtractedParam> = Vec::new();
    let skeleton = lgg_rec(e1, e2, &mut subst, &mut params);
    AntiUnified { skeleton, params }
}

/// Parse two single Loon expressions from source text and return their anti-unification.
pub fn anti_unify_sources(src1: &str, src2: &str) -> Result<AntiUnified, String> {
    let p1 = crate::parser::parse(src1).map_err(|e| format!("parse left: {}", e.message))?;
    let p2 = crate::parser::parse(src2).map_err(|e| format!("parse right: {}", e.message))?;
    let e1 = p1
        .first()
        .ok_or_else(|| "left source contained no expression".to_string())?;
    let e2 = p2
        .first()
        .ok_or_else(|| "right source contained no expression".to_string())?;
    Ok(anti_unify_exprs(e1, e2))
}

/// Emit a pure Loon operon + guarded `[handle ...]` wrapper around an anti-unified skeleton.
pub fn synthesize_guarded_handler(
    fn_name: &str,
    handler_name: &str,
    effect_op: &str,
    arg_names: &[&str],
    au: &AntiUnified,
) -> String {
    let theta_list: Vec<&str> = au.params.iter().map(|p| p.name.as_str()).collect();
    let mut all_fn_params = theta_list.clone();
    all_fn_params.extend_from_slice(arg_names);

    let mut handler_params = theta_list.clone();
    handler_params.push("pred-ok?");
    handler_params.push("thunk");

    let args_joined = arg_names.join(" ");
    let call_args = all_fn_params.join(" ");

    format!(
        "[fn {fn_name} [{fn_params}]\n  {body}]\n\n\
         [fn {handler_name} [{h_params}]\n  \
           [handle [thunk]\n    \
             [{effect_op} {args_joined}]\n      \
               [if [pred-ok? {args_joined}]\n        \
                 [resume [{fn_name} {call_args}]]\n        \
                 [resume [{effect_op} {args_joined}]]]]]",
        fn_params = all_fn_params.join(" "),
        body = au.skeleton,
        h_params = handler_params.join(" "),
    )
}

fn lgg_rec(
    e1: &Expr,
    e2: &Expr,
    subst: &mut HashMap<(String, String), String>,
    params: &mut Vec<ExtractedParam>,
) -> Expr {
    match (&e1.kind, &e2.kind) {
        (ExprKind::Int(a), ExprKind::Int(b)) if a == b => Expr::new(ExprKind::Int(*a), Span::ZERO),
        (ExprKind::Float(a), ExprKind::Float(b)) if a.to_bits() == b.to_bits() => {
            Expr::new(ExprKind::Float(*a), Span::ZERO)
        }
        (ExprKind::Bool(a), ExprKind::Bool(b)) if a == b => {
            Expr::new(ExprKind::Bool(*a), Span::ZERO)
        }
        (ExprKind::Str(a), ExprKind::Str(b)) if a == b => {
            Expr::new(ExprKind::Str(a.clone()), Span::ZERO)
        }
        (ExprKind::Keyword(a), ExprKind::Keyword(b)) if a == b => {
            Expr::new(ExprKind::Keyword(a.clone()), Span::ZERO)
        }
        (ExprKind::Symbol(a), ExprKind::Symbol(b)) if a == b => {
            Expr::new(ExprKind::Symbol(a.clone()), Span::ZERO)
        }
        (ExprKind::DotAccess(b1, f1), ExprKind::DotAccess(b2, f2))
            if f1 == f2 && b1.to_string() == b2.to_string() =>
        {
            Expr::new(
                ExprKind::DotAccess(Box::new((**b1).clone()), f1.clone()),
                Span::ZERO,
            )
        }
        (ExprKind::List(xs), ExprKind::List(ys))
            if xs.len() == ys.len()
                && !xs.is_empty()
                && heads_compatible(&xs[0], &ys[0]) =>
        {
            let merged = xs
                .iter()
                .zip(ys.iter())
                .map(|(a, b)| lgg_rec(a, b, subst, params))
                .collect();
            Expr::new(ExprKind::List(merged), Span::ZERO)
        }
        (ExprKind::Vec(xs), ExprKind::Vec(ys)) if xs.len() == ys.len() => {
            let merged = xs
                .iter()
                .zip(ys.iter())
                .map(|(a, b)| lgg_rec(a, b, subst, params))
                .collect();
            Expr::new(ExprKind::Vec(merged), Span::ZERO)
        }
        (ExprKind::Tuple(xs), ExprKind::Tuple(ys)) if xs.len() == ys.len() => {
            let merged = xs
                .iter()
                .zip(ys.iter())
                .map(|(a, b)| lgg_rec(a, b, subst, params))
                .collect();
            Expr::new(ExprKind::Tuple(merged), Span::ZERO)
        }
        _ => {
            let left_s = e1.to_string();
            let right_s = e2.to_string();
            let key = (left_s.clone(), right_s.clone());
            let name = subst
                .entry(key)
                .or_insert_with(|| {
                    let pname = format!("theta-{}", params.len());
                    params.push(ExtractedParam {
                        name: pname.clone(),
                        left: left_s,
                        right: right_s,
                    });
                    pname
                })
                .clone();
            Expr::new(ExprKind::Symbol(name), Span::ZERO)
        }
    }
}

fn heads_compatible(h1: &Expr, h2: &Expr) -> bool {
    match (&h1.kind, &h2.kind) {
        (ExprKind::Symbol(a), ExprKind::Symbol(b)) => a == b,
        (ExprKind::Keyword(a), ExprKind::Keyword(b)) => a == b,
        (ExprKind::DotAccess(b1, f1), ExprKind::DotAccess(b2, f2)) => {
            f1 == f2 && b1.to_string() == b2.to_string()
        }
        _ => false,
    }
}

// ─── 2. Mahalanobis-Gated Rank-1 Woodbury Continual Nullspace Bank ─────────

#[derive(Debug, Clone)]
pub struct WoodburyCell {
    /// Weight matrix `[d_out, d_in]` row-major.
    pub w: Vec<f64>,
    /// Inverse Fisher precision matrix `P = Lambda^{-1}` (`[d_in, d_in]` row-major).
    pub p: Vec<f64>,
    /// Samples this cell has explained (assimilated or coasted on).
    pub n: u64,
    /// Sum of normalized squared innovations `||eps||^2 / (1 + u^T P u)` over assimilated
    /// samples; divided by `n - d_in` it estimates the sensor noise variance.
    pub ss: f64,
    /// The cell has predicted at least one sample within `tau`.
    pub coasted: bool,
    /// Noise variance inherited from the cell this one was forked from (`0` for the first
    /// cell): sensor noise belongs to the sensor, so a young cell starts from it.
    pub prior_sigma_sq: f64,
    /// One-sided CUSUM of normalized innovations. A run of residuals that are each
    /// tolerable but too large on average raises it until the cell counts as contradicted.
    pub cusum: f64,
}

/// CUSUM allowance per sample (expected normalized innovation is `1`) and alarm level.
const CUSUM_SLACK: f64 = 3.0;
const CUSUM_ALARM: f64 = 25.0;

impl WoodburyCell {
    fn new(d_in: usize, d_out: usize, reg: f64, prior_sigma_sq: f64) -> Self {
        let mut p = vec![0.0; d_in * d_in];
        let inv_reg = 1.0 / reg;
        for i in 0..d_in {
            p[i * d_in + i] = inv_reg;
        }
        Self {
            w: vec![0.0; d_out * d_in],
            p,
            n: 0,
            ss: 0.0,
            coasted: false,
            prior_sigma_sq,
            cusum: 0.0,
        }
    }

    /// Record a sample the cell already predicts within `tau`: precision update only.
    fn confirm(&mut self, pu: &[f64], nu: f64, d_in: usize) {
        let denom = 1.0 + nu;
        for r in 0..d_in {
            let kr = pu[r] / denom;
            for c in 0..d_in {
                self.p[r * d_in + c] -= kr * pu[c];
            }
        }
        self.n += 1;
        self.coasted = true;
    }

    /// A cell is settled once it has measured its own noise: it predicted a sample within
    /// `tau`, or saw enough samples to estimate the residual variance. Until then it is
    /// not a candidate for recall, and a contradiction makes it hand over to a sibling
    /// that explains the sample or keep learning, never fork.
    fn settled(&self, d_in: usize) -> bool {
        self.coasted || self.n >= Self::warmup(d_in)
    }

    fn warmup(d_in: usize) -> u64 {
        (4 * d_in + 8) as u64
    }

    /// Residual variance per output this cell expects along a fully known direction.
    /// A settled cell uses its own innovations; a young one blends in the estimate it
    /// inherited at the fork, which then drops out. Never below the prior floor.
    fn sigma_sq(&self, d_in: usize, d_out: usize, floor: f64) -> f64 {
        let dof = self.n.saturating_sub(d_in as u64) as f64;
        let own = self.ss / d_out as f64;
        if !self.settled(d_in) && self.prior_sigma_sq > 0.0 {
            let prior_dof = Self::warmup(d_in) as f64;
            return floor.max((own + prior_dof * self.prior_sigma_sq) / (dof + prior_dof));
        }
        if dof == 0.0 {
            return floor;
        }
        floor.max(own / dof)
    }

    #[inline]
    fn predict(&self, u: &[f64], d_in: usize, d_out: usize) -> Vec<f64> {
        let mut y = vec![0.0; d_out];
        for r in 0..d_out {
            let mut sum = 0.0;
            let row = &self.w[r * d_in..(r + 1) * d_in];
            for c in 0..d_in {
                sum += row[c] * u[c];
            }
            y[r] = sum;
        }
        y
    }

    #[inline]
    fn p_vec(&self, u: &[f64], d_in: usize) -> (Vec<f64>, f64) {
        let mut pu = vec![0.0; d_in];
        let mut nu = 0.0;
        for r in 0..d_in {
            let mut sum = 0.0;
            let row = &self.p[r * d_in..(r + 1) * d_in];
            for c in 0..d_in {
                sum += row[c] * u[c];
            }
            pu[r] = sum;
            nu += u[r] * sum;
        }
        (pu, nu.max(0.0))
    }
}

/// Outcome of a real-time continual observation step.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PlasticOutcome {
    /// Residual below surprise threshold `tau`: `0` weight writes (only `P` tightens).
    Coast,
    /// Uncommitted nullspace direction assimilated via rank-1 Woodbury step.
    Assimilate,
    /// Contradiction in pinned subspace matched an existing archived sibling regime.
    Switch,
    /// Contradiction in pinned subspace forked a fresh sibling regime cell.
    Fork,
}

impl PlasticOutcome {
    pub fn keyword(self) -> &'static str {
        match self {
            PlasticOutcome::Coast => "coast",
            PlasticOutcome::Assimilate => "assimilate",
            PlasticOutcome::Switch => "switch",
            PlasticOutcome::Fork => "fork",
        }
    }
}

/// The active cell's answer for one input together with how far it can be trusted.
///
/// With `P = (reg I + sum u_i u_i^T)^-1` and `nu = u^T P u` (the leverage of `u`):
/// the answer's own standard error is `sigma * sqrt(nu)`, and the next oracle reply is
/// expected within `sigma * sqrt(1 + nu)` of it. All of this is input-side knowledge:
/// it says where the cell has data, not whether the rule it learned still holds.
#[derive(Debug, Clone, PartialEq)]
pub struct Confidence {
    /// The active cell's prediction (same as [`MahalanobisWoodburyBank::predict`]).
    pub pred: Vec<f64>,
    /// Index of the active cell.
    pub active: usize,
    /// Samples the active cell has explained.
    pub n: u64,
    /// The cell has measured its own noise (see `WoodburyCell::settled`).
    pub settled: bool,
    /// Residual noise estimate per output (standard deviation).
    pub sigma: f64,
    /// `u^T P u`.
    pub leverage: f64,
    /// Standard error of the prediction itself: `sigma * sqrt(u^T P u)`.
    pub fit_stderr: f64,
    /// Predictive standard error for a fresh observation at `u`:
    /// `sigma * sqrt(1 + u^T P u)`.
    pub stderr: f64,
    /// Mahalanobis distance of `u` from the inputs the cell has seen, measured in their
    /// (regularized, uncentered) second-moment matrix: `sqrt(n * u^T P u)`. About
    /// `sqrt(d_in)` for a typical seen input.
    pub novelty: f64,
}

/// Live bank of rank-1 Woodbury nullspace cells with scale-invariant Mahalanobis regime detection.
#[derive(Debug, Clone)]
pub struct MahalanobisWoodburyBank {
    pub d_in: usize,
    pub d_out: usize,
    pub reg: f64,
    pub tau: f64,
    pub z2_fork: f64,
    /// Running empirical target energy scale `E[||y||^2]` so regime detection is
    /// invariant to physical unit scaling (`1e-3` vs `1e+3`).
    pub y_scale_sq: f64,
    pub cells: Vec<WoodburyCell>,
    pub active: usize,
    pub updates: u64,
    pub forks: u64,
    pub switches: u64,
    pub coasts: u64,
}

impl MahalanobisWoodburyBank {
    pub fn new(d_in: usize, d_out: usize) -> Self {
        Self::with_hyperparams(d_in.max(1), d_out.max(1), 1e-6, 1e-8, 25.0)
    }

    pub fn with_hyperparams(
        d_in: usize,
        d_out: usize,
        reg: f64,
        tau: f64,
        z2_fork: f64,
    ) -> Self {
        Self {
            d_in,
            d_out,
            reg,
            tau,
            z2_fork,
            y_scale_sq: (d_out as f64) * 4.0,
            cells: vec![WoodburyCell::new(d_in, d_out, reg, 0.0)],
            active: 0,
            updates: 0,
            forks: 0,
            switches: 0,
            coasts: 0,
        }
    }

    pub fn predict(&self, u: &[f64]) -> Vec<f64> {
        assert_eq!(u.len(), self.d_in, "feature length mismatch");
        self.cells[self.active].predict(u, self.d_in, self.d_out)
    }

    /// What the active cell knows about its answer for `u` (see [`Confidence`]).
    pub fn confidence(&self, u: &[f64]) -> Confidence {
        assert_eq!(u.len(), self.d_in, "feature length mismatch");
        let cell = &self.cells[self.active];
        let sigma0_sq = (self.reg * self.y_scale_sq).max(1e-12);
        let sigma = cell.sigma_sq(self.d_in, self.d_out, sigma0_sq).sqrt();
        let (_, leverage) = cell.p_vec(u, self.d_in);
        Confidence {
            pred: cell.predict(u, self.d_in, self.d_out),
            active: self.active,
            n: cell.n,
            settled: cell.settled(self.d_in),
            sigma,
            leverage,
            fit_stderr: sigma * leverage.sqrt(),
            stderr: sigma * (1.0 + leverage).sqrt(),
            novelty: (cell.n as f64 * leverage).sqrt(),
        }
    }

    fn assimilate_on_active(&mut self, eps: &[f64], pu: &[f64], nu: f64) {
        let d_in = self.d_in;
        let d_out = self.d_out;
        let denom = 1.0 + nu;
        let k: Vec<f64> = pu.iter().map(|&v| v / denom).collect();
        let cell = &mut self.cells[self.active];
        cell.n += 1;
        cell.ss += eps.iter().map(|e| e * e).sum::<f64>() / denom;
        for r in 0..d_out {
            let er = eps[r];
            for c in 0..d_in {
                cell.w[r * d_in + c] += er * k[c];
            }
        }
        for r in 0..d_in {
            let kr = k[r];
            for c in 0..d_in {
                cell.p[r * d_in + c] -= kr * pu[c];
            }
        }
        self.updates += 1;
    }

    pub fn observe(&mut self, u: &[f64], y: &[f64]) -> PlasticOutcome {
        assert_eq!(u.len(), self.d_in, "feature length mismatch");
        assert_eq!(y.len(), self.d_out, "target length mismatch");

        let y_sq: f64 = y.iter().map(|&v| v * v).sum();
        if y_sq > self.y_scale_sq {
            self.y_scale_sq = y_sq;
        }
        let sigma0_sq = (self.reg * self.y_scale_sq).max(1e-12);

        let pred = self.cells[self.active].predict(u, self.d_in, self.d_out);
        let mut eps = vec![0.0; self.d_out];
        let mut err_sq = 0.0;
        for i in 0..self.d_out {
            let e = y[i] - pred[i];
            eps[i] = e;
            err_sq += e * e;
        }

        if 0.5 * err_sq <= self.tau {
            // No weight write, but the sample still counts as evidence: tighten `P` so the
            // cell knows it is certain along `u` and can tell a later contradiction apart.
            let (pu, nu) = self.cells[self.active].p_vec(u, self.d_in);
            self.cells[self.active].confirm(&pu, nu, self.d_in);
            self.coasts += 1;
            return PlasticOutcome::Coast;
        }

        let (pu, nu) = self.cells[self.active].p_vec(u, self.d_in);

        // 1. The residual is within what the active cell's own posterior predicts
        //    (`z2 <= z2_fork`): large `nu` means the cell knows little along `u`, so a
        //    large residual is expected there and is learned, not treated as a contradiction.
        let active_sigma_sq = self.cells[self.active].sigma_sq(self.d_in, self.d_out, sigma0_sq);
        let z2 = err_sq / (active_sigma_sq * (1.0 + nu));
        let active_settled = self.cells[self.active].settled(self.d_in);
        let cusum = (self.cells[self.active].cusum + z2 / self.d_out as f64 - CUSUM_SLACK).max(0.0);
        let drifting = cusum > CUSUM_ALARM;
        // `z2` sums over outputs (expectation `d_out`), so the gate widens with them.
        let gate = self.z2_fork + 3.0 * (self.d_out as f64 - 1.0);
        if z2 <= gate && !drifting {
            self.cells[self.active].cusum = cusum;
            self.assimilate_on_active(&eps, &pu, nu);
            return PlasticOutcome::Assimilate;
        }

        // 2. The active cell is contradicted. Hand over to the archived sibling that
        //    explains `(u, y)` best, if any does so within its own posterior.
        let mut best: Option<(usize, f64)> = None;
        for idx in 0..self.cells.len() {
            if idx == self.active || !self.cells[idx].settled(self.d_in) {
                continue;
            }
            let sib_pred = self.cells[idx].predict(u, self.d_in, self.d_out);
            let mut sib_err_sq = 0.0;
            for i in 0..self.d_out {
                let d = y[i] - sib_pred[i];
                sib_err_sq += d * d;
            }
            let (_, sib_nu) = self.cells[idx].p_vec(u, self.d_in);
            let sib_z2 = sib_err_sq
                / (self.cells[idx].sigma_sq(self.d_in, self.d_out, sigma0_sq) * (1.0 + sib_nu));
            if sib_z2 <= gate && best.as_ref().map_or(true, |b| sib_z2 < b.1) {
                best = Some((idx, sib_z2));
            }
        }
        // The recalled cell is not written on this sample: one sample can lie where two
        // regimes agree, so the recall has to hold on the next tick before it may learn.
        if let Some((idx, _)) = best {
            self.cells[self.active].cusum = 0.0;
            self.cells[idx].cusum = 0.0;
            self.active = idx;
            self.switches += 1;
            return PlasticOutcome::Switch;
        }

        // An unsettled cell that no sibling can relieve keeps learning: its residuals are
        // still how it measures its own noise, so it cannot be declared contradicted yet.
        if !active_settled {
            self.cells[self.active].cusum = 0.0;
            self.assimilate_on_active(&eps, &pu, nu);
            return PlasticOutcome::Assimilate;
        }

        // A young cell that was left after a few samples (one of them happened to fit an
        // older regime) is resumed rather than duplicated by a second fork, but only if
        // the sample fits what it has learned so far: resumed under another regime it
        // would average two rules.
        let mut young: Option<(usize, f64)> = None;
        for idx in 0..self.cells.len() {
            if idx == self.active || self.cells[idx].settled(self.d_in) {
                continue;
            }
            let pred = self.cells[idx].predict(u, self.d_in, self.d_out);
            let e2: f64 = y.iter().zip(&pred).map(|(a, b)| (a - b) * (a - b)).sum();
            let (_, nu) = self.cells[idx].p_vec(u, self.d_in);
            let z2 = e2 / (self.cells[idx].sigma_sq(self.d_in, self.d_out, sigma0_sq) * (1.0 + nu));
            if z2 <= gate && young.as_ref().map_or(true, |b| z2 < b.1) {
                young = Some((idx, z2));
            }
        }
        if let Some((idx, _)) = young {
            self.cells[self.active].cusum = 0.0;
            self.active = idx;
            self.switches += 1;
            let pred = self.cells[idx].predict(u, self.d_in, self.d_out);
            let young_eps: Vec<f64> = y.iter().zip(&pred).map(|(a, b)| a - b).collect();
            let (young_pu, young_nu) = self.cells[idx].p_vec(u, self.d_in);
            self.cells[idx].cusum = 0.0;
            self.assimilate_on_active(&young_eps, &young_pu, young_nu);
            return PlasticOutcome::Switch;
        }

        // 3. Genuinely novel contradicting regime -> fork one fresh cell and assimilate!
        let new_idx = self.cells.len();
        self.cells[self.active].cusum = 0.0;
        self.cells
            .push(WoodburyCell::new(self.d_in, self.d_out, self.reg, active_sigma_sq));
        self.active = new_idx;
        self.forks += 1;
        let (new_pu, new_nu) = self.cells[new_idx].p_vec(u, self.d_in);
        self.assimilate_on_active(y, &new_pu, new_nu);
        PlasticOutcome::Fork
    }
}
