//! Query-driven online learning of finite-state behaviour (`Automaton` layer).
//!
//! The teacher is anything that can be asked "what does this token string produce?"
//! (an interpreter, a test, a simulator) at a cost. The learner chooses the strings.
//! Its whole knowledge is live state, updated one answer at a time; nothing is
//! compiled, saved or refitted in a batch:
//!
//! 1. **Hankel table.** Rows are access strings `p` (one per state found so far) and
//!    their one-token extensions `p.a`; columns are distinguishing suffixes `s`; the
//!    cell is the oracle's output on `p.s`. Every answer is kept as votes per string.
//! 2. **Snap.** Two rows equal within `tol` are the same state. An extension row that
//!    matches no state becomes a new state (the table "closes" when none is left). The
//!    snapped table is a transition table plus an output per state: the hypothesis.
//!    Answers come from walking it, so they do not drift with length.
//! 3. **Self-check.** A hypothesis may answer only after (a) it reproduces every
//!    recorded answer in memory, (b) its pump suite (`v^j w^j`, `j` past the longest
//!    chain the hypothesis has along `v`) is asked and agrees, and (c) `eq_needed`
//!    further strings (random ones chosen by the learner, or strings seen in use)
//!    agreed in a row.
//! 4. **Repair.** A recorded answer the hypothesis gets wrong is a counterexample `w`.
//!    The learner asks `access(q_i).w[i..]` along the hypothesis' own path and adds
//!    the suffix `w[i+1..]` at the first step where the answer changes: that suffix
//!    tells two rows apart that had been snapped together.
//! 5. **Noise.** With `margin > 1` a string is settled only when its leading answer
//!    is `margin` votes ahead of the runner-up; the learner re-asks until then.
//! 6. **Hidden change.** Every new answer for a string that was once settled either
//!    agrees with it or contradicts it. A one-sided CUSUM sums the log-likelihood ratio
//!    of "the world changed" (contradicted with probability 0.3) against "label noise"
//!    (probability `p`, estimated from the minority votes seen so far; practically zero
//!    at `margin` 1, where the oracle is declared exact). When a trusted hypothesis is
//!    contradicted the learner first re-asks strings it already knows; on an alarm the
//!    last trusted table is archived and a fresh regime starts with the contradicting
//!    strings. An archived regime that explains `recall_n` settled answers of the new
//!    one is recalled, which also undoes a false alarm.
//! 7. **Memory.** Once a hypothesis is trusted, new strings it explains are recorded
//!    only up to `max_records`.
//!
//! The Hankel rank ([`Automaton::hankel_rank`], one-sided Jacobi SVD) is a diagnostic
//! computed on demand only; it is never on the learning or answering path.
//!
//! Limits: the output must be a function of a finite state reached by the tokens. A
//! behaviour with unbounded state keeps producing counterexamples (states and rank
//! grow) and the learner keeps deferring; past `max_states` it reports `:diverged`.

use std::collections::{HashMap, HashSet, VecDeque};
use std::time::Instant;

pub type Tok = u16;

/// Contradiction probability the alarm tests for.
const CHANGED: f64 = 0.3;
/// Alarm level `ln(1e6)`: at most one false alarm per million rechecks on average, if
/// the noise is independent and its rate is right (Lorden's bound).
const CUSUM_ALARM: f64 = 13.8;
/// Above this the learner re-asks known strings to settle the question.
const CUSUM_PROBE: f64 = CUSUM_ALARM / 3.0;
/// Prior on the noise rate: one minority vote in 50.
const PRIOR_VOTES: f64 = 50.0;
/// Noise rate of an oracle declared exact: one contradiction is an alarm.
const EXACT: f64 = 1e-7;
const PROBE_ROUNDS: u32 = 8;

#[derive(Debug, Clone)]
pub struct Config {
    pub alphabet: usize,
    /// Votes the leading answer must be ahead by before a string is settled.
    pub margin: u32,
    /// Consecutive agreeing checks before the hypothesis may answer.
    pub eq_needed: u32,
    pub max_states: usize,
    /// Two outputs within `tol` (max abs difference) are the same output.
    pub tol: f64,
    /// Ask the pump suite before trusting a hypothesis.
    pub pump: bool,
    /// Settled answers an archived regime must explain to be recalled.
    pub recall_n: u32,
    /// Known strings re-asked (besides the hypothesis path) when a trusted hypothesis
    /// is contradicted.
    pub recheck_n: usize,
    /// Strings remembered beyond which a trusted hypothesis records only surprises.
    pub max_records: usize,
    pub seed: u64,
}

impl Config {
    pub fn new(alphabet: usize, margin: u32) -> Self {
        Config {
            alphabet: alphabet.max(1),
            margin: margin.max(1),
            eq_needed: 200,
            max_states: 256,
            tol: 1e-9,
            pump: true,
            recall_n: 12,
            recheck_n: 16,
            max_records: 4096,
            seed: 1,
        }
    }
}

#[derive(Debug, Clone, Default)]
struct Votes {
    answers: Vec<(Vec<f64>, u32)>,
    /// Hypothesis version + 1 under which this string was counted as a passed check.
    checked: u32,
    /// The answer this string last settled on; kept while newer votes erode its lead.
    belief: Option<Vec<f64>>,
}

fn same(a: &[f64], b: &[f64], tol: f64) -> bool {
    a.len() == b.len() && a.iter().zip(b).all(|(x, y)| (x - y).abs() <= tol)
}

impl Votes {
    fn add(&mut self, y: &[f64], tol: f64) {
        match self.answers.iter_mut().find(|(v, _)| same(v, y, tol)) {
            Some((_, n)) => *n += 1,
            None => self.answers.push((y.to_vec(), 1)),
        }
    }

    /// Leading answer and its lead over the runner-up.
    fn lead(&self) -> Option<(&[f64], u32)> {
        let (mut best, mut second) = (None::<usize>, 0u32);
        for (i, (_, n)) in self.answers.iter().enumerate() {
            match best {
                Some(b) if *n <= self.answers[b].1 => second = second.max(*n),
                Some(b) => {
                    second = self.answers[b].1;
                    best = Some(i);
                }
                None => best = Some(i),
            }
        }
        best.map(|b| (self.answers[b].0.as_slice(), self.answers[b].1 - second))
    }

    fn settled(&self, margin: u32) -> Option<&[f64]> {
        self.lead().and_then(|(v, lead)| (lead >= margin).then_some(v))
    }
}

/// What one observation did to the live state.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Outcome {
    /// Recorded; no hypothesis to compare with (or not settled yet).
    Learn,
    /// Settled and equal to the hypothesis' answer.
    Confirm,
    /// Disagrees with the hypothesis or with a settled string, not settled yet.
    Doubt,
    /// Settled and different from the hypothesis' answer: the hypothesis is repaired.
    Counterexample,
    /// Contradictions of settled strings reached the alarm: a fresh regime started.
    Shift,
    /// An archived regime explained the new answers and is active again.
    Recall,
    /// More than `max_states` states: not finite-state as far as the learner can tell.
    Diverged,
}

impl Outcome {
    pub fn keyword(self) -> &'static str {
        match self {
            Outcome::Learn => "learn",
            Outcome::Confirm => "confirm",
            Outcome::Doubt => "doubt",
            Outcome::Counterexample => "counterexample",
            Outcome::Shift => "shift",
            Outcome::Recall => "recall",
            Outcome::Diverged => "diverged",
        }
    }
}

/// One regime: its recorded answers, table and hypothesis.
#[derive(Debug, Clone, Default)]
struct Machine {
    cache: HashMap<Vec<Tok>, Votes>,
    /// Access string per state; state 0 is the empty string.
    access: Vec<Vec<Tok>>,
    rows: Vec<Vec<f64>>,
    suffixes: Vec<Vec<Tok>>,
    /// `trans[state * alphabet + token]`.
    trans: Vec<u32>,
    out: Vec<Vec<f64>>,
    built: bool,
    /// The built hypothesis reproduces every settled answer in `cache`.
    hyp_ok: bool,
    /// It also passed its checks at some point and has not been changed since.
    verified: bool,
    version: u32,
    passed: u32,
    /// Strings that must be settled before anything else happens.
    queue: VecDeque<Vec<Tok>>,
    /// Known strings to ask once more (a trusted hypothesis was contradicted).
    recheck_q: VecDeque<Vec<Tok>>,
    cex: Option<Vec<Tok>>,
    /// The recorded row of the arrow `cex` blames was asked again.
    row_asked: bool,
    diverged: bool,
    margin_boost: u32,
    /// Votes counted for the noise rate, and those that went against the truth as known.
    votes: u64,
    minority: u64,
    /// The same since the CUSUM was last zero (they may belong to a changed world).
    pending: (u64, u64),
    cusum: f64,
    /// Batches of known strings re-asked in the current excursion of the CUSUM.
    probes: u32,
    /// The table as it was when it was last trusted, while it is under repair.
    trusted: Option<Box<Machine>>,
    /// Answers that contradicted this regime since its CUSUM was last zero.
    fresh: Vec<(Vec<Tok>, Vec<f64>)>,
    /// Archived regimes that still explain every settled answer of this one.
    candidates: Vec<(usize, u32)>,
}

impl Machine {
    fn new() -> Self {
        Machine { access: vec![Vec::new()], suffixes: vec![Vec::new()], ..Default::default() }
    }

    fn settled(&self, w: &[Tok], margin: u32) -> Option<&[f64]> {
        self.cache.get(w).and_then(|v| v.settled(margin))
    }

    /// The table alone: no records, no bookkeeping.
    fn table_only(&self) -> Machine {
        Machine {
            access: self.access.clone(),
            rows: self.rows.clone(),
            suffixes: self.suffixes.clone(),
            trans: self.trans.clone(),
            out: self.out.clone(),
            built: true,
            version: self.version,
            ..Default::default()
        }
    }

    /// Probability that a vote goes against the truth without any change of the world.
    fn noise(&self, margin: u32) -> f64 {
        if margin <= 1 {
            return EXACT;
        }
        ((self.minority as f64 + 1.0) / (self.votes as f64 + PRIOR_VOTES)).clamp(1e-3, 0.2)
    }

    fn state_after(&self, from: usize, w: &[Tok], k: usize) -> usize {
        let mut q = from;
        for &t in w {
            q = self.trans[q * k + t as usize] as usize;
        }
        q
    }

    fn predict(&self, w: &[Tok], k: usize) -> &[f64] {
        &self.out[self.state_after(0, w, k)]
    }

    fn prune(&mut self, margin: u32) {
        while let Some(front) = self.queue.front() {
            if self.cache.get(front).and_then(|v| v.settled(margin)).is_some() {
                self.queue.pop_front();
            } else {
                break;
            }
        }
    }

    fn bytes(&self) -> usize {
        let vec_hdr = std::mem::size_of::<Vec<u8>>();
        let mut b = 0;
        for (k, v) in &self.cache {
            b += 2 * vec_hdr + 2 * k.capacity() + std::mem::size_of::<Votes>() + 8;
            for (y, _) in &v.answers {
                b += vec_hdr + 8 * y.capacity() + 8;
            }
            b += v.belief.as_ref().map_or(0, |y| 8 * y.capacity());
        }
        for a in self.access.iter().chain(&self.suffixes).chain(&self.queue) {
            b += vec_hdr + 2 * a.capacity();
        }
        for r in self.rows.iter().chain(&self.out) {
            b += vec_hdr + 8 * r.capacity();
        }
        b + 4 * self.trans.capacity()
    }
}

/// Counters and clocks of a live learner (see [`Automaton::stats`]).
#[derive(Debug, Clone, Default)]
pub struct Stats {
    pub observations: u64,
    pub counterexamples: u64,
    pub shifts: u64,
    pub recalls: u64,
    pub observe_ns: u64,
    pub observe_max_ns: u64,
    pub predict_calls: u64,
    pub predict_ns: u64,
    pub predict_max_ns: u64,
    pub plan_calls: u64,
    pub plan_ns: u64,
    pub plan_max_ns: u64,
    /// Whole-table passes (close + hypothesis + replay of memory) and their time.
    pub rebuilds: u64,
    pub rebuild_ns: u64,
}

/// When to ask although the hypothesis is trusted (see [`Automaton::audit`]).
#[derive(Debug, Clone, Default)]
struct Audits {
    /// Requests seen while trusted; the clock of the ages below.
    now: u64,
    /// Hypothesis the entries belong to.
    of: (u32, u64),
    /// Time of the last confirmation, of any arrow and per arrow.
    any: u64,
    seen: Vec<u64>,
    /// Expected loss of the local answers given since then.
    risk_any: f64,
    risk: Vec<f64>,
}

/// A live, query-driven learner of one finite-state transducer.
#[derive(Debug, Clone)]
pub struct Automaton {
    pub cfg: Config,
    cur: Machine,
    archive: Vec<Machine>,
    rng: u64,
    pub stats: Stats,
    audits: Audits,
    /// Every output seen so far was a whole number.
    pub int_outputs: bool,
    /// `(observations, states)` each time a hypothesis passed its replay.
    pub history: Vec<(u64, usize)>,
}

impl Automaton {
    pub fn new(cfg: Config) -> Self {
        let rng = cfg.seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1;
        Automaton {
            cfg,
            cur: Machine::new(),
            archive: Vec::new(),
            rng,
            stats: Stats::default(),
            audits: Audits::default(),
            int_outputs: true,
            history: Vec::new(),
        }
    }

    fn margin(&self) -> u32 {
        self.cfg.margin + self.cur.margin_boost
    }

    fn below(&mut self, n: usize) -> usize {
        self.rng ^= self.rng << 13;
        self.rng ^= self.rng >> 7;
        self.rng ^= self.rng << 17;
        ((self.rng >> 11) % n.max(1) as u64) as usize
    }

    pub fn states(&self) -> usize {
        self.cur.access.len()
    }

    pub fn suffixes(&self) -> usize {
        self.cur.suffixes.len()
    }

    /// The distinguishing suffixes (columns) of the live table.
    pub fn suffix_strings(&self) -> Vec<Vec<Tok>> {
        self.cur.suffixes.clone()
    }

    /// The table is complete and explains every record; only checks are outstanding.
    pub fn closed(&self) -> bool {
        self.cur.hyp_ok && !self.cur.diverged
    }

    /// Strings it is known to need answers for (cells and repairs, not random checks).
    pub fn outstanding(&self) -> impl Iterator<Item = &Vec<Tok>> {
        let margin = self.margin();
        self.cur.queue.iter().filter(move |w| self.cur.settled(w, margin).is_none())
    }

    /// Forget queued checks that nobody has answered yet; doubts and cells stay.
    pub fn drop_checks(&mut self) {
        if self.closed() {
            let m = &mut self.cur;
            m.queue.retain(|w| m.cache.contains_key(w));
        }
    }

    pub fn regimes(&self) -> usize {
        self.archive.len() + 1
    }

    pub fn passed(&self) -> u32 {
        self.cur.passed
    }

    pub fn diverged(&self) -> bool {
        self.cur.diverged
    }

    pub fn recorded(&self) -> usize {
        self.cur.cache.len()
    }

    /// Heap bytes held by the live state (all regimes), estimated from capacities.
    pub fn bytes(&self) -> usize {
        self.cur.bytes() + self.archive.iter().map(Machine::bytes).sum::<usize>()
    }

    /// The hypothesis may answer: it reproduces all recorded answers, nothing it asked
    /// for is outstanding, and `eq_needed` checks agreed in a row.
    pub fn ready(&self) -> bool {
        let m = &self.cur;
        m.hyp_ok
            && !m.diverged
            && m.cex.is_none()
            && m.recheck_q.is_empty()
            && m.passed >= self.cfg.eq_needed
            && m.queue.iter().all(|w| m.settled(w, self.margin()).is_some())
    }

    /// The hypothesis' answer for `w` (`None` before the first hypothesis). Whether it
    /// may be used is [`Automaton::ready`]'s call.
    pub fn predict(&mut self, w: &[Tok]) -> Option<Vec<f64>> {
        let t0 = Instant::now();
        let k = self.cfg.alphabet;
        let out = (self.cur.built && w.iter().all(|&t| (t as usize) < k))
            .then(|| self.cur.predict(w, k).to_vec());
        let ns = t0.elapsed().as_nanos() as u64;
        self.stats.predict_calls += 1;
        self.stats.predict_ns += ns;
        self.stats.predict_max_ns = self.stats.predict_max_ns.max(ns);
        out
    }

    /// Should this request go to the oracle although the hypothesis could answer it?
    /// `price` is what a wrong answer costs, in audits.
    ///
    /// The world is taken to change at the rate it has shown: `(alarms + 1)` in all
    /// observations and local answers so far. Half of that is put on changes that touch
    /// everything, half on a single arrow of the table. An answer is then wrong with a
    /// probability that grows with the time since its arrows were last confirmed. The
    /// losses expected from local answers add up, and the audit is due when they reach the
    /// price of an audit: the balance that minimises the sum of both.
    ///
    /// Call it once per request; if it says no, the request counts as answered locally.
    pub fn audit(&mut self, w: &[Tok], price: f64) -> bool {
        if !self.ready() {
            return true;
        }
        let k = self.cfg.alphabet;
        let (m, a) = (&self.cur, &mut self.audits);
        a.now += 1;
        let of = (m.version, self.stats.shifts + (self.stats.recalls << 32));
        if a.of != of || a.seen.len() != m.trans.len() {
            (a.of, a.any, a.risk_any) = (of, a.now, 0.0);
            a.seen = vec![a.now; m.trans.len()];
            a.risk = vec![0.0; m.trans.len()];
        }
        let rate = (self.stats.shifts as f64 + 1.0) / (self.stats.observations + a.now) as f64;
        let each = 0.5 * rate * price;
        a.risk_any += each * (a.now - a.any) as f64;
        let mut due = a.risk_any;
        let mut q = 0usize;
        let mut path: Vec<usize> = Vec::with_capacity(w.len());
        for &t in w {
            path.push(q * k + t as usize);
            q = m.trans[q * k + t as usize] as usize;
        }
        path.sort_unstable();
        path.dedup();
        for e in path {
            a.risk[e] += each * (a.now - a.seen[e]) as f64 / a.seen.len() as f64;
            due += a.risk[e];
        }
        due >= 1.0
    }

    /// `w` was confirmed: everything its answer rests on is fresh again.
    fn confirmed(&mut self, w: &[Tok]) {
        let k = self.cfg.alphabet;
        let (m, a) = (&self.cur, &mut self.audits);
        if a.seen.len() != m.trans.len() {
            return;
        }
        (a.any, a.risk_any) = (a.now, 0.0);
        let mut q = 0usize;
        for &t in w {
            let e = q * k + t as usize;
            (a.seen[e], a.risk[e]) = (a.now, 0.0);
            q = m.trans[e] as usize;
        }
    }

    /// The settled recorded answer for exactly this string, if there is one.
    pub fn known(&self, w: &[Tok]) -> Option<Vec<f64>> {
        self.cur.settled(w, self.margin()).map(|v| v.to_vec())
    }

    /// Transition table (`states x alphabet`), output per state, access string per state.
    pub fn table(&self) -> Option<(Vec<Vec<u32>>, Vec<Vec<f64>>, Vec<Vec<Tok>>)> {
        let m = &self.cur;
        let k = self.cfg.alphabet;
        m.built.then(|| {
            (m.trans.chunks(k).map(|c| c.to_vec()).collect(), m.out.clone(), m.access.clone())
        })
    }

    /// Up to `n` strings the learner wants answered next, most useful first.
    pub fn plan(&mut self, n: usize) -> Vec<Vec<Tok>> {
        let t0 = Instant::now();
        let margin = self.margin();
        let mut out: Vec<Vec<Tok>> = Vec::new();
        while out.len() < n {
            match self.cur.recheck_q.pop_front() {
                Some(w) => out.push(w),
                None => break,
            }
        }
        self.cur.prune(margin);
        if out.len() < n
            && self.cur.queue.is_empty()
            && self.cur.hyp_ok
            && !self.cur.diverged
            && self.cur.passed < self.cfg.eq_needed
        {
            let want = (self.cfg.eq_needed - self.cur.passed) as usize;
            for _ in 0..want {
                if let Some(w) = self.random_test() {
                    self.cur.queue.push_back(w);
                }
            }
        }
        for w in &self.cur.queue {
            if out.len() >= n {
                break;
            }
            if self.cur.settled(w, margin).is_none() {
                out.push(w.clone());
            }
        }
        let ns = t0.elapsed().as_nanos() as u64;
        self.stats.plan_calls += 1;
        self.stats.plan_ns += ns;
        self.stats.plan_max_ns = self.stats.plan_max_ns.max(ns);
        out
    }

    /// A string not asked before: half uniform, half starting at a random state.
    fn random_test(&mut self) -> Option<Vec<Tok>> {
        let k = self.cfg.alphabet;
        let n = self.cur.access.len();
        let max_len = (2 * n + 4).clamp(8, 64);
        for _ in 0..8 {
            let mut w = if self.below(2) == 0 {
                Vec::new()
            } else {
                let s = self.below(n);
                self.cur.access[s].clone()
            };
            let len = 1 + self.below(if w.is_empty() { max_len } else { max_len / 2 });
            for _ in 0..len {
                let t = self.below(k) as Tok;
                w.push(t);
            }
            if !self.cur.cache.contains_key(&w) {
                return Some(w);
            }
        }
        None
    }

    /// Record the oracle's answer `y` for `w` and update the live state.
    pub fn observe(&mut self, w: &[Tok], y: &[f64]) -> Outcome {
        let t0 = Instant::now();
        let out = self.observe_inner(w, y);
        if out == Outcome::Confirm {
            self.confirmed(w);
        }
        let ns = t0.elapsed().as_nanos() as u64;
        self.stats.observations += 1;
        self.stats.observe_ns += ns;
        self.stats.observe_max_ns = self.stats.observe_max_ns.max(ns);
        out
    }

    fn observe_inner(&mut self, w: &[Tok], y: &[f64]) -> Outcome {
        let k = self.cfg.alphabet;
        if w.iter().any(|&t| t as usize >= k) || y.is_empty() {
            return Outcome::Learn;
        }
        if y.iter().any(|v| v.fract() != 0.0) {
            self.int_outputs = false;
        }
        let (tol, margin) = (self.cfg.tol, self.margin());
        let was_ready = self.ready();
        let m = &mut self.cur;
        // A trusted hypothesis with a full memory records only surprises.
        if was_ready
            && m.cache.len() >= self.cfg.max_records
            && !m.cache.contains_key(w)
            && same(m.predict(w, k), y, tol)
        {
            return Outcome::Confirm;
        }
        let p = m.noise(margin);
        let entry = m.cache.entry(w.to_vec()).or_default();
        let before = entry.settled(margin).map(|v| v.to_vec());
        let first = entry.answers.is_empty();
        let contradicted = entry.belief.as_ref().is_some_and(|b| !same(b, y, tol));
        // Only a belief the trusted table shares says anything about the world changing: the
        // others are the very strings under dispute.
        let recheck = entry.belief.as_ref().is_some_and(|b| {
            m.trusted.as_ref().map_or(true, |t| same(b, t.predict(w, k), tol))
        });
        entry.add(y, tol);
        let now = entry.settled(margin).map(|v| v.to_vec());
        if now.is_some() {
            entry.belief.clone_from(&now);
        }

        if contradicted && m.trusted.is_some() {
            // Under repair: once more, until the string is one thing or the other.
            m.recheck_q.push_front(w.to_vec());
        }

        // 1. An answer for a string that was settled once is a recheck of the regime.
        // Noise is counted on votes that were not picked for being odd: a string that is
        // asked again because its first answer looked wrong would inflate the rate.
        if recheck {
            m.pending.0 += 1;
            m.pending.1 += contradicted as u64;
        } else if m.verified {
            if first {
                m.pending.0 += 1;
                m.pending.1 += !same(m.predict(w, k), y, tol) as u64;
            }
        } else if now.is_some() {
            let e = &m.cache[w];
            let n: u32 = e.answers.iter().map(|a| a.1).sum();
            let top = e.answers.iter().map(|a| a.1).max().unwrap_or(0);
            m.pending.0 += n as u64;
            m.pending.1 += (n - top) as u64;
        }
        if recheck {
            let (x, y1) = (contradicted, 1.0 - CHANGED);
            m.cusum += if x { (CHANGED / p).ln() } else { (y1 / (1.0 - p)).ln() };
            m.cusum = m.cusum.max(0.0);
            if contradicted {
                m.fresh.push((w.to_vec(), y.to_vec()));
            }
            if m.cusum > CUSUM_ALARM {
                return self.shift();
            }
        }
        if m.cusum == 0.0 {
            m.votes += m.pending.0;
            m.minority += m.pending.1;
            m.pending = (0, 0);
            m.probes = 0;
            m.fresh.clear();
        } else if contradicted && m.cusum > CUSUM_PROBE && m.probes == 0 {
            self.probe(w);
        }

        // 2. A fresh regime on probation: does an archived one explain this answer?
        if let (None, Some(v)) = (&before, &now) {
            if let Some(o) = self.try_recall(w, v) {
                return o;
            }
        }

        // 3. Compare with the hypothesis.
        let m = &mut self.cur;
        let mut outcome = if contradicted { Outcome::Doubt } else { Outcome::Learn };
        if m.built && m.hyp_ok {
            let agrees = |v: &[f64]| same(v, m.predict(w, k), tol);
            match &now {
                Some(v) if agrees(v) => {
                    let e = m.cache.get_mut(w).unwrap();
                    if e.checked != m.version + 1 {
                        e.checked = m.version + 1;
                        m.passed += 1;
                    }
                    if !contradicted {
                        outcome = Outcome::Confirm;
                    }
                }
                Some(_) => {
                    self.stats.counterexamples += 1;
                    m.fresh.push((w.to_vec(), y.to_vec()));
                    // Checks of a refuted hypothesis are not worth asking any more.
                    m.queue.clear();
                    let trusted = was_ready || m.verified;
                    if trusted && m.trusted.is_none() {
                        m.trusted = Some(Box::new(m.table_only()));
                    }
                    m.cex = Some(w.to_vec());
                    m.hyp_ok = false;
                    m.verified = false;
                    if trusted {
                        // Is it the hypothesis or the world? Re-ask what it rests on.
                        self.probe(w);
                    }
                    outcome = Outcome::Counterexample;
                }
                None => {
                    let lead = m.cache[w].lead().map(|(v, _)| v.to_vec());
                    if lead.is_some_and(|v| !agrees(&v)) || contradicted {
                        if !m.queue.iter().any(|q| q.as_slice() == w) {
                            m.queue.push_front(w.to_vec());
                        }
                        outcome = Outcome::Doubt;
                    } else {
                        outcome = Outcome::Confirm;
                    }
                }
            }
        }
        let shifts = self.stats.shifts;
        self.advance();
        if self.stats.shifts > shifts {
            return Outcome::Shift;
        }
        if self.cur.diverged {
            return Outcome::Diverged;
        }
        if self.ready() {
            self.cur.verified = true;
            self.cur.trusted = None;
        }
        outcome
    }

    /// Queue known strings to be asked again: those along the hypothesis' path for `w`,
    /// and `recheck_n` random ones.
    fn probe(&mut self, w: &[Tok]) {
        let k = self.cfg.alphabet;
        let margin = self.margin();
        let m = &mut self.cur;
        m.probes += 1;
        let mut asks: Vec<Vec<Tok>> = Vec::new();
        if m.built {
            let mut q = 0usize;
            asks.push(m.access[0].clone());
            for &t in w {
                let mut a = m.access[q].clone();
                a.push(t);
                asks.push(a);
                q = m.trans[q * k + t as usize] as usize;
                asks.push(m.access[q].clone());
            }
        }
        let mut keys: Vec<&Vec<Tok>> =
            m.cache.iter().filter(|(_, v)| v.settled(margin).is_some()).map(|(s, _)| s).collect();
        keys.sort();
        let mut rng = self.rng;
        for _ in 0..self.cfg.recheck_n.min(keys.len()) {
            rng ^= rng << 13;
            rng ^= rng >> 7;
            rng ^= rng << 17;
            asks.push(keys[((rng >> 11) % keys.len() as u64) as usize].clone());
        }
        self.rng = rng;
        let mut seen: HashSet<Vec<Tok>> = m.recheck_q.iter().cloned().collect();
        for a in asks {
            if a.as_slice() != w && seen.insert(a.clone()) {
                m.recheck_q.push_back(a);
            }
        }
    }

    /// Archive the last trusted table of the contradicted regime and start a fresh one.
    fn shift(&mut self) -> Outcome {
        let (k, tol, base) = (self.cfg.alphabet, self.cfg.tol, self.cfg.margin);
        let mut old = std::mem::replace(&mut self.cur, Machine::new());
        let fresh = std::mem::take(&mut old.fresh);
        // The noise is the oracle's, not the machine's: the new regime starts from it.
        (self.cur.votes, self.cur.minority) = (old.votes, old.minority);
        let table = match old.trusted.take() {
            Some(t) => Some(*t),
            None => (old.built && old.hyp_ok && !old.diverged).then(|| old.table_only()),
        };
        if let Some(mut keep) = table {
            keep.votes = old.votes;
            keep.minority = old.minority;
            keep.hyp_ok = true;
            // Its records, less whatever the changed world wrote into them.
            keep.cache = old.cache;
            let Machine { cache, trans, out, .. } = &mut keep;
            cache.retain(|w, v| {
                let q = w.iter().fold(0usize, |q, &t| trans[q * k + t as usize] as usize);
                v.belief = v.settled(base).map(|y| y.to_vec());
                v.lead().is_some_and(|(y, _)| same(y, &out[q], tol))
            });
            self.archive.push(keep);
        }
        self.cur.candidates = (0..self.archive.len()).map(|i| (i, 0)).collect();
        self.stats.shifts += 1;
        let margin = self.margin();
        for (w, y) in &fresh {
            let e = self.cur.cache.entry(w.clone()).or_default();
            e.add(y, tol);
            e.belief = e.settled(margin).map(|v| v.to_vec());
            // Settled first: they tell a changed world from a false alarm.
            if !self.cur.queue.contains(w) {
                self.cur.queue.push_back(w.clone());
            }
        }
        let mut done = HashSet::new();
        for (w, _) in &fresh {
            if let Some(v) = self.cur.settled(w, margin).map(|v| v.to_vec()) {
                if done.insert(w) && self.try_recall(w, &v).is_some() {
                    return Outcome::Recall;
                }
            }
        }
        self.advance();
        Outcome::Shift
    }

    fn try_recall(&mut self, w: &[Tok], v: &[f64]) -> Option<Outcome> {
        if self.cur.candidates.is_empty() {
            return None;
        }
        let (k, tol) = (self.cfg.alphabet, self.cfg.tol);
        let archive = &self.archive;
        self.cur.candidates.retain_mut(|(i, n)| {
            let ok = same(archive[*i].predict(w, k), v, tol);
            *n += 1;
            ok
        });
        let hit = self.cur.candidates.iter().find(|(_, n)| *n >= self.cfg.recall_n).map(|c| c.0)?;
        let mut m = self.archive.remove(hit);
        m.passed = 0;
        m.version += 1;
        m.verified = false;
        m.hyp_ok = true;
        m.votes = self.cur.votes;
        m.minority = self.cur.minority;
        self.cur = m;
        self.stats.recalls += 1;
        Some(Outcome::Recall)
    }

    /// Do whatever the recorded answers now allow: repair, close the table, rebuild
    /// and replay the hypothesis. Returns as soon as it needs an answer it lacks.
    fn advance(&mut self) {
        let k = self.cfg.alphabet;
        let tol = self.cfg.tol;
        loop {
            let margin = self.margin();
            // The rechecks are in but undecided: ask for more before touching the table.
            if self.cur.recheck_q.is_empty()
                && self.cur.cusum > CUSUM_PROBE
                && (1..PROBE_ROUNDS).contains(&self.cur.probes)
            {
                self.probe(&[]);
            }
            let m = &mut self.cur;
            m.prune(margin);
            if !m.queue.is_empty() || !m.recheck_q.is_empty() || m.diverged || m.hyp_ok {
                return;
            }
            let t0 = Instant::now();
            self.stats.rebuilds += 1;
            let done = self.rebuild(k, tol, margin);
            self.stats.rebuild_ns += t0.elapsed().as_nanos() as u64;
            if self.cur.diverged && self.cur.trusted.is_some() {
                // It was right once and its records now contradict each other: the world
                // changed too quietly for the alarm.
                self.shift();
                return;
            }
            if done {
                return;
            }
        }
    }

    /// One pass. `true` when there is nothing more to do without new answers.
    fn rebuild(&mut self, k: usize, tol: f64, margin: u32) -> bool {
        let m = &mut self.cur;
        // 1. A counterexample against the built hypothesis: find the suffix that splits.
        if let Some(w) = m.cex.clone() {
            if m.built {
                let settled = m.settled(&w, margin).map(|v| v.to_vec());
                let trusted = m.trusted.as_ref().is_some_and(|t| t.version == m.version);
                if trusted && settled.is_some_and(|v| same(&v, m.predict(&w, k), tol)) {
                    // Asked again it agrees after all: the counterexample was noise.
                    m.cex = None;
                    m.row_asked = false;
                    m.trusted = None;
                    m.hyp_ok = true;
                    m.verified = true;
                    return true;
                }
                let mut q = 0usize;
                let mut alphas: Vec<Option<Vec<f64>>> = Vec::with_capacity(w.len() + 1);
                let mut missing = Vec::new();
                for i in 0..=w.len() {
                    let mut s = m.access[q].clone();
                    s.extend_from_slice(&w[i..]);
                    match m.settled(&s, margin) {
                        Some(v) => alphas.push(Some(v.to_vec())),
                        None => {
                            alphas.push(None);
                            missing.push(s);
                        }
                    }
                    if i < w.len() {
                        q = m.trans[q * k + w[i] as usize] as usize;
                    }
                }
                if !missing.is_empty() {
                    m.queue.extend(missing);
                    return false;
                }
                let split = (0..w.len()).find(|&i| {
                    !same(alphas[i].as_ref().unwrap(), alphas[i + 1].as_ref().unwrap(), tol)
                });
                // Before a table that was trusted is changed: is the arrow that failed still
                // what the records say? Its recorded row tells every pair of states apart, so
                // if the arrow moved, some cell of the row is contradicted now.
                if let (Some(i), true) = (split, m.trusted.is_some() && !m.row_asked) {
                    m.row_asked = true;
                    let mut u = m.access[m.state_after(0, &w[..i], k)].clone();
                    u.push(w[i]);
                    for s in &m.suffixes {
                        let cell: Vec<Tok> = u.iter().chain(s).copied().collect();
                        m.recheck_q.push_back(cell);
                    }
                    // And the counterexample itself: is it still one?
                    if margin > 1 {
                        for j in [i, i + 1] {
                            let mut s = m.access[m.state_after(0, &w[..j], k)].clone();
                            s.extend_from_slice(&w[j..]);
                            m.recheck_q.push_back(s);
                        }
                        m.recheck_q.push_back(w.clone());
                    }
                    return false;
                }
                let suffix = split.map(|i| w[i + 1..].to_vec());
                match suffix {
                    Some(s) if !m.suffixes.contains(&s) => m.suffixes.push(s),
                    _ => {
                        // The records disagree with themselves: trust nothing settled
                        // on thinner evidence than one more vote.
                        m.margin_boost += 1;
                        if m.margin_boost > 4 {
                            m.diverged = true;
                            return true;
                        }
                    }
                }
            }
            m.cex = None;
            m.row_asked = false;
            m.built = false;
        }

        // 2. Every cell of the table (state rows and their one-token extensions).
        let margin = self.cfg.margin + m.margin_boost;
        let mut missing: Vec<Vec<Tok>> = Vec::new();
        let mut seen: HashSet<Vec<Tok>> = HashSet::new();
        let n = m.access.len();
        let mut ext_rows: Vec<Option<Vec<f64>>> = Vec::with_capacity(n * (k + 1));
        for i in 0..n {
            for a in 0..=k {
                let mut base = m.access[i].clone();
                if a > 0 {
                    base.push((a - 1) as Tok);
                }
                let mut row: Option<Vec<f64>> = Some(Vec::new());
                for s in &m.suffixes {
                    let mut key = base.clone();
                    key.extend_from_slice(s);
                    match m.cache.get(&key).and_then(|v| v.settled(margin)) {
                        Some(v) => {
                            if let Some(r) = row.as_mut() {
                                r.extend_from_slice(v);
                            }
                        }
                        None => {
                            row = None;
                            if seen.insert(key.clone()) {
                                missing.push(key);
                            }
                        }
                    }
                }
                ext_rows.push(row);
            }
        }
        if !missing.is_empty() {
            m.queue.extend(missing);
            return false;
        }
        m.rows = (0..n).map(|i| ext_rows[i * (k + 1)].clone().unwrap()).collect();

        // 3. Snap every extension row to a state; one that fits none is a new state.
        let mut trans = vec![0u32; n * k];
        let mut promoted = false;
        for i in 0..n {
            for a in 0..k {
                let r = ext_rows[i * (k + 1) + a + 1].as_ref().unwrap();
                match m.rows.iter().position(|s| same(s, r, tol)) {
                    Some(j) => trans[i * k + a] = j as u32,
                    None => {
                        let mut acc = m.access[i].clone();
                        acc.push(a as Tok);
                        m.access.push(acc);
                        m.rows.push(r.clone());
                        promoted = true;
                    }
                }
            }
        }
        if m.access.len() > self.cfg.max_states {
            m.diverged = true;
            return true;
        }
        if promoted {
            return false;
        }

        // 4. The hypothesis, replayed against everything in memory.
        let d_out = m.rows[0].len() / m.suffixes.len();
        m.trans = trans;
        m.out = m.rows.iter().map(|r| r[..d_out].to_vec()).collect();
        m.built = true;
        m.version += 1;
        m.passed = 0;
        m.verified = false;
        let mut worst: Option<&Vec<Tok>> = None;
        let mut doubts: Vec<Vec<Tok>> = Vec::new();
        for (w, v) in &m.cache {
            let pred = m.predict(w, k);
            match v.settled(margin) {
                Some(y) if same(y, pred, tol) => {}
                Some(_) => {
                    if worst.map_or(true, |b| (w.len(), w) < (b.len(), b)) {
                        worst = Some(w);
                    }
                }
                None => {
                    if v.lead().is_some_and(|(y, _)| !same(y, pred, tol)) {
                        doubts.push(w.clone());
                    }
                }
            }
        }
        if let Some(w) = worst {
            m.cex = Some(w.clone());
            self.stats.counterexamples += 1;
            return false;
        }
        doubts.sort();
        m.queue.extend(doubts);
        m.hyp_ok = true;
        self.history.push((self.stats.observations, n));

        // 5. Pump suite: `v^j w^j` with `j` one past the hypothesis' own chain along `v`.
        if self.cfg.pump {
            let mut words: Vec<Vec<Tok>> = (0..k).map(|a| vec![a as Tok]).collect();
            if k <= 3 {
                for a in 0..k {
                    for b in 0..k {
                        words.push(vec![a as Tok, b as Tok]);
                    }
                }
            }
            let mut pumps = Vec::new();
            for v in &words {
                let mut visited = vec![false; n];
                let (mut q, mut rho) = (0usize, 0usize);
                while !visited[q] {
                    visited[q] = true;
                    rho += 1;
                    q = m.state_after(q, v, k);
                }
                let j = rho + 1;
                for w in &words {
                    let mut s = Vec::with_capacity(j * (v.len() + w.len()));
                    for _ in 0..j {
                        s.extend_from_slice(v);
                    }
                    for _ in 0..j {
                        s.extend_from_slice(w);
                    }
                    if !m.cache.contains_key(&s) {
                        pumps.push(s);
                    }
                }
            }
            m.queue.extend(pumps);
        }
        true
    }

    /// Numerical rank of the Hankel block the hypothesis rests on (state rows x
    /// suffix columns), by one-sided Jacobi SVD. Diagnostic only; `rank <= states`.
    pub fn hankel_rank(&self) -> usize {
        let m = &self.cur;
        let rows: Vec<&Vec<f64>> = m.rows.iter().collect();
        if rows.is_empty() || rows[0].is_empty() {
            return 0;
        }
        let s = singular_values(&rows);
        let top = s.first().copied().unwrap_or(0.0);
        s.iter().filter(|&&v| v > 1e-9 * top.max(1e-300)).count()
    }
}

/// Singular values (descending) of a dense matrix given as rows. One-sided Jacobi with
/// guards for zero and duplicate columns (0/0 otherwise).
pub fn singular_values(rows: &[&Vec<f64>]) -> Vec<f64> {
    let (r, c) = (rows.len(), rows[0].len());
    // Work on whichever side is shorter: columns stored as rows `u[j]`.
    let (m, n, mut u): (usize, usize, Vec<f64>) = if r >= c {
        let mut u = vec![0.0; c * r];
        for (i, row) in rows.iter().enumerate() {
            for j in 0..c {
                u[j * r + i] = row[j];
            }
        }
        (r, c, u)
    } else {
        let mut u = vec![0.0; r * c];
        for (i, row) in rows.iter().enumerate() {
            u[i * c..(i + 1) * c].copy_from_slice(row);
        }
        (c, r, u)
    };
    let scale = u.iter().map(|x| x * x).sum::<f64>().sqrt().max(1e-300);
    let tiny = (1e-15 * scale) * (1e-15 * scale);
    for _sweep in 0..60 {
        let mut rotated = false;
        for p in 0..n {
            for q in (p + 1)..n {
                let (lo, hi) = u.split_at_mut(q * m);
                let (up, uq) = (&mut lo[p * m..(p + 1) * m], &mut hi[..m]);
                let (mut app, mut aqq, mut apq) = (0.0, 0.0, 0.0);
                for i in 0..m {
                    app += up[i] * up[i];
                    aqq += uq[i] * uq[i];
                    apq += up[i] * uq[i];
                }
                if app <= tiny || aqq <= tiny || apq.abs() <= 1e-15 * (app * aqq).sqrt() {
                    continue;
                }
                rotated = true;
                let tau = (aqq - app) / (2.0 * apq);
                let t = if tau >= 0.0 {
                    1.0 / (tau + (1.0 + tau * tau).sqrt())
                } else {
                    -1.0 / (-tau + (1.0 + tau * tau).sqrt())
                };
                let cs = 1.0 / (1.0 + t * t).sqrt();
                let sn = t * cs;
                for i in 0..m {
                    let (x, y) = (up[i], uq[i]);
                    up[i] = cs * x - sn * y;
                    uq[i] = sn * x + cs * y;
                }
            }
        }
        if !rotated {
            break;
        }
    }
    let mut s: Vec<f64> =
        (0..n).map(|j| u[j * m..(j + 1) * m].iter().map(|x| x * x).sum::<f64>().sqrt()).collect();
    s.sort_by(|a, b| b.partial_cmp(a).unwrap());
    s
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Drive a learner against a Rust closure until it is ready (or `max` queries).
    fn teach(a: &mut Automaton, f: &dyn Fn(&[Tok]) -> Vec<f64>, max: usize) -> usize {
        let mut asked = 0;
        a.observe(&[], &f(&[]));
        while !a.ready() && asked < max && !a.diverged() {
            let plan = a.plan(16);
            if plan.is_empty() {
                break;
            }
            for w in plan {
                a.observe(&w, &f(&w));
                asked += 1;
            }
        }
        asked
    }

    #[test]
    fn learns_a_counter_with_reset() {
        // tokens: 0 = tick, 1 = reset; output = ticks since reset, mod 5.
        let f = |w: &[Tok]| {
            vec![w.iter().fold(0u32, |c, &t| if t == 1 { 0 } else { (c + 1) % 5 }) as f64]
        };
        let mut a = Automaton::new(Config::new(2, 1));
        let asked = teach(&mut a, &f, 10_000);
        assert!(a.ready(), "not ready after {asked} queries");
        assert_eq!(a.states(), 5);
        // One suffix column tells all five states apart, so the block has rank 1.
        assert!(a.hankel_rank() >= 1 && a.hankel_rank() <= 5);
        let w: Vec<Tok> = (0..5000).map(|i| ((i * 7 + i / 3) % 11 == 0) as Tok).collect();
        assert_eq!(a.predict(&w).unwrap(), f(&w));
    }

    #[test]
    fn an_unbounded_counter_never_becomes_ready() {
        // output 1 iff as many 0s as 1s: no finite table.
        let f = |w: &[Tok]| {
            let d: i64 = w.iter().map(|&t| if t == 0 { 1 } else { -1 }).sum();
            vec![(d == 0) as u8 as f64]
        };
        let mut cfg = Config::new(2, 1);
        cfg.max_states = 24;
        let mut a = Automaton::new(cfg);
        teach(&mut a, &f, 200_000);
        assert!(!a.ready());
        assert!(a.diverged(), "states {}", a.states());
    }

    #[test]
    fn a_hidden_change_is_archived_and_recalled() {
        let f0 = |w: &[Tok]| vec![(w.iter().filter(|&&t| t == 0).count() % 3) as f64];
        let f1 = |w: &[Tok]| vec![(w.iter().filter(|&&t| t == 1).count() % 4) as f64];
        let mut a = Automaton::new(Config::new(2, 1));
        teach(&mut a, &f0, 10_000);
        assert!(a.ready());
        // The world changes; one audited string exposes it.
        let w = [1u16, 1, 0, 1];
        let o = a.observe(&w, &f1(&w));
        assert!(matches!(o, Outcome::Counterexample | Outcome::Shift), "{o:?}");
        assert!(!a.ready());
        teach(&mut a, &f1, 10_000);
        assert!(a.ready());
        assert_eq!((a.stats.shifts, a.regimes(), a.states()), (1, 2, 4));
        // And changes back: the archived regime returns without relearning its table.
        let w = [0u16, 0, 0, 1];
        a.observe(&w, &f0(&w));
        let before = a.stats.observations;
        teach(&mut a, &f0, 10_000);
        assert!(a.ready());
        assert_eq!((a.stats.recalls, a.states()), (1, 3));
        assert!(a.stats.observations - before < 300, "{}", a.stats.observations - before);
    }

    /// Audits thin out while the world holds still and come back after an alarm.
    #[test]
    fn audits_follow_the_evidence() {
        let f = |w: &[Tok], m: usize| vec![(w.iter().filter(|&&t| t == 0).count() % m) as f64];
        let mut a = Automaton::new(Config::new(2, 1));
        teach(&mut a, &|w| f(w, 5), 10_000);
        let mut serve = |a: &mut Automaton, m: usize, n: usize| {
            let (mut asked, mut wrong) = (0, 0);
            for i in 0..n {
                let w: Vec<Tok> = (0..1 + (i * 7) % 23).map(|j| ((i * i + j * 5) % 3 == 0) as Tok).collect();
                if a.audit(&w, 10.0) {
                    asked += a.ready() as usize;
                    a.observe(&w, &f(&w, m));
                    teach(a, &|w| f(w, m), 10_000);
                } else {
                    wrong += (a.predict(&w) != Some(f(&w, m))) as usize;
                }
            }
            (asked, wrong)
        };
        let first = serve(&mut a, 5, 2000).0;
        serve(&mut a, 5, 8000);
        let later = serve(&mut a, 5, 2000).0;
        assert!(first > 2 * later && later > 0, "audits {first} then {later}");
        let (_, wrong) = serve(&mut a, 6, 2000);
        assert!(wrong < 150, "{wrong} wrong");
        assert_eq!(a.stats.shifts, 1);
        let after = serve(&mut a, 6, 2000).0;
        assert!(after > later, "audits {later} before the alarm, {after} after");
    }

    /// Label noise is not a changed world, a small change under noise is, and a string
    /// that settled wrongly does not spoil a trusted table.
    #[test]
    fn noise_is_told_from_change() {
        let mut noise = 0x1234_5678_9ABC_DEFFu64;
        let mut next = move || {
            noise ^= noise << 13;
            noise ^= noise >> 7;
            noise ^= noise << 17;
            noise >> 11
        };
        // Counter mod 5 with reset; in the second world the arrow 4 -> 0 goes to 1.
        let world = |w: &[Tok], wrap: u64| {
            w.iter().fold(0u64, |c, &t| if t == 1 { 0 } else if c == 4 { wrap } else { c + 1 })
        };
        let mut cfg = Config::new(2, 4);
        cfg.max_records = 1000;
        let mut a = Automaton::new(cfg);
        let mut live = |a: &mut Automaton, wrap: u64, steps: usize| {
            for _ in 0..steps {
                let w = a.plan(1).pop().unwrap_or_else(|| {
                    (0..1 + next() % 24).map(|_| (next() % 3 == 0) as Tok).collect()
                });
                let y = world(&w, wrap);
                let y = if next() % 20 == 0 { (y + 1 + next() % 4) % 5 } else { y };
                a.observe(&w, &[y as f64]);
            }
            let w: Vec<Tok> = (0..999).map(|i| (i % 13 == 0) as Tok).collect();
            assert_eq!(a.predict(&w), Some(vec![world(&w, wrap) as f64]));
        };
        live(&mut a, 0, 20_000);
        assert_eq!((a.stats.shifts, a.states()), (0, 5));
        assert!(a.recorded() < 2500, "{} records", a.recorded());
        live(&mut a, 1, 5000);
        assert_eq!((a.stats.shifts, a.stats.recalls), (1, 0));
        live(&mut a, 0, 5000);
        assert_eq!((a.stats.shifts, a.stats.recalls, a.regimes()), (2, 1, 2));
    }
}
