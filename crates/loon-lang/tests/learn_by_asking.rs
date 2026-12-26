//! "Learn by asking": a live `Automaton` as an inner effect handler in front of a costed
//! slow path (`samples/automaton/learn_by_asking.oo`).
//!
//! Everything happens inside one running Loon program: the request stream, the oracle
//! (ground-truth machines written as Loon functions, run by the Loon evaluator, cost
//! `1 + length` per call), the handler that asks the learner whether it can answer, and
//! the learner's own queries. The host only writes the configuration, reads the printed
//! lines and reads the learner's counters; there is no splice, no emitted source, no file.
//!
//! Thresholds, fixed before the tables were run (no per-machine values): `eq_needed`
//! 200, audit gap up to 32, `max_states` 256, `recall_n` 12, vote margin 1 with an exact
//! oracle, streams of 2,000 requests of 1..=32 uniform tokens, learner-query cost cap
//! 300,000. Seeds 1..=5.
//!
//! `learn_by_asking_headline` (fast) runs two machines and asserts the claims. The
//! tables are ignored (slow in a debug build):
//!   cargo test --release -p loon-lang --test learn_by_asking -- --ignored --nocapture --test-threads 1

use loon_lang::eir::place::Mode;
use loon_lang::eir::vm::{Session, Step};

const SAMPLE: &str = include_str!("../../../samples/automaton/learn_by_asking.oo");
const SEEDS: [u64; 5] = [1, 2, 3, 4, 5];

fn library() -> &'static str {
    let cut = SAMPLE.find("; --- main ---").expect("sample has the main marker");
    &SAMPLE[..cut]
}

#[derive(Clone, Debug)]
struct Machine {
    name: String,
    alphabet: usize,
    /// Loon expression over `toks` (and `t`).
    truth: String,
    /// Extra definitions (a random table).
    defs: String,
    out_mod: usize,
    walk: usize,
    /// States of the minimal machine (0: not finite-state).
    states: usize,
}

fn named(name: &str, alphabet: usize, truth: &str, out_mod: usize, states: usize) -> Machine {
    Machine {
        name: name.into(),
        alphabet,
        truth: truth.into(),
        defs: String::new(),
        out_mod,
        walk: 0,
        states,
    }
}

fn xorshift(x: &mut u64) -> u64 {
    *x ^= *x << 13;
    *x ^= *x >> 7;
    *x ^= *x << 17;
    *x >> 11
}

/// A random machine with `n` states over 3 tokens and a binary output, as Loon tables.
/// Returns the tables and the number of states of its minimal form (reachable states
/// merged by Moore refinement): what a perfect learner should find.
fn random_tables(n: usize, seed: u64) -> (Vec<Vec<usize>>, Vec<usize>, usize) {
    let k = 3;
    let mut x = (seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) ^ (n as u64) << 32) | 1;
    for _ in 0..8 {
        xorshift(&mut x);
    }
    let trans: Vec<Vec<usize>> =
        (0..n).map(|_| (0..k).map(|_| (xorshift(&mut x) % n as u64) as usize).collect()).collect();
    let out: Vec<usize> = (0..n).map(|_| (xorshift(&mut x) % 2) as usize).collect();
    let mut reach = vec![false; n];
    let mut stack = vec![0usize];
    reach[0] = true;
    while let Some(s) = stack.pop() {
        for &q in &trans[s] {
            if !reach[q] {
                reach[q] = true;
                stack.push(q);
            }
        }
    }
    let mut class: Vec<usize> = out.clone();
    loop {
        let mut sigs: Vec<Vec<usize>> = Vec::new();
        let mut next = vec![0usize; n];
        for s in 0..n {
            let mut sig = vec![class[s]];
            sig.extend(trans[s].iter().map(|&q| class[q]));
            next[s] = match sigs.iter().position(|v| *v == sig) {
                Some(i) => i,
                None => {
                    sigs.push(sig);
                    sigs.len() - 1
                }
            };
        }
        let count = |c: &[usize]| {
            let mut seen: Vec<usize> = (0..n).filter(|&s| reach[s]).map(|s| c[s]).collect();
            seen.sort();
            seen.dedup();
            seen.len()
        };
        let (a, b) = (count(&class), count(&next));
        class = next;
        if a == b {
            return (trans, out, b);
        }
    }
}

fn table_defs(suffix: &str, trans: &[Vec<usize>], out: &[usize]) -> String {
    let rows: Vec<String> = trans
        .iter()
        .map(|r| format!("#[{}]", r.iter().map(|q| q.to_string()).collect::<Vec<_>>().join(" ")))
        .collect();
    let outs: Vec<String> = out.iter().map(|o| o.to_string()).collect();
    format!(
        "[fn truth-tab{suffix} [toks]\n  [let tr #[{}]]\n  [let out #[{}]]\n  [loop [i 0 s 0]\n    \
         [if [>= i [len toks]] #[[nth out s]]\n      [recur [+ i 1] [nth [nth tr s] [nth toks i]]]]]]\n",
        rows.join(" "),
        outs.join(" ")
    )
}

fn random_machine(n: usize, seed: u64) -> Machine {
    let (trans, out, minimal) = random_tables(n, seed);
    Machine {
        name: format!("random-{n}"),
        alphabet: 3,
        truth: "[truth-tab toks]".into(),
        defs: table_defs("", &trans, &out),
        out_mod: 2,
        walk: 0,
        states: minimal,
    }
}

fn machines(seed: u64) -> Vec<Machine> {
    let mut b4 = named("brackets-4", 2, "[truth-brackets 4 toks]", 3, 6);
    b4.walk = 4;
    let mut b8 = named("brackets-8", 2, "[truth-brackets 8 toks]", 3, 10);
    b8.walk = 8;
    vec![
        named("mod-3", 2, "[truth-mod 3 toks]", 3, 3),
        named("mod-7", 2, "[truth-mod 7 toks]", 7, 7),
        named("flip-flop", 3, "[truth-flip toks]", 2, 2),
        named("reset-5", 3, "[truth-reset toks]", 5, 5),
        named("gated", 3, "[truth-gated toks]", 2, 8),
        named("s3-place", 2, "[truth-s3 0 toks]", 3, 3),
        named("s3-full", 2, "[truth-s3 1 toks]", 3, 6),
        named("s5-place", 4, "[truth-s5 0 toks]", 5, 5),
        named("s5-full", 4, "[truth-s5 1 toks]", 5, 120),
        b4,
        b8,
        random_machine(4, seed),
        random_machine(8, seed),
        random_machine(16, seed),
        random_machine(32, seed),
        named("tokeniser", 6, "[truth-tokeniser toks]", 3, 7),
    ]
}

#[derive(Clone, Debug)]
struct Run {
    seed: u64,
    n_req: usize,
    max_len: usize,
    /// Learner's own queries per asked request (0: passive).
    budget: usize,
    budget_total: f64,
    noise: f64,
    margin: u32,
    gap_max: f64,
    max_states: usize,
    /// `(length, strings)` of the fresh strings scored at the end.
    fresh: Vec<(usize, usize)>,
    /// A second machine that replaces the first for requests `from..to`.
    change: Option<(String, usize, usize)>,
}

impl Run {
    fn base(seed: u64) -> Self {
        Run {
            seed,
            n_req: 2000,
            max_len: 32,
            budget: 1_000_000,
            budget_total: 300_000.0,
            noise: 0.0,
            margin: 1,
            gap_max: 32.0,
            max_states: 256,
            fresh: vec![(64, 40), (1024, 20), (16384, 10)],
            change: None,
        }
    }
}

#[derive(Clone, Debug)]
struct Req {
    local: bool,
    correct: bool,
    cost: f64,
    learner_queries: f64,
    ready: bool,
}

#[derive(Clone, Debug, Default)]
struct Report {
    reqs: Vec<Req>,
    /// `(length, strings, correct, ready)`.
    fresh: Vec<(usize, usize, usize, bool)>,
    cost: f64,
    always: f64,
    calls: f64,
    local: f64,
    learner_cost: f64,
    learner_queries: f64,
    states: usize,
    ready: bool,
    diverged: bool,
    bytes: usize,
    observations: u64,
    observe_us: f64,
    observe_max_us: f64,
    predict_us: f64,
    predict_max_us: f64,
    plan_max_us: f64,
    rebuilds: u64,
    rebuild_ms: f64,
    shifts: u64,
    recalls: u64,
    regimes: usize,
    counterexamples: u64,
}

impl Report {
    /// First request answered by the learner alone.
    fn alone(&self) -> Option<usize> {
        self.reqs.iter().position(|r| r.local)
    }
    /// Oracle calls and cost before the first answer given alone.
    fn until_alone(&self) -> Option<(f64, f64)> {
        let t = self.alone()?;
        let asked = self.reqs[..t].iter().filter(|r| !r.local).count() as f64;
        let prev = &self.reqs[t];
        Some((asked + prev.learner_queries, prev.cost))
    }
    fn wrong_local(&self) -> usize {
        self.reqs.iter().filter(|r| r.local && !r.correct).count()
    }
    fn wrong_asked(&self) -> usize {
        self.reqs.iter().filter(|r| !r.local && !r.correct).count()
    }
    fn local_frac(&self) -> f64 {
        self.local / self.reqs.len().max(1) as f64
    }
    fn acc(&self, len: usize) -> Option<f64> {
        self.fresh.iter().find(|f| f.0 == len).map(|f| f.2 as f64 / f.1 as f64)
    }
}

fn program(m: &Machine, r: &Run) -> String {
    let truth = match &r.change {
        Some((other, from, to)) => {
            format!("[if [and [>= t {from}] [< t {to}]] {other} {}]", m.truth)
        }
        None => m.truth.clone(),
    };
    let fresh: String = r
        .fresh
        .iter()
        .map(|(len, count)| format!("          [fresh a {} {len} {count}]\n", r.n_req))
        .collect();
    format!(
        "{lib}\n{defs}\
         [fn cfg-seed [] {seed}]\n[fn cfg-alphabet [] {alphabet}]\n[fn cfg-max-len [] {max_len}]\n\
         [fn cfg-noise [] {noise:?}]\n[fn cfg-out-mod [] {out_mod}]\n[fn cfg-budget [] {budget}]\n\
         [fn cfg-budget-total [] {total:?}]\n[fn cfg-gap-max [] {gap:?}]\n[fn cfg-walk [] {walk}]\n\
         [fn cfg-trans [] #[#[0]]]\n[fn cfg-out [] #[0]]\n\
         [fn truth-at [t toks] {truth}]\n\n\
         [fn main []\n  [let a [Automaton.tune [Automaton.new [cfg-alphabet] {margin}] \"max-states\" {max_states}]]\n  \
         [let mut st [buf-zeros 16]]\n  [with-mem st [fn []\n    [with-oracle [fn []\n      \
         [with-learner a [fn []\n        [do\n          [Mem.set 3 1.0]\n          [run a 0 {n}]\n{fresh}          \
         [finish]]]]]]]]]\n",
        lib = library(),
        defs = m.defs,
        seed = r.seed,
        alphabet = m.alphabet,
        max_len = r.max_len,
        noise = r.noise,
        out_mod = m.out_mod,
        budget = r.budget,
        total = r.budget_total,
        gap = r.gap_max,
        walk = m.walk,
        margin = r.margin,
        max_states = r.max_states,
        n = r.n_req,
    )
}

fn run(m: &Machine, r: &Run) -> Report {
    let src = program(m, r);
    let exprs = loon_lang::parser::parse(&src).expect("program parses");
    let diags = loon_lang::check::Checker::new().check_program(&exprs);
    assert!(diags.is_empty(), "check errors for {}: {diags:?}", m.name);
    let mut session = Session::new(&src, &std::env::temp_dir(), Mode::Cpu).expect("session");
    let Step::Done(_) = session.start().unwrap_or_else(|e| panic!("{} failed: {e:?}", m.name)) else {
        panic!("program parked");
    };
    let mut rep = Report::default();
    for line in session.take_output() {
        let f: Vec<&str> = line.split('|').collect();
        let num = |i: usize| f[i].parse::<f64>().unwrap_or_else(|_| panic!("bad line {line}"));
        match f[0] {
            "Q" => rep.reqs.push(Req {
                local: num(2) == 1.0,
                correct: num(3) == 1.0,
                cost: num(4),
                learner_queries: num(5),
                ready: num(6) == 1.0,
            }),
            "F" => rep.fresh.push((num(1) as usize, num(2) as usize, num(3) as usize, num(4) == 1.0)),
            "END" => {
                rep.cost = num(1);
                rep.always = num(2);
                rep.calls = num(3);
                rep.local = num(4);
                rep.learner_cost = num(5);
                rep.learner_queries = num(6);
            }
            _ => {}
        }
    }
    assert_eq!(rep.reqs.len(), r.n_req, "{}: request lines", m.name);
    let a = &session.automata()[0];
    let s = &a.stats;
    let per = |ns: u64, n: u64| ns as f64 / 1e3 / n.max(1) as f64;
    rep.states = a.states();
    rep.ready = a.ready();
    rep.diverged = a.diverged();
    rep.bytes = a.bytes();
    rep.observations = s.observations;
    rep.observe_us = per(s.observe_ns, s.observations);
    rep.observe_max_us = s.observe_max_ns as f64 / 1e3;
    rep.predict_us = per(s.predict_ns, s.predict_calls);
    rep.predict_max_us = s.predict_max_ns as f64 / 1e3;
    rep.plan_max_us = s.plan_max_ns as f64 / 1e3;
    rep.rebuilds = s.rebuilds;
    rep.rebuild_ms = s.rebuild_ns as f64 / 1e6;
    rep.shifts = s.shifts;
    rep.recalls = s.recalls;
    rep.regimes = a.regimes();
    rep.counterexamples = s.counterexamples;
    rep
}

fn mean(xs: impl Iterator<Item = f64>) -> f64 {
    let v: Vec<f64> = xs.collect();
    v.iter().sum::<f64>() / v.len().max(1) as f64
}

fn max(xs: impl Iterator<Item = f64>) -> f64 {
    xs.fold(0.0, f64::max)
}

fn acc_cell(reps: &[Report], len: usize) -> String {
    let good: usize = reps.iter().filter_map(|r| r.fresh.iter().find(|f| f.0 == len)).map(|f| f.2).sum();
    let all: usize = reps.iter().filter_map(|r| r.fresh.iter().find(|f| f.0 == len)).map(|f| f.1).sum();
    format!("{good}/{all}")
}

/// Columns shared by the tables (means over seeds unless marked).
const HEAD: &str = "| machine | states true | states found | alone (of 5) | queries to alone | cost to alone \
                    | local | cost / always-ask | wrong local | acc 64 | acc 1,024 | acc 16,384 | bytes \
                    | us/update | max us/update | us/answer | max us/answer | rebuilds | rebuild ms |";
const RULE: &str = "|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|";

fn row(label: &str, truth: &str, reps: &[Report]) -> String {
    let alone: Vec<(f64, f64)> = reps.iter().filter_map(Report::until_alone).collect();
    let found: Vec<String> = reps.iter().map(|r| r.states.to_string()).collect();
    let found = if found.iter().all(|s| *s == found[0]) { found[0].clone() } else { found.join("/") };
    format!(
        "| {label} | {truth} | {found} | {} | {:.0} | {:.0} | {:.3} | {:.3} | {} | {} | {} | {} | {:.0} | {:.2} | {:.0} | {:.2} | {:.0} | {:.0} | {:.2} |",
        alone.len(),
        mean(alone.iter().map(|a| a.0)),
        mean(alone.iter().map(|a| a.1)),
        mean(reps.iter().map(Report::local_frac)),
        mean(reps.iter().map(|r| r.cost / r.always)),
        reps.iter().map(Report::wrong_local).sum::<usize>(),
        acc_cell(reps, 64),
        acc_cell(reps, 1024),
        acc_cell(reps, 16384),
        mean(reps.iter().map(|r| r.bytes as f64)),
        mean(reps.iter().map(|r| r.observe_us)),
        max(reps.iter().map(|r| r.observe_max_us)),
        mean(reps.iter().map(|r| r.predict_us)),
        max(reps.iter().map(|r| r.predict_max_us)),
        mean(reps.iter().map(|r| r.rebuilds as f64)),
        mean(reps.iter().map(|r| r.rebuild_ms)),
    )
}

fn truth_states(per_seed: &[Machine]) -> String {
    let s: Vec<String> = per_seed.iter().map(|m| m.states.to_string()).collect();
    if s.iter().all(|x| *x == s[0]) { s[0].clone() } else { s.join("/") }
}

// ─── fast headline ───────────────────────────────────────────────────────────

#[test]
fn learn_by_asking_headline() {
    for name in ["reset-5", "tokeniser"] {
        let m = machines(1).into_iter().find(|m| m.name == name).unwrap();
        let mut r = Run::base(1);
        r.n_req = 300;
        r.fresh = vec![(64, 10), (1024, 4)];
        let rep = run(&m, &r);
        println!(
            "{name}: states {} alone at request {:?}, local {:.3}, cost {:.0} vs always-ask {:.0}, wrong local {}",
            rep.states,
            rep.alone(),
            rep.local_frac(),
            rep.cost,
            rep.always,
            rep.wrong_local()
        );
        assert_eq!(rep.states, m.states, "{name}: states");
        assert!(rep.ready, "{name}: ready at the end");
        assert_eq!(rep.alone(), Some(1), "{name}: learned inside the first request");
        assert_eq!(rep.wrong_local(), 0, "{name}: wrong local answers");
        assert_eq!(rep.wrong_asked(), 0, "{name}: an exact oracle");
        assert!(rep.local_frac() > 0.9, "{name}: local {}", rep.local_frac());
        assert_eq!(rep.acc(64), Some(1.0), "{name}: fresh 64");
        assert_eq!(rep.acc(1024), Some(1.0), "{name}: fresh 1024");
        // One live table, no archive, nothing refitted after the checks passed.
        assert_eq!((rep.shifts, rep.regimes), (0, 1));
    }
    // reset-5 is cheap enough to pay for itself within 300 requests.
    let m = machines(1).into_iter().find(|m| m.name == "reset-5").unwrap();
    let mut r = Run::base(1);
    r.n_req = 300;
    r.fresh.clear();
    let rep = run(&m, &r);
    assert!(rep.cost < rep.always, "cost {} vs always-ask {}", rep.cost, rep.always);
}

/// A passive learner (no queries of its own) must never answer; it only records.
#[test]
fn learn_by_asking_passive_defers() {
    let m = machines(1).into_iter().find(|m| m.name == "reset-5").unwrap();
    let mut r = Run::base(1);
    r.n_req = 150;
    r.budget = 0;
    r.fresh.clear();
    let rep = run(&m, &r);
    assert_eq!(rep.wrong_local(), 0);
    assert_eq!(rep.learner_queries, 0.0);
    assert_eq!(rep.cost, rep.always, "every request went to the oracle or was answered right");
}

// ─── tables (ignored: slow in a debug build) ─────────────────────────────────

#[test]
#[ignore]
fn learn_by_asking_machines() {
    println!("\nexact oracle, active (unlimited query budget), 2,000 requests, 5 seeds\n\n{HEAD}\n{RULE}");
    let n = machines(1).len();
    let mut wrong = 0;
    for i in 0..n {
        let ms: Vec<Machine> = SEEDS.iter().map(|&s| machines(s)[i].clone()).collect();
        let reps: Vec<Report> = SEEDS.iter().zip(&ms).map(|(&s, m)| run(m, &Run::base(s))).collect();
        wrong += reps.iter().map(Report::wrong_local).sum::<usize>();
        println!("{}", row(&ms[0].name, &truth_states(&ms), &reps));
    }
    assert_eq!(wrong, 0, "wrong local answers with an exact oracle");
}

#[test]
#[ignore]
fn learn_by_asking_budgets() {
    println!("\npassive vs active: learner queries allowed per asked request, exact oracle, 5 seeds\n");
    println!("| budget {HEAD}\n|---{RULE}");
    for name in ["reset-5", "gated", "tokeniser", "random-16", "s5-full"] {
        for budget in [0usize, 4, 32, 1_000_000] {
            let reps: Vec<Report> = SEEDS
                .iter()
                .map(|&s| {
                    let m = machines(s).into_iter().find(|m| m.name == name).unwrap();
                    let mut r = Run::base(s);
                    r.budget = budget;
                    r.fresh = vec![(64, 40), (1024, 20)];
                    run(&m, &r)
                })
                .collect();
            let label = if budget == 0 { "0 (passive)".to_string() } else { budget.to_string() };
            println!("| {label} {}", row(name, "", &reps));
        }
    }
}

#[test]
#[ignore]
fn learn_by_asking_noise() {
    println!("\noracle noise (wrong answer with this probability, on requests and on learner queries), 5 seeds");
    println!("margin = votes the leading answer must be ahead by before a string counts\n");
    println!(
        "| machine | noise | margin | ready at end (of 5) | states found | local | cost / always-ask | wrong local \
         | wrong passed through from the oracle | acc 64 | acc 1,024 | oracle calls | false shifts |"
    );
    println!("|---|---|---|---|---|---|---|---|---|---|---|---|---|");
    for name in ["reset-5", "s3-place", "tokeniser", "random-16"] {
        for noise in [0.01, 0.05] {
            for margin in [1u32, 2, 3, 4] {
                let reps: Vec<Report> = SEEDS
                    .iter()
                    .map(|&s| {
                        let m = machines(s).into_iter().find(|m| m.name == name).unwrap();
                        let mut r = Run::base(s);
                        r.noise = noise;
                        r.margin = margin;
                        r.fresh = vec![(64, 40), (1024, 20)];
                        run(&m, &r)
                    })
                    .collect();
                let found: Vec<String> = reps.iter().map(|r| r.states.to_string()).collect();
                println!(
                    "| {name} | {noise} | {margin} | {} | {} | {:.3} | {:.3} | {} | {} | {} | {} | {:.0} | {} |",
                    reps.iter().filter(|r| r.ready).count(),
                    found.join("/"),
                    mean(reps.iter().map(Report::local_frac)),
                    mean(reps.iter().map(|r| r.cost / r.always)),
                    reps.iter().map(Report::wrong_local).sum::<usize>(),
                    reps.iter().map(Report::wrong_asked).sum::<usize>(),
                    acc_cell(&reps, 64),
                    acc_cell(&reps, 1024),
                    mean(reps.iter().map(|r| r.calls)),
                    reps.iter().map(|r| r.shifts).sum::<u64>(),
                );
            }
        }
    }
}

/// The machine is replaced at request 700 and comes back at request 1,400; nobody says so.
/// A change is noticed at the first request after it on which the learner starts asking
/// again (an audit disagreed). `gap` is the longest run of local answers between audits.
#[test]
#[ignore]
fn learn_by_asking_hidden_change() {
    const FROM: usize = 700;
    const TO: usize = 1400;
    println!("\nhidden change: machine A, then B for requests {FROM}..{TO}, then A again; exact oracle, 5 seeds\n");
    println!(
        "| A -> B | gap | seed | change 1: requests to notice | wrong local before \
         | wrong local after | change 2: requests to notice | wrong local before | wrong local after \
         | learner queries: first A / B / A again | shifts | recalls | regimes | wrong local before any change | acc 64 on A at end |"
    );
    println!("|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|");
    let mut early = 0;
    for (label, a, b) in [("reset-5 -> flip-flop", "reset-5", "flip-flop"), ("random-16 -> one arrow moved", "random-16", "")] {
        for gap in [32.0, 4.0] {
            for &s in &SEEDS {
                let mut m = machines(s).into_iter().find(|m| m.name == a).unwrap();
                let other = if b.is_empty() {
                    // The same random machine with one transition redirected.
                    let (mut trans, out, _) = random_tables(16, s);
                    trans[0][0] = (trans[0][0] + 1) % 16;
                    m.defs.push_str(&table_defs("-b", &trans, &out));
                    "[truth-tab-b toks]".to_string()
                } else {
                    machines(s).into_iter().find(|m| m.name == b).unwrap().truth
                };
                let mut r = Run::base(s);
                r.gap_max = gap;
                r.fresh = vec![(64, 40)];
                r.change = Some((other, FROM, TO));
                let rep = run(&m, &r);
                let wrong = |lo: usize, hi: usize| rep.reqs[lo..hi].iter().filter(|q| q.local && !q.correct).count();
                let lq = |t: usize| rep.reqs[t].learner_queries;
                let notice = |lo: usize, hi: usize| (lo..hi).find(|&t| lq(t) > lq(lo - 1));
                let show = |v: Option<usize>, lo: usize| v.map_or("never".to_string(), |x| (x - lo).to_string());
                let (n1, n2) = (notice(FROM, TO), notice(TO, r.n_req));
                early += wrong(0, FROM);
                println!(
                    "| {label} | {gap} | {s} | {} | {} | {} | {} | {} | {} | {:.0} / {:.0} / {:.0} | {} | {} | {} | {} | {} |",
                    show(n1, FROM),
                    wrong(FROM, n1.unwrap_or(TO)),
                    wrong(n1.unwrap_or(TO), TO),
                    show(n2, TO),
                    wrong(TO, n2.unwrap_or(r.n_req)),
                    wrong(n2.unwrap_or(r.n_req), r.n_req),
                    lq(FROM - 1),
                    lq(TO - 1) - lq(FROM - 1),
                    lq(r.n_req - 1) - lq(TO - 1),
                    rep.shifts,
                    rep.recalls,
                    rep.regimes,
                    wrong(0, FROM),
                    acc_cell(std::slice::from_ref(&rep), 64),
                );
            }
        }
    }
    assert_eq!(early, 0, "wrong local answers before anything changed");
}

/// Not finite-state: "as many 0s as 1s". The learner must keep deferring.
#[test]
#[ignore]
fn learn_by_asking_not_finite_state() {
    println!("\nnot finite-state (as many 0s as 1s; unbounded count), exact oracle, 5 seeds\n");
    println!(
        "| max states | seed | local answers | wrong local | ready at any request | diverged flag | states at end \
         | learner queries | learner cost | cost / always-ask | bytes | max us/update |"
    );
    println!("|---|---|---|---|---|---|---|---|---|---|---|---|");
    let mut wrong = 0;
    for max_states in [64usize, 256] {
        for &s in &SEEDS {
            let m = named("balance", 2, "[truth-balance toks]", 2, 0);
            let mut r = Run::base(s);
            r.max_states = max_states;
            r.fresh.clear();
            let rep = run(&m, &r);
            wrong += rep.wrong_local();
            println!(
                "| {max_states} | {s} | {:.0} | {} | {} | {} | {} | {:.0} | {:.0} | {:.3} | {} | {:.0} |",
                rep.local,
                rep.wrong_local(),
                rep.reqs.iter().filter(|q| q.ready).count(),
                rep.diverged,
                rep.states,
                rep.learner_queries,
                rep.learner_cost,
                rep.cost / rep.always,
                rep.bytes,
                rep.observe_max_us,
            );
        }
    }
    assert_eq!(wrong, 0, "confident wrong answers on a machine that is not finite-state");
}
