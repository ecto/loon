//! "Learn from use": a learned skill as an inner effect handler in front of a costed
//! slow path (`samples/plastic/learn_from_use.oo`).
//!
//! The Loon program runs the task stream and the handler tower. This host does the one
//! thing the language cannot do from inside a running program: between chunks of the
//! stream it anti-unifies the oracle's solved traces, synthesises a guarded handler per
//! skeleton, checks it and splices it into the live `Session` (the `Plastic` bank
//! survives the splice; the handler memory is carried over by hand).
//!
//! `learn_from_use_headline` runs one configuration and asserts the claims.
//! `learn_from_use_stress` (ignored: slow in a debug build) prints the stress table:
//!   cargo test --release -p loon-lang --test learn_from_use -- --ignored --nocapture
//! `learn_from_use_hidden_shifts` (ignored likewise) measures the audited handler
//! (`with-audited-cell`: `Plastic.confidence`, scheduled audits, CUSUM on audit
//! residuals, optional reissue) on shifts nobody announces, as a cost-vs-wrong curve.

use loon_lang::eir::place::Mode;
use loon_lang::eir::vm::{Session, Step};
use loon_lang::plastic::{anti_unify_sources, synthesize_guarded_handler, AntiUnified, ExtractedParam};

const SAMPLE: &str = include_str!("../../../samples/plastic/learn_from_use.oo");
/// Stated tolerance on an answer (same number as `tol` in the sample).
const TOL: f64 = 0.5;
const ASK_COST: f64 = 1000.0;
const CHUNK: usize = 50;
const BLOCK: usize = 100;
const MEM_SLOTS: usize = 240;

#[derive(Clone, Copy, Debug)]
struct Cfg {
    seed: u64,
    noise: f64,
    /// Regime shifts are announced to the handlers as a new session id.
    announce: bool,
    /// Distance of the "close" regime from regime 0 (0 = not in the pool).
    close: f64,
    late: bool,
    run_len: usize,
    gap_max: f64,
    /// Compiled symbolic handlers answer only inside the hull of the arguments their
    /// formula was confirmed on. `false`: anywhere, for the request kind.
    hull_guard: bool,
    n_tasks: usize,
    /// Numeric handler: `with-audited-cell` instead of `with-cell`.
    audited: bool,
    /// Audited handler: reissue the local answers since the last passed audit on an alarm.
    correct: bool,
    /// About half of the runs are announced (overrides `announce`).
    hint: bool,
}

impl Cfg {
    fn base(seed: u64) -> Self {
        Cfg {
            seed,
            noise: 0.05,
            announce: true,
            close: 0.0,
            late: true,
            run_len: 100,
            gap_max: 16.0,
            hull_guard: true,
            n_tasks: 2000,
            audited: false,
            correct: false,
            hint: false,
        }
    }
}

fn library() -> &'static str {
    let cut = SAMPLE.find("; --- main ---").expect("sample has the main marker");
    &SAMPLE[..cut]
}

// ─── symbolic learner: solved traces -> skeletons -> guarded handlers ─────────

struct Skeleton {
    src: String,
    n_params: usize,
}

struct Variant {
    kind: i64,
    trace: String,
    skel: usize,
    thetas: Vec<String>,
    lo: [f64; 2],
    hi: [f64; 2],
    support: u32,
}

#[derive(Default)]
struct Learner {
    skels: Vec<Skeleton>,
    variants: Vec<Variant>,
    /// Traces no skeleton could take (never happens in this stream; counted to be sure).
    rejected: usize,
}

fn is_number(s: &str) -> bool {
    s.parse::<f64>().is_ok()
}

/// Anti-unify `skel` with `trace`. Usable only when every hole stands for a number on
/// the trace side and for a number or an existing hole on the skeleton side, and the
/// result is still an expression (not one bare hole).
fn join(skel: &str, trace: &str) -> Option<AntiUnified> {
    let au = anti_unify_sources(skel, trace).ok()?;
    let ok = au
        .params
        .iter()
        .all(|p| is_number(&p.right) && (is_number(&p.left) || p.left.starts_with("theta-")));
    (ok && au.skeleton.to_string().starts_with('[')).then_some(au)
}

impl Learner {
    fn bind(&self, skel: usize, trace: &str) -> Option<Vec<String>> {
        let au = join(&self.skels[skel].src, trace)?;
        (au.skeleton.to_string() == self.skels[skel].src)
            // `{:?}` keeps the decimal point: the AST prints the float 32.0 as `32`.
            .then(|| {
                au.params
                    .iter()
                    .map(|p| format!("{:?}", p.right.parse::<f64>().unwrap()))
                    .collect()
            })
    }

    fn observe(&mut self, kind: i64, a: f64, b: f64, trace: &str) {
        if let Some(v) = self
            .variants
            .iter_mut()
            .find(|v| v.kind == kind && v.trace == trace)
        {
            v.lo = [v.lo[0].min(a), v.lo[1].min(b)];
            v.hi = [v.hi[0].max(a), v.hi[1].max(b)];
            v.support += 1;
            return;
        }
        // 1. A skeleton that already covers the trace.
        let mut home = (0..self.skels.len()).find_map(|i| self.bind(i, trace).map(|th| (i, th)));
        // 2. A skeleton that covers it after generalising (constants become holes).
        if home.is_none() {
            let widened = (0..self.skels.len())
                .find_map(|i| join(&self.skels[i].src, trace).map(|au| (i, au)));
            if let Some((i, au)) = widened {
                self.skels[i] = Skeleton {
                    src: au.skeleton.to_string(),
                    n_params: au.params.len(),
                };
                for vi in 0..self.variants.len() {
                    if self.variants[vi].skel == i {
                        let th = self
                            .bind(i, &self.variants[vi].trace)
                            .expect("a generalised skeleton still covers its variants");
                        self.variants[vi].thetas = th;
                    }
                }
                home = self.bind(i, trace).map(|th| (i, th));
            }
        }
        // 3. A new skeleton: the trace itself, no holes yet.
        if home.is_none() {
            if join(trace, trace).is_none() {
                self.rejected += 1;
                return;
            }
            self.skels.push(Skeleton {
                src: trace.to_string(),
                n_params: 0,
            });
            home = Some((self.skels.len() - 1, Vec::new()));
        }
        let (skel, thetas) = home.unwrap();
        self.variants.push(Variant {
            kind,
            trace: trace.to_string(),
            skel,
            thetas,
            lo: [a, b],
            hi: [a, b],
            support: 1,
        });
    }

    /// A formula is compiled once two solved traces agree on it.
    fn active(&self) -> Vec<&Variant> {
        self.variants.iter().filter(|v| v.support >= 2).collect()
    }

    /// Handler definitions and the nest of `with-skel-N` calls around `body`.
    fn synthesize(&self, hull_guard: bool, body: &str) -> (String, String) {
        let active = self.active();
        let mut defs = String::new();
        for (i, sk) in self.skels.iter().enumerate() {
            if !active.iter().any(|v| v.skel == i) {
                continue;
            }
            let skeleton = loon_lang::parser::parse(&sk.src).expect("skeleton parses")[0].clone();
            let params = (0..sk.n_params)
                .map(|k| ExtractedParam {
                    name: format!("theta-{k}"),
                    left: String::new(),
                    right: String::new(),
                })
                .collect();
            let au = AntiUnified { skeleton, params };
            defs.push_str(&synthesize_guarded_handler(
                &format!("skel-{i}"),
                &format!("with-skel-{i}"),
                "Slow.sym",
                &["t", "kind", "a", "b"],
                &au,
            ));
            defs.push_str("\n\n");
        }
        let mut nest = body.to_string();
        for v in &active {
            let guard = if hull_guard {
                format!(
                    "[and [= kind {}] [and [and [>= a {:?}] [<= a {:?}]] [and [>= b {:?}] [<= b {:?}]]]]",
                    v.kind, v.lo[0], v.hi[0], v.lo[1], v.hi[1]
                )
            } else {
                format!("[= kind {}]", v.kind)
            };
            nest = format!(
                "[with-skel-{} {} [fn [t kind a b] {guard}] [fn [] {nest}]]",
                v.skel,
                v.thetas.join(" ")
            );
        }
        (defs, nest)
    }
}

// ─── running the stream ──────────────────────────────────────────────────────

#[derive(Clone, Debug)]
struct Task {
    t: usize,
    numeric: bool,
    answer: f64,
    truth: f64,
    local: bool,
    /// A local answer that was later re-asked and reissued; `first` is what was given.
    corrected: bool,
    first: f64,
    /// Handler's count of contradictions by feedback, after the task.
    det: f64,
    /// Numeric: cell active after the task, hidden regime, features.
    cell: usize,
    regime: usize,
    u: [f64; 4],
}

struct Runner {
    cfg: Cfg,
    session: Option<Session>,
    mem: Vec<f64>,
    learner: Learner,
    splices: usize,
    dir: std::path::PathBuf,
}

impl Runner {
    fn new(cfg: Cfg) -> Self {
        let mut mem = vec![0.0; MEM_SLOTS];
        mem[2] = 1.0;
        Runner {
            cfg,
            session: None,
            mem,
            learner: Learner::default(),
            splices: 0,
            dir: std::env::temp_dir(),
        }
    }

    fn program(&self, start: usize, end: usize) -> String {
        let c = &self.cfg;
        let (defs, nest) = self.learner.synthesize(
            c.hull_guard,
            &format!("[do [run c {start} {end}] [print-mem]]"),
        );
        let mem: Vec<String> = self.mem.iter().map(|v| format!("{v:?}")).collect();
        format!(
            "{lib}\n\
             [fn cfg-seed [] {seed}]\n[fn cfg-noise [] {noise:?}]\n[fn cfg-announce [] {ann}]\n\
             [fn cfg-close [] {close:?}]\n[fn cfg-late [] {late}]\n[fn cfg-run-len [] {run_len}]\n\
             [fn cfg-gap-max [] {gap:?}]\n[fn cfg-correct [] {correct}]\n\n{defs}\
             [fn main []\n  [let c {cell}]\n  [let mut st [buf #[{mem}]]]\n  \
               [with-mem st [fn []\n    [with-oracle [fn []\n      [{handler} c [fn []\n        {nest}]]]]]]]\n",
            lib = library(),
            seed = c.seed,
            noise = c.noise,
            ann = if c.hint { 2 } else { c.announce as i32 },
            correct = c.correct as i32,
            handler = if c.audited { "with-audited-cell" } else { "with-cell" },
            close = c.close,
            late = c.late as i32,
            run_len = c.run_len,
            gap = c.gap_max,
            cell = if self.session.is_none() { "[Plastic.cell 5 1]" } else { "0" },
            mem = mem.join(" "),
        )
    }

    /// Run tasks `start..end`. With `learn`, solved traces update the skeleton library
    /// (it takes effect at the next chunk's splice).
    fn chunk(&mut self, start: usize, end: usize, learn: bool, out: &mut Vec<Task>) {
        let src = self.program(start, end);
        // The synthesised program must pass the checker with no diagnostics at all.
        let exprs = loon_lang::parser::parse(&src).expect("generated program parses");
        let diags = loon_lang::check::Checker::new().check_program(&exprs);
        assert!(diags.is_empty(), "generated program has check errors: {diags:?}\n{src}");
        match self.session.as_mut() {
            None => self.session = Some(Session::new(&src, &self.dir, Mode::Cpu).expect("session")),
            Some(s) => {
                s.splice_source(&src, &self.dir).expect("splice");
                self.splices += 1;
            }
        }
        let session = self.session.as_mut().unwrap();
        let Step::Done(_) = session.start().expect("chunk runs") else {
            panic!("chunk parked");
        };
        let mut tokens = self.mem[0];
        for line in session.take_output() {
            let f: Vec<&str> = line.split('|').collect();
            let num = |i: usize| f[i].parse::<f64>().unwrap_or_else(|_| panic!("bad line {line}"));
            match f[0] {
                "N" => {
                    out.push(Task {
                        t: num(1) as usize,
                        numeric: true,
                        answer: num(2),
                        truth: num(3),
                        local: num(4) == tokens,
                        corrected: false,
                        first: num(2),
                        det: num(11),
                        cell: num(5) as usize,
                        regime: num(6) as usize,
                        u: [num(7), num(8), num(9), num(10)],
                    });
                    tokens = num(4);
                }
                "S" => {
                    out.push(Task {
                        t: num(1) as usize,
                        numeric: false,
                        answer: num(3),
                        truth: num(4),
                        local: num(5) == tokens,
                        corrected: false,
                        first: num(3),
                        det: 0.0,
                        cell: 0,
                        regime: 0,
                        u: [0.0; 4],
                    });
                    tokens = num(5);
                }
                "C" => {
                    let t = num(1) as usize;
                    let task = out.iter_mut().rev().find(|k| k.t == t).expect("reissued task exists");
                    assert!(task.numeric && task.local && !task.corrected, "bad reissue {line}");
                    task.answer = num(2);
                    task.corrected = true;
                }
                "TRACE" if learn => self.learner.observe(num(2) as i64, num(3), num(4), f[5]),
                "MEM" => self.mem = (1..=MEM_SLOTS).map(num).collect(),
                _ => {}
            }
        }
        assert_eq!(tokens, self.mem[0], "token meter and task records disagree");
    }

    fn pass(&mut self, learn: bool) -> Vec<Task> {
        let mut out = Vec::new();
        let mut start = 0;
        while start < self.cfg.n_tasks {
            let end = (start + CHUNK).min(self.cfg.n_tasks);
            self.chunk(start, end, learn, &mut out);
            start = end;
        }
        assert_eq!(out.len(), self.cfg.n_tasks);
        out
    }
}

// ─── measurements ────────────────────────────────────────────────────────────

#[derive(Debug, Default, Clone)]
struct Report {
    cost_ratio: f64,
    local_frac: f64,
    num_local: usize,
    num_wrong: usize,
    sym_local: usize,
    sym_wrong: usize,
    mean_err: f64,
    worst_err: f64,
    cells: usize,
    regimes: usize,
    skeletons: usize,
    handlers: usize,
    splices: usize,
    /// Per block of `BLOCK` tasks: (tokens per task, fraction answered locally).
    blocks: Vec<(f64, f64)>,
    /// Earlier local numeric answers that the owning cell would now answer differently
    /// (by more than TOL) / correct then, wrong now.
    reg_changed: usize,
    reg_wrong: usize,
    /// Second pass over the whole stream with the compiled handlers frozen.
    replay_cost_ratio: f64,
    replay_num_wrong: usize,
    replay_sym_wrong: usize,
    replay_sym_changed: usize,
    /// Local numeric answers wrong as first given (before any reissue) / reissued.
    first_wrong: usize,
    reissued: usize,
    /// Hidden regime changes seen by the numeric stream; those the handler's feedback
    /// contradicted before the next change.
    shifts: usize,
    detected: usize,
    /// Numeric tasks between a change and its detection: mean, worst (detected only).
    delay_mean: f64,
    delay_worst: usize,
    /// Wrong first answers per change (all of them fall after some change): mean, worst.
    wrong_per_shift: f64,
    wrong_shift_worst: usize,
}

/// A wrong confident answer that stands (a reissued answer is the oracle's).
fn wrong(t: &Task) -> bool {
    t.local && !t.corrected && (t.answer - t.truth).abs() > TOL
}

fn first_wrong(t: &Task) -> bool {
    t.local && (t.first - t.truth).abs() > TOL
}

fn shift_stats(tasks: &[Task], rep: &mut Report) {
    let ns: Vec<&Task> = tasks.iter().filter(|t| t.numeric).collect();
    let starts: Vec<usize> = (1..ns.len()).filter(|&i| ns[i].regime != ns[i - 1].regime).collect();
    let (mut delays, mut wrongs) = (Vec::new(), Vec::new());
    for (k, &i) in starts.iter().enumerate() {
        let end = starts.get(k + 1).copied().unwrap_or(ns.len());
        wrongs.push(ns[i..end].iter().filter(|t| first_wrong(t)).count());
        if let Some(j) = (i..end).find(|&j| ns[j].det > ns[j - 1].det) {
            delays.push(j - i);
        }
    }
    rep.shifts = starts.len();
    rep.detected = delays.len();
    rep.delay_mean = delays.iter().sum::<usize>() as f64 / delays.len().max(1) as f64;
    rep.delay_worst = delays.iter().copied().max().unwrap_or(0);
    rep.wrong_per_shift = wrongs.iter().sum::<usize>() as f64 / wrongs.len().max(1) as f64;
    rep.wrong_shift_worst = wrongs.iter().copied().max().unwrap_or(0);
}

fn run_config(cfg: Cfg) -> Report {
    let mut r = Runner::new(cfg);
    let first = r.pass(true);
    let tokens_first = r.mem[0];

    let mut rep = Report::default();
    let n = first.len() as f64;
    rep.cost_ratio = tokens_first / (ASK_COST * n);
    let local: Vec<&Task> = first.iter().filter(|t| t.local && !t.corrected).collect();
    rep.first_wrong = first.iter().filter(|t| t.numeric && first_wrong(t)).count();
    rep.reissued = first.iter().filter(|t| t.corrected).count();
    shift_stats(&first, &mut rep);
    if std::env::var("LFU_DEBUG").is_ok() {
        // One line per numeric task: enough to see where an answer went wrong and why.
        for t in first.iter().filter(|t| t.numeric) {
            eprintln!(
                "D|{}|regime {}|cell {}|{}|err {:.3}|det {}",
                t.t,
                t.regime,
                t.cell,
                if t.corrected { "reissued" } else if t.local { "local" } else { "asked" },
                (t.first - t.truth).abs(),
                t.det
            );
        }
    }
    rep.local_frac = local.len() as f64 / n;
    rep.num_local = local.iter().filter(|t| t.numeric).count();
    rep.sym_local = local.len() - rep.num_local;
    rep.num_wrong = first.iter().filter(|t| t.numeric && wrong(t)).count();
    rep.sym_wrong = first.iter().filter(|t| !t.numeric && wrong(t)).count();
    let errs: Vec<f64> = local.iter().map(|t| (t.answer - t.truth).abs()).collect();
    rep.mean_err = errs.iter().sum::<f64>() / errs.len().max(1) as f64;
    rep.worst_err = errs.iter().cloned().fold(0.0, f64::max);
    for block in first.chunks(BLOCK) {
        let asked = block.iter().filter(|t| !t.local).count() as f64;
        rep.blocks.push((
            ASK_COST * asked / block.len() as f64,
            1.0 - asked / block.len() as f64,
        ));
    }
    let mut regimes: Vec<usize> = first.iter().filter(|t| t.numeric).map(|t| t.regime).collect();
    regimes.sort_unstable();
    regimes.dedup();
    rep.regimes = regimes.len();
    rep.skeletons = r.learner.skels.len();
    rep.handlers = r.learner.active().len();
    assert_eq!(r.learner.rejected, 0, "a solved trace fitted no skeleton");

    // Regressions, cell level: every earlier local numeric answer, re-answered by the
    // cell that gave it, with that cell's weights as they are after the whole stream.
    {
        let bank = &r.session.as_ref().unwrap().plastic_banks()[0];
        rep.cells = bank.cells.len();
        for t in first.iter().filter(|t| t.numeric && t.local && !t.corrected) {
            let w = &bank.cells[t.cell].w;
            let now = w[0] * t.u[0] + w[1] * t.u[1] + w[2] * t.u[2] + w[3] * t.u[3] + w[4];
            if (now - t.answer).abs() > TOL {
                rep.reg_changed += 1;
            }
            if (t.answer - t.truth).abs() <= TOL && (now - t.truth).abs() > TOL {
                rep.reg_wrong += 1;
            }
        }
    }

    // Regressions, end to end: the whole stream again through the final tower.
    // The replay is a new stream: answers still pending from the first pass are not its
    // to reissue (slot 7 is the audited handler's pending count, unused by `with-cell`).
    r.mem[7] = 0.0;
    let second = r.pass(false);
    rep.splices = r.splices;
    rep.replay_cost_ratio = (r.mem[0] - tokens_first) / (ASK_COST * n);
    rep.replay_num_wrong = second.iter().filter(|t| t.numeric && wrong(t)).count();
    rep.replay_sym_wrong = second.iter().filter(|t| !t.numeric && wrong(t)).count();
    rep.replay_sym_changed = first
        .iter()
        .zip(&second)
        .filter(|(a, b)| !a.numeric && (a.answer - b.answer).abs() > 1e-9)
        .count();
    for (a, b) in first.iter().zip(&second) {
        assert_eq!((a.t, a.numeric), (b.t, b.numeric), "replay saw a different stream");
        assert_eq!(a.truth, b.truth, "replay saw a different stream");
    }
    rep
}

fn row(label: &str, r: &Report) -> String {
    format!(
        "R|{label}|{:.3}|{:.3}|{}/{}|{}/{}|{:.4}|{:.3}|{}/{}|{}|{}|{}|{:.3}|{}|{}|{}",
        r.cost_ratio,
        r.local_frac,
        r.num_wrong,
        r.num_local,
        r.sym_wrong,
        r.sym_local,
        r.mean_err,
        r.worst_err,
        r.cells,
        r.regimes,
        r.handlers,
        r.reg_changed,
        r.reg_wrong,
        r.replay_cost_ratio,
        r.replay_num_wrong,
        r.replay_sym_wrong,
        r.replay_sym_changed,
    )
}

const HEADER: &str = "R|config|cost/always-ask|local frac|num wrong/local|sym wrong/local|mean err|worst err|cells/regimes|sym handlers|regress changed|regress wrong|replay cost|replay num wrong|replay sym wrong|replay sym changed";

#[test]
fn learn_from_use_headline() {
    let rep = run_config(Cfg::base(1));
    eprintln!("{HEADER}");
    eprintln!("{}", row("announced shifts, noise 0.05, seed 1", &rep));
    eprintln!("B|block of {BLOCK} tasks|tokens per task|local frac");
    for (i, (cost, local)) in rep.blocks.iter().enumerate() {
        eprintln!("B|{i}|{cost:.0}|{local:.2}");
    }
    eprintln!(
        "skeletons={} handlers={} splices={}",
        rep.skeletons, rep.handlers, rep.splices
    );

    assert!(rep.cost_ratio < 1.0, "no saving: {}", rep.cost_ratio);
    assert!(rep.sym_local > 0 && rep.num_local > 0, "a skill never answered");
    // A wrong confident answer is the failure that matters.
    assert_eq!(rep.sym_wrong, 0, "compiled handler gave a wrong answer");
    assert_eq!(rep.num_wrong, 0, "cell gave a wrong confident answer");
    // Nothing learned earlier may change.
    assert_eq!((rep.reg_changed, rep.reg_wrong), (0, 0), "a cell's old answers moved");
    assert_eq!(
        (rep.replay_sym_wrong, rep.replay_sym_changed),
        (0, 0),
        "symbolic answers moved on replay"
    );
    assert_eq!(rep.cells, rep.regimes, "one cell per regime");
}

#[test]
#[ignore = "slow in a debug build; prints the stress table"]
fn learn_from_use_stress() {
    let mut configs: Vec<(String, Cfg)> = Vec::new();
    for seed in 1..=3u64 {
        let base = Cfg::base(seed);
        configs.push((format!("base announced s{seed}"), base));
        configs.push((format!("hidden shifts s{seed}"), Cfg { announce: false, ..base }));
        configs.push((
            format!("hidden shifts, audit gap 4 s{seed}"),
            Cfg { announce: false, gap_max: 4.0, ..base },
        ));
        for noise in [0.0, 0.2, 0.5, 1.0] {
            configs.push((format!("noise {noise} s{seed}"), Cfg { noise, ..base }));
        }
        for close in [0.3, 1.0, 3.0] {
            configs.push((format!("close regime d={close} s{seed}"), Cfg { close, ..base }));
        }
        configs.push((format!("no late regime s{seed}"), Cfg { late: false, ..base }));
        configs.push((format!("short runs (40) s{seed}"), Cfg { run_len: 40, ..base }));
        configs.push((
            format!("sym guard by kind only s{seed}"),
            Cfg { hull_guard: false, ..base },
        ));
    }
    eprintln!("{HEADER}");
    for (label, cfg) in &configs {
        let rep = run_config(*cfg);
        eprintln!("{}", row(label, &rep));
        if label.starts_with("base announced s1") {
            for (i, (cost, local)) in rep.blocks.iter().enumerate() {
                eprintln!("B|{i}|{cost:.0}|{local:.2}");
            }
        }
    }
}

// ─── hidden shifts: the audited handler ──────────────────────────────────────

const HEADER2: &str = "H|config|cost/always-ask|local frac|num wrong standing/local|wrong as first given|reissued|worst err|shifts detected/seen|detect delay mean|worst|wrong per shift mean|worst|cells/regimes|regress changed|regress wrong|replay cost|replay num wrong";

fn row2(label: &str, r: &Report) -> String {
    format!(
        "H|{label}|{:.3}|{:.3}|{}/{}|{}|{}|{:.3}|{}/{}|{:.2}|{}|{:.2}|{}|{}/{}|{}|{}|{:.3}|{}",
        r.cost_ratio,
        r.local_frac,
        r.num_wrong,
        r.num_local,
        r.first_wrong,
        r.reissued,
        r.worst_err,
        r.detected,
        r.shifts,
        r.delay_mean,
        r.delay_worst,
        r.wrong_per_shift,
        r.wrong_shift_worst,
        r.cells,
        r.regimes,
        r.reg_changed,
        r.reg_wrong,
        r.replay_cost_ratio,
        r.replay_num_wrong,
    )
}

/// Audit budgets of the trade-off curve: most local answers between two audits.
const GAPS: [f64; 6] = [1.0, 2.0, 4.0, 8.0, 16.0, 32.0];

fn hidden_configs(seed: u64) -> Vec<(String, Cfg)> {
    let base = Cfg::base(seed);
    let hidden = Cfg { announce: false, ..base };
    let audited = Cfg { audited: true, ..hidden };
    let mut v: Vec<(String, Cfg)> = Vec::new();
    // Before: the streak handler, as in the stress table.
    v.push((format!("old announced s{seed}"), base));
    v.push((format!("old hidden gap 16 s{seed}"), hidden));
    v.push((format!("old hidden gap 4 s{seed}"), Cfg { gap_max: 4.0, ..hidden }));
    // No signal: the curve, without and with reissue.
    for gap_max in GAPS {
        v.push((format!("audited hidden gap {gap_max} s{seed}"), Cfg { gap_max, ..audited }));
    }
    for gap_max in GAPS {
        v.push((
            format!("audited hidden reissue gap {gap_max} s{seed}"),
            Cfg { gap_max, correct: true, ..audited },
        ));
    }
    // Side signal: half of the runs announced, all of them announced.
    for gap_max in [4.0, 16.0] {
        v.push((
            format!("audited half-announced gap {gap_max} s{seed}"),
            Cfg { gap_max, hint: true, ..audited },
        ));
        v.push((
            format!("audited half-announced reissue gap {gap_max} s{seed}"),
            Cfg { gap_max, hint: true, correct: true, ..audited },
        ));
    }
    v.push((format!("audited announced s{seed}"), Cfg { announce: true, ..audited }));
    // The harder rows, announced (old and audited) and hidden (audited, gap 4, reissue).
    let hard: [(&str, Cfg); 5] = [
        ("noise 0.5", Cfg { noise: 0.5, ..base }),
        ("close regime d=0.3", Cfg { close: 0.3, ..base }),
        ("close regime d=1", Cfg { close: 1.0, ..base }),
        ("close regime d=3", Cfg { close: 3.0, ..base }),
        ("short runs (40)", Cfg { run_len: 40, ..base }),
    ];
    for (name, cfg) in hard {
        v.push((format!("old announced {name} s{seed}"), cfg));
        v.push((format!("audited announced {name} s{seed}"), Cfg { audited: true, ..cfg }));
        v.push((
            format!("audited hidden reissue gap 4 {name} s{seed}"),
            Cfg { audited: true, announce: false, gap_max: 4.0, correct: true, ..cfg },
        ));
    }
    v
}

#[test]
#[ignore = "slow in a debug build; prints the hidden-shift table (LFU_ONLY=substring filters rows)"]
fn learn_from_use_hidden_shifts() {
    let only = std::env::var("LFU_ONLY").ok();
    eprintln!("{HEADER2}");
    for seed in 1..=3u64 {
        for (label, cfg) in hidden_configs(seed) {
            if only.as_ref().is_some_and(|o| !label.contains(o.as_str())) {
                continue;
            }
            let rep = run_config(cfg);
            eprintln!("{}", row2(&label, &rep));
        }
    }
}

/// Shifts nobody announces, no side signal: audit at most every 4 local answers and
/// reissue on an alarm. The numbers are those of seed 1 in the hidden-shift table.
#[test]
fn learn_from_use_hidden_shift_headline() {
    let gap_max = 4.0;
    let cfg = Cfg { announce: false, audited: true, correct: true, gap_max, ..Cfg::base(1) };
    let rep = run_config(cfg);
    eprintln!("{HEADER2}");
    eprintln!("{}", row2("audited hidden reissue gap 4 s1", &rep));

    assert!(rep.cost_ratio < 0.35, "cost: {}", rep.cost_ratio);
    assert!(rep.num_local > 600, "the cell rarely answered: {}", rep.num_local);
    // Every shift was caught by feedback, at the first audit after it ...
    assert_eq!(rep.detected, rep.shifts, "a hidden shift went unnoticed");
    assert!(rep.delay_worst <= gap_max as usize, "detected late: {}", rep.delay_worst);
    // ... which bounds the wrong answers given per shift by the audit gap. They are not
    // zero: nothing but an oracle reply can show that the rule changed.
    assert!(rep.wrong_shift_worst <= gap_max as usize, "{}", rep.wrong_shift_worst);
    assert!(rep.first_wrong > 0 && rep.first_wrong <= rep.shifts * gap_max as usize);
    // All of them were reissued; no wrong confident answer stands.
    assert_eq!(rep.num_wrong, 0, "a wrong confident answer stands");
    assert!(rep.reissued >= rep.first_wrong);
    assert_eq!(rep.sym_wrong, 0, "compiled handler gave a wrong answer");
    assert_eq!((rep.reg_changed, rep.reg_wrong), (0, 0), "a cell's old answers moved");
    assert_eq!(rep.replay_num_wrong, 0, "a wrong answer stands on replay");
    assert_eq!(rep.cells, rep.regimes, "one cell per regime");
}
