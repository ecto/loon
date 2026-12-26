//! A bank of small [`Automaton`] learners in place of one big one.
//!
//! Every answer `y` (a vector) is shown to several learners, each of which sees only a
//! *feature* of it: the whole of `y`, a row ("what is at place `j`?") or a column ("at which
//! places is the value `v`?"). A feature of a finite-state behaviour is finite-state
//! itself, so each part is learned exactly and nothing has to be assumed about parts being
//! independent: if they are coupled, a part simply needs more states. A product of machines
//! whose outputs show its components then costs the sum of their sizes, not the product.
//!
//! Which features are worth it is not known beforehand. The whole, the rows and the columns
//! are learned side by side, the route that promises to need the fewest questions first;
//! every answer goes to all of them. The first complete set of tables that determines `y`
//! is checked and used, the rest is dropped.
//!
//! If a trusted part is contradicted later, only that part relearns.
//!
//! [`shared_storage`] finds parts that are one transition graph entered at different states.
//! [`congruence_factors`] splits a finished flat table through its congruences (partitions
//! that every token respects); that saves storage, not questions.

use crate::automaton::{Automaton, Config, Tok};
use std::collections::{BTreeMap, HashMap, HashSet};

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Feature {
    Whole,
    /// Coordinate `j`.
    Row(usize),
    /// Which coordinates are equal to `v`.
    Column(f64),
}

impl Feature {
    fn of(self, y: &[f64]) -> Vec<f64> {
        match self {
            Feature::Whole => y.to_vec(),
            Feature::Row(j) => vec![y[j]],
            Feature::Column(v) => y.iter().map(|&x| (x == v) as u8 as f64).collect(),
        }
    }
}

#[derive(Debug, Clone)]
struct Part {
    feature: Feature,
    learner: Automaton,
    /// Questions this part asked.
    spent: u64,
}

#[derive(Debug, Clone)]
pub struct Factored {
    cfg: Config,
    parts: Vec<Part>,
    /// Shown to parts that join later; empty once the features are chosen.
    log: Vec<(Vec<Tok>, Vec<f64>)>,
    /// Length of the output and the values seen in it.
    len: usize,
    values: Vec<f64>,
    /// The parts that answer are chosen and the others gone.
    chosen: bool,
    pub observations: u64,
}

/// With more distinct values than this no columns are tried.
const MAX_VALUES: usize = 32;

impl Factored {
    pub fn new(cfg: Config) -> Self {
        Factored { cfg, parts: Vec::new(), log: Vec::new(), len: 0, values: Vec::new(), chosen: false, observations: 0 }
    }

    fn add(&mut self, feature: Feature) {
        let mut cfg = self.cfg.clone();
        cfg.seed = cfg.seed.wrapping_add(7919 * self.parts.len() as u64);
        let mut learner = Automaton::new(cfg);
        for (w, y) in &self.log {
            learner.observe(w, &feature.of(y));
        }
        self.parts.push(Part { feature, learner, spent: 0 });
    }

    pub fn observe(&mut self, w: &[Tok], y: &[f64]) {
        self.observations += 1;
        if self.parts.is_empty() {
            self.len = y.len();
            self.add(Feature::Whole);
            if y.len() > 1 {
                (0..y.len()).for_each(|j| self.add(Feature::Row(j)));
            }
        }
        if !self.chosen {
            self.log.push((w.to_vec(), y.to_vec()));
        }
        let columns = !self.chosen || self.parts.iter().any(|p| matches!(p.feature, Feature::Column(_)));
        if y.len() > 1 && columns {
            for &v in y {
                if self.values.contains(&v) {
                    continue;
                }
                self.values.push(v);
                if self.values.len() <= MAX_VALUES {
                    // Late comers (a value nobody had seen) start from what is logged.
                    let log = if self.chosen { None } else { self.log.pop() };
                    self.add(Feature::Column(v));
                    self.log.extend(log);
                } else if !self.chosen {
                    self.parts.retain(|p| !matches!(p.feature, Feature::Column(_)));
                }
            }
        }
        for p in &mut self.parts {
            p.learner.observe(w, &p.feature.of(y));
        }
        if !self.chosen {
            if let Some(c) = self.cover().filter(|c| c.iter().all(|&i| self.parts[i].learner.ready())) {
                let mut i = 0;
                self.parts.retain(|_| {
                    i += 1;
                    c.contains(&(i - 1))
                });
                self.log = Vec::new();
                let share = self.cfg.max_records / self.parts.len();
                self.parts.iter_mut().for_each(|p| p.learner.cfg.max_records = share);
                self.chosen = true;
            }
        }
    }

    /// Sets of parts that each determine the whole output.
    fn routes(&self) -> Vec<Vec<usize>> {
        let of = |f: fn(Feature) -> bool| -> Vec<usize> {
            (0..self.parts.len()).filter(|&i| f(self.parts[i].feature)).collect()
        };
        let all = [
            of(|f| f == Feature::Whole),
            of(|f| matches!(f, Feature::Row(_))),
            of(|f| matches!(f, Feature::Column(_))),
        ];
        all.into_iter().filter(|r| !r.is_empty()).collect()
    }

    /// The route with complete tables that has the fewest states.
    fn cover(&self) -> Option<Vec<usize>> {
        self.routes()
            .into_iter()
            .filter(|r| self.chosen || r.iter().all(|&i| self.parts[i].learner.closed()))
            .min_by_key(|r| r.iter().map(|&i| self.parts[i].learner.states()).sum::<usize>())
    }

    /// The next question, if there is one.
    pub fn plan(&mut self) -> Option<Vec<Tok>> {
        if self.parts.is_empty() {
            return Some(Vec::new());
        }
        if let Some(c) = self.cover() {
            // The pump strings of the largest part are past the chains of the others too.
            let top = c.iter().copied().max_by_key(|&i| self.parts[i].learner.states());
            for &i in c.iter().filter(|&&i| Some(i) != top) {
                self.parts[i].learner.drop_checks();
            }
            // Checks: one string checks every part, so ask for the one that needs most.
            let mut c: Vec<usize> = c.into_iter().filter(|&i| !self.parts[i].learner.ready()).collect();
            c.sort_by_key(|&i| (self.parts[i].learner.closed(), self.parts[i].learner.passed()));
            return c.into_iter().find_map(|i| self.ask(i));
        }
        // Best first: a route is worth at least the questions it has spent plus the distinct
        // ones it is known to need, so follow the route for which that is least. A route
        // that needs many states shows it early and is left alone.
        let bound = |r: &Vec<usize>| {
            let open = r.iter().map(|&i| &self.parts[i].learner).filter(|l| !l.closed());
            let need: HashSet<&Vec<Tok>> = open.flat_map(|l| l.outstanding()).collect();
            r.iter().map(|&i| self.parts[i].spent).sum::<u64>() + need.len() as u64
        };
        let mut route = self.routes().into_iter().min_by_key(bound)?;
        route.retain(|&i| !self.parts[i].learner.closed());
        route.sort_by_key(|&i| (self.parts[i].learner.states(), i));
        route.into_iter().find_map(|i| self.ask(i))
    }

    fn ask(&mut self, i: usize) -> Option<Vec<Tok>> {
        let w = self.parts[i].learner.plan(1).pop()?;
        self.parts[i].spent += 1;
        Some(w)
    }

    pub fn ready(&self) -> bool {
        self.chosen && self.parts.iter().all(|p| p.learner.ready())
    }

    /// `None` when there is no table yet or the parts contradict each other.
    pub fn predict(&mut self, w: &[Tok]) -> Option<Vec<f64>> {
        let c = self.cover()?;
        let mut y: Vec<Option<f64>> = vec![None; self.len];
        for i in c {
            let out = self.parts[i].learner.predict(w)?;
            match self.parts[i].feature {
                Feature::Whole => return Some(out),
                Feature::Row(j) => y[j] = Some(out[0]),
                Feature::Column(v) => {
                    for (y, _) in y.iter_mut().zip(&out).filter(|x| *x.1 == 1.0) {
                        if y.replace(v).is_some() {
                            return None;
                        }
                    }
                }
            }
        }
        y.into_iter().collect()
    }

    pub fn features(&self) -> Vec<Feature> {
        self.parts.iter().map(|p| p.feature).collect()
    }

    pub fn states(&self) -> Vec<usize> {
        self.parts.iter().map(|p| p.learner.states()).collect()
    }

    pub fn shifts(&self) -> u64 {
        self.parts.iter().map(|p| p.learner.stats.shifts).sum()
    }

    pub fn recalls(&self) -> u64 {
        self.parts.iter().map(|p| p.learner.stats.recalls).sum()
    }

    /// Transition tables of the parts.
    pub fn tables(&self) -> Vec<Vec<Vec<u32>>> {
        self.parts.iter().filter_map(|p| p.learner.table().map(|t| t.0)).collect()
    }

    pub fn bytes(&self) -> usize {
        self.parts.iter().map(|p| p.learner.bytes()).sum::<usize>()
            + self.log.iter().map(|(w, y)| 48 + 2 * w.capacity() + 8 * y.capacity()).sum::<usize>()
    }
}

/// One stored transition graph and the parts read off it: `(part, start state)`.
#[derive(Debug, Clone)]
pub struct Graph {
    pub trans: Vec<Vec<u32>>,
    pub readers: Vec<(usize, usize)>,
}

/// Store each transition graph once: a part that is a quotient of a stored graph entered at
/// some state needs only that start state and an output per state.
pub fn shared_storage(tables: &[Vec<Vec<u32>>]) -> Vec<Graph> {
    let mut order: Vec<usize> = (0..tables.len()).collect();
    order.sort_by_key(|&i| std::cmp::Reverse(tables[i].len()));
    let mut graphs: Vec<Graph> = Vec::new();
    for i in order {
        let t = &tables[i];
        // Does walking `g` from `s` determine the state of `t`?
        let reads = |g: &Vec<Vec<u32>>, s: usize| {
            let mut to = vec![u32::MAX; g.len()];
            to[s] = 0;
            let mut stack = vec![s];
            while let Some(q) = stack.pop() {
                for a in 0..t[0].len() {
                    let (n, m) = (g[q][a] as usize, t[to[q] as usize][a]);
                    if to[n] == u32::MAX {
                        to[n] = m;
                        stack.push(n);
                    } else if to[n] != m {
                        return false;
                    }
                }
            }
            true
        };
        let hit = graphs.iter().enumerate().find_map(|(j, g)| {
            (0..g.trans.len()).find(|&s| reads(&g.trans, s)).map(|s| (j, s))
        });
        match hit {
            Some((j, s)) => graphs[j].readers.push((i, s)),
            None => graphs.push(Graph { trans: t.clone(), readers: vec![(i, 0)] }),
        }
    }
    graphs
}

fn root(p: &mut [usize], mut x: usize) -> usize {
    while p[x] != x {
        p[x] = p[p[x]];
        x = p[x];
    }
    x
}

/// Merge `a` with `b` and everything the tokens then force.
fn merge(p: &mut [usize], trans: &[Vec<u32>], a: usize, b: usize) {
    let mut todo = vec![(a, b)];
    while let Some((a, b)) = todo.pop() {
        let (x, y) = (root(p, a), root(p, b));
        if x != y {
            p[x] = y;
            // Enough to follow the merged pair: chains of pairs connect the rest.
            for (&u, &v) in trans[a].iter().zip(&trans[b]) {
                todo.push((u as usize, v as usize));
            }
        }
    }
}

/// Split a table into quotients that together determine the state. Each is a maximal
/// congruence that keeps some pair of states apart, grown greedily from `tries` random
/// orders. Returns the quotient tables, or the table itself if nothing smaller was found.
pub fn congruence_factors(trans: &[Vec<u32>], tries: usize, seed: u64) -> Vec<Vec<Vec<u32>>> {
    let n = trans.len();
    let mut rng = seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1;
    let mut next = || {
        rng ^= rng << 13;
        rng ^= rng >> 7;
        rng ^= rng << 17;
        (rng >> 11) as usize
    };
    let mut parts: Vec<Vec<usize>> = Vec::new();
    let mut pairs: Vec<(usize, usize)> = (0..n).flat_map(|a| (0..a).map(move |b| (a, b))).collect();
    loop {
        let apart = |parts: &Vec<Vec<usize>>, a: usize, b: usize| parts.iter().any(|c| c[a] != c[b]);
        let Some(&(a, b)) = pairs.iter().find(|p| !apart(&parts, p.0, p.1)) else { break };
        let mut best: Option<(usize, Vec<usize>)> = None;
        for _ in 0..tries.max(1) {
            let mut p: Vec<usize> = (0..n).collect();
            for i in (1..pairs.len()).rev() {
                pairs.swap(i, next() % (i + 1));
            }
            for &(x, y) in &pairs {
                if root(&mut p, x) == root(&mut p, y) {
                    continue;
                }
                let mut q = p.clone();
                merge(&mut q, trans, x, y);
                if root(&mut q, a) != root(&mut q, b) {
                    p = q;
                }
            }
            // Blocks numbered from the start state.
            let mut ids: HashMap<usize, usize> = HashMap::new();
            let c: Vec<usize> = (0..n)
                .map(|x| {
                    let r = root(&mut p, x);
                    let k = ids.len();
                    *ids.entry(r).or_insert(k)
                })
                .collect();
            if best.as_ref().map_or(true, |b| ids.len() < b.0) {
                best = Some((ids.len(), c));
            }
        }
        parts.push(best.unwrap().1);
    }
    let total = |ps: &[Vec<usize>]| ps.iter().map(|c| c.iter().max().unwrap() + 1).sum::<usize>();
    // Drop parts the others make unnecessary.
    let mut i = 0;
    while i < parts.len() {
        let mut rest = parts.clone();
        rest.remove(i);
        let distinct: BTreeMap<Vec<usize>, ()> =
            (0..n).map(|s| (rest.iter().map(|c| c[s]).collect(), ())).collect();
        if distinct.len() == n && !rest.is_empty() {
            parts = rest;
        } else {
            i += 1;
        }
    }
    if parts.is_empty() || total(&parts) >= n {
        return vec![trans.to_vec()];
    }
    parts
        .iter()
        .map(|c| {
            let m = c.iter().max().unwrap() + 1;
            let mut t = vec![vec![0u32; trans[0].len()]; m];
            for s in 0..n {
                for (a, &q) in trans[s].iter().enumerate() {
                    t[c[s]][a] = c[q as usize] as u32;
                }
            }
            t
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn teach(a: &mut Factored, f: &dyn Fn(&[Tok]) -> Vec<f64>) -> usize {
        let mut asked = 0;
        while !a.ready() && asked < 20_000 {
            let Some(w) = a.plan() else { break };
            a.observe(&w, &f(&w));
            asked += 1;
        }
        asked
    }

    #[test]
    fn five_points_and_four_swaps() {
        let f = |w: &[Tok]| {
            let mut p = [0.0, 1.0, 2.0, 3.0, 4.0];
            w.iter().for_each(|&t| p.swap(t as usize, t as usize + 1));
            p.to_vec()
        };
        let mut a = Factored::new(Config::new(4, 1));
        let asked = teach(&mut a, &f);
        assert!(a.ready(), "not ready after {asked}");
        assert!(asked < 481, "{asked} questions");
        assert_eq!(a.states(), vec![5; 5]);
        let w: Vec<Tok> = (0..5000u32).map(|i| ((i * i + i / 7) % 4) as Tok).collect();
        assert_eq!(a.predict(&w), Some(f(&w)));
        let g = shared_storage(&a.tables());
        assert_eq!((g.len(), g[0].trans.len()), (1, 5), "one graph on five points");
    }

    #[test]
    fn a_product_costs_its_parts() {
        let f = |w: &[Tok]| {
            let n = |t: Tok| w.iter().filter(|&&x| x == t).count();
            vec![(n(0) % 5) as f64, (n(1) % 7) as f64, (n(2) % 11) as f64]
        };
        let mut a = Factored::new(Config::new(3, 1));
        teach(&mut a, &f);
        assert!(a.ready());
        assert_eq!(a.states(), vec![5, 7, 11]);
    }

    #[test]
    fn congruences_split_a_table() {
        // Z15 with +1: a product of Z3 and Z5.
        let t: Vec<Vec<u32>> = (0..15).map(|s| vec![(s + 1) % 15]).collect();
        let mut n: Vec<usize> = congruence_factors(&t, 4, 1).iter().map(|x| x.len()).collect();
        n.sort();
        assert_eq!(n, vec![3, 5]);
        // Z8 does not split.
        let t: Vec<Vec<u32>> = (0..8).map(|s| vec![(s + 1) % 8]).collect();
        assert_eq!(congruence_factors(&t, 4, 1).len(), 1);
    }
}
