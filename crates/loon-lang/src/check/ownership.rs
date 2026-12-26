use crate::ast::{Expr, ExprKind, NodeId};
use crate::errors::codes::ErrorCode;
use crate::errors::{LoonDiagnostic, OwnershipDiagram};
use crate::syntax::Span;
use crate::types::{Subst, Type};
use std::collections::HashMap;

#[derive(Debug, Clone)]
pub struct OwnershipError {
    pub message: String,
    pub span: Span,
    pub why: String,
    pub fix: String,
}

impl std::fmt::Display for OwnershipError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "ownership error at {}..{}: {}\n  why: {}\n  fix: {}",
            self.span.start, self.span.end, self.message, self.why, self.fix
        )
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
enum BindingState {
    Alive,
    Moved,
    MutBorrowed,
}

impl BindingState {
    /// Order for joining branches: the more restrictive state wins.
    fn rank(self) -> u8 {
        match self {
            BindingState::Alive => 0,
            BindingState::MutBorrowed => 1,
            BindingState::Moved => 2,
        }
    }
}

/// How a function uses a particular parameter.
///
/// This is Loon's answer to what other languages make you write down. Rust
/// spells it `&T` / `&mut T` / `T` at every signature; here it is inferred
/// from the body and then used the same way — to decide what a call site may
/// do with a binding, and (for kernels) which direction data has to move
/// across a placement boundary.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ParamMode {
    /// Parameter is only read — immutable borrow at call site.
    Borrow,
    /// Parameter is mutated (push!, set!) — mutable borrow at call site.
    MutBorrow,
    /// Parameter escapes (returned, stored in data structure) — move at call site.
    Move,
}

#[derive(Debug, Clone)]
struct Binding {
    state: BindingState,
    defined_at: Span,
    moved_at: Option<Span>,
    is_copy: bool,
    is_mut: bool,
}

/// Checks alternative arms from the same starting state and joins the results,
/// so a move in one arm is invisible to its siblings but visible afterwards.
struct Branches {
    before: Vec<HashMap<String, Binding>>,
    after: Option<Vec<HashMap<String, Binding>>>,
}

impl Branches {
    fn new(checker: &OwnershipChecker<'_>) -> Self {
        Self {
            before: checker.scopes.clone(),
            after: None,
        }
    }

    fn arm<'a>(
        &mut self,
        checker: &mut OwnershipChecker<'a>,
        check: impl FnOnce(&mut OwnershipChecker<'a>),
    ) {
        checker.scopes = self.before.clone();
        checker.push_scope();
        check(checker);
        checker.pop_scope();
        let result = std::mem::take(&mut checker.scopes);
        match &mut self.after {
            None => self.after = Some(result),
            Some(after) => {
                for (into, from) in after.iter_mut().zip(result) {
                    for (name, binding) in from {
                        match into.get_mut(&name) {
                            // Moved in any arm means possibly moved after.
                            Some(b) if b.state.rank() >= binding.state.rank() => {}
                            _ => {
                                into.insert(name, binding);
                            }
                        }
                    }
                }
            }
        }
    }

    fn join(self, checker: &mut OwnershipChecker<'_>) {
        checker.scopes = self.after.unwrap_or(self.before);
    }
}

/// The names mode analysis is tracking: a function's parameters, then the
/// variables of each enclosing `loop`. A slot's index is its index in the mode
/// vector, so a shadowed name is blanked rather than removed.
#[derive(Clone)]
struct Names {
    slots: Vec<String>,
    /// First slot of the innermost loop, whose variables run to the end.
    loop_start: usize,
}

impl Names {
    fn new(params: &[String]) -> Self {
        Self {
            slots: params.to_vec(),
            loop_start: params.len(),
        }
    }

    fn slot(&self, name: &str) -> Option<usize> {
        self.slots.iter().position(|s| s == name)
    }

    fn shadow(&mut self, name: &str) {
        for s in self.slots.iter_mut().filter(|s| *s == name) {
            s.clear();
        }
    }

    fn enter_loop(&self, vars: Vec<String>) -> Self {
        let mut inner = self.clone();
        for var in &vars {
            inner.shadow(var);
        }
        inner.loop_start = inner.slots.len();
        inner.slots.extend(vars);
        inner
    }
}

/// An arm of a `match`: pattern, optional `[when guard]` condition, body.
type MatchArm<'e> = (&'e Expr, Option<&'e Expr>, &'e Expr);

/// Split the arms of a `match` the way the type checker does.
fn match_arms(arms: &[Expr]) -> Vec<MatchArm<'_>> {
    let mut out = Vec::new();
    let mut i = 0;
    while i + 1 < arms.len() {
        let guard = match &arms[i + 1].kind {
            ExprKind::List(g)
                if i + 2 < arms.len()
                    && matches!(g.first().map(|h| &h.kind), Some(ExprKind::Symbol(s)) if s == "when") =>
            {
                g.get(1)
            }
            _ => None,
        };
        if guard.is_some() {
            out.push((&arms[i], guard, &arms[i + 2]));
            i += 3;
        } else {
            out.push((&arms[i], None, &arms[i + 1]));
            i += 2;
        }
    }
    out
}

/// Every variable a pattern binds, at any depth.
fn pattern_vars<'e>(pattern: &'e Expr, out: &mut Vec<(&'e str, Span)>) {
    match &pattern.kind {
        ExprKind::Symbol(s)
            if s != "_" && !s.starts_with(':') && !s.starts_with(char::is_uppercase) =>
        {
            out.push((s, pattern.span));
        }
        ExprKind::List(items) => items.iter().skip(1).for_each(|p| pattern_vars(p, out)),
        ExprKind::Vec(items) | ExprKind::Tuple(items) => {
            items.iter().for_each(|p| pattern_vars(p, out));
        }
        _ => {}
    }
}

/// The `[name init name init ...]` pairs of a `loop`.
fn loop_bindings(form: Option<&Expr>) -> &[Expr] {
    match form.map(|f| &f.kind) {
        Some(ExprKind::List(items)) => items,
        _ => &[],
    }
}

pub struct OwnershipChecker<'a> {
    scopes: Vec<HashMap<String, Binding>>,
    pub errors: Vec<LoonDiagnostic>,
    /// Functions known to only borrow (not move) their args
    borrow_fns: std::collections::HashSet<String>,
    /// Types known to be Copy
    copy_types: std::collections::HashSet<String>,
    /// Type side-table from the type checker
    type_of: Option<&'a HashMap<NodeId, Type>>,
    /// Substitution for resolving type variables
    subst: Option<&'a Subst>,
    /// Per-parameter borrow/move modes for analyzed user-defined functions
    fn_param_modes: HashMap<String, Vec<ParamMode>>,
    /// Functions whose modes `solve_modes` settled for the whole program.
    /// These win over a builtin of the same name.
    program_fns: std::collections::HashSet<String>,
}

impl<'a> OwnershipChecker<'a> {
    pub fn new() -> Self {
        let mut borrow_fns = std::collections::HashSet::new();
        // Builtins that only read/borrow their arguments
        for name in [
            "println",
            "print",
            "str",
            "len",
            "nth",
            "get",
            "contains?",
            "empty?",
            "+",
            "-",
            "*",
            "/",
            "quot",
            "rem",
            "%",
            "mod",
            ">",
            "<",
            ">=",
            "<=",
            "=",
            "not",
            "and",
            "or",
            // Persistent-collection builtins: they return NEW collections
            // (structural sharing) and never consume the original, so the
            // argument stays usable afterwards on every backend.
            "map",
            "filter",
            "each",
            "fold",
            "reduce",
            "sum",
            "sort",
            "sort-by",
            "reverse",
            "conj",
            "cons",
            "keys",
            "values",
            "vals",
            "entries",
            "merge",
            "assoc",
            "update",
            "remove",
            "join",
            "split",
            "range",
            // `resume` continues a captured continuation with a value. A
            // multi-shot continuation may be resumed more than once, so resume
            // must NOT consume (move) its argument — treat it as a borrow. This
            // lets the escaping/answer-passing style (e.g. `[[resume s] s]`)
            // reuse a value across the resume without a false move error.
            "resume",
            // Buffer readers. `[at buf i]` observes one element, and the rest
            // inspect or copy out without consuming, so a kernel parameter
            // that is only read stays a borrow — which is what makes it an
            // `:in` (host-to-device only) argument at a placement boundary.
            "at",
            "buf-len",
            "buf-dtype",
            "buf->vec",
        ] {
            borrow_fns.insert(name.to_string());
        }
        // Every registry builtin is pure (mutators such as `push!` are
        // deliberately not in the registry), so none consumes an argument.
        for spec in crate::builtins::BUILTINS {
            borrow_fns.insert(spec.name.to_string());
        }
        let mut copy_types = std::collections::HashSet::new();
        for ty in ["Int", "Float", "Bool", "Keyword"] {
            copy_types.insert(ty.to_string());
        }
        Self {
            scopes: vec![HashMap::new()],
            errors: Vec::new(),
            borrow_fns,
            copy_types,
            type_of: None,
            subst: None,
            fn_param_modes: HashMap::new(),
            program_fns: std::collections::HashSet::new(),
        }
    }

    /// Create an ownership checker with type information from the type checker.
    pub fn with_type_info(type_of: &'a HashMap<NodeId, Type>, subst: &'a Subst) -> Self {
        let mut checker = Self::new();
        checker.type_of = Some(type_of);
        checker.subst = Some(subst);
        checker
    }

    /// Register additional user-defined Copy types (from `[derive Copy ...]`).
    pub fn with_derived_copy_types(mut self, types: &std::collections::HashSet<String>) -> Self {
        for t in types {
            self.copy_types.insert(t.clone());
        }
        self
    }

    /// Check if a type is a Copy type.
    fn is_copy_type(&self, ty: &Type) -> bool {
        match ty {
            // Dim values are plain floats at runtime — scalar, hence Copy.
            Type::Int | Type::Float | Type::Bool | Type::Keyword | Type::Dim(_) => true,
            Type::Con(name, _) => self.copy_types.contains(name.as_str()),
            _ => false,
        }
    }

    /// Look up whether the value expression for a binding is a Copy type.
    fn is_value_copy(&self, expr: &Expr) -> bool {
        if let (Some(type_of), Some(subst)) = (self.type_of, self.subst) {
            if let Some(ty) = type_of.get(&expr.id) {
                let resolved = subst.resolve(ty);
                return self.is_copy_type(&resolved);
            }
        }
        // Without type info, conservatively assume non-copy
        false
    }

    fn push_scope(&mut self) {
        self.scopes.push(HashMap::new());
    }

    fn pop_scope(&mut self) {
        self.scopes.pop();
    }

    fn define(&mut self, name: String, span: Span, is_copy: bool, is_mut: bool) {
        if let Some(scope) = self.scopes.last_mut() {
            scope.insert(
                name,
                Binding {
                    state: BindingState::Alive,
                    defined_at: span,
                    moved_at: None,
                    is_copy,
                    is_mut,
                },
            );
        }
    }

    fn get_binding(&self, name: &str) -> Option<&Binding> {
        for scope in self.scopes.iter().rev() {
            if let Some(b) = scope.get(name) {
                return Some(b);
            }
        }
        None
    }

    fn get_binding_mut(&mut self, name: &str) -> Option<&mut Binding> {
        for scope in self.scopes.iter_mut().rev() {
            if let Some(b) = scope.get_mut(name) {
                return Some(b);
            }
        }
        None
    }

    /// Build an ownership diagram showing the lifecycle of a binding.
    fn make_move_diagram(
        &self,
        name: &str,
        defined: Span,
        moved: Span,
        used: Span,
    ) -> OwnershipDiagram {
        OwnershipDiagram {
            lines: vec![
                format!("  {name} defined at {}..{}", defined.start, defined.end),
                format!(
                    "  {name} moved   at {}..{}  -- ownership transferred",
                    moved.start, moved.end
                ),
                format!(
                    "  {name} used    at {}..{}  -- ERROR: value no longer available",
                    used.start, used.end
                ),
            ],
        }
    }

    fn use_binding(&mut self, name: &str, span: Span) {
        if let Some(binding) = self.get_binding(name) {
            if binding.state == BindingState::Moved {
                let defined = binding.defined_at;
                let moved = binding.moved_at.unwrap_or(defined);
                let why_msg = format!(
                    "'{name}' was moved at {}..{} and can no longer be used",
                    moved.start, moved.end
                );
                let fix_msg =
                    format!("clone '{name}' before moving, or restructure to avoid the move");
                let diagram = self.make_move_diagram(name, defined, moved, span);
                self.errors.push(
                    LoonDiagnostic::new(ErrorCode::E0300, format!("use of moved value '{name}'"))
                        .with_why(&why_msg)
                        .with_fix(&fix_msg)
                        .with_label(span, format!("'{name}' used after move"), true)
                        .with_label(moved, format!("'{name}' moved here"), false)
                        .with_ownership_diagram(diagram),
                );
            }
        }
    }

    fn move_binding(&mut self, name: &str, span: Span) {
        if let Some(binding) = self.get_binding(name) {
            if binding.is_copy {
                return; // Copy types don't move
            }
            if binding.state == BindingState::Moved {
                let defined = binding.defined_at;
                let moved = binding.moved_at.unwrap_or(defined);
                let diagram = self.make_move_diagram(name, defined, moved, span);
                self.errors.push(
                    LoonDiagnostic::new(ErrorCode::E0300, format!("use of moved value '{name}'"))
                        .with_why(format!(
                            "'{name}' was already moved at {}..{}",
                            moved.start, moved.end
                        ))
                        .with_fix(format!("clone '{name}' before the first move"))
                        .with_label(span, format!("'{name}' used after move"), true)
                        .with_label(moved, format!("'{name}' moved here"), false)
                        .with_ownership_diagram(diagram),
                );
                return;
            }
        }
        if let Some(binding) = self.get_binding_mut(name) {
            if !binding.is_copy {
                binding.state = BindingState::Moved;
                binding.moved_at = Some(span);
            }
        }
    }

    fn mut_borrow(&mut self, name: &str, span: Span) {
        if let Some(binding) = self.get_binding(name) {
            if !binding.is_mut {
                self.errors.push(
                    LoonDiagnostic::new(
                        ErrorCode::E0301,
                        format!("cannot mutably borrow immutable binding '{name}'"),
                    )
                    .with_why("only bindings declared with [let mut ...] can be mutably borrowed")
                    .with_fix(format!("declare '{name}' as [let mut {name} ...]"))
                    .with_label(
                        span,
                        "mutable borrow of immutable binding",
                        true,
                    ),
                );
                return;
            }
            if binding.state == BindingState::MutBorrowed {
                self.errors.push(
                    LoonDiagnostic::new(
                        ErrorCode::E0302,
                        format!("cannot borrow '{name}' as mutable more than once"),
                    )
                    .with_why("Loon prevents aliased mutable references to eliminate data races")
                    .with_fix("ensure the first mutable borrow is no longer in use")
                    .with_label(span, "second mutable borrow", true),
                );
            }
        }
        if let Some(binding) = self.get_binding_mut(name) {
            binding.state = BindingState::MutBorrowed;
        }
    }

    /// Does calling `name` only read its arguments? A program function of the
    /// same name shadows the builtin.
    fn is_borrow_builtin(&self, name: &str) -> bool {
        self.borrow_fns.contains(name) && !self.program_fns.contains(name)
    }

    /// Analyze a function body to determine how each parameter is used.
    /// `param_names` is the list of parameter names, `body` is the function body expressions.
    fn analyze_param_modes(&self, param_names: &[String], body: &[Expr]) -> Vec<ParamMode> {
        let mut modes: Vec<ParamMode> = vec![ParamMode::Borrow; param_names.len()];
        self.classify_seq(body, &Names::new(param_names), &mut modes, true);
        modes
    }

    /// Classify a statement sequence. The last expression inherits the
    /// return position; a `let` shadows a parameter for what follows it.
    fn classify_seq(
        &self,
        body: &[Expr],
        names: &Names,
        modes: &mut [ParamMode],
        in_return_pos: bool,
    ) {
        let mut names = names.clone();
        for (i, expr) in body.iter().enumerate() {
            let last = i + 1 == body.len();
            self.classify_expr(expr, &names, modes, in_return_pos && last);
            if let ExprKind::List(items) = &expr.kind {
                if matches!(items.first().map(|h| &h.kind), Some(ExprKind::Symbol(s)) if s == "let")
                {
                    let is_mut = matches!(items.get(1).map(|m| &m.kind), Some(ExprKind::Symbol(s)) if s == "mut");
                    if let Some(ExprKind::Symbol(bound)) =
                        items.get(if is_mut { 2 } else { 1 }).map(|b| &b.kind)
                    {
                        names.shadow(bound);
                    }
                }
            }
        }
    }

    /// Classify one argument that is consumed with `mode` if it is a bare
    /// parameter; anything else is analyzed as a nested expression.
    fn classify_arg(&self, arg: &Expr, mode: ParamMode, names: &Names, modes: &mut [ParamMode]) {
        if let ExprKind::Symbol(name) = &arg.kind {
            if let Some(idx) = names.slot(name) {
                Self::escalate(&mut modes[idx], mode);
            }
            return;
        }
        self.classify_expr(arg, names, modes, false);
    }

    /// Walk an expression classifying how each parameter is used.
    /// `in_return_pos` is true when this expression is the tail/return position.
    fn classify_expr(
        &self,
        expr: &Expr,
        names: &Names,
        modes: &mut [ParamMode],
        in_return_pos: bool,
    ) {
        match &expr.kind {
            ExprKind::Symbol(_) => {
                if in_return_pos {
                    // A bare symbol in return position means it escapes
                    self.classify_arg(expr, ParamMode::Move, names, modes);
                }
            }
            ExprKind::List(items) if !items.is_empty() => {
                let ExprKind::Symbol(head) = &items[0].kind else {
                    // Head is not a symbol — generic call, treat all args as Move
                    for item in items.iter().skip(1) {
                        self.classify_arg(item, ParamMode::Move, names, modes);
                    }
                    return;
                };
                match head.as_str() {
                    "fn" | "type" | "trait" | "impl" | "sig" | "pub" | "test" | "derive" => {
                        // Don't descend into nested definitions
                    }
                    "let" => {
                        // [let name val] or [let mut name val]: the value
                        // expressions, not the binding name
                        let is_mut = items.len() > 2
                            && matches!(&items[1].kind, ExprKind::Symbol(s) if s == "mut");
                        for item in items.iter().skip(if is_mut { 3 } else { 2 }) {
                            self.classify_expr(item, names, modes, false);
                        }
                    }
                    "if" => {
                        // condition is not in return position
                        if items.len() > 1 {
                            self.classify_expr(&items[1], names, modes, false);
                        }
                        // then and else branches inherit return position
                        for item in items.iter().skip(2) {
                            self.classify_expr(item, names, modes, in_return_pos);
                        }
                    }
                    "do" => self.classify_seq(&items[1..], names, modes, in_return_pos),
                    "match" if items.len() > 1 => {
                        self.classify_match(&items[1], &items[2..], names, modes, in_return_pos)
                    }
                    "loop" => self.classify_loop(items, names, modes, in_return_pos),
                    "recur" => {
                        // Handing a loop variable back to itself changes
                        // nothing. Any other value now goes wherever the
                        // variable goes: assume it escapes.
                        for (i, item) in items[1..].iter().enumerate() {
                            let same = matches!(&item.kind, ExprKind::Symbol(s)
                                if names.slot(s) == Some(names.loop_start + i));
                            if !same {
                                self.classify_arg(item, ParamMode::Move, names, modes);
                            }
                        }
                    }
                    "push!" | "set!" | "put" => {
                        // First arg is mutably borrowed. `put` is the
                        // kernel element write; treating it exactly like
                        // `set!` is what makes a written-to kernel buffer
                        // infer as `:inout` with no annotation.
                        if let Some(target) = items.get(1) {
                            if matches!(target.kind, ExprKind::Symbol(_)) {
                                self.classify_arg(target, ParamMode::MutBorrow, names, modes);
                            }
                        }
                        // Remaining args: analyze normally
                        for item in items.iter().skip(2) {
                            self.classify_expr(item, names, modes, false);
                        }
                    }
                    fname if self.is_borrow_builtin(fname) => {
                        // Bare symbols are just borrowed; still recurse for
                        // nested exprs.
                        for item in items.iter().skip(1) {
                            self.classify_expr(item, names, modes, false);
                        }
                    }
                    fname => {
                        // User-defined or unknown function. A parameter used
                        // as the head shadows any function of that name.
                        let callee_modes = self
                            .fn_param_modes
                            .get(fname)
                            .filter(|_| names.slot(fname).is_none());
                        for (i, item) in items.iter().skip(1).enumerate() {
                            let mode = callee_modes
                                .and_then(|m| m.get(i).copied())
                                .unwrap_or(ParamMode::Move);
                            self.classify_arg(item, mode, names, modes);
                        }
                    }
                }
            }
            ExprKind::Vec(items) | ExprKind::Set(items) | ExprKind::Tuple(items) => {
                // Stored in a data structure → Move
                for item in items {
                    self.classify_arg(item, ParamMode::Move, names, modes);
                }
            }
            ExprKind::Map(pairs) => {
                for (k, v) in pairs {
                    self.classify_arg(k, ParamMode::Move, names, modes);
                    self.classify_arg(v, ParamMode::Move, names, modes);
                }
            }
            _ => {}
        }
    }

    /// A loop variable is analyzed like a parameter of the loop body, and an
    /// initial value is used however the variable it seeds is used.
    fn classify_loop(
        &self,
        items: &[Expr],
        names: &Names,
        modes: &mut [ParamMode],
        in_return_pos: bool,
    ) {
        let bindings = loop_bindings(items.get(1));
        let body = items.get(2..).unwrap_or_default();
        let vars: Vec<String> = bindings
            .iter()
            .step_by(2)
            .map(|v| match &v.kind {
                ExprKind::Symbol(s) => s.clone(),
                _ => String::new(),
            })
            .collect();

        // Outer slots first, then the loop variables that shadow them.
        let outer = names.slots.len();
        let inner = names.enter_loop(vars);
        let mut all = modes.to_vec();
        all.resize(inner.slots.len(), ParamMode::Borrow);
        self.classify_seq(body, &inner, &mut all, in_return_pos);
        modes.copy_from_slice(&all[..outer]);

        for (init, mode) in bindings.iter().skip(1).step_by(2).zip(&all[outer..]) {
            self.classify_arg(init, *mode, names, modes);
        }
    }

    /// Matching reads the scrutinee. Taking a piece out of it is a borrow, as
    /// it is for `nth` and `get`; binding all of it to a variable aliases it,
    /// so it is assumed to escape.
    fn classify_match(
        &self,
        scrutinee: &Expr,
        arms: &[Expr],
        names: &Names,
        modes: &mut [ParamMode],
        in_return_pos: bool,
    ) {
        self.classify_expr(scrutinee, names, modes, false);
        for (pattern, guard, body) in match_arms(arms) {
            let mut vars = Vec::new();
            pattern_vars(pattern, &mut vars);
            if matches!(pattern.kind, ExprKind::Symbol(_)) && !vars.is_empty() {
                self.classify_arg(scrutinee, ParamMode::Move, names, modes);
            }
            let mut names = names.clone();
            for (var, _) in vars {
                names.shadow(var);
            }
            if let Some(guard) = guard {
                self.classify_expr(guard, &names, modes, false);
            }
            self.classify_expr(body, &names, modes, in_return_pos);
        }
    }

    /// Escalate a param mode: Borrow < MutBorrow < Move
    fn escalate(mode: &mut ParamMode, new: ParamMode) {
        let rank = |m: &ParamMode| match m {
            ParamMode::Borrow => 0,
            ParamMode::MutBorrow => 1,
            ParamMode::Move => 2,
        };
        if rank(&new) > rank(mode) {
            *mode = new;
        }
    }

    pub fn check_expr(&mut self, expr: &Expr) {
        match &expr.kind {
            ExprKind::Symbol(name) => {
                self.use_binding(name, expr.span);
            }
            ExprKind::List(items) if !items.is_empty() => {
                self.check_list(items, expr.span);
            }
            ExprKind::Vec(items) | ExprKind::Set(items) | ExprKind::Tuple(items) => {
                for item in items {
                    self.check_expr(item);
                }
            }
            ExprKind::Map(pairs) => {
                for (k, v) in pairs {
                    self.check_expr(k);
                    self.check_expr(v);
                }
            }
            _ => {}
        }
    }

    fn check_list(&mut self, items: &[Expr], _span: Span) {
        if items.is_empty() {
            return;
        }
        let head = &items[0];
        if let ExprKind::Symbol(s) = &head.kind {
            match s.as_str() {
                "fn" if items.len() > 1 && matches!(&items[1].kind, ExprKind::Symbol(_)) => {
                    // Named function: [fn name [params] body...]
                    self.check_defn(&items[1..]);
                    return;
                }
                "let" => {
                    self.check_let(&items[1..]);
                    return;
                }
                "fn" => {
                    self.check_fn_body(&items[1..]);
                    return;
                }
                "if" => {
                    if let Some(cond) = items.get(1) {
                        self.check_expr(cond);
                    }
                    let mut arms = Branches::new(self);
                    for arm in items.iter().skip(2) {
                        arms.arm(self, |c| c.check_expr(arm));
                    }
                    if items.len() == 3 {
                        arms.arm(self, |_| {}); // no else: may be skipped
                    }
                    arms.join(self);
                    return;
                }
                "match" => {
                    self.check_match(&items[1..]);
                    return;
                }
                "loop" => {
                    self.check_loop(&items[1..]);
                    return;
                }
                "recur" => {
                    // Rebinds the loop variables, as `let` would.
                    for item in &items[1..] {
                        self.check_expr(item);
                    }
                    return;
                }
                "do" => {
                    for item in &items[1..] {
                        self.check_expr(item);
                    }
                    return;
                }
                "pipe" | "type" | "test" | "pub" | "trait" | "impl" | "sig" | "derive" => {
                    for item in &items[1..] {
                        self.check_expr(item);
                    }
                    return;
                }
                "push!" | "put" => {
                    // Writes through the first argument, reads the rest — a
                    // mutable borrow, not a move: the caller still owns the
                    // buffer (or vector) afterwards.
                    if items.len() > 1 {
                        if let ExprKind::Symbol(name) = &items[1].kind {
                            self.mut_borrow(name, items[1].span);
                        }
                    }
                    for item in &items[2..] {
                        self.check_expr(item);
                    }
                    return;
                }
                name if self.is_borrow_builtin(name) => {
                    // These builtins only borrow
                    for item in &items[1..] {
                        self.check_expr(item);
                    }
                    return;
                }
                _ => {}
            }
        }

        // Effect operations consume their arguments by default, which is what
        // makes "responding twice with the same value is a compile error" a
        // property of the language rather than a convention.
        //
        // `Place` is the exception, and not by special pleading: placement is
        // defined to read its inputs and write through its outputs, never to
        // take ownership of either. `[Place.run k n x out]` leaves the caller
        // owning both `x` and `out` — indeed `[Place.read out]` afterwards is
        // the entire point, and is how a program gets its results back.
        if let ExprKind::DotAccess(base, _) = &items[0].kind {
            if matches!(&base.kind, ExprKind::Symbol(b) if b == "Place" || b == "Plastic" || b == "Automaton") {
                for item in &items[1..] {
                    self.check_expr(item);
                }
                return;
            }
        }

        // Generic function call — head is borrowed, args use per-param modes if available
        let callee_name = if let ExprKind::Symbol(s) = &items[0].kind {
            Some(s.clone())
        } else {
            None
        };
        // A local binding shadows a function of the same name: what it holds is
        // unknown, so its arguments are assumed consumed.
        let callee_modes = callee_name
            .filter(|n| self.get_binding(n).is_none())
            .and_then(|n| self.fn_param_modes.get(&n).cloned());

        self.check_expr(&items[0]);
        // Arguments are all evaluated before the call consumes any of them, so
        // `[f s [len s]]` reads `s` first. Check compound arguments, then
        // apply the callee's modes to the bare ones.
        for item in &items[1..] {
            if !matches!(item.kind, ExprKind::Symbol(_)) {
                self.check_expr(item);
            }
        }
        for (i, item) in items[1..].iter().enumerate() {
            if let ExprKind::Symbol(ref name) = item.kind {
                let mode = callee_modes
                    .as_ref()
                    .and_then(|m| m.get(i).copied())
                    .unwrap_or(ParamMode::Move);
                match mode {
                    ParamMode::Borrow => {
                        self.use_binding(name, item.span);
                    }
                    ParamMode::MutBorrow => {
                        self.mut_borrow(name, item.span);
                    }
                    ParamMode::Move => {
                        self.move_binding(name, item.span);
                    }
                }
            }
        }
    }

    fn check_match(&mut self, args: &[Expr]) {
        let Some(scrutinee) = args.first() else {
            return;
        };
        self.check_expr(scrutinee);
        let mut arms = Branches::new(self);
        for (pattern, guard, body) in match_arms(&args[1..]) {
            arms.arm(self, |c| {
                let mut vars = Vec::new();
                pattern_vars(pattern, &mut vars);
                for (var, span) in vars {
                    c.define_untracked(var, span);
                }
                if let Some(guard) = guard {
                    c.check_expr(guard);
                }
                c.check_expr(body);
            });
        }
        arms.join(self);
    }

    fn check_loop(&mut self, args: &[Expr]) {
        self.push_scope();
        for pair in loop_bindings(args.first()).chunks(2) {
            if let Some(init) = pair.get(1) {
                self.check_expr(init);
            }
            if let ExprKind::Symbol(var) = &pair[0].kind {
                self.define_untracked(var, pair[0].span);
            }
        }
        for expr in args.iter().skip(1) {
            self.check_expr(expr);
        }
        self.pop_scope();
    }

    /// Bind a pattern or loop variable. It shadows outer names, but its own
    /// moves are not tracked: a pattern variable is a piece borrowed from the
    /// scrutinee, and its type is not always known, so it cannot be told
    /// apart from a Copy value.
    fn define_untracked(&mut self, name: &str, span: Span) {
        self.define(name.to_string(), span, true, false);
    }

    fn check_defn(&mut self, args: &[Expr]) {
        if args.len() < 2 {
            return;
        }
        // Check function body in a new scope
        let mut body_start = 2;
        if body_start < args.len() {
            if matches!(&args[body_start].kind, ExprKind::Set(_) | ExprKind::Map(_)) {
                body_start += 1;
            }
        }

        // Extract function name for param mode registration
        let fn_name = if let ExprKind::Symbol(name) = &args[0].kind {
            Some(name.clone())
        } else {
            None
        };

        // Register params with type-based Copy detection
        if let ExprKind::List(params) = &args[1].kind {
            // Analyze param modes before checking the body
            let param_names: Vec<String> = params
                .iter()
                .filter_map(|p| {
                    if let ExprKind::Symbol(name) = &p.kind {
                        Some(name.clone())
                    } else {
                        None
                    }
                })
                .collect();

            if let Some(ref name) = fn_name {
                // Top-level functions are already solved. A nested one is
                // solved here, on its own.
                if !self.program_fns.contains(name) {
                    self.fn_param_modes.remove(name);
                    let body = args[body_start..].to_vec();
                    self.solve_modes(&[(name.clone(), param_names, body)]);
                }
            }

            // A parameter the analysis just inferred as mutably borrowed IS
            // mutable inside this body — that is what the inference means.
            // Requiring `let mut` on a parameter would be asking the author to
            // restate a conclusion the compiler already reached, and there is
            // nowhere to write it anyway.
            let modes = fn_name
                .as_ref()
                .and_then(|n| self.fn_param_modes.get(n).cloned())
                .unwrap_or_default();

            self.push_scope();
            for (idx, p) in params.iter().enumerate() {
                if let ExprKind::Symbol(name) = &p.kind {
                    let is_copy = self.is_value_copy(p);
                    let is_mut = matches!(modes.get(idx), Some(ParamMode::MutBorrow));
                    self.define(name.clone(), p.span, is_copy, is_mut);
                }
            }
            for expr in &args[body_start..] {
                self.check_expr(expr);
            }
            self.pop_scope();
        }
    }

    fn check_let(&mut self, args: &[Expr]) {
        if args.len() < 2 {
            return;
        }
        let (binding, val_idx, is_mut) = if matches!(&args[0].kind, ExprKind::Symbol(s) if s == "mut")
        {
            if args.len() < 3 {
                return;
            }
            (&args[1], 2, true)
        } else {
            (&args[0], 1, false)
        };

        // Check the value expression first
        if val_idx < args.len() {
            self.check_expr(&args[val_idx]);
        }

        // Register the binding, using type info for Copy detection
        if let ExprKind::Symbol(name) = &binding.kind {
            let is_copy = if val_idx < args.len() {
                self.is_value_copy(&args[val_idx])
            } else {
                false
            };
            self.define(name.clone(), binding.span, is_copy, is_mut);
        }
    }

    fn check_fn_body(&mut self, args: &[Expr]) {
        if args.is_empty() {
            return;
        }
        if let ExprKind::List(params) = &args[0].kind {
            self.push_scope();
            for p in params {
                if let ExprKind::Symbol(name) = &p.kind {
                    let is_copy = self.is_value_copy(p);
                    self.define(name.clone(), p.span, is_copy, false);
                }
            }
            for expr in &args[1..] {
                self.check_expr(expr);
            }
            self.pop_scope();
        }
    }

    pub fn check_program(&mut self, exprs: &[Expr]) -> Vec<LoonDiagnostic> {
        // Solve modes first, so a call's answer depends neither on definition
        // order nor on whether the callee is recursive.
        let defns = Self::collect_fn_defns(exprs);
        self.program_fns = defns.iter().map(|(name, ..)| name.clone()).collect();
        self.solve_modes(&defns);
        for expr in exprs {
            self.check_expr(expr);
        }
        std::mem::take(&mut self.errors)
    }

    /// Per-parameter modes for every named function seen so far.
    pub fn param_modes(&self) -> &HashMap<String, Vec<ParamMode>> {
        &self.fn_param_modes
    }

    /// Infer modes for a set of functions that may call each other.
    ///
    /// Least fixed point: start every parameter at `Borrow` and re-analyze,
    /// only ever escalating, until nothing changes. A parameter that merely
    /// goes round a recursive cycle is therefore read, not consumed, and the
    /// answer does not depend on definition order. Escalation is monotone over
    /// three modes, so this terminates.
    fn solve_modes(&mut self, defns: &[(String, Vec<String>, Vec<Expr>)]) {
        for (name, params, _) in defns {
            let modes = self.fn_param_modes.entry(name.clone()).or_default();
            if modes.len() < params.len() {
                modes.resize(params.len(), ParamMode::Borrow);
            }
        }
        let mut changed = true;
        while changed {
            changed = false;
            for (name, params, body) in defns {
                let found = self.analyze_param_modes(params, body);
                let modes = self.fn_param_modes.get_mut(name).expect("seeded above");
                for (mode, new) in modes.iter_mut().zip(found) {
                    let before = *mode;
                    Self::escalate(mode, new);
                    changed |= *mode != before;
                }
            }
        }
    }

    /// Every `[fn name [params] body...]` in the program, including those
    /// nested inside module-level forms, as (name, param names, body).
    fn collect_fn_defns(exprs: &[Expr]) -> Vec<(String, Vec<String>, Vec<Expr>)> {
        let mut out = Vec::new();
        for expr in exprs {
            Self::collect_fn_defns_into(expr, &mut out);
        }
        out
    }

    fn collect_fn_defns_into(expr: &Expr, out: &mut Vec<(String, Vec<String>, Vec<Expr>)>) {
        let ExprKind::List(items) = &expr.kind else {
            return;
        };
        let Some(head) = items.first() else {
            return;
        };
        if let ExprKind::Symbol(h) = &head.kind {
            if h == "fn" && items.len() >= 3 {
                if let (ExprKind::Symbol(name), ExprKind::List(params)) =
                    (&items[1].kind, &items[2].kind)
                {
                    let param_names: Vec<String> = params
                        .iter()
                        .filter_map(|p| match &p.kind {
                            ExprKind::Symbol(n) => Some(n.clone()),
                            _ => None,
                        })
                        .collect();
                    // Skip an effect-row annotation between params and body,
                    // exactly as `check_defn` does.
                    let mut body_start = 3;
                    if body_start < items.len()
                        && matches!(&items[body_start].kind, ExprKind::Set(_) | ExprKind::Map(_))
                    {
                        body_start += 1;
                    }
                    out.push((name.clone(), param_names, items[body_start..].to_vec()));
                    return;
                }
            }
        }
        // Not a function definition — look inside for nested ones.
        for item in items {
            Self::collect_fn_defns_into(item, out);
        }
    }
}

/// Infer parameter modes for a program without reporting ownership errors.
///
/// The full ownership check runs as a separate frontend pass and its results
/// are thrown away with the checker. The *modes* it computes along the way are
/// useful to the compiler proper — they say, for each parameter, whether a
/// caller's value is read, mutated, or consumed — so this entry point runs the
/// same analysis for its modes alone. Diagnostics are discarded here; the
/// dedicated pass is still what reports them.
pub fn infer_param_modes(exprs: &[Expr]) -> HashMap<String, Vec<ParamMode>> {
    let mut checker = OwnershipChecker::new();
    let _ = checker.check_program(exprs);
    checker.fn_param_modes
}

impl Default for OwnershipChecker<'_> {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::parse;

    fn check(src: &str) -> Vec<LoonDiagnostic> {
        let exprs = parse(src).unwrap();
        let mut checker = OwnershipChecker::new();
        checker.check_program(&exprs)
    }

    fn check_with_types(src: &str) -> Vec<LoonDiagnostic> {
        let exprs = parse(src).unwrap();
        let mut type_checker = crate::check::Checker::new();
        for expr in &exprs {
            type_checker.infer(expr);
        }
        let mut checker =
            OwnershipChecker::with_type_info(&type_checker.type_of, &type_checker.subst);
        checker.check_program(&exprs)
    }

    #[test]
    fn no_error_simple() {
        let errors = check(r#"[let x 42] [println x]"#);
        assert!(errors.is_empty(), "unexpected errors: {:?}", errors);
    }

    #[test]
    fn http_double_send_is_compile_error() {
        // An HTTP response body is MOVED into Http.respond and consumed there;
        // performing the effect a second time with the same value must be a
        // use-after-move error (the "double send is a compile error" property).
        let errors = check(
            "[type Response [Resp Int String]] \
             [effect Http [respond [Response] Unit]] \
             [fn handler [] [let r [Resp 200 \"hi\"]] [Http.respond r] [Http.respond r]]",
        );
        assert!(
            errors.iter().any(|e| e.message().contains("moved")),
            "expected use-after-move, got: {errors:?}"
        );
        // A single send is fine.
        let ok = check(
            "[type Response [Resp Int String]] \
             [effect Http [respond [Response] Unit]] \
             [fn handler [] [let r [Resp 200 \"hi\"]] [Http.respond r]]",
        );
        assert!(ok.is_empty(), "single send should be clean: {ok:?}");
    }

    #[test]
    fn use_after_move() {
        let errors = check(
            r#"
            [fn take [s] s]
            [fn main []
              [let name "alice"]
              [take name]
              [println name]]
        "#,
        );
        // `take` is not in borrow_fns, so `name` gets moved, then used
        assert!(
            errors.iter().any(|e| e.message().contains("moved")),
            "expected use-after-move error, got: {:?}",
            errors
        );
    }

    #[test]
    fn mut_borrow_immutable() {
        let errors = check(
            r#"
            [fn main []
              [let v #[1 2 3]]
              [push! v 4]]
        "#,
        );
        assert!(
            errors.iter().any(|e| e.message().contains("immutable")),
            "expected immutable borrow error, got: {:?}",
            errors
        );
    }

    #[test]
    fn mut_borrow_ok() {
        let errors = check(
            r#"
            [fn main []
              [let mut v #[1 2 3]]
              [push! v 4]]
        "#,
        );
        assert!(errors.is_empty(), "unexpected errors: {:?}", errors);
    }

    #[test]
    fn copy_type_no_move_error() {
        // Int is Copy, so using x after passing to a function should be fine
        let errors = check_with_types(
            r#"
            [fn take [s] s]
            [let x 42]
            [take x]
            [println x]
        "#,
        );
        assert!(
            errors.is_empty(),
            "Int is Copy, should not error: {:?}",
            errors
        );
    }

    #[test]
    fn non_copy_type_move_error() {
        // Vec is not Copy, so using v after passing to a function should error
        let errors = check_with_types(
            r#"
            [fn consume [v] v]
            [let v #[1 2 3]]
            [consume v]
            [println v]
        "#,
        );
        assert!(
            errors.iter().any(|e| e.message().contains("moved")),
            "Vec is not Copy, should error: {:?}",
            errors
        );
    }

    #[test]
    fn param_inference_read_only_no_move() {
        // A function that only reads its param (passes to println) should not move it
        let errors = check(
            r#"
            [fn greet [name] [println name]]
            [let name "alice"]
            [greet name]
            [println name]
        "#,
        );
        assert!(
            errors.is_empty(),
            "read-only param should not move: {:?}",
            errors
        );
    }

    #[test]
    fn param_inference_returned_param_moves() {
        // A function that returns its param should move it
        let errors = check(
            r#"
            [fn identity [x] x]
            [let name "alice"]
            [identity name]
            [println name]
        "#,
        );
        assert!(
            errors.iter().any(|e| e.message().contains("moved")),
            "returned param should move: {:?}",
            errors
        );
    }

    #[test]
    fn param_inference_mixed_params() {
        // One param is read-only, one is returned — only the returned one should move
        let errors = check(
            r#"
            [fn pick_second [a b] [println a] b]
            [let x "hello"]
            [let y "world"]
            [pick_second x y]
            [println x]
        "#,
        );
        // x should NOT be moved (only read via println inside pick_second)
        assert!(
            errors.is_empty(),
            "read-only param x should not move: {:?}",
            errors
        );
    }

    #[test]
    fn param_inference_mixed_params_escaped_is_moved() {
        // The returned param should be moved
        let errors = check(
            r#"
            [fn pick_second [a b] [println a] b]
            [let x "hello"]
            [let y "world"]
            [pick_second x y]
            [println y]
        "#,
        );
        assert!(
            errors.iter().any(|e| e.message().contains("moved")),
            "returned param y should move: {:?}",
            errors
        );
    }

    #[test]
    fn derive_copy_no_move_error() {
        // A type with [derive Copy] should not trigger move errors
        let exprs = parse(
            r#"
            [derive Copy [type Point [Point Int Int]]]
            [fn take [p] p]
            [let p [Point 1 2]]
            [take p]
            [println p]
        "#,
        )
        .unwrap();
        let mut type_checker = crate::check::Checker::new();
        for expr in &exprs {
            type_checker.infer(expr);
        }
        let mut checker =
            OwnershipChecker::with_type_info(&type_checker.type_of, &type_checker.subst)
                .with_derived_copy_types(&type_checker.derived_copy_types);
        let errors = checker.check_program(&exprs);
        assert!(
            errors.is_empty(),
            "derive Copy type should not trigger move error: {:?}",
            errors
        );
    }
}
