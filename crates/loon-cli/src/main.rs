mod json_diag;
mod repl;

use clap::{Parser, Subcommand};
use owo_colors::OwoColorize;
use std::path::PathBuf;

#[derive(Parser)]
#[command(name = "loon", about = "The Loon programming language", version = env!("GIT_VERSION"))]
struct Cli {
    #[command(subcommand)]
    command: Command,
}

#[derive(Subcommand)]
enum Command {
    /// Create a new Loon project
    New { name: String },
    /// Build a Loon file to WASM
    Build {
        file: PathBuf,
        /// Optimize the output
        #[arg(long)]
        release: bool,
    },
    /// Compile a Loon file to a bare-metal boot image (EIR, no host runtime)
    Image {
        file: PathBuf,
        /// Where to write the image (default: <file>.img next to the source)
        #[arg(short, long)]
        out: Option<PathBuf>,
    },
    /// Run a Loon file (interpreter)
    Run {
        file: PathBuf,
        /// Skip the static checker and go straight to the VM. The VM still
        /// fails loudly at runtime; this only drops the up-front pass.
        #[arg(long)]
        unchecked: bool,
        /// Run via WASM compilation + wasmtime instead of interpreter
        #[arg(long)]
        wasm: bool,
        /// Use the legacy tree-walking interpreter instead of the EIR VM
        #[arg(long)]
        legacy: bool,
        /// Compile to native code via Cranelift and run
        #[arg(long)]
        native: bool,
        /// Record every nondeterministic effect result to a trace file
        /// (Loon data format), for `loon replay`
        #[arg(long, value_name = "TRACE")]
        record: Option<PathBuf>,
        /// Where kernels run when nothing handles `Place`: `cpu` (one memory,
        /// no transfers) or `device` (separate memory, transfers accounted)
        #[arg(long, value_name = "MODE", default_value = "cpu")]
        place: String,
        /// Print placement accounting — launches, transfers, bytes — on exit
        #[arg(long)]
        place_stats: bool,
    },
    /// Re-run a program feeding recorded effect results back from a trace
    /// (see `loon run --record`) — same trace, same execution, same crash
    Replay {
        /// Trace file written by `loon run --record`
        trace: PathBuf,
        /// The program to replay
        file: PathBuf,
    },
    /// Start the REPL
    Repl,
    /// Run tests in a file
    Test { file: PathBuf },
    /// Type-check without building
    Check {
        file: PathBuf,
        /// Emit diagnostics as JSON Lines on stdout (machine interface;
        /// see docs/machine-interface.md)
        #[arg(long)]
        json: bool,
    },
    /// Print a compact language card for LLM system prompts
    Card {
        /// Emit the card as structured JSON sections
        #[arg(long)]
        json: bool,
    },
    /// Explain an error code
    Explain { code: String },
    /// Start the LSP server
    Lsp,
    /// Format Loon source files
    Fmt {
        /// Files to format (recursively finds .oo files in directories)
        files: Vec<PathBuf>,
        /// Check formatting without modifying files (exit 1 if unformatted)
        #[arg(long)]
        check: bool,
    },
    /// Pre-render a route to static HTML (for SSR/SSG)
    Render {
        file: PathBuf,
        /// The route path to render (e.g. "/guide/basics")
        #[arg(long)]
        route: String,
    },
    /// Add a dependency to pkg.oo
    Add {
        /// Package source (e.g. github.com/cam/json)
        source: String,
        /// Version constraint (e.g. ^1.2)
        #[arg(short, long)]
        version: Option<String>,
        /// Effects to grant (e.g. Net,IO)
        #[arg(short, long)]
        grant: Option<String>,
    },
    /// Remove a dependency from pkg.oo
    Remove {
        /// Package source to remove
        source: String,
    },
    /// Update dependencies
    Update {
        /// Specific package to update (all if omitted)
        source: Option<String>,
    },
    /// Show why a dependency is included
    Why {
        /// Package source to trace
        source: String,
    },
    /// Audit dependencies for security
    Audit {
        /// Show capability grants for all deps
        #[arg(long)]
        capabilities: bool,
    },
    /// Verify a crash fix against a recorded trace (the fix oracle): replay
    /// the trace and report FIXED (exit 0), REPRODUCED (exit 10), or
    /// DIVERGED (exit 11). With no arguments, verifies package cache
    /// integrity against lockfile hashes.
    /// Check laws in a verify directory: bounded falsification, then the
    /// rewrite kernel on proof objects. Prints a report (JSON with --json).
    Prove {
        /// Verify directory (default: verify/)
        dir: Option<PathBuf>,
        /// Emit a single JSON report
        #[arg(long)]
        json: bool,
        /// Bounded-evaluation input size
        #[arg(long, default_value = "6")]
        bound: usize,
        /// Seed for generated Int inputs
        #[arg(long)]
        seed: Option<u64>,
    },
    Verify {
        /// Trace file written by `loon run --record`
        trace: Option<PathBuf>,
        /// The (fixed) program to check against the trace
        file: Option<PathBuf>,
        /// Emit a single JSON object instead of human-readable output
        #[arg(long)]
        json: bool,
    },
    /// Package for publishing (create tarball + hash)
    Publish,
    /// Manage the package cache
    Cache {
        #[command(subcommand)]
        action: CacheAction,
    },
    /// Search for packages
    Search {
        /// Search query
        query: String,
    },
    /// Initialize pkg.oo in the current directory
    Init,
}

#[derive(Subcommand)]
enum CacheAction {
    /// Remove unused cached packages
    Clean,
    /// Pre-download all dependencies for offline work
    Warm,
}

fn main() {
    let cli = Cli::parse();
    match cli.command {
        Command::Run {
            ref file,
            unchecked,
            wasm,
            legacy,
            native,
            ref record,
            ref place,
            place_stats,
        } => {
            let place_mode = match loon_lang::eir::place::Mode::parse(place) {
                Some(m) => m,
                None => {
                    eprintln!(
                        "{}: unknown placement mode '{place}' — expected 'cpu' or 'device'",
                        "error".red().bold()
                    );
                    std::process::exit(1);
                }
            };
            if (place_mode != loon_lang::eir::place::Mode::Cpu || place_stats)
                && (wasm || legacy || native)
            {
                eprintln!(
                    "{}: --place/--place-stats require the default EIR VM backend \
                     (drop --wasm/--legacy/--native)",
                    "error".red().bold()
                );
                std::process::exit(1);
            }
            if record.is_some() && (wasm || legacy || native) {
                eprintln!(
                    "{}: --record requires the default EIR VM backend \
                     (drop --wasm/--legacy/--native)",
                    "error".red().bold()
                );
                std::process::exit(1);
            }
            if native {
                run_file_native(file);
            } else if wasm {
                run_file_wasm(file);
            } else if legacy {
                run_file_legacy(file);
            } else {
                run_file(file, record.as_deref(), unchecked, place_mode, place_stats);
            }
        }
        Command::Replay {
            ref trace,
            ref file,
        } => replay_file(trace, file),
        Command::Check { ref file, json } => check_file(file, json),
        Command::Card { json } => print_card(json),
        Command::Build { ref file, release } => build_file(file, release),
        Command::Image { ref file, ref out } => build_image(file, out.as_deref()),
        Command::Repl => repl::run_repl(),
        Command::New { ref name } => new_project(name),
        Command::Test { ref file } => test_file(file),
        Command::Explain { ref code } => explain_error(code),
        Command::Lsp => start_lsp(),
        Command::Fmt {
            ref files, check, ..
        } => fmt_files(files, check),
        Command::Render {
            ref file,
            ref route,
        } => render_route(file, route),
        Command::Add {
            ref source,
            ref version,
            ref grant,
        } => pkg_add(source, version.as_deref(), grant.as_deref()),
        Command::Remove { ref source } => pkg_remove(source),
        Command::Update { ref source } => pkg_update(source.as_deref()),
        Command::Why { ref source } => pkg_why(source),
        Command::Audit { capabilities } => pkg_audit(capabilities),
        Command::Prove {
            ref dir,
            json,
            bound,
            seed,
        } => prove_dir(dir.as_deref(), json, bound, seed),
        Command::Verify {
            ref trace,
            ref file,
            json,
        } => match (trace, file) {
            (Some(trace), Some(file)) => verify_fix(trace, file, json),
            (None, None) if !json => pkg_verify(),
            _ => {
                eprintln!(
                    "{}: usage: loon verify <trace.oo> <program.oo> [--json] \
                     (or `loon verify` with no arguments for cache integrity)",
                    "error".red().bold()
                );
                std::process::exit(1);
            }
        },
        Command::Publish => pkg_publish(),
        Command::Cache { ref action } => match action {
            CacheAction::Clean => pkg_cache_clean(),
            CacheAction::Warm => pkg_cache_warm(),
        },
        Command::Search { ref query } => pkg_search(query),
        Command::Init => pkg_init(),
    }
}

fn start_lsp() {
    let rt = tokio::runtime::Runtime::new().unwrap();
    rt.block_on(loon_lsp::run_stdio());
}

/// Run the checker before executing, rendering diagnostics exactly like
/// `loon check`. Hard errors abort with a non-zero exit; warnings print to
/// stderr but do not block execution. Parse errors are left for the backend,
/// which reports them with its own span handling.
fn precheck_source(path: &std::path::Path, source: &str) {
    let exprs = match loon_lang::parser::parse(source) {
        Ok(exprs) => exprs,
        Err(_) => return,
    };
    let filename = path.to_string_lossy().to_string();
    let base_dir = path.parent().unwrap_or(std::path::Path::new("."));
    let mut checker = loon_lang::check::Checker::with_base_dir(base_dir);
    let mut errors = checker.check_program(&exprs);
    if errors.iter().all(|e| e.code.is_warning()) {
        use loon_lang::check::ownership::OwnershipChecker;
        let mut own = OwnershipChecker::with_type_info(&checker.type_of, &checker.subst)
            .with_derived_copy_types(&checker.derived_copy_types);
        errors.extend(own.check_program(&checker.expanded_program));
    }
    for err in &errors {
        loon_lang::errors::report_diagnostic(&filename, source, err);
    }
    if errors.iter().any(|e| !e.code.is_warning()) {
        std::process::exit(1);
    }
}

fn run_file(
    path: &PathBuf,
    record: Option<&std::path::Path>,
    unchecked: bool,
    place_mode: loon_lang::eir::place::Mode,
    show_place_stats: bool,
) {
    let source = match std::fs::read_to_string(path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("{} reading {}: {e}", "error".red().bold(), path.display());
            std::process::exit(1);
        }
    };

    if !unchecked {
        precheck_source(path, &source);
    }
    let base_dir = path.parent().unwrap_or_else(|| std::path::Path::new("."));
    let result = match record {
        Some(trace_path) => {
            // Creating the recorder truncates the trace file, and traces use
            // the same .oo extension as programs — refuse to clobber the
            // program with its own trace on a tab-completion slip.
            let clobbers_program = trace_path == path.as_path()
                || matches!(
                    (std::fs::canonicalize(path), std::fs::canonicalize(trace_path)),
                    (Ok(a), Ok(b)) if a == b
                );
            if clobbers_program {
                eprintln!(
                    "{}: --record would overwrite the program {} with its trace; \
                     choose a different trace path (e.g. trace.oo)",
                    "error".red().bold(),
                    path.display()
                );
                std::process::exit(1);
            }
            // The same slip can point --record at any other source file — a
            // module the program loads, a manifest, another program. Refuse
            // to truncate an existing file unless it looks like a trace
            // (finalized vector `#[…]`, line-delimited `{:effect …}` entries,
            // or empty). Re-recording over an old trace stays a one-liner.
            match std::fs::read_to_string(trace_path) {
                Ok(existing) => {
                    let head = existing.trim_start();
                    let looks_like_trace =
                        head.is_empty() || head.starts_with("#[") || head.starts_with("{:effect");
                    if !looks_like_trace {
                        eprintln!(
                            "{}: --record would overwrite {} which does not look like a \
                             trace; choose a different trace path or delete the file first",
                            "error".red().bold(),
                            trace_path.display()
                        );
                        std::process::exit(1);
                    }
                }
                Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
                Err(e) => {
                    // Exists but unreadable (binary, directory, permissions):
                    // definitely not a trace we wrote.
                    eprintln!(
                        "{}: --record would overwrite {} which cannot be read as a \
                         trace ({e}); choose a different trace path",
                        "error".red().bold(),
                        trace_path.display()
                    );
                    std::process::exit(1);
                }
            }
            let recorder = match loon_lang::eir::replay::TraceRecorder::create(trace_path) {
                Ok(r) => r,
                Err(e) => {
                    eprintln!(
                        "{} creating trace {}: {e}",
                        "error".red().bold(),
                        trace_path.display()
                    );
                    std::process::exit(1);
                }
            };
            let r = loon_lang::eir::vm::eval_eir_recorded(&source, base_dir, recorder);
            // Record the run's outcome (crash class + step count) at the end
            // of the trace so `loon verify` has ground truth to compare a
            // fixed program against. Best-effort: a failure here degrades
            // verify, it does not fail the run.
            let steps = std::fs::read_to_string(trace_path)
                .ok()
                .and_then(|src| loon_lang::eir::replay::parse_trace(&src).ok())
                .map(|entries| loon_lang::eir::replay::nondet_count(&entries));
            let outcome = match &r {
                Ok(_) => loon_lang::eir::replay::TraceOutcome {
                    status: "ok".to_string(),
                    error_class: None,
                    error: None,
                    steps,
                },
                Err(e) => loon_lang::eir::replay::TraceOutcome {
                    status: "crash".to_string(),
                    error_class: Some(e.kind.class().to_string()),
                    error: Some(e.to_string()),
                    steps,
                },
            };
            if let Err(e) = loon_lang::eir::replay::append_outcome(trace_path, &outcome) {
                eprintln!(
                    "{} recording outcome in trace {}: {e}",
                    "warning".yellow().bold(),
                    trace_path.display()
                );
            }
            // Entries were flushed line-by-line during the run (so a crash
            // still leaves a loadable trace); fold them into a single Loon
            // vector now that the run is over — whether it succeeded or not.
            if let Err(e) = loon_lang::eir::replay::finalize_trace_file(trace_path) {
                eprintln!(
                    "{} finalizing trace {}: {e}",
                    "warning".yellow().bold(),
                    trace_path.display()
                );
            }
            r
        }
        None if place_mode != loon_lang::eir::place::Mode::Cpu || show_place_stats => {
            match loon_lang::eir::vm::eval_eir_placed(&source, base_dir, place_mode) {
                Ok((r, stats)) => {
                    if show_place_stats {
                        print!("{}", stats.table());
                    }
                    Ok(r)
                }
                Err(e) => Err(e),
            }
        }
        None => loon_lang::eir::vm::eval_eir_with_base_dir(&source, base_dir),
    };
    match result {
        Ok(_result) => {}
        Err(e) => {
            let filename = path.display().to_string();
            if let Some(span) = e.span {
                loon_lang::errors::report_error(&filename, &source, &e.to_string(), span);
            } else {
                eprintln!("{}: {e}", "error".red().bold());
            }
            if let Some(trace_path) = record {
                eprintln!(
                    "{} crash trace saved to {} — reproduce it with: loon replay {} {}\n\
                     {} after fixing, prove the crash is gone with: loon verify {} {}",
                    "note:".bold(),
                    trace_path.display(),
                    trace_path.display(),
                    path.display(),
                    "note:".bold(),
                    trace_path.display(),
                    path.display()
                );
            }
            std::process::exit(1);
        }
    }
}

/// `loon replay <trace> <program>`: re-run a program feeding recorded effect
/// results back in order. Deterministic by construction — including
/// reproducing the crash the trace was recorded from.
fn replay_file(trace_path: &PathBuf, path: &PathBuf) {
    let trace_src = match std::fs::read_to_string(trace_path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!(
                "{} reading trace {}: {e}",
                "error".red().bold(),
                trace_path.display()
            );
            std::process::exit(1);
        }
    };
    let entries = match loon_lang::eir::replay::parse_trace(&trace_src) {
        Ok(entries) => entries,
        Err(e) => {
            eprintln!(
                "{} in trace {}: {e}",
                "error".red().bold(),
                trace_path.display()
            );
            std::process::exit(1);
        }
    };

    let source = match std::fs::read_to_string(path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("{} reading {}: {e}", "error".red().bold(), path.display());
            std::process::exit(1);
        }
    };

    let base_dir = path.parent().unwrap_or_else(|| std::path::Path::new("."));
    match loon_lang::eir::vm::eval_eir_replayed(&source, base_dir, entries) {
        Ok((_result, remaining)) => {
            if remaining > 0 {
                eprintln!(
                    "{} program finished with {remaining} unused trace entr{} — \
                     the program (or its inputs) likely changed since the trace was recorded",
                    "warning".yellow().bold(),
                    if remaining == 1 { "y" } else { "ies" }
                );
            }
        }
        Err(e) => {
            let filename = path.display().to_string();
            let diverged = matches!(e.kind, loon_lang::eir::vm::VmErrorKind::ReplayDivergence(_));
            if let Some(span) = e.span {
                loon_lang::errors::report_error(&filename, &source, &e.to_string(), span);
            } else {
                eprintln!("{}: {e}", "error".red().bold());
            }
            if diverged {
                eprintln!(
                    "{} the program and the trace no longer agree; re-record with: \
                     loon run --record {} {}",
                    "fix:".bold(),
                    trace_path.display(),
                    path.display()
                );
            }
            std::process::exit(1);
        }
    }
}

/// `loon verify <trace> <program>` — the fix oracle. Replays the trace
/// against the program and classifies the outcome:
///
/// - FIXED (exit 0): the program consumed the trace compatibly and the
///   recorded crash did not reproduce.
/// - REPRODUCED (exit 10): same error class at the same step as the
///   recording — the bug still exists.
/// - DIVERGED (exit 11): the program requested a different op (or args)
///   than the trace before reaching the crash point — the change altered
///   behavior beyond the bug.
///
/// Traces recorded by older versions carry no `{:outcome …}` ground truth;
/// verify then degrades to COMPLETED (exit 0) / CRASHED (exit 10) /
/// DIVERGED (exit 11) and says which guarantee it cannot make.
fn verify_fix(trace_path: &PathBuf, path: &PathBuf, json: bool) {
    use loon_lang::eir::replay::{nondet_count, parse_trace_full, TraceOutcome};
    use loon_lang::eir::vm::VmErrorKind;

    let trace_src = match std::fs::read_to_string(trace_path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!(
                "{} reading trace {}: {e}",
                "error".red().bold(),
                trace_path.display()
            );
            std::process::exit(1);
        }
    };
    let (entries, recorded): (_, Option<TraceOutcome>) = match parse_trace_full(&trace_src) {
        Ok(parsed) => parsed,
        Err(e) => {
            eprintln!(
                "{} in trace {}: {e}",
                "error".red().bold(),
                trace_path.display()
            );
            std::process::exit(1);
        }
    };
    let source = match std::fs::read_to_string(path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("{} reading {}: {e}", "error".red().bold(), path.display());
            std::process::exit(1);
        }
    };

    let total = nondet_count(&entries);
    let base_dir = path.parent().unwrap_or_else(|| std::path::Path::new("."));
    let (result, consumed) = loon_lang::eir::vm::eval_eir_verified(&source, base_dir, entries);

    // A program that does not even parse is a bad input, not a verdict.
    if let Err(e) = &result {
        if e.context
            .as_deref()
            .is_some_and(|c| c.starts_with("parse error"))
        {
            eprintln!(
                "{} in {}: {}",
                "error".red().bold(),
                path.display(),
                e.context.as_deref().unwrap_or("parse error")
            );
            std::process::exit(1);
        }
    }

    // Classify. `step` is the nondeterministic-op index most relevant to the
    // verdict (crash step or divergence trace index).
    let rec_crash = recorded.as_ref().filter(|o| o.is_crash());
    let rec_ok = recorded.as_ref().filter(|o| !o.is_crash());
    let rec_class = rec_crash.and_then(|o| o.error_class.as_deref());
    let rec_steps = recorded.as_ref().and_then(|o| o.steps);
    let (verdict, exit_code, step, detail): (&str, i32, Option<usize>, String) = match &result {
        Ok(_) => {
            if let Some(o) = rec_crash {
                (
                    "fixed",
                    0,
                    o.steps,
                    format!(
                        "program completed without the recorded crash ({} at step {}); \
                         consumed {consumed}/{total} recorded ops",
                        o.error_class.as_deref().unwrap_or("unknown"),
                        o.steps.map_or("?".to_string(), |s| s.to_string()),
                    ),
                )
            } else if rec_ok.is_some() {
                (
                    "fixed",
                    0,
                    None,
                    format!(
                        "program completed; the recorded run also completed \
                         (consumed {consumed}/{total} recorded ops)"
                    ),
                )
            } else {
                (
                    "completed",
                    0,
                    None,
                    format!(
                        "program completed, consuming {consumed}/{total} recorded ops \
                         compatibly; the trace has no recorded outcome, so verify cannot \
                         confirm the recording crashed — re-record with a current loon \
                         for a FIXED/REPRODUCED verdict"
                    ),
                )
            }
        }
        Err(e) => match &e.kind {
            VmErrorKind::ReplayDivergence(d) if d.exhausted => {
                if rec_crash.is_some() {
                    (
                        "fixed",
                        0,
                        Some(consumed),
                        format!(
                            "program consumed the entire trace ({consumed}/{total} ops) \
                             without reproducing the recorded crash, then continued past \
                             the end of the recording ({}); behavior beyond the recorded \
                             history is not verified",
                            d.message
                        ),
                    )
                } else if rec_ok.is_some() {
                    (
                        "diverged",
                        11,
                        Some(d.step),
                        format!(
                            "the recorded run completed after {total} ops but the program \
                             requested more: {}",
                            d.message
                        ),
                    )
                } else {
                    (
                        "diverged",
                        11,
                        Some(d.step),
                        format!(
                            "{}; the trace has no recorded outcome, so verify cannot tell \
                             a fix continuing past the crash point from a behavior change — \
                             re-record with a current loon",
                            d.message
                        ),
                    )
                }
            }
            VmErrorKind::ReplayDivergence(d) => (
                "diverged",
                11,
                Some(d.step),
                format!(
                    "the program diverged from the trace before the crash point: {}",
                    d.message
                ),
            ),
            kind => {
                let class = kind.class();
                if recorded.is_none() {
                    (
                        "crashed",
                        10,
                        Some(consumed),
                        format!(
                            "program crashed at step {consumed} ({class}: {e}); the trace \
                             has no recorded outcome, so verify cannot confirm this is the \
                             same crash the recording died of — re-record with a current loon"
                        ),
                    )
                } else if rec_ok.is_some() {
                    (
                        "diverged",
                        11,
                        Some(consumed),
                        format!(
                            "the recorded run completed but the program crashed at step \
                             {consumed} ({class}: {e})"
                        ),
                    )
                } else if rec_class == Some(class) && rec_steps == Some(consumed) {
                    (
                        "reproduced",
                        10,
                        Some(consumed),
                        format!(
                            "the recorded crash still happens: {class} at step {consumed} \
                             ({e}); recorded error was: {}",
                            rec_crash
                                .and_then(|o| o.error.as_deref())
                                .unwrap_or("<unrecorded>")
                        ),
                    )
                } else {
                    (
                        "diverged",
                        11,
                        Some(consumed),
                        format!(
                            "the program crashed differently: {class} at step {consumed} \
                             ({e}); the recording crashed with {} at step {}",
                            rec_class.unwrap_or("unknown"),
                            rec_steps.map_or("?".to_string(), |s| s.to_string()),
                        ),
                    )
                }
            }
        },
    };

    if json {
        let recorded_json = recorded.as_ref().map(|o| {
            serde_json::json!({
                "status": o.status,
                "error_class": o.error_class,
                "error": o.error,
                "steps": o.steps,
            })
        });
        let obj = serde_json::json!({
            "verdict": verdict,
            "exit_code": exit_code,
            "step": step,
            "detail": detail,
            "trace_ops_consumed": consumed,
            "trace_ops_total": total,
            "recorded_outcome": recorded_json,
        });
        println!("{obj}");
    } else {
        let label = verdict.to_uppercase();
        let label = match verdict {
            "fixed" | "completed" => label.green().bold().to_string(),
            "reproduced" | "crashed" => label.red().bold().to_string(),
            _ => label.yellow().bold().to_string(),
        };
        println!("{label} — {detail}");
    }
    std::process::exit(exit_code);
}

fn run_file_native(path: &PathBuf) {
    let source = match std::fs::read_to_string(path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("{} reading {}: {e}", "error".red().bold(), path.display());
            std::process::exit(1);
        }
    };

    precheck_source(path, &source);
    match loon_lang::eir::native::eval_native(&source) {
        Ok(_result) => {}
        Err(e) => {
            eprintln!("{}: {e}", "error".red().bold());
            std::process::exit(1);
        }
    }
}

fn run_file_legacy(path: &PathBuf) {
    eprintln!(
        "{}: --legacy runs the tree-walking interpreter, which diverges from \
         the EIR VM on nested handlers, effect forwarding, and abort, and is \
         slated for removal. Run without --legacy to use the reference backend.",
        "warning".yellow().bold()
    );
    let source = match std::fs::read_to_string(path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("{} reading {}: {e}", "error".red().bold(), path.display());
            std::process::exit(1);
        }
    };

    let filename = path.to_string_lossy().to_string();
    let base_dir = path.parent().unwrap_or(std::path::Path::new("."));
    match loon_lang::parser::parse(&source) {
        Ok(exprs) => match loon_lang::interp::eval_program_with_base_dir(&exprs, Some(base_dir)) {
            Ok(_) => {}
            Err(e) => {
                eprintln!("{}: {e}", "error".red().bold());
                std::process::exit(1);
            }
        },
        Err(e) => {
            loon_lang::errors::report_error(&filename, &source, &e.message, e.span);
            std::process::exit(1);
        }
    }
}

fn run_file_wasm(path: &PathBuf) {
    let source = match std::fs::read_to_string(path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("{} reading {}: {e}", "error".red().bold(), path.display());
            std::process::exit(1);
        }
    };

    precheck_source(path, &source);
    let filename = path.to_string_lossy().to_string();
    let exprs = match loon_lang::parser::parse(&source) {
        Ok(exprs) => exprs,
        Err(e) => {
            loon_lang::errors::report_error(&filename, &source, &e.message, e.span);
            std::process::exit(1);
        }
    };

    let wasm_bytes = match loon_lang::codegen::compile(&exprs) {
        Ok(w) => w,
        Err(e) => {
            eprintln!("{}: {e}", "codegen error".red().bold());
            std::process::exit(1);
        }
    };

    // Run the module on a thread with a large stack. Most deep recursion is
    // proper-tail-call optimized (O(1) stack), but a few patterns — e.g. a
    // deeply recursive `try` whose handler recurses — still grow the native
    // stack; a generous stack keeps them from overflowing.
    let run = move || run_wasm_module(wasm_bytes);
    let handle = std::thread::Builder::new()
        .stack_size(1024 * 1024 * 1024)
        .spawn(run)
        .expect("spawn wasm execution thread");
    handle.join().expect("wasm execution thread panicked");
}

fn run_wasm_module(wasm_bytes: Vec<u8>) {
    // Enable the WebAssembly tail-call proposal so the codegen's `return_call`
    // instructions (proper tail calls for named/mutual recursion) run in O(1)
    // stack. Raise the wasm stack limit to match the large native stack above.
    let mut config = wasmtime::Config::new();
    config.wasm_tail_call(true);
    config.max_wasm_stack(900 * 1024 * 1024);
    let engine = wasmtime::Engine::new(&config).unwrap_or_else(|e| {
        eprintln!("{}: {e}", "wasmtime error".red().bold());
        std::process::exit(1);
    });
    let module = match wasmtime::Module::new(&engine, &wasm_bytes) {
        Ok(m) => m,
        Err(e) => {
            eprintln!("{}: {e}", "wasmtime error".red().bold());
            std::process::exit(1);
        }
    };

    let mut linker = wasmtime::Linker::new(&engine);
    // Host formatter for floats: the wasm value model is untagged i64, so floats
    // arrive as their bit pattern; format with the same Display as the VM and
    // write a line to stdout.
    linker
        .func_wrap(
            "loon:rt",
            "print-f64",
            |_caller: wasmtime::Caller<'_, WasiCtx>, bits: i64| -> i64 {
                use std::io::Write;
                let v = f64::from_bits(bits as u64);
                let mut out = std::io::stdout().lock();
                let _ = writeln!(out, "{v}");
                let _ = out.flush();
                0
            },
        )
        .unwrap_or_else(|e| {
            eprintln!(
                "{}: failed to link print-f64: {e}",
                "wasmtime error".red().bold()
            );
            std::process::exit(1);
        });
    // Host implementation of the `IO.read-file` effect: read the path string
    // from guest memory, read the file, copy its bytes into the guest heap
    // (bumping the exported `heap_ptr` global), and return a packed
    // `(ptr << 32) | len` string — the same ABI codegen uses.
    linker
        .func_wrap(
            "loon:effects/io",
            "read-file",
            |mut caller: wasmtime::Caller<'_, WasiCtx>, packed: i64| -> i64 {
                use wasmtime::{Extern, Val};
                let mem = match caller.get_export("memory") {
                    Some(Extern::Memory(m)) => m,
                    _ => return 0,
                };
                let heap = match caller.get_export("heap_ptr") {
                    Some(Extern::Global(g)) => g,
                    _ => return 0,
                };
                let ptr = ((packed >> 32) & 0xffff_ffff) as usize;
                let len = (packed & 0xffff_ffff) as usize;
                let path = {
                    let data = mem.data(&caller);
                    match data
                        .get(ptr..ptr + len)
                        .and_then(|b| std::str::from_utf8(b).ok())
                    {
                        Some(s) => s.to_string(),
                        None => return 0,
                    }
                };
                let content = std::fs::read_to_string(&path).unwrap_or_default();
                let bytes = content.into_bytes();
                let cur = match heap.get(&mut caller) {
                    Val::I32(v) => v as usize,
                    _ => return 0,
                };
                let end = cur + bytes.len();
                if mem.data(&caller).len() < end {
                    return 0; // out of heap headroom
                }
                mem.data_mut(&mut caller)[cur..end].copy_from_slice(&bytes);
                if heap.set(&mut caller, Val::I32(end as i32)).is_err() {
                    return 0;
                }
                ((cur as i64) << 32) | (bytes.len() as i64)
            },
        )
        .unwrap_or_else(|e| {
            eprintln!(
                "{}: failed to link IO.read-file: {e}",
                "wasmtime error".red().bold()
            );
            std::process::exit(1);
        });
    wasmtime_wasi::preview1::add_to_linker_sync(&mut linker, |s: &mut WasiCtx| s).unwrap_or_else(
        |e| {
            eprintln!(
                "{}: failed to link WASI: {e}",
                "wasmtime error".red().bold()
            );
            std::process::exit(1);
        },
    );

    let wasi = wasmtime_wasi::WasiCtxBuilder::new()
        .inherit_stdio()
        .inherit_env()
        .build_p1();

    let mut store = wasmtime::Store::new(&engine, wasi);

    // Effect operations emit an import for their no-handler default path. Ops
    // handled by a tail-resumptive `handle` never take that path at runtime, but
    // the import is still declared, and user-defined effects have no host
    // implementation. Define any such leftover imports as traps so the module
    // instantiates; a trap only fires if an unhandled effect is actually
    // performed.
    if let Err(e) = linker.define_unknown_imports_as_traps(&module) {
        eprintln!("{}: {e}", "wasmtime error".red().bold());
        std::process::exit(1);
    }

    let instance = match linker.instantiate(&mut store, &module) {
        Ok(i) => i,
        Err(e) => {
            eprintln!("{}: {e}", "wasmtime error".red().bold());
            std::process::exit(1);
        }
    };

    // Try _start (WASI command), then fall back to main
    if let Ok(start) = instance.get_typed_func::<(), ()>(&mut store, "_start") {
        if let Err(e) = start.call(&mut store, ()) {
            eprintln!("{}: {e}", "runtime error".red().bold());
            std::process::exit(1);
        }
    } else if let Ok(main_fn) = instance.get_typed_func::<(), ()>(&mut store, "main") {
        if let Err(e) = main_fn.call(&mut store, ()) {
            eprintln!("{}: {e}", "runtime error".red().bold());
            std::process::exit(1);
        }
    } else {
        eprintln!("{}: no _start or main export found", "error".red().bold());
        std::process::exit(1);
    }
}

type WasiCtx = wasmtime_wasi::preview1::WasiP1Ctx;

fn check_file(path: &PathBuf, json: bool) {
    let source = match std::fs::read_to_string(path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("{} reading {}: {e}", "error".red().bold(), path.display());
            std::process::exit(1);
        }
    };

    let filename = path.to_string_lossy().to_string();
    match loon_lang::parser::parse(&source) {
        Ok(exprs) => {
            let base_dir = path.parent().unwrap_or(std::path::Path::new("."));
            let mut checker = loon_lang::check::Checker::with_base_dir(base_dir);
            let mut errors = checker.check_program(&exprs);
            // Ownership check runs after type checking, on the expanded
            // program, using the inferred types so Copy types are recognized.
            if errors.iter().all(|e| e.code.is_warning()) {
                use loon_lang::check::ownership::OwnershipChecker;
                let mut own = OwnershipChecker::with_type_info(&checker.type_of, &checker.subst)
                    .with_derived_copy_types(&checker.derived_copy_types);
                errors.extend(own.check_program(&checker.expanded_program));
            }
            if json {
                // Machine interface: pure JSONL on stdout, exit codes
                // unchanged (non-empty diagnostics → exit 1, as before).
                json_diag::emit_report(&filename, &source, &errors);
                if !errors.is_empty() {
                    std::process::exit(1);
                }
            } else if errors.is_empty() {
                println!("{}", "OK — no type errors".green().bold());
            } else {
                for err in &errors {
                    loon_lang::errors::report_diagnostic(&filename, &source, err);
                }
                // Warnings (E0209, W0100, ...) are advisory: report them but
                // only a true error fails the check.
                if errors.iter().any(|e| !e.code.is_warning()) {
                    std::process::exit(1);
                }
                println!("{}", "OK — warnings only".yellow().bold());
            }
        }
        Err(e) => {
            if json {
                let diag: loon_lang::errors::LoonDiagnostic = e.into();
                json_diag::emit_report(&filename, &source, std::slice::from_ref(&diag));
            } else {
                loon_lang::errors::report_error(&filename, &source, &e.message, e.span);
            }
            std::process::exit(1);
        }
    }
}

/// `loon card`: print the compact language card for LLM system prompts.
/// Content lives in card.md (versioned with the compiler); `--json` emits
/// {"schema_version", "loon_version", "card"} plus per-section entries.
fn print_card(json: bool) {
    const CARD: &str = include_str!("card.md");
    let version = env!("GIT_VERSION");
    let mut card = CARD.replace("{{VERSION}}", version);

    // Builtins section is generated from the shared registry so the card
    // can never drift from what the checker/interp/VM actually implement.
    card.push_str("\n## Builtins\n\n");
    for b in loon_lang::builtins::BUILTINS {
        card.push_str(&format!("`{}` : {} — {}\n", b.name, b.sig, b.doc));
    }
    if json {
        // Split on `## ` headings into structured sections.
        let mut sections = Vec::new();
        for chunk in card.split("\n## ") {
            let (title, body) = match chunk.split_once('\n') {
                Some((t, b)) => (t.trim_start_matches("# ").trim(), b.trim()),
                None => (chunk.trim(), ""),
            };
            sections.push(serde_json::json!({ "title": title, "body": body }));
        }
        let out = serde_json::json!({
            "schema_version": json_diag::SCHEMA_VERSION,
            "loon_version": version,
            "sections": sections,
        });
        println!("{out}");
    } else {
        println!("{card}");
    }
}

/// Compile to a boot image: EIR with the frontend stripped off.
///
/// The unikernel cannot parse or check, so everything that can fail statically
/// has to fail here instead.
fn build_image(path: &PathBuf, out: Option<&std::path::Path>) {
    let source = match std::fs::read_to_string(path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("{} reading {}: {e}", "error".red().bold(), path.display());
            std::process::exit(1);
        }
    };

    precheck_source(path, &source);

    let exprs = match loon_lang::parser::parse(&source) {
        Ok(exprs) => exprs,
        Err(e) => {
            eprintln!("{}: parse error: {}", "error".red().bold(), e.message);
            std::process::exit(1);
        }
    };
    let base_dir = path.parent().unwrap_or_else(|| std::path::Path::new("."));
    let mut checker = loon_lang::check::Checker::with_base_dir(base_dir);
    checker.check_program(&exprs);
    let module = loon_lang::eir::lower::lower(&checker);
    let image = loon_lang::eir::image::encode(&module);

    let out_path = match out {
        Some(p) => p.to_path_buf(),
        None => path.with_extension("img"),
    };
    if let Some(dir) = out_path.parent() {
        let _ = std::fs::create_dir_all(dir);
    }
    if let Err(e) = std::fs::write(&out_path, &image) {
        eprintln!(
            "{} writing {}: {e}",
            "error".red().bold(),
            out_path.display()
        );
        std::process::exit(1);
    }
    println!(
        "  {} {} ({} bytes, {} functions, {} strings)",
        "Imaged".green().bold(),
        out_path.display(),
        image.len(),
        module.funcs.len(),
        module.strings.len(),
    );
}

fn build_file(path: &PathBuf, release: bool) {
    let source = match std::fs::read_to_string(path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("{} reading {}: {e}", "error".red().bold(), path.display());
            std::process::exit(1);
        }
    };

    let filename = path.to_string_lossy().to_string();
    match loon_lang::parser::parse(&source) {
        Ok(exprs) => match loon_lang::codegen::compile(&exprs) {
            Ok(wasm) => {
                let original_size = wasm.len();
                let output = if release { optimize_wasm(&wasm) } else { wasm };

                let out_dir = path
                    .parent()
                    .unwrap_or(std::path::Path::new("."))
                    .join("target");
                let _ = std::fs::create_dir_all(&out_dir);
                let stem = path.file_stem().unwrap_or_default().to_string_lossy();
                let out_path = out_dir.join(format!("{stem}.wasm"));
                std::fs::write(&out_path, &output).unwrap_or_else(|e| {
                    eprintln!(
                        "{} writing {}: {e}",
                        "error".red().bold(),
                        out_path.display()
                    );
                    std::process::exit(1);
                });

                if release {
                    let saved = original_size.saturating_sub(output.len());
                    let pct = if original_size > 0 {
                        (saved as f64 / original_size as f64) * 100.0
                    } else {
                        0.0
                    };
                    println!(
                        "  {} {} ({} bytes, optimized from {} bytes, -{:.1}%)",
                        "Compiled".green().bold(),
                        out_path.display(),
                        output.len(),
                        original_size,
                        pct,
                    );
                } else {
                    println!(
                        "  {} {} ({} bytes)",
                        "Compiled".green().bold(),
                        out_path.display(),
                        output.len()
                    );
                }
            }
            Err(e) => {
                eprintln!("{}: {e}", "codegen error".red().bold());
                std::process::exit(1);
            }
        },
        Err(e) => {
            loon_lang::errors::report_error(&filename, &source, &e.message, e.span);
            std::process::exit(1);
        }
    }
}

/// Basic WASM optimization: strip the custom name section.
/// A more thorough pass would do dead-code elimination by walking exports,
/// but parsing the full WASM function/code sections is non-trivial without
/// a dedicated library. Stripping name sections is simple and effective.
fn optimize_wasm(wasm: &[u8]) -> Vec<u8> {
    // WASM binary format: 8-byte header (magic + version), then sections.
    // Each section: 1 byte id, LEB128 size, payload.
    // Custom sections have id 0. The name section is a custom section
    // whose payload starts with the name "name".
    if wasm.len() < 8 {
        return wasm.to_vec();
    }

    let mut out = Vec::with_capacity(wasm.len());
    out.extend_from_slice(&wasm[..8]); // magic + version

    let mut pos = 8;
    while pos < wasm.len() {
        if pos >= wasm.len() {
            break;
        }
        let section_id = wasm[pos];
        pos += 1;

        // Read LEB128 size
        let (size, bytes_read) = read_leb128(&wasm[pos..]);
        let size_start = pos;
        pos += bytes_read;

        let section_end = pos + size as usize;
        if section_end > wasm.len() {
            // Malformed, just copy the rest
            out.push(section_id);
            out.extend_from_slice(&wasm[size_start..]);
            break;
        }

        if section_id == 0 {
            // Custom section - check if it's the "name" section
            let payload = &wasm[pos..section_end];
            if is_name_section(payload) {
                // Skip this section entirely
                pos = section_end;
                continue;
            }
        }

        // Copy this section as-is
        out.push(section_id);
        out.extend_from_slice(&wasm[size_start..section_end]);
        pos = section_end;
    }

    out
}

fn read_leb128(bytes: &[u8]) -> (u32, usize) {
    let mut result: u32 = 0;
    let mut shift = 0;
    for (i, &byte) in bytes.iter().enumerate() {
        result |= ((byte & 0x7f) as u32) << shift;
        if byte & 0x80 == 0 {
            return (result, i + 1);
        }
        shift += 7;
        if shift >= 35 {
            return (result, i + 1);
        }
    }
    (result, bytes.len())
}

fn is_name_section(payload: &[u8]) -> bool {
    // The custom section payload starts with a name (LEB128 length + UTF-8 bytes).
    if payload.is_empty() {
        return false;
    }
    let (name_len, bytes_read) = read_leb128(payload);
    let name_start = bytes_read;
    let name_end = name_start + name_len as usize;
    if name_end > payload.len() {
        return false;
    }
    &payload[name_start..name_end] == b"name"
}

fn new_project(name: &str) {
    let dir = std::path::Path::new(name);
    let src_dir = dir.join("src");
    std::fs::create_dir_all(&src_dir).unwrap_or_else(|e| {
        eprintln!("{} creating directory: {e}", "error".red().bold());
        std::process::exit(1);
    });

    let pkg_content = format!(
        r#"{{
  :name "{name}"
  :version "0.1.0"

  :deps {{}}
}}
"#
    );
    std::fs::write(dir.join("pkg.oo"), pkg_content).unwrap();

    let main_content = r#"[fn main []
  [println "hello, world!"]]
"#;
    std::fs::write(src_dir.join("main.oo"), main_content).unwrap();

    println!("  {} {name}/", "Created".green().bold());
    println!("  {} {name}/src/main.oo", "Created".green().bold());
    println!("  {} {name}/pkg.oo", "Created".green().bold());
    println!("  {} cd {name} && loon run src/main.oo", "->".dimmed());
}

fn prove_dir(dir: Option<&std::path::Path>, json: bool, bound: usize, seed: Option<u64>) {
    let dir = dir.unwrap_or_else(|| std::path::Path::new("verify"));
    let mut opts = loon_lang::verify::Options {
        bound,
        ..Default::default()
    };
    if let Some(s) = seed {
        opts.seed = s;
    }
    let report = match loon_lang::verify::run_dir(dir, &opts) {
        Ok(r) => r,
        Err(e) => {
            eprintln!("{} {e}", "error".red().bold());
            std::process::exit(1);
        }
    };
    if json {
        println!("{}", report.to_json());
    } else {
        print!("{}", report.to_text());
    }
    if !report.sound {
        std::process::exit(2);
    }
}

fn test_file(path: &PathBuf) {
    let source = match std::fs::read_to_string(path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("{} reading {}: {e}", "error".red().bold(), path.display());
            std::process::exit(1);
        }
    };

    let filename = path.to_string_lossy().to_string();
    // Tests run on the EIR VM — the reference backend for effect/handler
    // semantics (the legacy tree-walker diverges on nested handlers, effect
    // forwarding, and abort; see backend_parity). Each test is executed by
    // appending a synthetic `main` that calls it (last-binding-wins, so it
    // shadows any real `main` in the file), then running the whole module.
    let exprs = match loon_lang::parser::parse(&source) {
        Ok(e) => e,
        Err(e) => {
            loon_lang::errors::report_error(&filename, &source, &e.message, e.span);
            std::process::exit(1);
        }
    };

    // Discover test function names: [test name [params] body...] or
    // [test fn name [params] body...].
    let test_fns: Vec<String> = {
        let mut names = Vec::new();
        for expr in &exprs {
            if let loon_lang::ast::ExprKind::List(items) = &expr.kind {
                if items.len() >= 3 {
                    if let loon_lang::ast::ExprKind::Symbol(s) = &items[0].kind {
                        if s == "test" {
                            if let loon_lang::ast::ExprKind::Symbol(s2) = &items[1].kind {
                                if s2 == "fn" {
                                    if items.len() >= 4 {
                                        if let loon_lang::ast::ExprKind::Symbol(name) =
                                            &items[2].kind
                                        {
                                            names.push(name.clone());
                                        }
                                    }
                                } else {
                                    names.push(s2.clone());
                                }
                            }
                        }
                    }
                }
            }
        }
        names
    };

    if test_fns.is_empty() {
        println!("No tests found in {filename}");
        return;
    }

    println!(
        "  Running {} tests from {}...",
        test_fns.len().bold(),
        filename.dimmed()
    );

    let base_dir = path.parent().unwrap_or_else(|| std::path::Path::new("."));
    let mut passed = 0;
    let mut failed = 0;

    for name in &test_fns {
        let start = std::time::Instant::now();
        let harness = format!("{source}\n[fn main [] [{name}]]");
        let result = loon_lang::eir::vm::eval_eir_with_base_dir(&harness, base_dir);
        let elapsed = start.elapsed().as_secs_f64() * 1000.0;
        match result {
            Ok(_) => {
                println!("  {} {name} ({elapsed:.1}ms)", "pass".green());
                passed += 1;
            }
            Err(e) => {
                println!("  {} {name} ({elapsed:.1}ms)\n    {e}", "FAIL".red().bold());
                failed += 1;
            }
        }
    }

    println!();
    if failed == 0 {
        println!("  {} {} passed", "✓".green().bold(), passed);
    } else {
        println!(
            "  {} passed, {} failed",
            passed.to_string().green(),
            failed.to_string().red().bold()
        );
        std::process::exit(1);
    }
}

fn fmt_files(files: &[PathBuf], check: bool) {
    let paths = if files.is_empty() {
        collect_loon_files(&PathBuf::from("."))
    } else {
        let mut all = Vec::new();
        for f in files {
            if f.is_dir() {
                all.extend(collect_loon_files(f));
            } else {
                all.push(f.clone());
            }
        }
        all
    };

    if paths.is_empty() {
        println!("No .oo files found");
        return;
    }

    let mut changed_count = 0;
    let mut error_count = 0;

    for path in &paths {
        let source = match std::fs::read_to_string(path) {
            Ok(s) => s,
            Err(e) => {
                eprintln!("{} reading {}: {e}", "error".red().bold(), path.display());
                error_count += 1;
                continue;
            }
        };

        let (exprs, comments) = match loon_lang::parser::parse_with_comments(&source) {
            Ok(out) => out,
            Err(e) => {
                eprintln!(
                    "{} parsing {}: {}",
                    "error".red().bold(),
                    path.display(),
                    e.message
                );
                error_count += 1;
                continue;
            }
        };

        let formatted = loon_lang::fmt::format_program_with_comments(&exprs, &comments, &source);

        if formatted != source {
            changed_count += 1;
            if check {
                println!("  {} {}", "would format".yellow().bold(), path.display());
            } else {
                if let Err(e) = std::fs::write(path, &formatted) {
                    eprintln!("{} writing {}: {e}", "error".red().bold(), path.display());
                    error_count += 1;
                    continue;
                }
                println!("  {} {}", "formatted".green().bold(), path.display());
            }
        }
    }

    if check {
        if changed_count > 0 {
            println!(
                "\n{} file(s) would be reformatted",
                changed_count.to_string().yellow().bold()
            );
            std::process::exit(1);
        } else if error_count == 0 {
            println!("{}", "All files already formatted".green().bold());
        }
    } else if changed_count == 0 && error_count == 0 {
        println!("{}", "All files already formatted".green().bold());
    } else if changed_count > 0 {
        println!("\n{} file(s) formatted", changed_count);
    }

    if error_count > 0 {
        std::process::exit(1);
    }
}

fn collect_loon_files(dir: &PathBuf) -> Vec<PathBuf> {
    let mut result = Vec::new();
    let entries = match std::fs::read_dir(dir) {
        Ok(e) => e,
        Err(_) => return result,
    };
    for entry in entries.flatten() {
        let path = entry.path();
        if path.is_dir() {
            // Skip hidden directories and target/
            let name = path.file_name().unwrap_or_default().to_string_lossy();
            if !name.starts_with('.') && name != "target" {
                result.extend(collect_loon_files(&path));
            }
        } else if path.extension().is_some_and(|e| e == "oo" || e == "loon") {
            result.push(path);
        }
    }
    result.sort();
    result
}

/// Try to parse, type-check, and eval a snippet. Returns true on success.
/// Prints diagnostics or the result value.
fn run_code_live(code: &str) -> bool {
    use loon_lang::check::ownership::OwnershipChecker;
    use loon_lang::check::Checker;

    let exprs = match loon_lang::parser::parse(code) {
        Ok(e) => e,
        Err(e) => {
            eprintln!("    {} {}", "parse error:".red(), e.message);
            return false;
        }
    };

    // Type check
    let mut checker = Checker::new();
    let type_errors = checker.check_program(&exprs);
    if !type_errors.is_empty() {
        for diag in &type_errors {
            eprintln!("    {} {}", format!("[{}]", diag.code).red(), diag.what);
        }
        return false;
    }

    // Ownership check (on macro-expanded program)
    let mut own = OwnershipChecker::new();
    let own_errors = own.check_program(&checker.expanded_program);
    if !own_errors.is_empty() {
        for diag in &own_errors {
            eprintln!("    {} {}", format!("[{}]", diag.code).red(), diag.what);
        }
        return false;
    }

    // Eval
    match loon_lang::interp::eval_program(&exprs) {
        Ok(val) => {
            let s = format!("{val}");
            if s != "()" {
                println!("    => {}", s.green());
            }
            true
        }
        Err(e) => {
            eprintln!("    {} {e}", "runtime error:".red());
            false
        }
    }
}

fn explain_error(code: &str) {
    use loon_lang::errors::codes::ErrorCode;
    use loon_lang::errors::tutorials::{get_tutorial, TutorialStep};
    use rustyline::DefaultEditor;

    // Map old codes to new codes for backwards compatibility
    let error_code = match code {
        "E0001" | "E0300" => Some(ErrorCode::E0300),
        "E0002" | "E0301" => Some(ErrorCode::E0301),
        "E0003" | "E0302" => Some(ErrorCode::E0302),
        "E0010" | "E0200" => Some(ErrorCode::E0200),
        "E0020" | "E0400" => Some(ErrorCode::E0400),
        "E0100" => Some(ErrorCode::E0100),
        "E0101" => Some(ErrorCode::E0101),
        "E0102" => Some(ErrorCode::E0102),
        "E0103" => Some(ErrorCode::E0103),
        "E0201" => Some(ErrorCode::E0201),
        "E0202" => Some(ErrorCode::E0202),
        "E0203" => Some(ErrorCode::E0203),
        "E0204" => Some(ErrorCode::E0204),
        "E0205" => Some(ErrorCode::E0205),
        "E0206" => Some(ErrorCode::E0206),
        "E0207" => Some(ErrorCode::E0207),
        "E0209" => Some(ErrorCode::E0209),
        "E0401" => Some(ErrorCode::E0401),
        "E0403" => Some(ErrorCode::E0403),
        "E0404" => Some(ErrorCode::E0404),
        "E0405" => Some(ErrorCode::E0405),
        "E0500" => Some(ErrorCode::E0500),
        "E0501" => Some(ErrorCode::E0501),
        "E0502" => Some(ErrorCode::E0502),
        _ => None,
    };

    let Some(ec) = error_code else {
        eprintln!("Unknown error code: {code}");
        eprintln!("Known codes:");
        eprintln!("  E01xx: parse errors    (E0100-E0103)");
        eprintln!("  E02xx: type errors     (E0200-E0207)");
        eprintln!("  E03xx: ownership errors (E0300-E0302)");
        eprintln!("  E04xx: effect errors   (E0400-E0405)");
        eprintln!("  E05xx: module errors   (E0500-E0502)");
        eprintln!("Legacy codes: E0001 -> E0300, E0002 -> E0301, E0003 -> E0302, E0010 -> E0200, E0020 -> E0400");
        std::process::exit(1);
    };

    let Some(tutorial) = get_tutorial(ec) else {
        println!("{}: {}\n", ec, ec.title());
        println!("Category: {}", ec.category());
        println!("No tutorial available for this error code yet.");
        return;
    };

    let total = tutorial.steps.len();
    let mut idx = 0;
    let mut rl = DefaultEditor::new().expect("failed to create editor");

    println!(
        "\n{} {} — {}\n",
        "Tutorial:".bold(),
        ec.to_string().cyan().bold(),
        tutorial.title.bold()
    );
    println!(
        "  {} steps · press {} to advance, {} to go back, {} to quit\n",
        total,
        "Enter".bold(),
        "b".bold(),
        "q".bold(),
    );

    while idx < total {
        let step = &tutorial.steps[idx];
        println!("  {} {}/{total}", "Step".dimmed(), (idx + 1),);
        println!();

        match step {
            TutorialStep::Text(text) => {
                println!("{text}\n");
            }
            TutorialStep::Demo { code, explanation } => {
                println!("  {}", "Example:".cyan().bold());
                for line in code.lines() {
                    println!("    {}", line.dimmed());
                }
                println!();
                println!("  {}", "Running...".dimmed());
                // Strip trailing comments for execution
                let exec_code: String = code
                    .lines()
                    .map(|l| l.split(";;").next().unwrap_or(l).trim_end())
                    .collect::<Vec<_>>()
                    .join("\n");
                run_code_live(&exec_code);
                println!();
                println!("  {explanation}\n");
            }
            TutorialStep::Fix {
                before,
                after,
                explanation,
            } => {
                println!("  {} (should fail):", "Before".red().bold());
                for line in before.lines() {
                    println!("    {}", line.dimmed());
                }
                println!();
                run_code_live(before);
                println!();

                println!("  {} (should succeed):", "After".green().bold());
                for line in after.lines() {
                    println!("    {}", line.dimmed());
                }
                println!();
                run_code_live(after);
                println!();

                println!("  {explanation}\n");
            }
            TutorialStep::Try {
                prompt,
                hint,
                expected_output: _,
            } => {
                println!("  {}", "Your turn!".yellow().bold());
                println!("  {prompt}");
                println!(
                    "  Type {} for a hint, {} to skip.\n",
                    ":hint".bold(),
                    ":skip".bold(),
                );

                loop {
                    match rl.readline("  try> ") {
                        Ok(line) => {
                            let trimmed = line.trim();
                            if trimmed.is_empty() {
                                continue;
                            }
                            let _ = rl.add_history_entry(trimmed);
                            match trimmed {
                                ":hint" | ":h" => {
                                    println!("  {}: {hint}\n", "Hint".yellow());
                                    continue;
                                }
                                ":skip" | ":s" => {
                                    println!("  {}\n", "Skipped.".dimmed());
                                    break;
                                }
                                ":quit" | ":q" => return,
                                _ => {}
                            }
                            if run_code_live(trimmed) {
                                println!("  {}\n", "Correct!".green().bold());
                                break;
                            }
                            println!("  {}\n", "Try again, or type :hint for help.".dimmed());
                        }
                        Err(_) => return,
                    }
                }
            }
        }

        // Navigation prompt (skip for Try steps which handle their own flow)
        if !matches!(step, TutorialStep::Try { .. }) {
            if idx + 1 >= total {
                println!("  {}", "Tutorial complete!".green().bold());
                return;
            }
            match rl.readline(&format!(
                "  [step {}/{}] press Enter to continue, (b)ack, (q)uit: ",
                idx + 1,
                total
            )) {
                Ok(line) => {
                    let t = line.trim().to_lowercase();
                    if t == "q" || t == "quit" {
                        return;
                    }
                    if (t == "b" || t == "back") && idx > 0 {
                        idx -= 1;
                        continue;
                    }
                }
                Err(_) => return,
            }
        }

        idx += 1;
    }

    println!("  {}", "Tutorial complete!".green().bold());
}

fn render_route(path: &PathBuf, route: &str) {
    let source = match std::fs::read_to_string(path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("{} reading {}: {e}", "error".red().bold(), path.display());
            std::process::exit(1);
        }
    };

    let filename = path.to_string_lossy().to_string();
    let base_dir = path.parent().unwrap_or(std::path::Path::new("."));

    let exprs = match loon_lang::parser::parse(&source) {
        Ok(exprs) => exprs,
        Err(e) => {
            loon_lang::errors::report_error(&filename, &source, &e.message, e.span);
            std::process::exit(1);
        }
    };

    // Set up the HTML bridge with the target route
    let bridge = loon_lang::interp::html_bridge::HtmlBridge::new(route.to_string());
    bridge.install();

    // Run the program — this will call main() which mounts the app
    match loon_lang::interp::eval_program_with_base_dir(&exprs, Some(base_dir)) {
        Ok(_) => {}
        Err(e) => {
            eprintln!("{}: {e}", "error".red().bold());
            std::process::exit(1);
        }
    }

    // Serialize the result as JSON
    let html = bridge.to_html();
    let title = bridge.title();

    let html_json = serde_json::json!({
        "html": html,
        "title": title,
    });
    println!("{}", html_json);
}

// --- Package manager commands ---

fn pkg_verify() {
    let cwd = std::env::current_dir().unwrap_or_else(|e| {
        eprintln!("{}: {e}", "error".red().bold());
        std::process::exit(1);
    });

    let lockfile = match loon_lang::pkg::lockfile::Lockfile::load(&cwd) {
        Ok(Some(lf)) => lf,
        Ok(None) => {
            eprintln!(
                "{}: no lock.oo found (run {} first)",
                "error".red().bold(),
                "loon cache warm".bold()
            );
            std::process::exit(1);
        }
        Err(e) => {
            eprintln!("{}: {e}", "error".red().bold());
            std::process::exit(1);
        }
    };

    if lockfile.packages.is_empty() {
        println!("  No packages to verify");
        return;
    }

    let mut ok_count = 0;
    let mut fail_count = 0;
    let mut missing_count = 0;

    for pkg in &lockfile.packages {
        if pkg.hash.is_empty() {
            continue;
        }
        let short_hash = &pkg.hash[..12.min(pkg.hash.len())];

        if let Some(cached) = loon_lang::pkg::fetch::cached_path(&pkg.hash) {
            match loon_lang::pkg::fetch::normalize_and_hash(&cached) {
                Ok(actual) => {
                    if actual == pkg.hash {
                        println!("  {} {} ({})", "✓".green(), pkg.source, short_hash.dimmed());
                        ok_count += 1;
                    } else {
                        let actual_short = &actual[..12.min(actual.len())];
                        println!(
                            "  {} {} — hash mismatch! expected {}, got {}",
                            "✗".red().bold(),
                            pkg.source,
                            short_hash,
                            actual_short
                        );
                        fail_count += 1;
                    }
                }
                Err(e) => {
                    println!("  {} {} — error hashing: {e}", "✗".red().bold(), pkg.source);
                    fail_count += 1;
                }
            }
        } else {
            println!(
                "  {} {} — not in cache (run {})",
                "?".yellow(),
                pkg.source,
                "loon cache warm".bold()
            );
            missing_count += 1;
        }
    }

    println!();
    if fail_count == 0 && missing_count == 0 {
        println!("  {} {ok_count} package(s) verified", "✓".green().bold());
    } else {
        if fail_count > 0 {
            println!(
                "  {} {fail_count} hash mismatch(es) — run {}",
                "✗".red().bold(),
                "loon cache clean && loon cache warm".bold()
            );
        }
        if missing_count > 0 {
            println!(
                "  {} {missing_count} not cached — run {}",
                "?".yellow().bold(),
                "loon cache warm".bold()
            );
        }
        std::process::exit(1);
    }
}

fn pkg_publish() {
    let cwd = std::env::current_dir().unwrap_or_else(|e| {
        eprintln!("{}: {e}", "error".red().bold());
        std::process::exit(1);
    });

    let manifest = match loon_lang::pkg::Manifest::load(&cwd) {
        Ok(Some(m)) => m,
        Ok(None) => {
            eprintln!("{}: no pkg.oo found", "error".red().bold());
            std::process::exit(1);
        }
        Err(e) => {
            eprintln!("{}: {e}", "error".red().bold());
            std::process::exit(1);
        }
    };

    // Validate required fields
    if manifest.name.is_empty() {
        eprintln!("{}: pkg.oo must have a :name field", "error".red().bold());
        std::process::exit(1);
    }
    if manifest.version.is_empty() {
        eprintln!(
            "{}: pkg.oo must have a :version field",
            "error".red().bold()
        );
        std::process::exit(1);
    }

    // Check that src/lib.oo (or src/lib.loon) exists
    let lib_oo = cwd.join("src").join("lib.oo");
    let lib_path = if lib_oo.exists() {
        lib_oo
    } else {
        cwd.join("src").join("lib.loon")
    };
    if !lib_path.exists() {
        eprintln!(
            "{}: src/lib.oo not found (required for publishing)",
            "error".red().bold()
        );
        std::process::exit(1);
    }

    // Hash the source tree
    let hash = match loon_lang::pkg::fetch::normalize_and_hash(&cwd) {
        Ok(h) => h,
        Err(e) => {
            eprintln!("{}: hashing source tree: {e}", "error".red().bold());
            std::process::exit(1);
        }
    };

    // Create target directory and tarball
    let target_dir = cwd.join("target");
    let _ = std::fs::create_dir_all(&target_dir);
    let archive_name = format!("{}-{}.tar.gz", manifest.name, manifest.version);
    let archive_path = target_dir.join(&archive_name);

    let size = match loon_lang::pkg::fetch::create_tarball(&cwd, &archive_path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("{}: creating tarball: {e}", "error".red().bold());
            std::process::exit(1);
        }
    };

    // Count files
    let file_count = count_publishable_files(&cwd);

    let size_str = if size < 1024 {
        format!("{size} B")
    } else if size < 1024 * 1024 {
        format!("{:.1} KB", size as f64 / 1024.0)
    } else {
        format!("{:.1} MB", size as f64 / (1024.0 * 1024.0))
    };

    println!();
    println!(
        "  {}: {} v{}",
        "Package".bold(),
        manifest.name,
        manifest.version
    );
    println!(
        "  {}: {}",
        "Entry".bold(),
        lib_path.strip_prefix(&cwd).unwrap_or(&lib_path).display()
    );
    println!("  {}: {}", "Hash".bold(), &hash[..32.min(hash.len())]);
    println!("  {}: {} ({} files)", "Size".bold(), size_str, file_count);
    println!("  {}: {}", "Archive".bold(), archive_path.display());
    println!();
    println!(
        "  Ready to publish. {}",
        "(Use `loon add` with git repos to share packages)".dimmed()
    );
}

fn count_publishable_files(dir: &std::path::Path) -> usize {
    let mut count = 0;
    if let Ok(entries) = std::fs::read_dir(dir) {
        for entry in entries.flatten() {
            let path = entry.path();
            let name = entry.file_name().to_string_lossy().to_string();
            if name == ".git" || name == "target" || name == "lock.oo" || name == "lock.loon" {
                continue;
            }
            if path.is_dir() {
                count += count_publishable_files(&path);
            } else {
                count += 1;
            }
        }
    }
    count
}

fn pkg_init() {
    let cwd = std::env::current_dir().unwrap_or_else(|e| {
        eprintln!("{}: {e}", "error".red().bold());
        std::process::exit(1);
    });
    let pkg_path = cwd.join("pkg.oo");
    if pkg_path.exists() || cwd.join("pkg.loon").exists() {
        eprintln!("{}: pkg.oo already exists", "error".red().bold());
        std::process::exit(1);
    }

    let dir_name = cwd
        .file_name()
        .map(|n| n.to_string_lossy().to_string())
        .unwrap_or_else(|| "my-project".to_string());

    let content = format!(
        r#"{{
  :name "{dir_name}"
  :version "0.1.0"

  :deps {{}}
}}
"#
    );
    std::fs::write(&pkg_path, content).unwrap_or_else(|e| {
        eprintln!("{} writing pkg.oo: {e}", "error".red().bold());
        std::process::exit(1);
    });
    println!("  {} pkg.oo", "Created".green().bold());
}

fn pkg_add(source: &str, version: Option<&str>, grant: Option<&str>) {
    let cwd = std::env::current_dir().unwrap_or_else(|e| {
        eprintln!("{}: {e}", "error".red().bold());
        std::process::exit(1);
    });
    let pkg_oo = cwd.join("pkg.oo");
    let pkg_path = if pkg_oo.exists() {
        pkg_oo
    } else {
        cwd.join("pkg.loon")
    };
    if !pkg_path.exists() {
        eprintln!(
            "{}: no pkg.oo found (run {} first)",
            "error".red().bold(),
            "loon init".bold()
        );
        std::process::exit(1);
    }

    let mut content = std::fs::read_to_string(&pkg_path).unwrap_or_else(|e| {
        eprintln!("{}: {e}", "error".red().bold());
        std::process::exit(1);
    });

    // Build the dep value
    let dep_value = match (version, grant) {
        (Some(v), None) => format!("\"{}\"", v),
        (version, Some(g)) => {
            let effects: Vec<&str> = g.split(',').map(|s| s.trim()).collect();
            let grant_vec = effects
                .iter()
                .map(|e| format!("\"{}\"", e))
                .collect::<Vec<_>>()
                .join(" ");
            let ver = version.unwrap_or("*");
            format!("{{:version \"{}\" :grant #[{}]}}", ver, grant_vec)
        }
        (None, None) => "\"*\"".to_string(),
    };

    // Insert before the closing `}` of :deps
    // Simple approach: find `:deps {` and its matching `}`
    if let Some(deps_start) = content.find(":deps {") {
        let after_deps = &content[deps_start..];
        if let Some(brace_offset) = find_matching_brace(after_deps) {
            let insert_pos = deps_start + brace_offset;
            let entry = format!("\n    \"{}\" {}\n  ", source, dep_value);
            content.insert_str(insert_pos, &entry);
        }
    } else {
        // No :deps section — add one before the final `}`
        if let Some(last_brace) = content.rfind('}') {
            let entry = format!("\n  :deps {{\n    \"{}\" {}\n  }}", source, dep_value);
            content.insert_str(last_brace, &entry);
        }
    }

    std::fs::write(&pkg_path, &content).unwrap_or_else(|e| {
        eprintln!("{}: {e}", "error".red().bold());
        std::process::exit(1);
    });
    println!("  {} {source}", "Added".green().bold());

    // If domain-qualified, fetch and write lockfile
    if loon_lang::pkg::fetch::is_domain_qualified(source) {
        // Re-parse manifest to get the dependency
        match loon_lang::pkg::Manifest::parse(&content, &cwd) {
            Ok(manifest) => {
                if let Some(dep) = manifest.deps.get(source) {
                    print!("  {} {source}...", "Fetching".cyan().bold());
                    match loon_lang::pkg::fetch::fetch_and_cache(source, dep) {
                        Ok((_path, hash)) => {
                            println!(" {}", "done".green());
                            // Load or create lockfile and upsert
                            let mut lockfile = loon_lang::pkg::lockfile::Lockfile::load(&cwd)
                                .ok()
                                .flatten()
                                .unwrap_or_default();

                            let (_, subpath) = loon_lang::pkg::fetch::parse_source_name(source);
                            let version = dep
                                .version
                                .as_ref()
                                .map(|v| v.minimum())
                                .unwrap_or_else(|| loon_lang::pkg::Version::new(0, 0, 0));

                            let url =
                                dep.git
                                    .clone()
                                    .or_else(|| dep.url.clone())
                                    .unwrap_or_else(|| {
                                        loon_lang::pkg::fetch::git_url_from_source(source)
                                    });

                            lockfile.upsert(loon_lang::pkg::lockfile::LockedPackage {
                                source: source.to_string(),
                                version,
                                url,
                                subpath: subpath.map(|s| s.to_string()),
                                hash: hash.clone(),
                                deps: vec![],
                            });

                            if let Err(e) = lockfile.write(&cwd) {
                                eprintln!("{}: writing lock.oo: {e}", "error".red().bold());
                            } else {
                                println!(
                                    "  {} lock.oo (hash: {})",
                                    "Updated".green().bold(),
                                    &hash[..12.min(hash.len())]
                                );
                            }
                        }
                        Err(e) => {
                            println!();
                            eprintln!("  {} fetching {source}: {e}", "warning".yellow().bold());
                            eprintln!(
                                "  {} dependency added but not fetched — run {} to retry",
                                "note:".dimmed(),
                                "loon cache warm".bold()
                            );
                        }
                    }
                }
            }
            Err(e) => {
                eprintln!("{}: re-parsing pkg.oo: {e}", "error".red().bold());
            }
        }
    }
}

/// Find the position of the closing `}` matching the first `{` in s.
fn find_matching_brace(s: &str) -> Option<usize> {
    let mut depth = 0;
    let mut in_string = false;
    let mut escape = false;
    for (i, ch) in s.char_indices() {
        if escape {
            escape = false;
            continue;
        }
        if ch == '\\' && in_string {
            escape = true;
            continue;
        }
        if ch == '"' {
            in_string = !in_string;
            continue;
        }
        if in_string {
            continue;
        }
        if ch == '{' {
            depth += 1;
        } else if ch == '}' {
            depth -= 1;
            if depth == 0 {
                return Some(i);
            }
        }
    }
    None
}

fn pkg_remove(source: &str) {
    let cwd = std::env::current_dir().unwrap_or_else(|e| {
        eprintln!("{}: {e}", "error".red().bold());
        std::process::exit(1);
    });
    let pkg_oo = cwd.join("pkg.oo");
    let pkg_path = if pkg_oo.exists() {
        pkg_oo
    } else {
        cwd.join("pkg.loon")
    };
    if !pkg_path.exists() {
        eprintln!("{}: no pkg.oo found", "error".red().bold());
        std::process::exit(1);
    }

    let content = std::fs::read_to_string(&pkg_path).unwrap_or_else(|e| {
        eprintln!("{}: {e}", "error".red().bold());
        std::process::exit(1);
    });

    // Parse, remove the dep, rewrite
    let base_dir = cwd.clone();
    match loon_lang::pkg::Manifest::parse(&content, &base_dir) {
        Ok(manifest) => {
            if !manifest.deps.contains_key(source) {
                eprintln!("{}: '{}' not found in deps", "error".red().bold(), source);
                std::process::exit(1);
            }
        }
        Err(e) => {
            eprintln!("{}: {e}", "error".red().bold());
            std::process::exit(1);
        }
    }

    // Remove the line(s) containing the source from the deps section
    // Simple approach: find the dep entry and remove it
    let needle = format!("\"{}\"", source);
    let lines: Vec<&str> = content.lines().collect();
    let mut result = Vec::new();
    let mut i = 0;
    while i < lines.len() {
        if lines[i].contains(&needle) && lines[i].trim().starts_with('"') {
            // Check if value is on the same line or spans multiple lines
            if lines[i].contains('{') && !lines[i].contains('}') {
                // Multi-line map value — skip until closing }
                i += 1;
                while i < lines.len() && !lines[i].contains('}') {
                    i += 1;
                }
                i += 1; // skip the closing }
            } else {
                i += 1; // skip single line
            }
            continue;
        }
        result.push(lines[i]);
        i += 1;
    }

    std::fs::write(&pkg_path, result.join("\n") + "\n").unwrap_or_else(|e| {
        eprintln!("{}: {e}", "error".red().bold());
        std::process::exit(1);
    });
    println!("  {} {source}", "Removed".green().bold());
}

fn pkg_update(source: Option<&str>) {
    let cwd = std::env::current_dir().unwrap_or_else(|e| {
        eprintln!("{}: {e}", "error".red().bold());
        std::process::exit(1);
    });

    let manifest = match loon_lang::pkg::Manifest::load(&cwd) {
        Ok(Some(m)) => m,
        Ok(None) => {
            eprintln!("{}: no pkg.oo found", "error".red().bold());
            std::process::exit(1);
        }
        Err(e) => {
            eprintln!("{}: {e}", "error".red().bold());
            std::process::exit(1);
        }
    };

    // If a specific source is given, only update that one
    let deps_to_update: Vec<(&String, &loon_lang::pkg::manifest::Dependency)> = match source {
        Some(s) => {
            if let Some(dep) = manifest.deps.get(s) {
                vec![(manifest.deps.get_key_value(s).unwrap().0, dep)]
            } else {
                eprintln!("{}: '{s}' not found in deps", "error".red().bold());
                std::process::exit(1);
            }
        }
        None => manifest.deps.iter().collect(),
    };

    // Clear cached versions for the deps we're updating
    let mut lockfile = loon_lang::pkg::lockfile::Lockfile::load(&cwd)
        .ok()
        .flatten()
        .unwrap_or_default();

    let mut updated = 0;
    for (src, dep) in &deps_to_update {
        if dep.is_path_dep() || !loon_lang::pkg::fetch::is_domain_qualified(src) {
            continue;
        }

        // Remove from lockfile to force re-fetch
        lockfile.packages.retain(|p| &p.source != *src);

        print!("  {} {src}...", "Updating".cyan().bold());
        match loon_lang::pkg::fetch::fetch_and_cache(src, dep) {
            Ok((_path, hash)) => {
                println!(" {}", "done".green());
                let (_, subpath) = loon_lang::pkg::fetch::parse_source_name(src);
                let version = dep
                    .version
                    .as_ref()
                    .map(|v| v.minimum())
                    .unwrap_or_else(|| loon_lang::pkg::Version::new(0, 0, 0));
                let url = dep
                    .git
                    .clone()
                    .or_else(|| dep.url.clone())
                    .unwrap_or_else(|| loon_lang::pkg::fetch::git_url_from_source(src));

                lockfile.upsert(loon_lang::pkg::lockfile::LockedPackage {
                    source: src.to_string(),
                    version,
                    url,
                    subpath: subpath.map(|s| s.to_string()),
                    hash: hash.clone(),
                    deps: vec![],
                });
                updated += 1;
            }
            Err(e) => {
                println!();
                eprintln!("  {} {src}: {e}", "FAIL".red().bold());
            }
        }
    }

    if updated > 0 {
        if let Err(e) = lockfile.write(&cwd) {
            eprintln!("{}: writing lock.oo: {e}", "error".red().bold());
        } else {
            println!(
                "\n  {} lock.oo ({updated} package(s))",
                "Updated".green().bold()
            );
        }
    } else {
        println!("  Nothing to update");
    }
}

fn pkg_why(source: &str) {
    let cwd = std::env::current_dir().unwrap_or_else(|e| {
        eprintln!("{}: {e}", "error".red().bold());
        std::process::exit(1);
    });

    match loon_lang::pkg::Manifest::load(&cwd) {
        Ok(Some(manifest)) => {
            if manifest.deps.contains_key(source) {
                println!("  {} -> {source} (direct dependency)", manifest.name);
            } else {
                // Check if it's a transitive dep via the lockfile
                match loon_lang::pkg::lockfile::Lockfile::load(&cwd) {
                    Ok(Some(lockfile)) => {
                        if lockfile.get(source).is_some() {
                            // Find who depends on it
                            let dependents: Vec<&str> = lockfile
                                .packages
                                .iter()
                                .filter(|p| p.deps.iter().any(|d| d == source))
                                .map(|p| p.source.as_str())
                                .collect();
                            if dependents.is_empty() {
                                println!("  {source} is in lock.oo (transitive dependency)");
                            } else {
                                println!("  {source} is a transitive dependency, required by:");
                                for dep in dependents {
                                    println!("    -> {dep}");
                                }
                            }
                        } else {
                            println!("  {source} is not a dependency");
                        }
                    }
                    _ => {
                        println!("  {source} is not a dependency");
                    }
                }
            }
        }
        Ok(None) => {
            eprintln!("{}: no pkg.oo found", "error".red().bold());
            std::process::exit(1);
        }
        Err(e) => {
            eprintln!("{}: {e}", "error".red().bold());
            std::process::exit(1);
        }
    }
}

fn pkg_audit(capabilities: bool) {
    let cwd = std::env::current_dir().unwrap_or_else(|e| {
        eprintln!("{}: {e}", "error".red().bold());
        std::process::exit(1);
    });

    let manifest = match loon_lang::pkg::Manifest::load(&cwd) {
        Ok(Some(m)) => m,
        Ok(None) => {
            eprintln!("{}: no pkg.oo found", "error".red().bold());
            std::process::exit(1);
        }
        Err(e) => {
            eprintln!("{}: {e}", "error".red().bold());
            std::process::exit(1);
        }
    };

    if capabilities {
        // Legacy --capabilities mode: just show grants per dep
        println!("  {}", "Dependency Capabilities".bold());
        println!("  {}", "─".repeat(50));
        if manifest.deps.is_empty() {
            println!("  No dependencies");
            return;
        }
        for (name, dep) in &manifest.deps {
            let grants = if dep.grant.is_empty() {
                "pure (no effects)".dimmed().to_string()
            } else {
                dep.grant.join(", ")
            };
            println!("  {} -> {}", name, grants);
        }
        return;
    }

    // Full audit mode
    let mut has_issues = false;

    println!("  {}", "Dependency Audit".bold());
    println!("  {}", "─".repeat(50));

    // 1. Capabilities
    println!("\n  {}", "Capabilities".bold());
    if manifest.deps.is_empty() {
        println!("    No dependencies");
    } else {
        for (name, dep) in &manifest.deps {
            let grants = if dep.grant.is_empty() {
                "pure (no effects)".dimmed().to_string()
            } else {
                dep.grant.join(", ")
            };
            println!("    {} -> {}", name, grants);
        }
    }

    // 2. Transitive grants
    println!("\n  {}", "Transitive Grants".bold());
    let lockfile = loon_lang::pkg::lockfile::Lockfile::load(&cwd)
        .ok()
        .flatten();

    if let Some(ref lf) = lockfile {
        let violations = loon_lang::pkg::capability::check_transitive_grants(lf, &manifest);
        if violations.is_empty() {
            println!(
                "    {} All transitive dependencies have required grants",
                "✓".green()
            );
        } else {
            has_issues = true;
            for v in &violations {
                println!(
                    "    {} {} needs '{}' (via {})",
                    "✗".red(),
                    v.source,
                    v.effect_needed,
                    v.parent
                );
                println!("      {}", v.reason.dimmed());
            }
        }
    } else {
        println!(
            "    {} No lockfile found — run {}",
            "?".yellow(),
            "loon cache warm".bold()
        );
    }

    // 3. Cache integrity
    println!("\n  {}", "Cache Integrity".bold());
    if let Some(ref lf) = lockfile {
        let (verified, mismatches) = verify_lockfile_hashes(lf);
        if mismatches.is_empty() {
            println!(
                "    {} {}/{} packages verified",
                "✓".green(),
                verified,
                verified
            );
        } else {
            has_issues = true;
            for (source, expected, actual) in &mismatches {
                println!(
                    "    {} {} — hash mismatch! expected {}, got {}",
                    "✗".red(),
                    source,
                    &expected[..12.min(expected.len())],
                    &actual[..12.min(actual.len())]
                );
            }
            let ok = verified - mismatches.len();
            println!(
                "    {}/{} OK, {} mismatched",
                ok,
                verified,
                mismatches.len().to_string().red().bold()
            );
        }
    } else {
        println!("    {} No lockfile found", "?".yellow());
    }

    // 4. Stale lockfile check
    println!("\n  {}", "Lockfile".bold());
    if let Some(ref lf) = lockfile {
        let mut unlocked = Vec::new();
        for (source, dep) in &manifest.deps {
            if dep.is_path_dep() {
                continue;
            }
            if lf.get(source).is_none() {
                unlocked.push(source.as_str());
            }
        }
        if unlocked.is_empty() {
            println!("    {} All dependencies locked", "✓".green());
        } else {
            has_issues = true;
            for s in &unlocked {
                println!("    {} {} not in lockfile", "✗".red(), s);
            }
            println!(
                "    Run {} to lock all dependencies",
                "loon cache warm".bold()
            );
        }
    } else if manifest.deps.values().any(|d| !d.is_path_dep()) {
        has_issues = true;
        println!(
            "    {} No lockfile — run {}",
            "✗".red(),
            "loon cache warm".bold()
        );
    } else {
        println!("    {} No remote dependencies to lock", "✓".green());
    }

    if has_issues {
        std::process::exit(1);
    }
}

/// Verify all locked packages in the lockfile. Returns (total_verified, mismatches).
fn verify_lockfile_hashes(
    lockfile: &loon_lang::pkg::lockfile::Lockfile,
) -> (usize, Vec<(String, String, String)>) {
    let mut verified = 0;
    let mut mismatches = Vec::new();

    for pkg in &lockfile.packages {
        if pkg.hash.is_empty() {
            continue;
        }
        if let Some(cached) = loon_lang::pkg::fetch::cached_path(&pkg.hash) {
            verified += 1;
            match loon_lang::pkg::fetch::normalize_and_hash(&cached) {
                Ok(actual) => {
                    if actual != pkg.hash {
                        mismatches.push((pkg.source.clone(), pkg.hash.clone(), actual));
                    }
                }
                Err(_) => {
                    mismatches.push((
                        pkg.source.clone(),
                        pkg.hash.clone(),
                        "<hash error>".to_string(),
                    ));
                }
            }
        }
    }

    (verified, mismatches)
}

fn pkg_cache_clean() {
    let cache_dir = loon_lang::pkg::fetch::cache_dir();
    if cache_dir.exists() {
        match std::fs::remove_dir_all(&cache_dir) {
            Ok(_) => println!(
                "  {} cache at {}",
                "Cleaned".green().bold(),
                cache_dir.display()
            ),
            Err(e) => eprintln!("{}: {e}", "error".red().bold()),
        }
    } else {
        println!("  Cache directory does not exist");
    }
}

fn pkg_cache_warm() {
    let cwd = std::env::current_dir().unwrap_or_else(|e| {
        eprintln!("{}: {e}", "error".red().bold());
        std::process::exit(1);
    });

    let manifest = match loon_lang::pkg::Manifest::load(&cwd) {
        Ok(Some(m)) => m,
        Ok(None) => {
            eprintln!("{}: no pkg.oo found", "error".red().bold());
            std::process::exit(1);
        }
        Err(e) => {
            eprintln!("{}: {e}", "error".red().bold());
            std::process::exit(1);
        }
    };

    if manifest.deps.is_empty() {
        println!("  No dependencies to fetch");
        return;
    }

    println!(
        "  {} dependencies (including transitive)...",
        "Resolving".cyan().bold()
    );

    // Use the resolver to discover and fetch all transitive deps
    match loon_lang::pkg::resolve::resolve(&manifest, &cwd) {
        Ok(graph) => {
            // Build lockfile from resolved graph
            let mut lockfile = loon_lang::pkg::lockfile::Lockfile::load(&cwd)
                .ok()
                .flatten()
                .unwrap_or_default();

            let mut count = 0;
            for (source, pkg) in &graph.packages {
                if let Some(ref hash) = pkg.hash {
                    let (_, subpath) = loon_lang::pkg::fetch::parse_source_name(source);
                    let url = manifest
                        .deps
                        .get(source)
                        .and_then(|d| d.git.clone().or_else(|| d.url.clone()))
                        .unwrap_or_else(|| loon_lang::pkg::fetch::git_url_from_source(source));

                    lockfile.upsert(loon_lang::pkg::lockfile::LockedPackage {
                        source: source.clone(),
                        version: pkg.version.clone(),
                        url,
                        subpath: subpath.map(|s| s.to_string()),
                        hash: hash.clone(),
                        deps: pkg.deps.clone(),
                    });
                    count += 1;
                    println!(
                        "  {} {source} ({})",
                        "OK".green(),
                        &hash[..12.min(hash.len())]
                    );
                } else if pkg.cached_path.is_some() {
                    println!("  {} {source} (path dep)", "OK".green());
                }
            }

            if count > 0 {
                if let Err(e) = lockfile.write(&cwd) {
                    eprintln!("{}: writing lock.oo: {e}", "error".red().bold());
                } else {
                    println!(
                        "\n  {} lock.oo ({count} package(s))",
                        "Updated".green().bold()
                    );
                }
            } else {
                println!("\n  All dependencies cached");
            }
        }
        Err(e) => {
            eprintln!("{}: {e}", "error".red().bold());
            std::process::exit(1);
        }
    }
}

fn pkg_search(query: &str) {
    let cwd = std::env::current_dir().unwrap_or_default();

    // Load manifest for custom indices (if present)
    let custom_indices = match loon_lang::pkg::Manifest::load(&cwd) {
        Ok(Some(manifest)) => manifest.indices,
        _ => std::collections::HashMap::new(),
    };

    let index = loon_lang::pkg::index::combined_index(&custom_indices);
    let results = index.search(query);
    if results.is_empty() {
        println!("  No packages found for '{query}'");
    } else {
        for entry in &results {
            let ver = entry
                .versions
                .last()
                .map(|v| v.version.as_str())
                .unwrap_or("?");
            let license = entry.license.as_deref().unwrap_or("");
            println!(
                "  {} {} {} — {}",
                entry.source.bold(),
                format!("v{ver}").dimmed(),
                if license.is_empty() {
                    String::new()
                } else {
                    format!("({})", license).dimmed().to_string()
                },
                entry.description
            );
        }
        println!(
            "\n  {} result(s). Use {} to add a dependency.",
            results.len(),
            "loon add <source>".bold()
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn wasm_magic_number() {
        // A minimal Loon program that compiles to WASM should produce valid WASM bytes
        let source = r#"[fn main [] 42]"#;
        let exprs = loon_lang::parser::parse(source).expect("parse failed");
        let wasm = loon_lang::codegen::compile(&exprs).expect("compile failed");
        assert!(
            wasm.len() >= 8,
            "WASM output too small: {} bytes",
            wasm.len()
        );
        assert_eq!(&wasm[..4], b"\0asm", "WASM magic number missing");
        // Version 1
        assert_eq!(&wasm[4..8], &[1, 0, 0, 0], "unexpected WASM version");
    }

    #[test]
    fn optimize_wasm_preserves_magic() {
        let source = r#"[fn main [] 42]"#;
        let exprs = loon_lang::parser::parse(source).expect("parse failed");
        let wasm = loon_lang::codegen::compile(&exprs).expect("compile failed");
        let optimized = optimize_wasm(&wasm);
        assert!(optimized.len() >= 8);
        assert_eq!(&optimized[..4], b"\0asm");
        assert!(
            optimized.len() <= wasm.len(),
            "optimized should not be larger"
        );
    }

    #[test]
    fn optimize_wasm_strips_name_section() {
        // Build a WASM binary with a custom "name" section appended
        let source = r#"[fn main [] 42]"#;
        let exprs = loon_lang::parser::parse(source).expect("parse failed");
        let mut wasm = loon_lang::codegen::compile(&exprs).expect("compile failed");

        // Append a custom name section: id=0, payload = [4, 'n','a','m','e', ...some data...]
        let name_payload = b"\x04name\x00\x01\x00"; // minimal name section content
        let section_size = name_payload.len() as u8;
        wasm.push(0); // custom section id
        wasm.push(section_size); // LEB128 size (fits in one byte)
        wasm.extend_from_slice(name_payload);

        let original_len = wasm.len();
        let optimized = optimize_wasm(&wasm);
        assert!(
            optimized.len() < original_len,
            "expected name section to be stripped: {} vs {}",
            optimized.len(),
            original_len
        );
    }

    #[test]
    fn leb128_decoding() {
        assert_eq!(read_leb128(&[0x00]), (0, 1));
        assert_eq!(read_leb128(&[0x7f]), (127, 1));
        assert_eq!(read_leb128(&[0x80, 0x01]), (128, 2));
        assert_eq!(read_leb128(&[0xe5, 0x8e, 0x26]), (624485, 3));
    }
}
