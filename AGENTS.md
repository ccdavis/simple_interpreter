# Repository Guidelines

## Project Structure & Module Organization
- `src/main.rs` provides the CLI entry point; it tokenizes input and kicks off parsing and interpretation.
- `src/lex.rs`/`src/token.rs` handle scanning; `src/parser.rs` and `src/compiler.rs` flatten syntax into the IR defined in `src/expression.rs`; execution lives in `src/interpreter.rs` with shared types in `src/types.rs`, runtime values in `src/value.rs`, and symbol handling in `src/symbols.rs`.
- Control flow is emitted as explicit `Branch`/`BranchFalse`/`BranchTrue` instructions with backpatched targets; nothing at runtime reconstructs block extents. See CLAUDE.md for the slot/frame model before changing `Expr` or the VM loop.
- `tests/` holds only the benchmark and verification harness (`mandelbrot.p` for profiling, `mandelbrot_small.p` plus its Python oracle `mandelbrot_reference.py`, the `*_bench.p` timing cases, and the `mandelbrot.py`/`mandelbrot.rb` comparison scripts). Working sample programs live in `examples/*.p` -- see `examples/README.md`.
- Build outputs go to `target/`; profiling assets (`prof.sh` and its committed output `profile.svg`) sit at repo root. `perf.data` and other scratch output are gitignored.

## Build, Test, and Development Commands
- `cargo build` — debug build.
- `cargo build --release` — optimized build for perf work.
- `cargo run -- examples/simple_add.p` — run the interpreter against a sample program; swap in any `examples/*.p`.
- `cargo test` — unit tests in `interpreter.rs` (end-to-end programs) and `compiler.rs` (emitted-code shape).
- `cargo fmt` and `cargo clippy -- -D warnings` — format and lint before sending changes.
- `./prof.sh [program]` — generate `profile.svg` flamegraph (needs `perf` + the `flamegraph` cargo package); defaults to `tests/mandelbrot.p`.
- Language comparison: `tests/mandelbrot_bench.{p,py,rb}` are line-for-line ports of one another and render identically; see CLAUDE.md for the last measured timings.

## Coding Style & Naming Conventions
- Rust 2021; keep `cargo fmt` clean and favor explicit types on public APIs.
- Use `snake_case` for modules/functions/locals, `CamelCase` for types/enums, and `SCREAMING_SNAKE_CASE` for constants.
- Keep parser/compiler logic grouped by stage (lex → parse → compile → interpret) and favor focused match arms.
- Add brief doc comments when intent is non-obvious (e.g., new `Expr` variants or interpreter control-flow tweaks).

## Testing Guidelines
- Exercise behavior via `.p` programs: start with `examples/simple_add.p` for smoke checks, then heavier cases like `tests/mandelbrot.p`.
- When adding features, add a unit test in `src/interpreter.rs` (behaviour) or `src/compiler.rs` (emitted code); add a `.p` to `examples/` only if it demonstrates something worth documenting.
- For perf changes, run the release build and, if relevant, `./prof.sh`; summarize `profile.svg` in the PR.

## Commit & Pull Request Guidelines
- Commit messages are short sentence-style summaries (no strict prefixes); keep under ~72 characters and describe the change.
- PRs should cover scope/intent, verification commands (`cargo run -- …`, `cargo fmt`, etc.), and notes on new tests or profiling artifacts. Link issues when present and call out behavioral changes to existing `.p` samples.
