# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

This is a Rust-based interpreter that compiles a programming language to a flattened structure and interprets it left-to-right rather than recursively top-down. The design prioritizes performance over language features.

## Architecture

### Core Modules
- `expression.rs`: The `Expr` instruction set (8 bytes) and `ExpressionPool` (tape + constant pool + function table)
- `compiler.rs`: Contains `LanguageParser` which performs single-pass recursive descent parsing
- `interpreter.rs`: The VM that executes instructions left-to-right through a vector
- `parser.rs`: Token-stream infrastructure (`ParserState`) plus error recovery
- `lex.rs`: Hand-rolled lexical analyzer (`Scanner`)
- `symbols.rs`: Scoped symbol table mapping names to slots
- `types.rs`: Type system definitions (`LangType`)
- `token.rs`: Token definitions for the lexer
- `value.rs`: Runtime `Value` and `RuntimeError`, shared by the constant pool and the VM

### Key Design Decisions
- The VM loops through instructions sequentially (not tree-walking) for cache locality
- A three-address register machine: each instruction names its destination slot
- Instructions are **8 bytes**, asserted by a test in `expression.rs`. Slots are `u16`,
  types live in a parallel array, and literals live in a constant pool, so none of them
  are in the instruction stream
- The instruction set is **type-specialised**: `BinaryInt` / `BinaryFloat` / `ConcatStr`
  and `CompareInt` / `CompareFloat` / `CompareStr` / `CompareBool` rather than one generic
  operator that inspects its operands. This is why the 8-byte budget matters -- a tag,
  a one-byte operator and three `u16` slots is exactly eight, with no room for a type tag
- Single-pass compilation with immediate emission
- Type checking happens during parsing using the symbol table

#### Control flow
Control flow is **explicit**: `Branch`, `BranchFalse`, `BranchTrue`. Targets are filled in
by backpatching -- emit the branch with a placeholder, keep its `ExprRef` in a local, and
call `pool.patch(branch, pool.next_addr())` once the target is known. There is no label
table, and no runtime structure describes where a block ends.

A `for` loop's condition is emitted *inside* the loop (after `loop_top`), so the whole
condition re-evaluates on every iteration. `and`/`or` lower to branches around a result
slot, which is what makes them short-circuit correctly even inside a loop condition.

#### Slots and call frames
A `Slot` is a register in the current frame; at run time it resolves to `fp + slot`. A
`Call` gives the callee a fresh block of registers above the caller's, which is what makes
recursion work. Parameters occupy slots `0..arity` of the callee's frame.

Slots are allocated and **reused** (`Layout` in `compiler.rs`):
- Named variables sit at the bottom of the frame (`locals_top`).
- Expression temporaries stack above them (`temp_top`), and are released as they are
  consumed -- callers must `free_temp` in reverse order of allocation, since only the top
  temporary can be popped.
- `end_statement()` releases all temporaries at each statement boundary.
- Entering a block sets `locals_top = temp_top`, so a block's variables are allocated
  *above* any temporary the enclosing construct still has live (an `if`/`for` condition,
  or a short-circuit operator's result). This is what makes the reuse safe; the tests
  `block_locals_do_not_clobber_a_live_loop_condition` and
  `short_circuit_result_survives_nested_temporaries` pin it.
- `high_water` is the frame size: the peak live-value count, not the instruction count.
  `fib` needs 5 slots for a ~20-instruction body.

Function bodies see only their own parameters and locals; they cannot reference top-level
variables (`SymbolTable` scopes marked `barrier` stop name resolution).

#### Type specialisation and conversions
The compiler knows every operand type, so the VM never re-derives one. This works because
the language has **no implicit promotion**: an integer never becomes a float on its own,
in an expression, a comparison, an assignment, an argument or a `return`. Mixing them is a
type error, and the message names the conversion that fixes it.

`Flt(x)` and `Int(x)` are the only way across, and they are the only source of
`IntToFloat` / `FloatToInt` on the tape. `Int(..)` takes the integer part, truncating
toward zero, so `Int(-2.9)` is `-2` rather than `-3`. Applying a conversion to a literal
is folded into the constant pool, so a loop never re-converts the same value.

This is what keeps `combine`, `comparable` and `assignable` down to "the types must
match", and it is why the compiler has no coercion machinery: `conversion()` handles a
construct the programmer wrote, rather than five call sites quietly inserting widenings
that the source does not show. A function may not be named after a type, since the
conversion would shadow it.

### Verification
`ExpressionPool::verify()` checks the whole tape once before it runs: every slot lands
inside the frame live at that address, every branch target and function entry inside the
tape, every constant index inside the pool, and the tape ends with `Halt`.

**This is load-bearing for memory safety, not a debugging aid.** `interpreter::run` indexes
registers and the tape with `get_unchecked` -- worth ~2x on arithmetic-heavy programs --
and verification is what makes that sound. Anything it rejects is a compiler bug. If you
add an instruction or an unchecked access, extend `verify()` and `Expr::max_slot()` in the
same change; the tests in `expression.rs` pin each rejection, and
`compiler_output_always_verifies` checks that everything the compiler emits passes.

### Errors
The compiler never calls `std::process::exit` or panics on bad input. Everything returns
`Result<_, CompilerError>`, and `parse_program` collects multiple errors by synchronizing
at statement boundaries. Running returns `ExecError`, which separates a program that
failed verification (`Malformed`) from one that ran and faulted (`Runtime`).

## Commands

### Build and Run
```bash
# Build the project
cargo build

# Run a program
cargo run <filename.p>
cargo run tests/mandelbrot.p

# Build release version (optimized)
cargo build --release
```

### Development
```bash
# Run clippy for lints
cargo clippy

# Format code
cargo fmt

# Run tests
cargo test
```

### Profiling
```bash
# Generate flamegraph (requires perf and flamegraph cargo package)
./prof.sh
```

## Language Syntax

The language uses Pascal-like syntax with Rust influences:
- Variable declaration: `let x := value;`
- Assignment: `x := value`
- Conditionals: `if (condition) { ... } else { ... };`
- Loops: `for (condition) { ... };`
- Output: `output expression;`
- Functions: `func add(a: Int, b: Int) -> Int { return a + b };`
- Calls use named arguments: `add(a: 1, b: 2)`
- Operators: `+`, `-`, `*`, `/`, `and`, `or`, `=`, `<>`, `>`, `<`, `>=`, `<=`
- `and` binds tighter than `or`; both are left-associative and short-circuit
- Type annotations: `Int`, `Float` (or `Flt`), `Str`, `Bool`, `Unit`
- Conversions: `Flt(n)` widens an integer, `Int(x)` takes a float's integer part
  (truncating toward zero). There is **no implicit promotion** -- `1 + 2.5` is a type
  error, write `Flt(1) + 2.5`. Type names are reserved, so no function may be called `Int`
- Semicolons separate statements (not terminate); a trailing `;` before `}` is allowed
- Blocks introduce a scope; variables declared inside one are not visible outside

## Programs

Behaviour is pinned by unit tests in `interpreter.rs` (end-to-end programs, one test per
historical control-flow bug, plus slot-reuse aliasing cases) and `compiler.rs`
(emitted-code shape: branch targets in range, loop conditions inside the loop, variable
references emitting no instructions, frames not growing with code size). Those tests use
inline source strings, so no `.p` file is needed to run `cargo test`.

`tests/` holds only the benchmark and verification harness:
- `mandelbrot.p`: the flagship benchmark; `prof.sh` profiles this one
- `mandelbrot_small.p`: 80x40, fast enough for a smoke check
- `mandelbrot_reference.py`: an independent Python transliteration of `mandelbrot_small.p`,
  used as a correctness oracle (see its docstring for the diff command)
- `mandelbrot.py`, `mandelbrot.rb`: comparison implementations
- `mandelbrot_bench.p`: 400x400, the timing case
- `mandelbrot_bench.py`, `mandelbrot_bench.rb`: line-for-line ports of `mandelbrot_bench.p`
  for language comparison. They render byte-identically, so they double as cross-checks
- `fib_bench.p`: recursion benchmark, exercises call frames rather than arithmetic

Note that `mandelbrot.py` and `mandelbrot.rb` are *demo* scripts, not benchmarks: they use
a different region, resolution and iteration cap, and build 2D arrays. Use the
`mandelbrot_bench.*` trio for timing.

## Profiling and benchmarks

`./prof.sh [program]` writes `profile.svg` (defaults to `tests/mandelbrot.p`). It locates a
usable `perf` itself, since `/usr/bin/perf` is a dispatcher that fails under WSL2, and
samples `cpu-clock` because WSL2 exposes no hardware PMU. `[profile.release] debug = true`
in `Cargo.toml` exists so DWARF unwinding works; release builds have no frame pointers.
Symbols are demangled through `c++filt`, which understands the v0 scheme this toolchain
emits and `perf` does not.

Last measured on `tests/mandelbrot_bench.p` (400x400, max 100 iterations, best of 3 --
all three produce byte-identical output):

| | time |
|---|---|
| ruby 3.2.3 | 0.31 s |
| rust-interpreter-demo | 0.32 s |
| python 3.12.3 | 0.66 s |

`tests/fib_bench.p` (fib(31), recursion rather than arithmetic) runs in 0.11 s.

The profile is ~97% inside `interpreter::run`. Two findings worth keeping in mind before
optimising further:

- **Bounds checks dominated, and the profile understated them badly.** Removing them took
  the benchmark from 0.66 s to 0.34 s, a 1.94x speedup, even though `perf` attributed only
  ~3.8% to `Vec::index`. The compare instruction is cheap; what costs is the optimisation
  the panic paths inhibit across the dispatch loop. This is why `run` verifies once and
  then indexes unchecked (see "Verification" above). It also means percentages from a
  sampling profile are a poor guide to what removing something will actually buy.
- **`Value` not being `Copy` costs much less than it looks.** It holds an `Rc<String>`, so
  every register write runs a real drop: ~3.5% of the current runtime, about 12 ms of
  340 ms. Making it `Copy` by replacing the `Rc` with an index into a string table does
  *not* work on its own -- `line := line + "*"` allocates at run time, and an append-only
  table never frees the intermediates (~2 GB of dead strings on `tests/mandelbrot.p`).
  The `Rc` is what frees them. Doing this properly needs a GC or manual refcounting, and
  manual refcounting puts the branch straight back.

Type specialisation (above) removed the runtime operand-type dispatch and was worth a
further ~6%, taking 0.34 s to 0.32 s. Worth less than it looks, because the branch it
removed was highly predictable -- the same arm every time through a loop. Making
conversions explicit in the language afterwards cost nothing at run time and removed the
compiler's coercion machinery entirely.

What is left is the `Value` representation itself: the register write and `Value`'s drop
are now the two largest inlined costs at ~4% each. Both are inherent to a 16-byte enum
with a `Drop` impl, so the next step would be the `Copy` representation described above,
which needs a garbage collector to be viable.

`examples/` holds working programs kept as documentation of what the language supports;
see `examples/README.md` for an index. They are not run by `cargo test`.

## Current Limitations
- No mutual recursion: a function must be declared before it is called
- No nested function declarations, and no closures
- Functions cannot read top-level variables (parameters only)
- No data structures (arrays, etc.)
- No module system
- At most 65535 simultaneously live values per frame (the `u16` slot encoding); the
  compiler reports this rather than truncating