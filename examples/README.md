# Examples

Working programs in the language, kept as documentation of what the interpreter supports.
Every file here runs correctly; run one with:

```bash
cargo run --release examples/simple_add.p
```

These are *not* part of the automated test suite -- behaviour is pinned by the unit tests
in `src/interpreter.rs` and `src/compiler.rs`. The benchmark and verification programs
live in `tests/` instead.

## Basics
| File | Shows |
|---|---|
| `simple_add.p` | variables, arithmetic, `output` |
| `simple_debug.p` | the smallest useful program |
| `simple_for.p`, `for_test_simple.p`, `for_empty.p`, `for_test_init.p` | `for` loops |
| `loops.p` | nested loops over floats |
| `fib.p` | iterative Fibonacci, F(53) |

## Functions
| File | Shows |
|---|---|
| `simple_func.p`, `add_func.p`, `func_test2.p` | declaration, named arguments |
| `simple_const.p` | a function with no parameters |
| `func_no_call.p` | a declaration that is never called |
| `test_func_return.p` | returning a `Str` |
| `test_cond_return.p` | `return` from both arms of an `if` |
| `functions.p` | several functions, including a `-> Unit` one |
| `recursive_test.p` | recursion with locals live across the call |
| `nested_func.p`, `nested_func_test.p` | functions calling functions |
| `debug_func.p`, `trace_func.p` | small programs used while bringing calls up |

## Conversions
The language has no implicit int/float promotion; `Flt(n)` and `Int(x)` are explicit.
`examples/mandelbrot_functions.p` and `tests/mandelbrot*.p` show them in use, e.g.
`width / Flt(x_resolution)`.

## Scope
| File | Shows |
|---|---|
| `nested_scopes.p` | shadowing across three nesting levels |
| `scope_assignment.p` | assigning to an outer variable vs shadowing it |
| `scope_error.p` | re-declaring a name in the same scope (allowed; the later one wins) |

## Short-circuit operators
These were the cases that exposed the loop-condition bug: the `and` in a loop condition
has to be re-evaluated on every iteration, not just the first.

| File | Shows |
|---|---|
| `test_and_cond.p` | `and` in a `for` condition |
| `test_and_nofunc.p`, `test_complex_and.p` | a flag that goes false mid-loop, ending it |

## Mandelbrot
| File | Shows |
|---|---|
| `mandelbrot_functions.p` | 80x40, membership test factored into a function |
| `mandelbrot_simple_func.p` | 10x8, early `return` from inside a nested loop |
| `test_mandel_func.p` | membership as a `-> Bool` function, two probe points |
| `test_mandel_debug.p` | the same with tracing output |

`mandelbrot_functions.p` renders identically to `tests/mandelbrot_small.p` and to
`tests/mandelbrot_reference.py`, so the function and inline versions cross-check.
