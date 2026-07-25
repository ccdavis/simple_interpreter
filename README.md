The project demonstrates a technique for compiling a programming language to a flattened structure and interpreting it mostly left to right, rather than recursively top-down. The compiler adds to the target byte code in a natural recursive descent style.

The parser and compiler design illustrate how to design a single pass parser-compiler with recursive descent.

There's a hand rolled lexical analyzer to produce the tokens for the parser.

The interpreter architecture performs several times faster than classic tree-walking without significantly complicating the interpreter or target format.

It also has the benefit of being relatively  easy to translate to other intermediate representations and even assembly languages. 

One disadvantage is that it will be harder to apply sophisticated optimizations since there's no AST, or at least one has to create one after the fact to analyze the program, then re-emit the flattened code if you wanted to optimize on a tree.

The interpreter ends up resembling a register machine like Lua's. 

It executes pretty fast. The Mandelbrot benchmark runs nearly exactly as fast as the equivalent program on Ruby 3.2.3 and twice as fast as the CPython 3.12 benchmark program. Best of three on `tests/mandelbrot_bench.p` (400x400, 100 iterations per point), against line-for-line ports of the same program:

| | time |
|---|---|
| ruby 3.2.3 | 0.31 s |
| rust-interpreter-demo | 0.32 s |
| python 3.12.3 | 0.66 s |


I wrote the first version of the  lexer, parser, compiler and (flawed) interpreter by hand. Then I used Claude Opus4.6 to try to improve the interpreter, with mixed success. Later I used Opus 5 to review and clean up minor issues in the compiler and implement back-patching, allowing for a reasonable interpreter design and performance improvements.

## Goals

The goal for now is to make a language and interpreter sufficient to write and test out interesting benchmark programs and try to maximize performance of the interpreter, while keeping a clean single-pass compiler implementation.

## Non Goals

* An interesting programming language
* Fully featured language  with data structures or modules

### Interpreter

The `Expr` type started out as the expressions of the language itself, treated as bytecode at a somewhat higher level than a typical vm would. It has drifted toward being real bytecode. The tree-shaped variants (`If`, `For`, `StmtList`) are replaced by explicit branches, and arithmetic split into one instruction per operand type. What's left is a three-address register machine with `LoadConst`, `BinaryFloat`, `BranchFalse`, `Call`, `Return`.  Each instruction names the slot it writes. See the `expression` module.

The vm loops through a vector of expressions in order left to right, rather than navigating them semantically top-down as a tree. That ought to improve cache locality for better performance. If we show this interpretation strategy produces correct program execution, we could confidently make a simple translator from the expressions to WASM or even assembly. The expressions contain all the necessary information to generate labels for flow-control.

Two different kinds of index show up in the emitted expressions. Jump targets are absolute addresses into the instruction "tape", filled in by back-patching once the compiler knows where a block ends; see `if_stmt` and `for_stmt` in the compiler. Operands, on the other hand, are slots: Registers relative to the current call frame. The same instruction addresses a different register in each activation of a function. That's what makes recursion work without the compiler knowing anything about frames.

All variants of the `Expr` type fit in 8 bytes, and a test in the `expression` module asserts it.  Keeping instructions to 8 bytes requires side tables: types live in an array parallel to the instructions rather than inside them, literals live in a constant pool, and slots are `u16`. There is a one-byte tag, a one-byte operator and three slots.

###   Performance and profiling

The sample program now matches Ruby and runs about twice as fast as Python (numbers above). It's faster by a lot compared to a tree-walk interpreter I wrote a few years ago.

Once I tested a 1600 x 1600 Mandelbrot image with 100 iterations per point against my language and Ruby and Python, I wanted to profile my interpreter. The Rust `flamegraph` package is a nice and mostly easy way to get flamegraphs working for compiled programs (once you have perf set up properly for your system.) `./prof.sh` wraps it up: it finds a usable `perf` itself, samples `cpu-clock` because WSL2 exposes no hardware PMU, and pipes the folded stacks through `c++filt` so the Rust v0 symbol names are readable.

The Rust compiler is almost too good here. The main `run()` method inlines everything it calls, so ~97% of the graph is just `run()`. To get anything out of it you need DWARF call graphs and inline expansion, which is why the release profile includes debug info. With that, the inlined frames show up individually and the graph is useful.

The big lesson was that **a sampling profile is a poor guide to what removing something will actually buy.** `perf` attributed only ~3.8% to bounds-checked indexing on the register vector. Removing those checks made the benchmark 1.94x faster (0.66 s to 0.34 s). The compare instruction really is cheap; what costs is the optimization the panic paths inhibit across the whole dispatch loop. Conversely, type dispatch *looked* like it should be expensive and was worth about 6%, because the branch it removed was highly predictable -- a loop takes the same arm every iteration.

Skipping bounds checks needs justifying, so `ExpressionPool::verify()` walks the tape once before it runs and proves every slot lands inside its frame, every branch target inside the tape, and that the program ends with `Halt`. After that the VM can index unchecked. It's the same bargain a bytecode verifier makes: pay once, then trust the code.

###  Design improvement ideas

#### Speed up type-generic operations -- done

This one is implemented, so what follows is a description rather than a plan.

The old design had a single `Add(lhs, rhs)` instruction and the interpreter picked the right arithmetic with a `match` on the operand types, every time it executed. Since the compiler already knows every type, that match was re-deriving something it had been told.

The AOT option below is what I did: the compiler emits the specialized instruction directly, on the spot, with no second pass. `Binary(Add, ..)` became `BinaryInt` / `BinaryFloat` / `ConcatStr`, and comparisons split the same way into `CompareInt` / `CompareFloat` / `CompareStr` / `CompareBool`. A type tag as a third byte would have pushed `Expr` to 12, so the type went into the instruction name instead of into a field.

Doing it on the spot only works because operands are guaranteed to agree by the time an instruction is emitted, which is why the language now has no implicit int/float promotion. `Flt(x)` and `Int(x)` are explicit, mixing the two is a type error, and the error message names the conversion that fixes it. 

It was worth about 6% performance. Less than I expected, for the reason in the profiling section: the branch it removed was already predicted well.

##### JIT

Instead of runtime dispatch to the right type of instruction, a JIT could realize that the particular expression will always use the same types  and skip the match, generating or plucking out a ready made function. In Rust you could do this with closures. That approach might hurt the cache efficiency so profiling would be called for.  

This approach has the advantage that it can  adapt to statically typed or dynamically typed languages up to a point. As the interpreter runs it can usually know that every time it returns to an instruction the operands will be the same type as the first time (but not in all scenarios.) Since this language is statically typed the AOT route above was simpler and got the same result.

#### What's left

The remaining headroom is the `Value` representation itself. It's a 16-byte enum with a `Drop` impl, so every register write costs a drop check (~3.5%) on top of the write. Making it `Copy` sounds obvious and doesn't work on its own: `line := line + "*"` allocates at run time, and replacing the `Rc<String>` with an index into a string table means nothing ever frees the intermediates -- about 2 GB of dead strings on `tests/mandelbrot.p`. The `Rc` is what frees them. Doing it properly needs a garbage collector, and manual refcounting just puts the branch back.

#### Fully replace expressions / instructions with function pointers / closures

In this model of interpretation   the VM becomes radically simplified: The compiler spits out functions for operations -- there's no "instruction set" as such, and the VM state becomes simpler to manage.  The "instructions" the compiler outputs consists of an array of function pointers. In the traditional VM (and my current design) the VM is mostly a big "switch" or "match" for every type of operation but in this new model that evaporates.

Each function the compiler emits will return  an offset from its current instruction pointer, which can include negative offsets for looping behavior. You still have a basic stack for remembering scopes. 

The functions take the VM as an argument and their other arguments will carry the specific data needed for their work.   Normally the function will return 1, which will increment the VM's instruction pointer by 1, and it calls the function at that index in the instructions and the interpretation continues.

How you implement this technique highly depends on the  language being used -- it may be nearly impossible in plain C. In Rust I think you'd use boxed closures. 

I've seen this before, or some variation of it anyhow. Here <a href="https://planetscale.com/blog/faster-interpreters-in-go-catching-up-with-cpp"> Faster Interpreters in Go </a> explains it pretty well with  performance test results. They point out there's a 20% overhead on these "instruction" functions. I'm not sure how similar a Rust implementation using boxed fn would be, but probably similar. It might turn out that just doing specialized operations would be faster for some types of work.

Finally, I have to note that aside from likely performance benefits, the function-list technique ought to make maintaining the language as a whole a lot easier. There's basically no separate VM and front end of the interpreter to keep in sync: You add new functionality to the language by having the compiler emit new kinds of functions. The VM is bound to execute them as long as they behave like the other function-instructions.

##### Compile the compiled expressions 

Since the `Expr` enums are much like rather high-level  assembly language, one could try to transpile them to a real intermediate representation for a backend like QBE or Cranelift or LLVM. Or, you could make a translation layer to true assembly even. Labeling addresses and managing the stack would be some extra work.

## Parser and Compiler Details

The parser works its way top-down recursively through the `source` input tokens to terminals in the language's grammar.  It's organized so that each parse function for an expression variant adds an expression to the `target` in order. The parsing order transforms the  hypothetical syntax tree to the flat structure the interpreter needs. 

The single pass compilation process uses the parser and a symbol table to remember where values live -- every parse function returns the slot holding its result along with that result's data type. When it has parsed a variable's declaration it stores that slot in the symbol table, scoped, along with the type. Type checking then happens on the way up as those pairs are threaded through the expression grammar, with symbol table lookups for names defined elsewhere.

Slots are allocated and reused rather than handed out one per expression: variables sit at the bottom of a frame, expression temporaries stack above them and are released as they're consumed, and everything is released at each statement boundary. A frame ends up as large as the peak number of values rather than the instruction count -- `fib` needs 5 slots for a ~20-instruction body. The one subtlety is that a block's variables have to be allocated above any temporary the enclosing construct still holds on to, or a local declared inside a loop body could overwrite the condition the loop is about to re-test.

This design is necessary to implement control flow well in the interpreter. The trick is not to derive jump targets from the shape of the tree. Emit an explicit `Branch` / `BranchFalse` with a placeholder, keep its address in a local, and patch it once you know where the block ended. `for` loops emit the condition *inside* the loop so it re-evaluates properly, and `and` / `or` lower to branches around a result slot, which is what makes them short-circuit correctly even in a loop condition.

## The Language

The language has the bare minimum features to write interesting benchmark programs: variables, "for" loops, "if" statements, logical and comparison operators, arithmetic, an 'output' statement, several data types -- and functions, including recursion.

I've written a naive Mandelbrot set renderer as a first real program to benchmark. 

The syntax has some warts I know how to correct, and will at some point.

```
let x := 8;
let y := 999;
let result := false;
if (x > y) {
    result := true
} else {
    result := false;
};

let factors := 0;
for (x < y) {
    if (x / 9 * 9 = x and x / 2 * 2 = x) {
        output "Factor of 9 and two!";
        output x;
        factors := factors + 1
    };
    x := x + 1
};
output "Total factors of 9 and two:";
output factors
```

That prints 55. (Yes, this is not an interesting benchmark.) There's no modulo operator yet, hence the `x / 9 * 9 = x` divisibility test -- `/` on two integers is integer division.

Functions take named arguments and need type annotations:

```
func factorial(n: Int) -> Int {
    if (n <= 1) { return 1 };
    return n * factorial(n: n - 1)
};

output factorial(n: 10)
```

Conversions between `Int` and `Float` are explicit, Pascal style, named after the type:

```
let width := 3.0;
let steps := 400;
let increment := width / Flt(steps);
```

`Int(x)` goes the other way and takes the integer part, truncating toward zero, so `Int(-2.9)` is `-2`. There's no implicit promotion at all -- `1 + 2.5` is a type error, and so is passing an `Int` where a `Float` parameter is declared. See `examples/` for a directory of small working programs, one per feature.

As in Pascal, the ';' separates statements rather than terminating them, so the last statement in a list needs no semicolon -- though a trailing one is allowed and means nothing. Some statements have a value and some don't: `output` and `let` yield theirs, while an assignment or an `if` yields nothing, and the program reports the value of its last top-level statement. I'd like to expose that properly one day so `if` can be used as an expression and blocks can yield values the way Rust's do.

The '(',')' symbols are redundant in the "if" and "for" statements. The ':=' assignment statement is also used on variable declaration which I don't love, though maybe it's fine. 

at some point I'd like to add mutable and immutable variables in case that helps with performance tuning. Also I'd like some basic structured data type like arrays at least to make more algorithms easier to express.
