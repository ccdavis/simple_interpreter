//! A small statically-typed language, compiled in one pass to a flat instruction tape
//! and executed by a register VM.
//!
//! The pipeline runs left to right, one pass per stage:
//!
//! ```text
//!   source text --[lex]--> tokens --[compiler]--> instruction tape --[interpreter]--> value
//! ```
//!
//! There is no syntax tree. The compiler emits instructions as it parses, so the parse
//! functions in [`compiler`] double as the code generator: each returns the slot holding
//! its result and that result's type, which is how type checking happens on the way up
//! without a separate pass.
//!
//! Where to start reading:
//!
//! * [`expression`] -- the instruction set, and the program the other two stages agree on
//! * [`compiler`] -- the grammar, and how control flow becomes branches
//! * [`interpreter`] -- the execution loop, which is smaller than you might expect

pub mod compiler;
pub mod expression;
pub mod interpreter;
pub mod lex;
pub mod parser;
pub mod symbols;
pub mod token;
pub mod types;
pub mod value;

use compiler::LanguageParser;
use std::fs;
use token::Token;

/// Compile and run a token stream, reporting any errors. Returns a process exit code.
pub fn compile_and_run(code: Vec<Token>) -> i32 {
    let mut parser = LanguageParser::new(code);
    let program = match parser.parse_program() {
        Ok(program) => program,
        Err(errors) => {
            // Compilation collects as many errors as it can rather than stopping at the
            // first, so report all of them.
            for e in errors {
                eprintln!("{}", e);
            }
            return 1;
        }
    };

    match interpreter::run(&program) {
        Ok(outcome) => {
            println!("Total instructions: {}", outcome.instructions);
            println!("Final value: {}", outcome.value);
            0
        }
        Err(e) => {
            eprintln!("{}", e);
            1
        }
    }
}

fn main() {
    let Some(filename) = std::env::args().nth(1) else {
        eprintln!("Supply a file name as the first argument to the interpreter.");
        std::process::exit(1);
    };
    let source = match fs::read_to_string(&filename) {
        Ok(text) => text,
        Err(e) => {
            eprintln!("Error reading '{}': {}", filename, e);
            std::process::exit(1);
        }
    };
    let tokens = lex::Scanner::new(&source).tokenize();
    std::process::exit(compile_and_run(tokens));
}
