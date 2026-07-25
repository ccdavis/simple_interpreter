//! The virtual machine.
//!
//! One loop over a flat array of instructions. Because the compiler resolved every name
//! to a slot, every jump to an address, and every operator to a type, there is nothing
//! left to look up at run time -- which is why this file is the shortest stage.

use super::expression::{Expr, ExpressionPool, VerifyError};
use super::token::{CompareOp, Op};

pub use super::value::{RuntimeError, Value};

use std::fmt;

const DEBUG: bool = false;
const MAX_CALL_DEPTH: usize = 10_000;

/// A suspended activation, restored by `Return`.
struct Frame {
    return_addr: usize,
    /// The caller's frame pointer.
    caller_fp: usize,
    /// Absolute register the return value is written into.
    result_register: usize,
}

pub struct Outcome {
    pub value: Value,
    pub instructions: u64,
}

/// Why a run did not produce a value.
#[derive(Debug, Clone, PartialEq)]
pub enum ExecError {
    /// The program failed verification, so it was never started.
    Malformed(VerifyError),
    /// The program ran and hit a fault.
    Runtime(RuntimeError),
}

impl fmt::Display for ExecError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Self::Malformed(e) => write!(f, "{}", e),
            Self::Runtime(e) => write!(f, "{}", e),
        }
    }
}

impl std::error::Error for ExecError {}

impl From<VerifyError> for ExecError {
    fn from(e: VerifyError) -> Self {
        ExecError::Malformed(e)
    }
}

impl From<RuntimeError> for ExecError {
    fn from(e: RuntimeError) -> Self {
        ExecError::Runtime(e)
    }
}

/// Apply a comparison to two already-unwrapped operands of the same type.
#[inline(always)]
fn compare<T: PartialOrd + PartialEq + ?Sized>(op: &CompareOp, lhs: &T, rhs: &T) -> bool {
    match op {
        CompareOp::Eq => lhs == rhs,
        CompareOp::Ne => lhs != rhs,
        CompareOp::Lt => lhs < rhs,
        CompareOp::Gt => lhs > rhs,
        CompareOp::Lte => lhs <= rhs,
        CompareOp::Gte => lhs >= rhs,
    }
}

/// Execute the tape.
///
/// The loop is genuinely linear: fetch, compute, write the destination register, advance.
/// Branches assign the program counter directly. There is no control stack for blocks and
/// nothing at run time needs to work out where a block ends -- the compiler already wrote
/// the targets down.
///
/// Every operand is a slot in the current frame, so a register is `fp + slot`. A `Call`
/// gives the callee a fresh block of registers above the caller's, which is what makes
/// recursion work. Frames are sized by the compiler to the function's peak live-value
/// count, so they are typically a handful of registers regardless of code size.
///
/// Register and tape access here is unchecked, which is worth roughly a factor of two on
/// arithmetic-heavy programs -- not so much for the compare instruction as for the
/// optimisation the panic paths inhibit. `pool.verify()` below is what pays for it.
pub fn run(pool: &ExpressionPool) -> Result<Outcome, ExecError> {
    if DEBUG {
        pool.debug_dump();
    }

    // Everything below indexes registers and the tape without bounds checks. This is the
    // one call that makes that sound: it proves every slot lands inside its frame, every
    // branch target and function entry inside the tape, and that the tape ends with Halt
    // so `pc` cannot walk off the end. Do not remove it, and do not introduce an
    // unchecked access for anything it does not already check.
    pool.verify()?;

    let mut registers: Vec<Value> = vec![Value::None; pool.main_frame_size.max(1)];
    let mut frames: Vec<Frame> = Vec::with_capacity(64);
    let mut staged_args: Vec<Value> = Vec::with_capacity(16);
    let mut register_top = pool.main_frame_size;
    let mut fp: usize = 0;
    let mut instructions: u64 = 0;
    let mut pc: usize = 0;

    /// Read a slot in the current frame.
    ///
    /// SAFETY: verification proved `slot < frame_size` for the frame live at this
    /// address, and every frame is allocated to at least its `frame_size` before `fp` is
    /// set to it, so `fp + slot` is always in bounds.
    macro_rules! reg {
        ($slot:expr) => {
            unsafe { registers.get_unchecked(fp + $slot.index()) }
        };
    }

    /// Write a slot in the current frame. Same invariant as `reg!`.
    macro_rules! set_reg {
        ($slot:expr, $value:expr) => {{
            let value = $value;
            *unsafe { registers.get_unchecked_mut(fp + $slot.index()) } = value;
        }};
    }

    loop {
        instructions += 1;

        if DEBUG {
            println!("{:>6}: {:?}  (fp {})", pc, pool.exprs[pc], fp);
        }

        // SAFETY: `pc` starts at 0 in a non-empty tape and only ever becomes a verified
        // branch target, a verified function entry, or `pc + 1` for an instruction that
        // is not the final Halt.
        match unsafe { pool.exprs.get_unchecked(pc) } {
            Expr::Halt => break,

            Expr::Unit(dest) => set_reg!(dest, Value::None),

            // SAFETY: verification proved every constant index is inside the pool.
            Expr::LoadConst(dest, k) => {
                set_reg!(
                    dest,
                    unsafe { pool.constants.get_unchecked(*k as usize) }.clone()
                )
            }

            Expr::Copy(dest, src) => set_reg!(dest, reg!(src).clone()),

            Expr::IntToFloat(dest, src) => {
                let v = reg!(src).as_int("Flt(..)")?;
                set_reg!(dest, Value::Flt(v as f64));
            }

            // Truncates toward zero, so Int(-2.7) is -2. `as` saturates at the integer
            // bounds and maps NaN to 0 rather than being undefined.
            Expr::FloatToInt(dest, src) => {
                let v = reg!(src).as_float("Int(..)")?;
                set_reg!(dest, Value::Int(v as i64));
            }

            Expr::NegateInt(dest, src) => {
                let v = reg!(src).as_int("unary '-'")?;
                set_reg!(dest, Value::Int(v.wrapping_neg()));
            }

            Expr::NegateFloat(dest, src) => {
                let v = reg!(src).as_float("unary '-'")?;
                set_reg!(dest, Value::Flt(-v));
            }

            // No type dispatch: the compiler already proved both operands are integers.
            Expr::BinaryInt(op, dest, lhs, rhs) => {
                let l = reg!(lhs).as_int("integer arithmetic")?;
                let r = reg!(rhs).as_int("integer arithmetic")?;
                let value = match op {
                    Op::Add => l.wrapping_add(r),
                    Op::Sub => l.wrapping_sub(r),
                    Op::Mul => l.wrapping_mul(r),
                    Op::Div => {
                        if r == 0 {
                            return Err(RuntimeError::DivideByZero.into());
                        }
                        l.wrapping_div(r)
                    }
                };
                set_reg!(dest, Value::Int(value));
            }

            Expr::BinaryFloat(op, dest, lhs, rhs) => {
                let l = reg!(lhs).as_float("float arithmetic")?;
                let r = reg!(rhs).as_float("float arithmetic")?;
                let value = match op {
                    Op::Add => l + r,
                    Op::Sub => l - r,
                    Op::Mul => l * r,
                    // IEEE division: x/0.0 is an infinity, not a fault.
                    Op::Div => l / r,
                };
                set_reg!(dest, Value::Flt(value));
            }

            Expr::ConcatStr(dest, lhs, rhs) => {
                let value = {
                    let l = reg!(lhs).as_string("string concatenation")?;
                    let r = reg!(rhs).as_string("string concatenation")?;
                    Value::concat(l, r)
                };
                set_reg!(dest, value);
            }

            Expr::CompareInt(op, dest, lhs, rhs) => {
                let l = reg!(lhs).as_int("integer comparison")?;
                let r = reg!(rhs).as_int("integer comparison")?;
                set_reg!(dest, Value::Bool(compare(op, &l, &r)));
            }

            Expr::CompareFloat(op, dest, lhs, rhs) => {
                let l = reg!(lhs).as_float("float comparison")?;
                let r = reg!(rhs).as_float("float comparison")?;
                set_reg!(dest, Value::Bool(compare(op, &l, &r)));
            }

            Expr::CompareStr(op, dest, lhs, rhs) => {
                let value = {
                    let l = reg!(lhs).as_string("string comparison")?;
                    let r = reg!(rhs).as_string("string comparison")?;
                    compare(op, l, r)
                };
                set_reg!(dest, Value::Bool(value));
            }

            Expr::CompareBool(op, dest, lhs, rhs) => {
                let l = reg!(lhs).as_bool("boolean comparison")?;
                let r = reg!(rhs).as_bool("boolean comparison")?;
                set_reg!(dest, Value::Bool(compare(op, &l, &r)));
            }

            Expr::Output(dest, src) => {
                let v = reg!(src).clone();
                println!("{}", v);
                set_reg!(dest, v);
            }

            Expr::Branch(target) => {
                pc = *target as usize;
                continue;
            }

            Expr::BranchFalse(cond, target) => {
                if !reg!(cond).as_bool("branch condition")? {
                    pc = *target as usize;
                    continue;
                }
            }

            Expr::BranchTrue(cond, target) => {
                if reg!(cond).as_bool("branch condition")? {
                    pc = *target as usize;
                    continue;
                }
            }

            Expr::Arg(src) => staged_args.push(reg!(src).clone()),

            Expr::Call(func_id, dest) => {
                // Verification proved this index is valid; calls are rare enough that the
                // check costs nothing measurable, so it stays.
                let info = &pool.functions[func_id.0 as usize];
                if frames.len() >= MAX_CALL_DEPTH {
                    return Err(RuntimeError::CallStackOverflow.into());
                }
                let new_fp = register_top;
                let frame_size = info.frame_size as usize;
                if registers.len() < new_fp + frame_size {
                    registers.resize(new_fp + frame_size, Value::None);
                }
                // The staged arguments are already in parameter order, and parameters
                // occupy the first slots of the new frame.
                let arity = info.params.len();
                if staged_args.len() < arity {
                    return Err(ExecError::Malformed(VerifyError {
                        problem: "call reached with too few staged arguments",
                        address: pc as u32,
                    }));
                }
                for (k, value) in staged_args.drain(staged_args.len() - arity..).enumerate() {
                    registers[new_fp + k] = value;
                }
                frames.push(Frame {
                    return_addr: pc + 1,
                    caller_fp: fp,
                    result_register: fp + dest.index(),
                });
                register_top = new_fp + frame_size;
                fp = new_fp;
                pc = info.entry as usize;
                continue;
            }

            Expr::Return(src) => {
                let value = reg!(src).clone();
                let frame = match frames.pop() {
                    Some(f) => f,
                    None => break, // 'return' at top level: nothing left to return to
                };
                registers[frame.result_register] = value;
                // This frame started at fp, so releasing it is just moving the top back.
                register_top = fp;
                fp = frame.caller_fp;
                pc = frame.return_addr;
                continue;
            }
        }

        pc += 1;
    }

    Ok(Outcome {
        value: registers[pool.result_slot.index()].clone(),
        instructions,
    })
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::compiler::{CompilerError, LanguageParser};
    use crate::lex::Scanner;

    /// Compile and run, returning the program's final value.
    fn eval(source: &str) -> Result<Value, String> {
        let pool = compile(source)?;
        match run(&pool) {
            Ok(outcome) => Ok(outcome.value),
            Err(e) => Err(e.to_string()),
        }
    }

    fn compile(source: &str) -> Result<ExpressionPool, String> {
        let mut scanner = Scanner::new(source);
        let tokens = scanner.tokenize();
        let mut parser = LanguageParser::new(tokens);
        parser
            .parse_program()
            .map_err(|errors: Vec<CompilerError>| {
                errors
                    .iter()
                    .map(|e| e.to_string())
                    .collect::<Vec<String>>()
                    .join("\n")
            })
    }

    fn expect(source: &str, expected: &str) {
        match eval(source) {
            Ok(value) => assert_eq!(expected, value.to_string(), "for program:\n{}", source),
            Err(e) => panic!(
                "expected '{}' but compilation/execution failed:\n{}",
                expected, e
            ),
        }
    }

    // ---- basics ------------------------------------------------------------

    #[test]
    fn literals_and_arithmetic() {
        expect("output 5 + 9 * 55", "500");
        expect("output (5 + 9) * 55", "770");
        expect("output 7 / 2", "3");
        expect("output 7.0 / 2.0", "3.5");
        expect("output \"Hello\"", "Hello");
        expect("output \"a\" + \"b\"", "ab");
        expect("output -3 + 10", "7");
        expect("output - 2.5 * 2.0", "-5");
    }

    #[test]
    fn let_and_assign() {
        expect("let a := 8; output a", "8");
        expect("let a := 2; a := a + 1; output a", "3");
        expect("let a := 1; let b := a + 1; output b", "2");
    }

    #[test]
    fn divide_by_zero_is_a_runtime_error() {
        assert!(eval("output 1 / 0")
            .unwrap_err()
            .contains("division by zero"));
    }

    // ---- regressions: control flow ----------------------------------------

    /// A bare `if` whose condition is false used to abandon a control-stack frame,
    /// which stopped the enclosing loop after a single iteration.
    #[test]
    fn bare_if_inside_a_loop_does_not_break_the_loop() {
        expect(
            "let i := 0;
             for (i < 3) {
                 if (i = 99) { output \"never\" };
                 i := i + 1
             };
             output i",
            "3",
        );
    }

    /// Block extents used to be derived from the last statement's *node* address, but
    /// compound statements are emitted before their bodies, so the computed address
    /// landed inside the nested block.
    #[test]
    fn compound_statement_last_in_a_block() {
        expect(
            "let i := 0;
             for (i < 3) {
                 i := i + 1;
                 if (i = 2) { output \"two\" } else { output \"not two\" }
             };
             output i",
            "3",
        );
    }

    /// The same bug, without a loop: control fell out of the `then` branch straight
    /// into the `else` branch when the last statement of `then` was itself an `if`.
    #[test]
    fn nested_if_does_not_fall_through_to_the_outer_else() {
        let source = "let a := 1;
             let hits := 0;
             if (a = 1) {
                 if (a = 1) { hits := hits + 1 } else { hits := hits + 10 }
             } else {
                 hits := hits + 100
             };
             output hits";
        expect(source, "1");
    }

    /// Loop conditions used to re-run only their root node, so anything computed in a
    /// subexpression went stale and the loop never terminated.
    #[test]
    fn loop_condition_subexpressions_are_re_evaluated() {
        expect("let i := 0; for (i + 1 < 4) { i := i + 1 }; output i", "3");
    }

    /// `and` in a loop condition used to be skipped entirely after the first iteration.
    #[test]
    fn and_in_a_loop_condition_is_re_evaluated() {
        expect(
            "let keep_going := true;
             let i := 0;
             for (keep_going and i < 10) { keep_going := false; i := i + 1 };
             output i",
            "1",
        );
    }

    #[test]
    fn nested_loops() {
        expect(
            "let x := 1; let y := 1; let outer := 0; let inner := 0;
             for (x < 5) {
                 outer := outer + 1;
                 y := 1;
                 for (y < 10) { inner := inner + 1; y := y + 1 };
                 x := x + 1
             };
             output inner + outer",
            "40",
        );
    }

    #[test]
    fn if_else_chooses_the_right_branch() {
        expect(
            "let a := 2; if (a = 2) { output 99 } else { output 0 }; output a",
            "2",
        );
        expect(
            "let a := 3; if (a = 2) { output 99 } else { output 0 }; output a",
            "3",
        );
    }

    /// A trailing `if` used to fail to parse: at EOF the token check matched anything,
    /// so the parser speculatively entered a non-existent `else`.
    #[test]
    fn if_at_end_of_program_parses() {
        expect("let a := 1; if (a = 1) { output \"yes\" }", "None");
    }

    // ---- regressions: operators -------------------------------------------

    /// `and` binds tighter than `or`, and both are left-associative.
    #[test]
    fn logical_precedence() {
        expect("output false and true or true", "True");
        expect("output true or false and false", "True");
        expect("output false or true and false", "False");
        expect("output true and true or false", "True");
    }

    #[test]
    fn logical_short_circuit() {
        // The right operand of a false `and` must not run: 1/0 would trap if it did.
        expect("let a := 0; output a > 1 and 10 / a > 1", "False");
        // Likewise the right operand of a true `or`.
        expect("let a := 0; output a = 0 or 10 / a > 1", "True");
    }

    #[test]
    fn comparisons() {
        expect("output 1 < 2", "True");
        expect("output 2 <= 2", "True");
        expect("output 3 <> 4", "True");
        expect("output 3 = 4", "False");
        expect("output 5 >= 6", "False");
    }

    /// A trailing semicolon used to inject an empty statement that changed the block's
    /// type, making otherwise identical branches fail to type check.
    #[test]
    fn trailing_semicolon_in_a_block_is_allowed() {
        expect(
            "let a := 0;
             if (a = 0) { a := 1; } else { output \"hi\"; };
             output a",
            "1",
        );
    }

    // ---- functions ---------------------------------------------------------

    #[test]
    fn simple_function() {
        expect(
            "func add(a: Int, b: Int) -> Int { return a + b };
             output add(a: 5, b: 3)",
            "8",
        );
    }

    #[test]
    fn arguments_may_be_written_in_any_order() {
        expect(
            "func sub(a: Int, b: Int) -> Int { return a - b };
             output sub(b: 3, a: 10)",
            "7",
        );
    }

    #[test]
    fn recursion() {
        expect(
            "func factorial(n: Int) -> Int {
                 if (n <= 1) { return 1 };
                 return n * factorial(n: n - 1)
             };
             output factorial(n: 10)",
            "3628800",
        );
    }

    #[test]
    fn recursion_with_two_live_calls_per_frame() {
        // Each activation must keep its own `n` across the recursive calls.
        expect(
            "func fib(n: Int) -> Int {
                 if (n < 2) { return n };
                 return fib(n: n - 1) + fib(n: n - 2)
             };
             output fib(n: 20)",
            "6765",
        );
    }

    #[test]
    fn nested_calls_as_arguments() {
        expect(
            "func add(a: Int, b: Int) -> Int { return a + b };
             func mul(x: Int, y: Int) -> Int { return x * y };
             output add(a: mul(x: 2, y: 3), b: mul(x: 4, y: 5))",
            "26",
        );
    }

    #[test]
    fn functions_returning_unit() {
        expect(
            "func greet(name: Str) -> Unit { output \"Hello,\"; output name };
             greet(name: \"Alice\");
             output \"done\"",
            "done",
        );
    }

    #[test]
    fn top_level_code_does_not_fall_into_a_function_body() {
        expect(
            "let a := 1;
             func never_called(x: Int) -> Int { return 999 };
             a := a + 1;
             output a",
            "2",
        );
    }

    #[test]
    fn runaway_recursion_reports_stack_overflow() {
        let err = eval("func f(n: Int) -> Int { return f(n: n) }; output f(n: 1)").unwrap_err();
        assert!(err.contains("call stack overflow"), "got: {}", err);
    }

    // ---- type specialisation ------------------------------------------------

    /// There is no implicit promotion. Mixing integers and floats anywhere -- arithmetic,
    /// comparison, assignment, arguments, return -- is a type error, and the message
    /// names the conversion that fixes it.
    #[test]
    fn mixing_integers_and_floats_is_rejected() {
        for (source, needle) in [
            ("output 1 + 2.5", "use Flt(..)"),
            ("output 2.5 + 1", "use Flt(..)"),
            ("output 1 < 2.5", "use Flt(..)"),
            ("output 2 = 2.0", "use Flt(..)"),
            ("let f := 1.0; f := 2", "use Flt(..)"),
            ("let n := 1; n := 2.0", "use Int(..)"),
            (
                "func g(x: Float) -> Float { return x }; output g(x: 3)",
                "use Flt(..)",
            ),
            ("func h(n: Int) -> Float { return n }", "use Flt(..)"),
        ] {
            expect_error(source, needle);
        }
    }

    /// `Flt` and `Int` are the only way across the numeric divide.
    #[test]
    fn explicit_conversions() {
        expect("output Flt(1) + 2.5", "3.5");
        expect("output 2.5 + Flt(1)", "3.5");
        expect("output Flt(7) / 2.0", "3.5");
        expect("output 7 / Int(2.0)", "3");
        expect("output Flt(1) < 2.5", "True");
        expect("output Flt(2) = 2.0", "True");
        expect("let f := 1.0; f := Flt(2); output f", "2");
        expect("let n := 1; n := Int(2.7); output n", "2");
        expect(
            "func g(x: Float) -> Float { return x * 2.0 }; output g(x: Flt(3))",
            "6",
        );
        expect(
            "func h(n: Int) -> Float { return Flt(n) }; output h(n: 4) + 0.25",
            "4.25",
        );
    }

    /// `Int(..)` is the integer part: it truncates toward zero rather than flooring, so
    /// Int(-2.9) is -2, not -3.
    #[test]
    fn int_conversion_truncates_toward_zero() {
        expect("output Int(2.9)", "2");
        expect("output Int(2.1)", "2");
        expect("output Int(-2.9)", "-2");
        expect("output Int(-2.1)", "-2");
        expect("output Int(0.0)", "0");
    }

    /// Converting to the type a value already has is allowed and costs nothing.
    #[test]
    fn conversions_to_the_same_type_are_a_no_op() {
        expect("output Int(3)", "3");
        expect("output Flt(3.5)", "3.5");
    }

    #[test]
    fn conversions_between_unrelated_types_are_rejected() {
        expect_error("output Int(\"abc\")", "Can't convert string to integer");
        expect_error("output Flt(true)", "Can't convert boolean to float");
        expect_error("output Str(1)", "Can't convert integer to string");
    }

    #[test]
    fn a_function_may_not_be_named_after_a_type() {
        expect_error(
            "func Int(n: Int) -> Int { return n }",
            "reserved for conversions",
        );
    }

    #[test]
    fn comparisons_of_matching_types() {
        expect("output 2.5 < 1.5", "False");
        expect("output 3.0 >= 3.0", "True");
        expect("output \"a\" < \"b\"", "True");
        expect("output true = true", "True");
        expect("output true <> false", "True");
    }

    #[test]
    fn integer_division_by_zero_still_traps() {
        assert!(eval("output 1 / 0")
            .unwrap_err()
            .contains("division by zero"));
        assert!(eval("let a := 0; output 5 / a")
            .unwrap_err()
            .contains("division by zero"));
    }

    /// Float division follows IEEE rather than trapping.
    #[test]
    fn float_division_by_zero_is_infinity() {
        expect("output 1.0 / 0.0", "inf");
        expect("output -1.0 / 0.0", "-inf");
    }

    #[test]
    fn string_concatenation_and_comparison() {
        expect("output \"ab\" + \"cd\"", "abcd");
        expect(
            "let s := \"\"; s := s + \"x\"; s := s + \"y\"; output s",
            "xy",
        );
        expect("output \"abc\" = \"abc\"", "True");
    }

    // ---- slot reuse safety -------------------------------------------------

    /// Block locals are allocated above any live temporary of the enclosing construct,
    /// so declaring variables inside a loop body cannot overwrite the loop's condition.
    #[test]
    fn block_locals_do_not_clobber_a_live_loop_condition() {
        expect(
            "let i := 0;
             let total := 0;
             for (i < 3) {
                 let a := 100;
                 let b := 200;
                 total := total + a + b;
                 i := i + 1
             };
             output total",
            "900",
        );
    }

    #[test]
    fn slot_reuse_survives_nested_blocks() {
        expect(
            "let i := 0;
             let total := 0;
             for (i < 3) {
                 if (i < 10) {
                     let x := 5;
                     if (x = 5) { let y := 6; total := total + x + y }
                 };
                 i := i + 1
             };
             output total",
            "33",
        );
    }

    /// The result slot of a short-circuit operator must survive the temporaries its
    /// right-hand side allocates.
    #[test]
    fn short_circuit_result_survives_nested_temporaries() {
        expect("output false or (1 + 2 + 3 = 6 and 2 * 3 = 6)", "True");
        expect("output true and (1 + 1 = 3 or 4 - 1 = 3)", "True");
        expect("output (1 = 1 and 2 = 2) or (3 = 4 and 5 = 5)", "True");
    }

    /// Deeply nested arithmetic reuses temporaries; the result must still be right.
    #[test]
    fn deep_expressions_reuse_temporaries_correctly() {
        expect("output 1 + 2 * 3 + 4 * 5 + 6 * 7 + 8 * 9 + 10", "151");
        expect("output ((1 + 2) * (3 + 4)) - ((5 + 6) * (7 - 8))", "32");
    }

    /// Each activation keeps its own locals across a recursive call. If frames shared
    /// slots, `here` would come back holding the callee's value.
    #[test]
    fn recursion_keeps_locals_live_across_the_call() {
        expect(
            "func sum_to(n: Int) -> Int {
                 if (n <= 0) { return 0 };
                 let half := n - 1;
                 let rest := sum_to(n: half);
                 let here := n;
                 return here + rest
             };
             output sum_to(n: 100)",
            "5050",
        );
    }

    /// Arguments are staged before the frame is switched, so an argument that is itself
    /// a call must not disturb the outer call's staged values.
    #[test]
    fn nested_calls_in_several_argument_positions() {
        expect(
            "func add3(a: Int, b: Int, c: Int) -> Int { return a + b + c };
             func twice(n: Int) -> Int { return n * 2 };
             output add3(a: twice(n: 1), b: twice(n: 2), c: twice(n: 3))",
            "12",
        );
    }

    // ---- compile errors ----------------------------------------------------

    fn expect_error(source: &str, needle: &str) {
        match compile(source) {
            Ok(_) => panic!("expected an error containing '{}' for:\n{}", needle, source),
            Err(e) => assert!(
                e.contains(needle),
                "expected an error containing '{}' but got:\n{}",
                needle,
                e
            ),
        }
    }

    #[test]
    fn type_errors_are_reported_not_fatal() {
        expect_error(
            "let a := 1; let b := true; output a and b",
            "must be boolean",
        );
        expect_error("output \"a\" - \"b\"", "Can't apply '-' to string");
        expect_error("let a := 1; a := \"text\"", "Can't assign");
        expect_error("if (1) { output 1 }", "must be boolean");
    }

    #[test]
    fn unknown_identifiers_are_reported() {
        expect_error("output nope", "Undeclared identifier 'nope'");
        expect_error("nope := 1", "Unknown identifier: 'nope'");
    }

    #[test]
    fn syntax_errors_are_reported() {
        expect_error("output 1 output 2", "Expected end of program");
        expect_error("let := 5", "Expected a variable name");
        expect_error("let a := 1; a := ", "is not a legal part of an expression");
        expect_error("if (true) { output 1 ", "Expected '}'");
    }

    /// An empty program is legal and simply has no value.
    #[test]
    fn empty_program() {
        expect("", "None");
        expect("   // just a comment\n", "None");
    }

    /// Errors no longer abort the process, so more than one can be reported at a time.
    #[test]
    fn several_errors_are_collected() {
        let errors = compile("output nope1; output nope2; output nope3").unwrap_err();
        assert_eq!(3, errors.lines().count(), "got:\n{}", errors);
    }

    #[test]
    fn variables_are_scoped_to_their_block() {
        expect_error(
            "if (true) { let inner := 1 }; output inner",
            "Undeclared identifier 'inner'",
        );
    }

    #[test]
    fn a_function_body_cannot_see_top_level_variables() {
        expect_error(
            "let global := 1; func f(x: Int) -> Int { return global }; output f(x: 1)",
            "Undeclared identifier 'global'",
        );
    }

    #[test]
    fn call_arity_and_labels_are_checked() {
        expect_error(
            "func add(a: Int, b: Int) -> Int { return a + b }; output add(a: 1)",
            "missing argument 'b'",
        );
        expect_error(
            "func add(a: Int, b: Int) -> Int { return a + b }; output add(a: 1, b: 2, c: 3)",
            "has no parameter named 'c'",
        );
        expect_error(
            "func add(a: Int, b: Int) -> Int { return a + b }; output add(a: 1, b: \"x\")",
            "Parameter 'b'",
        );
        expect_error(
            "func f(n: Int) -> Int { return \"text\" }; output f(n: 1)",
            "supplies string",
        );
    }
}
