//! The instruction set and the compiled program.
//!
//! This is the contract between the two halves of the system: `compiler` writes an
//! `ExpressionPool`, `interpreter` executes one. Everything the VM needs is decided here
//! at compile time -- which register to write, where to jump, what type the operands are.

use super::token::{CompareOp, Op};
use super::types::LangType;
use super::value::Value;

/// A register in the current call frame.
///
/// Slots are allocated by the compiler and reused: named variables sit at the bottom of
/// a frame and expression temporaries are stacked above them, freed as they are consumed.
/// A frame is therefore as large as the function's peak *live* value count, not its
/// instruction count.
///
/// At run time the register a slot refers to is `frame_pointer + slot`, which is what
/// gives each activation of a function its own copy and makes recursion work.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Default)]
pub struct Slot(pub u16);

impl Slot {
    #[inline(always)]
    pub fn index(self) -> usize {
        self.0 as usize
    }
}

/// The largest frame the slot encoding can describe.
pub const MAX_SLOTS: u32 = u16::MAX as u32;

/// Index into `ExpressionPool::functions`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FuncId(pub u32);

/// The instruction set: a three-address register machine, 8 bytes per instruction.
///
/// Control flow is explicit -- there are no tree-shaped nodes here, and nothing at run
/// time has to reconstruct where a block ends.
///
/// It is also *type-specialised*: the compiler knows every operand type, so there is one
/// instruction per (operation, operand type) rather than one generic instruction that
/// re-derives types at run time. The language has no implicit promotion, so operands
/// always already agree -- `IntToFloat` and `FloatToInt` appear only where the source
/// wrote `Flt(..)` or `Int(..)`.
///
/// Each variant is a one-byte tag plus a one-byte operator plus three `u16` slots, which
/// is exactly the eight-byte budget.
#[derive(Clone, Debug, PartialEq)]
pub enum Expr {
    /// dest := constants[k]
    LoadConst(Slot, u32),
    /// dest := src. Also serves as assignment, since the destination is explicit.
    Copy(Slot, Slot),
    /// dest := src as f64. Emitted for `Flt(x)`; the language has no implicit widening,
    /// so this only ever appears where the source asked for it.
    IntToFloat(Slot, Slot),
    /// dest := src truncated toward zero. Emitted for `Int(x)`.
    FloatToInt(Slot, Slot),

    // --- arithmetic, one instruction per operand type ------------------------
    NegateInt(Slot, Slot),
    NegateFloat(Slot, Slot),
    /// dest := lhs op rhs, both integers
    BinaryInt(Op, Slot, Slot, Slot),
    /// dest := lhs op rhs, both floats
    BinaryFloat(Op, Slot, Slot, Slot),
    /// dest := lhs + rhs, both strings
    ConcatStr(Slot, Slot, Slot),

    // --- comparisons, one instruction per operand type -----------------------
    CompareInt(CompareOp, Slot, Slot, Slot),
    CompareFloat(CompareOp, Slot, Slot, Slot),
    CompareStr(CompareOp, Slot, Slot, Slot),
    CompareBool(CompareOp, Slot, Slot, Slot),

    /// print src, and keep it in dest so the program has a reportable value
    Output(Slot, Slot),

    // --- control flow -------------------------------------------------------
    Branch(u32),
    BranchFalse(Slot, u32),
    BranchTrue(Slot, u32),

    // --- functions ----------------------------------------------------------
    /// Stage one argument for the next `Call`.
    Arg(Slot),
    /// Call a function, leaving the returned value in dest.
    Call(FuncId, Slot),
    Return(Slot),

    /// dest := unit
    Unit(Slot),
    Halt,
}

/// Everything the compiler knows about a function.
#[derive(Clone, Debug)]
pub struct FuncInfo {
    pub name: String,
    /// First instruction of the body. Parameters occupy slots `0..params.len()`.
    pub entry: u32,
    /// One past the last instruction of the body. Bodies are contiguous, so `entry..end`
    /// is exactly the range of addresses that run in this function's frame.
    pub end: u32,
    /// Registers this function's activation needs: its peak live-value count.
    pub frame_size: u16,
    pub params: Vec<Param>,
    pub return_type: LangType,
}

#[derive(Clone, Debug)]
pub struct Param {
    pub name: String,
    pub param_type: LangType,
}

#[derive(Clone, Debug, Default)]
pub struct ExpressionPool {
    /// The instruction tape.
    pub exprs: Vec<Expr>,
    /// Compile-time type produced by each instruction, parallel to `exprs`. The VM never
    /// reads this -- types are not part of the instruction stream, which is what keeps
    /// `Expr` at 8 bytes.
    pub types: Vec<LangType>,
    pub constants: Vec<Value>,
    pub functions: Vec<FuncInfo>,
    /// Slot holding the value of the last top-level statement, reported as the result.
    pub result_slot: Slot,
    /// Registers needed by top-level code; call frames are allocated above this.
    pub main_frame_size: usize,
}

impl ExpressionPool {
    pub fn new() -> Self {
        Self {
            exprs: Vec::with_capacity(1024),
            types: Vec::with_capacity(1024),
            constants: Vec::new(),
            functions: Vec::new(),
            result_slot: Slot(0),
            main_frame_size: 0,
        }
    }

    pub fn size(&self) -> usize {
        self.exprs.len()
    }

    /// Address the next emitted instruction will occupy. This is the whole of the
    /// "label" machinery: a jump target is just a number you write down.
    pub fn next_addr(&self) -> u32 {
        self.exprs.len() as u32
    }

    /// Emit an instruction and return its tape address.
    pub fn add(&mut self, expr: Expr) -> u32 {
        self.add_with_type(expr, &LangType::Unresolved)
    }

    pub fn add_with_type(&mut self, expr: Expr, expr_type: &LangType) -> u32 {
        let address = self.exprs.len() as u32;
        self.exprs.push(expr);
        self.types.push(*expr_type);
        address
    }

    /// Intern a constant, reusing an existing entry when the value is already pooled.
    pub fn add_constant(&mut self, value: Value) -> u32 {
        if let Some(existing) = self
            .constants
            .iter()
            .position(|c| constants_equal(c, &value))
        {
            return existing as u32;
        }
        self.constants.push(value);
        (self.constants.len() - 1) as u32
    }

    /// Replace the instruction just emitted. Used for peephole rewrites, where the
    /// compiler discovers a moment later that it could have emitted something better.
    pub fn rewrite_last(&mut self, expr: Expr, expr_type: &LangType) {
        let last = self.exprs.len() - 1;
        self.exprs[last] = expr;
        self.types[last] = *expr_type;
    }

    /// Point an already-emitted branch at `target`. This is the entirety of backpatching.
    pub fn patch(&mut self, branch_addr: u32, target: u32) {
        match &mut self.exprs[branch_addr as usize] {
            Expr::Branch(t) | Expr::BranchFalse(_, t) | Expr::BranchTrue(_, t) => *t = target,
            other => panic!(
                "Internal compiler error: tried to patch a non-branch: {:?}",
                other
            ),
        }
    }

    pub fn debug_dump(&self) {
        for f in &self.functions {
            println!(
                "// func {} entry={} frame={} slots -> {}",
                f.name, f.entry, f.frame_size, f.return_type
            );
        }
        println!("// main frame = {} slots", self.main_frame_size);
        for address in 0..self.size() {
            let annotation = match &self.exprs[address] {
                Expr::LoadConst(_, k) => format!("   ; {}", self.constants[*k as usize]),
                Expr::Call(FuncId(id), _) => format!("   ; {}", self.functions[*id as usize].name),
                _ => String::new(),
            };
            println!(
                "{}:\t{:?}\t\t{:?}{}",
                address, self.exprs[address], self.types[address], annotation
            );
        }
    }
}

/// A structural defect in a program, found before it runs.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct VerifyError {
    pub problem: &'static str,
    pub address: u32,
}

impl std::fmt::Display for VerifyError {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(
            f,
            "Malformed program at instruction {}: {}",
            self.address, self.problem
        )
    }
}

impl std::error::Error for VerifyError {}

impl Expr {
    /// The highest frame slot this instruction touches. Used by the verifier to prove
    /// every access lands inside the frame.
    fn max_slot(&self) -> u16 {
        match self {
            Expr::BinaryInt(_, d, l, r)
            | Expr::BinaryFloat(_, d, l, r)
            | Expr::CompareInt(_, d, l, r)
            | Expr::CompareFloat(_, d, l, r)
            | Expr::CompareStr(_, d, l, r)
            | Expr::CompareBool(_, d, l, r) => d.0.max(l.0).max(r.0),
            Expr::ConcatStr(d, l, r) => d.0.max(l.0).max(r.0),
            Expr::Copy(d, s)
            | Expr::IntToFloat(d, s)
            | Expr::FloatToInt(d, s)
            | Expr::NegateInt(d, s)
            | Expr::NegateFloat(d, s)
            | Expr::Output(d, s) => d.0.max(s.0),
            Expr::LoadConst(d, _) | Expr::Call(_, d) | Expr::Unit(d) => d.0,
            Expr::BranchFalse(s, _) | Expr::BranchTrue(s, _) | Expr::Arg(s) | Expr::Return(s) => {
                s.0
            }
            Expr::Branch(_) | Expr::Halt => 0,
        }
    }
}

impl ExpressionPool {
    /// Check every instruction before running it.
    ///
    /// This exists so the interpreter can skip bounds checks on its hot path. Validating
    /// once, up front, is what makes that sound: after this returns `Ok`, every slot is
    /// known to land inside its frame, every branch target and function entry inside the
    /// tape, and every constant index inside the pool. It is the same bargain a bytecode
    /// verifier makes -- pay O(program size) once, then trust the code.
    ///
    /// Anything this rejects is a compiler bug rather than bad user input; the compiler
    /// is supposed to make all of it impossible.
    pub fn verify(&self) -> Result<(), VerifyError> {
        let len = self.exprs.len();
        let fail = |problem, address| Err(VerifyError { problem, address });

        if len == 0 {
            return fail("program is empty", 0);
        }
        // The interpreter relies on this to know `pc` can never walk off the end.
        if !matches!(self.exprs.last(), Some(Expr::Halt)) {
            return fail("program does not end with Halt", (len - 1) as u32);
        }

        // Which frame is live at each address? Top-level code runs in main's frame;
        // a function body runs in its own.
        let mut frame_size = vec![self.main_frame_size as u32; len];
        for (id, f) in self.functions.iter().enumerate() {
            if f.entry as usize > len || f.end as usize > len || f.entry > f.end {
                return fail("function body range is outside the tape", id as u32);
            }
            for size in &mut frame_size[f.entry as usize..f.end as usize] {
                *size = f.frame_size as u32;
            }
        }

        for (address, expr) in self.exprs.iter().enumerate() {
            let addr = address as u32;
            if u32::from(expr.max_slot()) >= frame_size[address] {
                return fail("slot is outside the current frame", addr);
            }
            match expr {
                Expr::Branch(target)
                | Expr::BranchFalse(_, target)
                | Expr::BranchTrue(_, target) => {
                    if *target as usize >= len {
                        return fail("branch target is outside the tape", addr);
                    }
                }
                Expr::LoadConst(_, k) => {
                    if *k as usize >= self.constants.len() {
                        return fail("constant index is outside the pool", addr);
                    }
                }
                Expr::Call(id, _) if id.0 as usize >= self.functions.len() => {
                    return fail("call references an unknown function", addr);
                }
                _ => {}
            }
        }

        if usize::from(self.result_slot.0) >= self.main_frame_size {
            return fail("result slot is outside main's frame", 0);
        }
        Ok(())
    }
}

/// Constant-pool identity. Floats compare by bit pattern so that pooling never changes
/// program meaning (notably for NaN and -0.0).
fn constants_equal(a: &Value, b: &Value) -> bool {
    match (a, b) {
        (Value::Flt(x), Value::Flt(y)) => x.to_bits() == y.to_bits(),
        (Value::Int(x), Value::Int(y)) => x == y,
        (Value::Bool(x), Value::Bool(y)) => x == y,
        (Value::Str(x), Value::Str(y)) => x == y,
        (Value::None, Value::None) => true,
        _ => false,
    }
}

#[cfg(test)]
mod test {
    use super::*;

    /// A minimal well-formed program: load 7, print it, stop.
    fn good() -> ExpressionPool {
        let mut pool = ExpressionPool::new();
        let k = pool.add_constant(Value::Int(7));
        pool.add(Expr::LoadConst(Slot(0), k));
        pool.add(Expr::Output(Slot(1), Slot(0)));
        pool.add(Expr::Halt);
        pool.result_slot = Slot(1);
        pool.main_frame_size = 2;
        pool
    }

    fn rejection(pool: &ExpressionPool) -> &'static str {
        pool.verify()
            .expect_err("expected verification to reject this program")
            .problem
    }

    #[test]
    fn a_well_formed_program_verifies() {
        assert_eq!(Ok(()), good().verify());
    }

    /// Each of these would be an out-of-bounds access in the interpreter's hot loop,
    /// which skips bounds checks precisely because verification ruled them out.
    #[test]
    fn verification_rejects_a_slot_outside_the_frame() {
        let mut pool = good();
        pool.exprs[1] = Expr::Output(Slot(1), Slot(9));
        assert_eq!("slot is outside the current frame", rejection(&pool));
    }

    #[test]
    fn verification_rejects_a_branch_off_the_end() {
        let mut pool = good();
        pool.exprs[1] = Expr::Branch(999);
        assert_eq!("branch target is outside the tape", rejection(&pool));
    }

    #[test]
    fn verification_rejects_an_unpatched_looking_constant() {
        let mut pool = good();
        pool.exprs[0] = Expr::LoadConst(Slot(0), 42);
        assert_eq!("constant index is outside the pool", rejection(&pool));
    }

    #[test]
    fn verification_rejects_a_missing_halt() {
        let mut pool = good();
        pool.exprs.pop();
        pool.types.pop();
        assert_eq!("program does not end with Halt", rejection(&pool));
    }

    #[test]
    fn verification_rejects_an_unknown_function() {
        let mut pool = good();
        pool.exprs[1] = Expr::Call(FuncId(3), Slot(1));
        assert_eq!("call references an unknown function", rejection(&pool));
    }

    #[test]
    fn verification_rejects_a_result_slot_outside_main() {
        let mut pool = good();
        pool.result_slot = Slot(5);
        assert_eq!("result slot is outside main's frame", rejection(&pool));
    }

    /// A slot legal in a function's frame may still be illegal in main's, and vice
    /// versa, so the check has to follow which frame is live at each address.
    #[test]
    fn verification_uses_the_frame_live_at_each_address() {
        let mut pool = good();
        pool.functions.push(FuncInfo {
            name: "f".to_string(),
            entry: 1,
            end: 2,
            frame_size: 16,
            params: Vec::new(),
            return_type: LangType::Integer,
        });
        // Slot 9 is outside main's 2-slot frame but inside f's 16-slot frame, and
        // address 1 belongs to f.
        pool.exprs[1] = Expr::Output(Slot(9), Slot(9));
        assert_eq!(Ok(()), pool.verify());

        // The same instruction at an address outside f is rejected.
        pool.functions[0].entry = 2;
        pool.functions[0].end = 2;
        assert_eq!("slot is outside the current frame", rejection(&pool));
    }

    #[test]
    fn verification_rejects_a_body_range_off_the_tape() {
        let mut pool = good();
        pool.functions.push(FuncInfo {
            name: "f".to_string(),
            entry: 1,
            end: 900,
            frame_size: 4,
            params: Vec::new(),
            return_type: LangType::Unit,
        });
        assert_eq!("function body range is outside the tape", rejection(&pool));
    }

    /// Everything the compiler emits must pass, or the interpreter is unsound.
    #[test]
    fn compiler_output_always_verifies() {
        let programs = [
            "output 1 + 2",
            "let a := 1; if (a = 1) { output a } else { output 0 }",
            "let i := 0; for (i < 3) { i := i + 1 }; output i",
            "output true and false or true",
            "func f(n: Int) -> Int { if (n < 2) { return n }; return f(n: n - 1) };
             output f(n: 5)",
            "func g(a: Int, b: Str) -> Unit { output b; output a }; g(a: 1, b: \"x\")",
        ];
        for source in programs {
            let mut scanner = crate::lex::Scanner::new(source);
            let tokens = scanner.tokenize();
            let mut parser = crate::compiler::LanguageParser::new(tokens);
            let pool = parser.parse_program().expect("should compile");
            assert_eq!(Ok(()), pool.verify(), "did not verify:\n{}", source);
        }
    }

    /// The whole point of the flat tape is that instructions are small and dense, so
    /// this is a real design constraint rather than trivia. Types and string payloads
    /// used to live inside `Expr`, which pushed it to 40 bytes.
    #[test]
    fn instructions_stay_small() {
        assert!(
            std::mem::size_of::<Expr>() <= 8,
            "Expr grew to {} bytes",
            std::mem::size_of::<Expr>()
        );
    }
}
