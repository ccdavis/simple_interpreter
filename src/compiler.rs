//! Single-pass recursive-descent parser that emits instructions as it parses.
//!
//! Each function corresponds to one rule of the grammar and returns the slot holding its
//! result together with that result's type, so type checking happens on the way up
//! without a separate pass over a tree.
//!
//! Two ideas carry most of the design:
//!
//! * **Control flow is explicit.** `if` and `for` emit branch instructions whose targets
//!   are filled in later (`backpatching`). The only state that survives across a parse
//!   function is a local holding the address of a branch still waiting for its target --
//!   there is no label table, and no interaction between control flow and scoping.
//! * **Slots are allocated and reused.** [`Layout`] hands out frame registers: variables
//!   at the bottom, expression temporaries stacked above and released as they are
//!   consumed. A frame ends up as large as the peak number of live values rather than the
//!   instruction count.

use crate::token::TokenLocation;

use super::expression::{Expr, ExpressionPool, FuncId, FuncInfo, Param, Slot, MAX_SLOTS};
use super::parser::ParserState;
use super::symbols::SymbolTable;
use super::token::{CompareOp, LogicalOp, Op, Token, TokenValue};
use super::types::LangType;
use super::value::Value;
use std::collections::HashMap;
use std::fmt;

/// One `name: value` pair at a call site, kept until the arguments can be matched
/// against the parameter list.
struct Argument {
    label: String,
    slot: Slot,
    arg_type: LangType,
    /// Where the label appeared, for error reporting.
    token: Token,
}

/// An expression always has a value, so it always yields a slot.
pub type CompileResult = Result<(Slot, LangType), CompilerError>;
/// A statement may or may not have a value (`output` does, `x := 1` does not).
pub type StatementResult = Result<Option<(Slot, LangType)>, CompilerError>;

/// Slot allocation for one function's frame.
///
/// Named variables occupy the bottom of the frame and expression temporaries are stacked
/// above them. Temporaries are released as they are consumed and reset wholesale at each
/// statement boundary, so the frame only has to be as large as the peak number of
/// simultaneously live values.
#[derive(Clone, Copy, Debug)]
struct Layout {
    /// Slots below this hold named variables currently in scope.
    locals_top: u32,
    /// Next free temporary slot.
    temp_top: u32,
    /// Peak `temp_top`: exactly the frame size this function needs.
    high_water: u32,
}

impl Layout {
    /// A fresh frame with `reserved` slots already spoken for (a function's parameters).
    fn new(reserved: u32) -> Self {
        Self {
            locals_top: reserved,
            temp_top: reserved,
            high_water: reserved,
        }
    }

    /// Take the next free slot for an intermediate value. None when the frame is full.
    fn alloc_temp(&mut self) -> Option<Slot> {
        if self.temp_top >= MAX_SLOTS {
            return None;
        }
        let slot = self.temp_top;
        self.temp_top += 1;
        self.high_water = self.high_water.max(self.temp_top);
        Some(Slot(slot as u16))
    }

    /// Release a temporary so the next allocation can reuse it.
    ///
    /// Only the most recently allocated temporary can be popped, so callers release in
    /// reverse order of allocation. Releasing anything else -- a variable's slot, or a
    /// temporary that is still buried -- is silently a no-op, which is what makes this
    /// safe to call on any operand without first asking what kind of slot it is.
    fn free_temp(&mut self, slot: Slot) {
        let slot = u32::from(slot.0);
        if slot >= self.locals_top && slot + 1 == self.temp_top {
            self.temp_top = slot;
        }
    }

    /// Take a slot that stays live for the rest of the enclosing scope.
    fn declare_local(&mut self) -> Option<Slot> {
        if self.locals_top >= MAX_SLOTS {
            return None;
        }
        let slot = self.locals_top;
        self.locals_top += 1;
        self.temp_top = self.temp_top.max(self.locals_top);
        self.high_water = self.high_water.max(self.temp_top);
        Some(Slot(slot as u16))
    }

    /// Release every temporary held by the statement that just finished.
    fn end_statement(&mut self) {
        self.temp_top = self.locals_top;
    }

    /// Open a block. Its variables are allocated *above* any temporary the enclosing
    /// construct still has live -- an `if` or `for` condition, say -- so a block local
    /// can never overwrite the condition the loop is about to re-test. Returns the state
    /// to hand back to `exit_block`.
    fn enter_block(&mut self) -> Self {
        let saved = *self;
        self.locals_top = self.temp_top;
        saved
    }

    fn exit_block(&mut self, saved: Self) {
        // high_water is the running maximum and deliberately survives the restore.
        self.locals_top = saved.locals_top;
        self.temp_top = saved.temp_top;
    }
}

/// Translates source into the flat instruction tape in `ExpressionPool`.
///
/// Control flow is emitted as explicit branches with backpatched targets. The only state
/// that needs to survive across a parse function is a local holding the address of a
/// branch that still needs its target filled in -- there is no label table and no
/// interaction between control flow and the symbol table.
pub struct LanguageParser {
    source: ParserState,
    target: ExpressionPool,
    symbols: SymbolTable,
    layout: Layout,
    function_ids: HashMap<String, FuncId>,
    /// Declared return type of the function being compiled, if any.
    current_return_type: Option<LangType>,
    errors: Vec<CompilerError>,
}

impl LanguageParser {
    pub fn new(code: Vec<Token>) -> Self {
        Self {
            source: ParserState::new(code),
            target: ExpressionPool::new(),
            symbols: SymbolTable::default(),
            layout: Layout::new(0),
            function_ids: HashMap::new(),
            current_return_type: None,
            errors: Vec::new(),
        }
    }

    // -- slot allocation -----------------------------------------------------
    //
    // `Layout` owns the policy; these two wrappers exist only because running out of
    // slots needs a token to report against. Everything else calls `self.layout` directly.

    fn alloc_temp(&mut self, at: &Token) -> Result<Slot, CompilerError> {
        match self.layout.alloc_temp() {
            Some(slot) => Ok(slot),
            None => Err(self.type_error("Too many live values in one function", at)),
        }
    }

    fn declare_local(&mut self, at: &Token) -> Result<Slot, CompilerError> {
        match self.layout.declare_local() {
            Some(slot) => Ok(slot),
            None => Err(self.type_error("Too many variables in one function", at)),
        }
    }

    /// A built-in type conversion: `Flt(x)`, `Int(x)`.
    ///
    /// The language has no implicit promotion, so these are the only way an integer
    /// becomes a float or the reverse. Making them explicit is what lets the instruction
    /// set stay type-specialised without the compiler quietly inserting conversions that
    /// the source does not show. Called with the type name consumed and the parser on '('.
    fn conversion(&mut self, to: LangType, name_token: &Token) -> CompileResult {
        self.source.expect(&TokenValue::LeftParen)?;
        let (slot, from) = self.or_expression()?;
        self.source.expect(&TokenValue::RightParen)?;

        if from == to {
            return Ok((slot, to)); // converting to the type it already has
        }

        let instruction: fn(Slot, Slot) -> Expr = match (&from, &to) {
            (LangType::Integer, LangType::Float) => Expr::IntToFloat,
            (LangType::Float, LangType::Integer) => Expr::FloatToInt,
            _ => {
                return Err(
                    self.type_error(format!("Can't convert {} to {}", from, to), name_token)
                );
            }
        };

        // Peephole: converting a literal is done in the constant pool, so a loop never
        // re-converts the same value.
        let literal = match self.target.exprs.last() {
            Some(Expr::LoadConst(dest, k)) if *dest == slot => {
                match self.target.constants.get(*k as usize) {
                    Some(Value::Int(i)) if matches!(to, LangType::Float) => {
                        Some(Value::Flt(*i as f64))
                    }
                    Some(Value::Flt(f)) if matches!(to, LangType::Integer) => {
                        Some(Value::Int(*f as i64))
                    }
                    _ => None,
                }
            }
            _ => None,
        };
        if let Some(value) = literal {
            let k = self.target.add_constant(value);
            self.target.rewrite_last(Expr::LoadConst(slot, k), &to);
            return Ok((slot, to));
        }

        self.layout.free_temp(slot);
        let dest = self.alloc_temp(name_token)?;
        self.target.add_with_type(instruction(dest, slot), &to);
        Ok((dest, to))
    }

    /// Pick the arithmetic instruction for two operands of the same type.
    ///
    /// This is also the one place that decides which operators apply to which types, so
    /// the callers do not each need their own check: `+` concatenates strings, nothing
    /// else works on them, and no arithmetic works on booleans.
    fn emit_binary(
        &mut self,
        op: Op,
        operand_type: LangType,
        dest: Slot,
        lhs: Slot,
        rhs: Slot,
        at: &Token,
    ) -> Result<(), CompilerError> {
        let instruction = match (operand_type, op) {
            (LangType::Integer, _) => Expr::BinaryInt(op, dest, lhs, rhs),
            (LangType::Float, _) => Expr::BinaryFloat(op, dest, lhs, rhs),
            (LangType::String, Op::Add) => Expr::ConcatStr(dest, lhs, rhs),
            _ => {
                return Err(
                    self.type_error(format!("Can't apply '{}' to {}", op, operand_type), at)
                );
            }
        };
        self.target.add_with_type(instruction, &operand_type);
        Ok(())
    }

    /// Pick the comparison instruction for two operands of the same type.
    fn emit_compare(
        &mut self,
        op: CompareOp,
        operand_type: LangType,
        dest: Slot,
        lhs: Slot,
        rhs: Slot,
        at: &Token,
    ) -> Result<(), CompilerError> {
        let instruction = match operand_type {
            LangType::Integer => Expr::CompareInt(op, dest, lhs, rhs),
            LangType::Float => Expr::CompareFloat(op, dest, lhs, rhs),
            LangType::String => Expr::CompareStr(op, dest, lhs, rhs),
            LangType::Boolean => Expr::CompareBool(op, dest, lhs, rhs),
            other => {
                return Err(self.type_error(format!("Can't compare values of type {}", other), at));
            }
        };
        self.target.add_with_type(instruction, &LangType::Boolean);
        Ok(())
    }

    // -- error helpers -------------------------------------------------------

    fn syntax(&self, message: impl Into<String>, t: &Token) -> CompilerError {
        CompilerError::Syntax(message.into(), t.location().clone())
    }

    fn type_error(&self, message: impl Into<String>, t: &Token) -> CompilerError {
        CompilerError::Type(message.into(), t.location().clone())
    }

    fn unknown(&self, message: impl Into<String>, t: &Token) -> CompilerError {
        CompilerError::UnknownIdentifier(message.into(), t.location().clone())
    }

    fn next_token(&self) -> Token {
        self.source.peek().clone()
    }

    fn expect_identifier(&mut self, what: &str) -> Result<(String, Token), CompilerError> {
        let token = self.next_token();
        match token.value() {
            TokenValue::Ident(name) => {
                let name = name.clone();
                self.source.advance();
                Ok((name, token))
            }
            other => Err(self.syntax(format!("Expected {} but found '{}'", what, other), &token)),
        }
    }

    /// A value of type `from` may be stored where `to` is expected.
    ///
    /// Exact match only. An integer does not become a float on the way into a variable,
    /// a parameter or a `return`; the source has to say `Flt(..)`.
    fn assignable(from: LangType, to: LangType) -> bool {
        from == to
    }

    /// For a binary operator either side could be converted, so suggest the lossless
    /// direction: widen the integer rather than truncating the float.
    fn mixed_numeric_hint(lhs: LangType, rhs: LangType) -> &'static str {
        if lhs.scalar() && rhs.scalar() && lhs != rhs {
            "; use Flt(..) on the integer operand"
        } else {
            ""
        }
    }

    /// Every construct that tests a value needs a boolean.
    fn require_boolean(
        &self,
        actual: LangType,
        context: &str,
        at: &Token,
    ) -> Result<(), CompilerError> {
        if matches!(actual, LangType::Boolean) {
            Ok(())
        } else {
            Err(self.type_error(
                format!("{} must be boolean, but this is {}", context, actual),
                at,
            ))
        }
    }

    /// Where the wanted type is fixed -- assignment, an argument, a return -- there is
    /// only one conversion that helps.
    fn conversion_hint(from: LangType, to: LangType) -> &'static str {
        match (from, to) {
            (LangType::Integer, LangType::Float) => "; use Flt(..) to convert",
            (LangType::Float, LangType::Integer) => "; use Int(..) to convert",
            _ => "",
        }
    }

    // -- program -------------------------------------------------------------

    pub fn parse_program(&mut self) -> Result<ExpressionPool, Vec<CompilerError>> {
        let last = match self.statement_list() {
            Ok(last) => last,
            Err(e) => {
                self.errors.push(e);
                None
            }
        };

        if !self.source.is_finished() {
            let t = self.next_token();
            let e = self.syntax(
                format!("Expected end of program but found '{}'", t.value()),
                &t,
            );
            self.errors.push(e);
        }

        // The program's reported value is the value of its last top-level statement.
        let result_slot = match last {
            Some((slot, _)) => slot,
            None => {
                let eof = self.next_token();
                match self.alloc_temp(&eof) {
                    Ok(slot) => {
                        self.target.add_with_type(Expr::Unit(slot), &LangType::Unit);
                        slot
                    }
                    Err(e) => {
                        self.errors.push(e);
                        Slot(0)
                    }
                }
            }
        };
        self.target.add(Expr::Halt);
        self.target.result_slot = result_slot;
        self.target.main_frame_size = self.layout.high_water.max(1) as usize;

        if self.errors.is_empty() {
            Ok(std::mem::replace(&mut self.target, ExpressionPool::new()))
        } else {
            Err(self.errors.clone())
        }
    }

    /// Statements separated by `;`, with an optional trailing `;`.
    ///
    /// Returns the slot and type of the last statement, if it had a value. A failed
    /// statement is recorded and skipped so one syntax error does not hide the rest.
    fn statement_list(&mut self) -> StatementResult {
        let mut last: Option<(Slot, LangType)> = None;
        loop {
            if self.source.is_finished() || self.source.check(&TokenValue::RightBrace) {
                break;
            }
            self.layout.end_statement();
            let before = self.source.position();
            match self.statement() {
                Ok(result) => last = result,
                Err(e) => {
                    self.errors.push(e);
                    self.source.synchronize();
                    // Never spin on a token the recovery point didn't move past.
                    if self.source.position() == before {
                        self.source.advance();
                    }
                    continue;
                }
            }
            if !self.source.matches(&[TokenValue::SemiColon]) {
                break;
            }
        }
        Ok(last)
    }

    /// `{ statement_list }` in its own lexical scope and slot range.
    fn block(&mut self) -> Result<(), CompilerError> {
        self.source.expect(&TokenValue::LeftBrace)?;
        let saved = self.layout.enter_block();
        self.symbols.enter_scope();
        let result = self.statement_list();
        self.symbols.exit_scope();
        self.layout.exit_block(saved);
        result?;
        self.source.expect(&TokenValue::RightBrace)?;
        Ok(())
    }

    fn statement(&mut self) -> StatementResult {
        let look_ahead = self.next_token();
        match look_ahead.value() {
            TokenValue::Let => self.let_stmt(),
            TokenValue::If => self.if_stmt(),
            TokenValue::For => self.for_stmt(),
            TokenValue::Output => self.output_stmt(),
            TokenValue::Func => self.func_decl(),
            TokenValue::Return => self.return_stmt(),
            TokenValue::Ident(name) => {
                let name = name.clone();
                self.source.advance();
                if self.source.check(&TokenValue::Assign) {
                    self.assign_stmt(&name, &look_ahead)
                } else if self.source.check(&TokenValue::LeftParen) {
                    self.call_or_conversion(&name, &look_ahead).map(Some)
                } else {
                    let found = self.next_token();
                    Err(self.syntax(
                        format!(
                            "Expected ':=' or '(' after '{}' but found '{}'",
                            name,
                            found.value()
                        ),
                        &found,
                    ))
                }
            }
            other => Err(self.syntax(format!("'{}' cannot begin a statement", other), &look_ahead)),
        }
    }

    // -- statements ----------------------------------------------------------

    fn let_stmt(&mut self) -> StatementResult {
        self.source.expect(&TokenValue::Let)?;
        let (name, name_token) = self.expect_identifier("a variable name")?;
        self.source.expect(&TokenValue::Assign)?;
        let (value, value_type) = self.or_expression()?;
        if matches!(value_type, LangType::Unit) {
            return Err(self.type_error(
                format!("Can't bind '{}' to an expression that has no value", name),
                &name_token,
            ));
        }
        // The initialiser's temporaries are dead now, so the variable can take the
        // lowest free slot -- often the very one the initialiser landed in.
        let slot = self.declare_local(&name_token)?;
        self.target
            .add_with_type(Expr::Copy(slot, value), &value_type);
        self.symbols.define(&name, slot, value_type);
        Ok(Some((slot, value_type)))
    }

    fn assign_stmt(&mut self, identifier: &str, id_token: &Token) -> StatementResult {
        self.source.expect(&TokenValue::Assign)?;
        let (value, value_type) = self.or_expression()?;
        let symbol = match self.symbols.lookup(identifier) {
            Some(s) => s.clone(),
            None => {
                return Err(self.unknown(format!("Unknown identifier: '{}'", identifier), id_token))
            }
        };
        if !Self::assignable(value_type, symbol.symbol_type) {
            return Err(self.type_error(
                format!(
                    "Can't assign a {} to '{}', which is a {}{}",
                    value_type,
                    identifier,
                    symbol.symbol_type,
                    Self::conversion_hint(value_type, symbol.symbol_type)
                ),
                id_token,
            ));
        }
        self.target
            .add_with_type(Expr::Copy(symbol.slot, value), &LangType::Unit);
        Ok(None)
    }

    fn output_stmt(&mut self) -> StatementResult {
        let token = self.source.expect(&TokenValue::Output)?;
        let (value, value_type) = self.or_expression()?;
        self.layout.free_temp(value);
        let dest = self.alloc_temp(&token)?;
        self.target
            .add_with_type(Expr::Output(dest, value), &value_type);
        Ok(Some((dest, value_type)))
    }

    /// ```text
    ///     <cond>
    ///     BranchFalse cond -> else_start        (or -> end, with no else)
    ///     <then>
    ///     Branch -> end
    /// else_start:
    ///     <else>
    /// end:
    /// ```
    fn if_stmt(&mut self) -> StatementResult {
        self.source.expect(&TokenValue::If)?;
        self.source.expect(&TokenValue::LeftParen)?;
        let cond_token = self.next_token();
        let (cond, cond_type) = self.or_expression()?;
        if !matches!(cond_type, LangType::Boolean) {
            return Err(self.type_error(
                format!(
                    "An 'if' condition must be boolean, but this is {}",
                    cond_type
                ),
                &cond_token,
            ));
        }
        self.source.expect(&TokenValue::RightParen)?;

        // The condition's slot is deliberately left allocated: `enter_block_layout` then
        // places the branches' variables above it, so nothing can overwrite it.
        let else_jump = self.target.add(Expr::BranchFalse(cond, 0));
        self.block()?;

        if self.source.matches(&[TokenValue::Else]) {
            let end_jump = self.target.add(Expr::Branch(0));
            let else_start = self.target.next_addr();
            self.target.patch(else_jump, else_start);
            self.block()?;
            let end = self.target.next_addr();
            self.target.patch(end_jump, end);
        } else {
            let end = self.target.next_addr();
            self.target.patch(else_jump, end);
        }
        // An 'if' is a statement, not an expression: it has no value of its own.
        Ok(None)
    }

    /// ```text
    /// top:
    ///     <cond>                       emitted inside the loop, so it re-evaluates
    ///     BranchFalse cond -> end
    ///     <body>
    ///     Branch -> top
    /// end:
    /// ```
    pub fn for_stmt(&mut self) -> StatementResult {
        self.source.expect(&TokenValue::For)?;
        // Everything from here on re-executes each iteration, including the condition's
        // subexpressions. That is the whole fix for stale loop conditions.
        let loop_top = self.target.next_addr();
        self.source.expect(&TokenValue::LeftParen)?;
        let cond_token = self.next_token();
        let (cond, cond_type) = self.or_expression()?;
        if !matches!(cond_type, LangType::Boolean) {
            return Err(self.type_error(
                format!(
                    "A 'for' condition must be boolean, but this is {}",
                    cond_type
                ),
                &cond_token,
            ));
        }
        self.source.expect(&TokenValue::RightParen)?;

        let exit_jump = self.target.add(Expr::BranchFalse(cond, 0));
        self.block()?;
        self.target.add(Expr::Branch(loop_top));
        let end = self.target.next_addr();
        self.target.patch(exit_jump, end);
        Ok(None)
    }

    // -- functions -----------------------------------------------------------

    fn type_annotation(&mut self) -> Result<LangType, CompilerError> {
        let (name, token) = self.expect_identifier("a type name")?;
        match LangType::from_name(&name) {
            Some(t) => Ok(t),
            None => Err(self.type_error(format!("Unknown type '{}'", name), &token)),
        }
    }

    fn func_decl(&mut self) -> StatementResult {
        self.source.expect(&TokenValue::Func)?;
        let (name, name_token) = self.expect_identifier("a function name")?;

        if self.current_return_type.is_some() {
            return Err(self.syntax(
                "Nested function declarations are not supported".to_string(),
                &name_token,
            ));
        }
        if self.function_ids.contains_key(&name) {
            return Err(self.syntax(
                format!("Function '{}' is already defined", name),
                &name_token,
            ));
        }
        if LangType::from_name(&name).is_some() {
            return Err(self.syntax(
                format!("'{}' is a type name and is reserved for conversions", name),
                &name_token,
            ));
        }

        self.source.expect(&TokenValue::LeftParen)?;
        let mut params: Vec<Param> = Vec::new();
        if !self.source.check(&TokenValue::RightParen) {
            loop {
                let (param_name, param_token) = self.expect_identifier("a parameter name")?;
                self.source.expect(&TokenValue::Colon)?;
                let param_type = self.type_annotation()?;
                if params.iter().any(|p| p.name == param_name) {
                    return Err(self.syntax(
                        format!("Duplicate parameter '{}'", param_name),
                        &param_token,
                    ));
                }
                params.push(Param {
                    name: param_name,
                    param_type,
                });
                if !self.source.matches(&[TokenValue::Comma]) {
                    break;
                }
            }
        }
        self.source.expect(&TokenValue::RightParen)?;
        self.source.expect(&TokenValue::Arrow)?;
        let return_type = self.type_annotation()?;

        if params.len() as u32 >= MAX_SLOTS {
            return Err(self.syntax("Too many parameters", &name_token));
        }

        // Register the signature before compiling the body so a function can call itself.
        let func_id = FuncId(self.target.functions.len() as u32);
        self.target.functions.push(FuncInfo {
            name: name.clone(),
            entry: 0,
            end: 0,
            frame_size: 0,
            params: params.clone(),
            return_type,
        });
        self.function_ids.insert(name.clone(), func_id);

        // Top-level control must not fall into the body.
        let skip = self.target.add(Expr::Branch(0));
        let entry = self.target.next_addr();

        // A fresh frame: parameters occupy slots 0..arity, everything else stacks above.
        let saved_layout = self.layout;
        self.layout = Layout::new(params.len() as u32);
        self.symbols.enter_function_scope();
        for (index, p) in params.iter().enumerate() {
            self.symbols
                .define(&p.name, Slot(index as u16), p.param_type);
        }
        self.current_return_type = Some(return_type);

        let body = self.func_body(&name_token);

        self.current_return_type = None;
        let frame_size = self.layout.high_water;
        self.layout = saved_layout;
        self.symbols.exit_scope();
        body?;

        let after = self.target.next_addr();
        let info = &mut self.target.functions[func_id.0 as usize];
        info.entry = entry;
        info.end = after;
        info.frame_size = frame_size as u16;

        self.target.patch(skip, after);
        Ok(None)
    }

    fn func_body(&mut self, at: &Token) -> Result<(), CompilerError> {
        self.source.expect(&TokenValue::LeftBrace)?;
        self.statement_list()?;
        self.source.expect(&TokenValue::RightBrace)?;
        // Falling off the end of a body returns unit rather than running into whatever
        // instruction happens to come next.
        self.layout.end_statement();
        let unit = self.alloc_temp(at)?;
        self.target.add_with_type(Expr::Unit(unit), &LangType::Unit);
        self.target.add(Expr::Return(unit));
        Ok(())
    }

    fn return_stmt(&mut self) -> StatementResult {
        let return_token = self.source.expect(&TokenValue::Return)?;
        let expected = match &self.current_return_type {
            Some(t) => *t,
            None => {
                return Err(self.syntax("'return' outside of a function", &return_token));
            }
        };

        let ends_statement = self.source.is_finished()
            || self.source.check(&TokenValue::SemiColon)
            || self.source.check(&TokenValue::RightBrace);

        let (value, value_type) = if ends_statement {
            let slot = self.alloc_temp(&return_token)?;
            self.target.add_with_type(Expr::Unit(slot), &LangType::Unit);
            (slot, LangType::Unit)
        } else {
            self.or_expression()?
        };

        if !Self::assignable(value_type, expected) {
            return Err(self.type_error(
                format!(
                    "This function returns {}, but this 'return' supplies {}{}",
                    expected,
                    value_type,
                    Self::conversion_hint(value_type, expected)
                ),
                &return_token,
            ));
        }
        self.target
            .add_with_type(Expr::Return(value), &LangType::Unit);
        Ok(None)
    }

    /// An identifier followed by `(`: either a built-in conversion or a call. Both
    /// `statement` and `factor` reach this, so the decision lives in one place.
    fn call_or_conversion(&mut self, name: &str, name_token: &Token) -> CompileResult {
        match LangType::from_name(name) {
            Some(to) => self.conversion(to, name_token),
            None => self.call_expr(name, name_token),
        }
    }

    /// A call, with the name already consumed and the parser sitting on '('.
    fn call_expr(&mut self, name: &str, name_token: &Token) -> CompileResult {
        let func_id = match self.function_ids.get(name) {
            Some(id) => *id,
            None => {
                return Err(self.unknown(format!("Unknown function '{}'", name), name_token));
            }
        };
        let info = self.target.functions[func_id.0 as usize].clone();

        self.source.expect(&TokenValue::LeftParen)?;
        // Arguments are labelled, so they are evaluated in written order but passed in
        // parameter order.
        let mut supplied: Vec<Argument> = Vec::new();
        if !self.source.check(&TokenValue::RightParen) {
            loop {
                let (label, token) = self.expect_identifier("an argument name")?;
                self.source.expect(&TokenValue::Colon)?;
                let (slot, arg_type) = self.or_expression()?;
                if supplied.iter().any(|a| a.label == label) {
                    return Err(self.syntax(
                        format!("Argument '{}' supplied more than once", label),
                        &token,
                    ));
                }
                supplied.push(Argument {
                    label,
                    slot,
                    arg_type,
                    token,
                });
                if !self.source.matches(&[TokenValue::Comma]) {
                    break;
                }
            }
        }
        self.source.expect(&TokenValue::RightParen)?;

        for arg in &supplied {
            if !info.params.iter().any(|p| p.name == arg.label) {
                return Err(self.unknown(
                    format!("'{}' has no parameter named '{}'", name, arg.label),
                    &arg.token,
                ));
            }
        }

        for param in &info.params {
            let arg = match supplied.iter().find(|a| a.label == param.name) {
                Some(arg) => arg,
                None => {
                    return Err(self.syntax(
                        format!("Call to '{}' is missing argument '{}'", name, param.name),
                        name_token,
                    ));
                }
            };
            if !Self::assignable(arg.arg_type, param.param_type) {
                return Err(self.type_error(
                    format!(
                        "Parameter '{}' of '{}' is {}, but the argument is {}{}",
                        param.name,
                        name,
                        param.param_type,
                        arg.arg_type,
                        Self::conversion_hint(arg.arg_type, param.param_type)
                    ),
                    &arg.token,
                ));
            }
            self.target.add(Expr::Arg(arg.slot));
        }

        // The arguments have been staged, so their temporaries are dead. Release them in
        // reverse order of allocation so the return value can reuse the space.
        for arg in supplied.iter().rev() {
            self.layout.free_temp(arg.slot);
        }
        let dest = self.alloc_temp(name_token)?;
        self.target
            .add_with_type(Expr::Call(func_id, dest), &info.return_type);
        Ok((dest, info.return_type))
    }

    // -- expressions ---------------------------------------------------------

    fn check_logical(&self, wanted: &LogicalOp) -> bool {
        matches!(self.source.peek().value(), TokenValue::LogicalOperator(op) if op == wanted)
    }

    /// Short-circuiting `and` and `or`.
    ///
    /// Both lower to the same shape; the only difference is which way the branch jumps
    /// and what sits at the next precedence level down:
    ///
    /// ```text
    ///     <lhs>
    ///     Copy r <- lhs
    ///     BranchTrue r -> end        'or' skips the rhs once it is already true
    ///     <rhs>                      ('and' uses BranchFalse and skips once false)
    ///     Copy r <- rhs
    /// end:
    /// ```
    ///
    /// `r` stays allocated while the right-hand side is compiled, so the rhs's
    /// temporaries stack above it and cannot clobber the value the branch skipped to.
    /// Emitting the branches here, rather than special-casing `and` in the VM, is what
    /// makes short-circuiting work inside a loop condition as well as anywhere else.
    fn short_circuit(
        &mut self,
        op: LogicalOp,
        branch: fn(Slot, u32) -> Expr,
        operand: fn(&mut Self) -> CompileResult,
    ) -> CompileResult {
        let (mut lhs, mut lhs_type) = operand(self)?;
        while self.check_logical(&op) {
            let op_token = self.next_token();
            self.source.advance();
            self.require_boolean(
                lhs_type,
                &format!("The left operand of '{}'", op),
                &op_token,
            )?;

            self.layout.free_temp(lhs);
            let result = self.alloc_temp(&op_token)?;
            self.target
                .add_with_type(Expr::Copy(result, lhs), &LangType::Boolean);
            let skip_rhs = self.target.add(branch(result, 0));

            let (rhs, rhs_type) = operand(self)?;
            self.require_boolean(
                rhs_type,
                &format!("The right operand of '{}'", op),
                &op_token,
            )?;
            self.layout.free_temp(rhs);
            self.target
                .add_with_type(Expr::Copy(result, rhs), &LangType::Boolean);

            let end = self.target.next_addr();
            self.target.patch(skip_rhs, end);
            lhs = result;
            lhs_type = LangType::Boolean;
        }
        Ok((lhs, lhs_type))
    }

    /// `or` binds loosest, so it sits at the top of the expression grammar.
    fn or_expression(&mut self) -> CompileResult {
        self.short_circuit(LogicalOp::Or, Expr::BranchTrue, Self::and_expression)
    }

    /// `and` binds tighter than `or`.
    fn and_expression(&mut self) -> CompileResult {
        self.short_circuit(LogicalOp::And, Expr::BranchFalse, Self::comparison)
    }

    fn comparison(&mut self) -> CompileResult {
        let (lhs, lhs_type) = self.simple_expression()?;
        let look_ahead = self.next_token();
        if let &TokenValue::CompareOperator(compare_op) = look_ahead.value() {
            self.source.advance();
            let (rhs, rhs_type) = self.simple_expression()?;
            if !LangType::comparable(lhs_type, rhs_type) {
                return Err(self.type_error(
                    format!(
                        "Can't compare {} with {}{}",
                        lhs_type,
                        rhs_type,
                        Self::mixed_numeric_hint(lhs_type, rhs_type)
                    ),
                    &look_ahead,
                ));
            }
            self.layout.free_temp(rhs);
            self.layout.free_temp(lhs);
            let dest = self.alloc_temp(&look_ahead)?;
            self.emit_compare(compare_op, lhs_type, dest, lhs, rhs, &look_ahead)?;
            Ok((dest, LangType::Boolean))
        } else {
            Ok((lhs, lhs_type))
        }
    }

    fn simple_expression(&mut self) -> CompileResult {
        let lead = self.next_token();
        let mut negated = false;
        if let TokenValue::Operator(op) = lead.value() {
            if op.is_add_op() {
                negated = matches!(op, Op::Sub);
                self.source.advance();
            }
        }

        let (mut lhs, mut lhs_type) = self.term()?;
        if negated {
            if !lhs_type.scalar() {
                return Err(self.type_error(
                    format!("Unary '-' needs a number, but this is {}", lhs_type),
                    &lead,
                ));
            }
            self.layout.free_temp(lhs);
            let dest = self.alloc_temp(&lead)?;
            let instruction = if matches!(lhs_type, LangType::Float) {
                Expr::NegateFloat(dest, lhs)
            } else {
                Expr::NegateInt(dest, lhs)
            };
            self.target.add_with_type(instruction, &lhs_type);
            lhs = dest;
        }

        loop {
            let op_token = self.next_token();
            let op = match op_token.value() {
                TokenValue::Operator(o) if o.is_add_op() => *o,
                _ => break,
            };
            self.source.advance();
            let (rhs, rhs_type) = self.term()?;
            let result_type = self.combine(lhs_type, rhs_type, &op_token)?;
            self.layout.free_temp(rhs);
            self.layout.free_temp(lhs);
            let dest = self.alloc_temp(&op_token)?;
            self.emit_binary(op, result_type, dest, lhs, rhs, &op_token)?;
            lhs = dest;
            lhs_type = result_type;
        }
        Ok((lhs, lhs_type))
    }

    fn term(&mut self) -> CompileResult {
        let (mut lhs, mut lhs_type) = self.factor()?;
        loop {
            let op_token = self.next_token();
            let op = match op_token.value() {
                TokenValue::Operator(o) if o.is_mul_op() => *o,
                _ => break,
            };
            self.source.advance();
            let (rhs, rhs_type) = self.factor()?;
            let result_type = self.combine(lhs_type, rhs_type, &op_token)?;
            self.layout.free_temp(rhs);
            self.layout.free_temp(lhs);
            let dest = self.alloc_temp(&op_token)?;
            self.emit_binary(op, result_type, dest, lhs, rhs, &op_token)?;
            lhs = dest;
            lhs_type = result_type;
        }
        Ok((lhs, lhs_type))
    }

    fn combine(&self, lhs: LangType, rhs: LangType, at: &Token) -> Result<LangType, CompilerError> {
        LangType::type_of_expression_parts(lhs, rhs).ok_or_else(|| {
            self.type_error(
                format!(
                    "Can't combine {} with {}{}",
                    lhs,
                    rhs,
                    Self::mixed_numeric_hint(lhs, rhs)
                ),
                at,
            )
        })
    }

    fn constant(&mut self, value: Value, value_type: LangType, at: &Token) -> CompileResult {
        let k = self.target.add_constant(value);
        let dest = self.alloc_temp(at)?;
        self.target
            .add_with_type(Expr::LoadConst(dest, k), &value_type);
        Ok((dest, value_type))
    }

    // AKA "primary expressions"
    fn factor(&mut self) -> CompileResult {
        let look_ahead = self.next_token();
        match look_ahead.value().clone() {
            TokenValue::Float(f) => {
                self.source.advance();
                self.constant(Value::Flt(f), LangType::Float, &look_ahead)
            }
            TokenValue::Integer(i) => {
                self.source.advance();
                self.constant(Value::Int(i), LangType::Integer, &look_ahead)
            }
            TokenValue::Str(s) => {
                self.source.advance();
                self.constant(Value::str(s), LangType::String, &look_ahead)
            }
            TokenValue::Bool(b) => {
                self.source.advance();
                self.constant(Value::Bool(b), LangType::Boolean, &look_ahead)
            }
            TokenValue::Ident(name) => {
                self.source.advance();
                if self.source.check(&TokenValue::LeftParen) {
                    return self.call_or_conversion(&name, &look_ahead);
                }
                // A variable reference emits no instruction at all: the variable *is*
                // a slot, so referring to it is just naming that slot.
                match self.symbols.lookup(&name) {
                    Some(symbol) => Ok((symbol.slot, symbol.symbol_type)),
                    None => {
                        Err(self.unknown(format!("Undeclared identifier '{}'", name), &look_ahead))
                    }
                }
            }
            TokenValue::LeftParen => {
                self.source.advance();
                let inner = self.or_expression()?;
                self.source.expect(&TokenValue::RightParen)?;
                Ok(inner)
            }
            other => Err(self.syntax(
                format!("'{}' is not a legal part of an expression", other),
                &look_ahead,
            )),
        }
    }
} // impl

#[derive(Debug, Clone, PartialEq)]
pub enum CompilerError {
    Syntax(String, TokenLocation),
    Type(String, TokenLocation),
    UnknownIdentifier(String, TokenLocation),
}

impl fmt::Display for CompilerError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        use CompilerError::*;
        match self {
            Syntax(err, loc) => write!(
                f,
                "Syntax error at line {}, column {}: {}",
                loc.line, loc.column, err
            ),
            Type(err, loc) => write!(
                f,
                "Type error at line {}, column {}: {}",
                loc.line, loc.column, err
            ),
            UnknownIdentifier(err, loc) => write!(
                f,
                "Unknown identifier at line {}, column {}: {}",
                loc.line, loc.column, err
            ),
        }
    }
}

impl std::error::Error for CompilerError {}

#[cfg(test)]
mod test {
    use super::*;
    use crate::expression::Expr;
    use crate::lex::Scanner;

    fn compile(source: &str) -> ExpressionPool {
        let mut scanner = Scanner::new(source);
        let tokens = scanner.tokenize();
        let mut parser = LanguageParser::new(tokens);
        match parser.parse_program() {
            Ok(pool) => pool,
            Err(errors) => panic!(
                "failed to compile:\n{}",
                errors
                    .iter()
                    .map(|e| e.to_string())
                    .collect::<Vec<_>>()
                    .join("\n")
            ),
        }
    }

    fn branch_target(expr: &Expr) -> Option<u32> {
        match expr {
            Expr::Branch(t) | Expr::BranchFalse(_, t) | Expr::BranchTrue(_, t) => Some(*t),
            _ => None,
        }
    }

    /// Every jump target must be a real instruction. A backpatch that was never applied
    /// would show up here as a target of 0.
    #[test]
    fn all_branch_targets_are_in_range() {
        let programs = [
            "let a := 1; if (a = 1) { output a }",
            "let a := 1; if (a = 1) { output a } else { output 0 }",
            "let i := 0; for (i < 3) { i := i + 1 }",
            "let i := 0; for (i < 3) { if (i = 1) { output i }; i := i + 1 }",
            "output true and false or true",
            "func f(n: Int) -> Int { return n }; output f(n: 1)",
        ];
        for source in programs {
            let pool = compile(source);
            for (addr, expr) in pool.exprs.iter().enumerate() {
                if let Some(target) = branch_target(expr) {
                    assert!(
                        (target as usize) < pool.size(),
                        "branch at {} targets {} which is outside a {}-instruction program:\n{}",
                        addr,
                        target,
                        pool.size(),
                        source
                    );
                    assert_ne!(0, target, "unpatched branch at {} in:\n{}", addr, source);
                }
            }
        }
    }

    /// A loop's condition must be emitted *inside* the loop so it re-runs each pass.
    /// The back edge therefore has to jump to a point before the condition's own code.
    #[test]
    fn loop_condition_sits_inside_the_loop() {
        let pool = compile("let i := 0; for (i + 1 < 4) { i := i + 1 }");

        let exit_at = pool
            .exprs
            .iter()
            .position(|e| matches!(e, Expr::BranchFalse(..)))
            .expect("expected a loop exit branch");
        let back_edge = pool
            .exprs
            .iter()
            .filter_map(branch_target)
            .find(|t| (*t as usize) < exit_at)
            .expect("expected a backwards branch");

        // The `i + 1` of the condition must be between the loop top and the exit test.
        let condition_work = pool.exprs[back_edge as usize..exit_at]
            .iter()
            .any(|e| matches!(e, Expr::BinaryInt(..) | Expr::BinaryFloat(..)));
        assert!(
            condition_work,
            "the condition's subexpressions are outside the loop body"
        );
    }

    /// Referring to a variable is naming a slot, so it must not emit an instruction.
    /// Each extra `+ a` should cost exactly one `Binary` and nothing else.
    #[test]
    fn variable_references_emit_no_instructions() {
        let one = compile("let a := 1; output a").size();
        let four = compile("let a := 1; output a + a + a + a").size();
        assert_eq!(one + 3, four);
    }

    /// Literals live in a side pool rather than inside the instruction, and repeated
    /// literals share one entry.
    #[test]
    fn constants_are_pooled_and_deduplicated() {
        let pool = compile("let s := \"x\" + \"x\"; output 2 + 2 + 2");
        assert_eq!(2, pool.constants.len(), "constants: {:?}", pool.constants);
    }

    // -- type specialisation --------------------------------------------------

    /// One instruction per operand type, chosen by the compiler, so the VM never has to
    /// ask what a register holds.
    #[test]
    fn arithmetic_is_specialised_by_operand_type() {
        let has = |src: &str, want: fn(&Expr) -> bool| compile(src).exprs.iter().any(want);

        assert!(has("output 1 + 2", |e| matches!(e, Expr::BinaryInt(..))));
        assert!(has("output 1.0 + 2.0", |e| matches!(
            e,
            Expr::BinaryFloat(..)
        )));
        assert!(has("output \"a\" + \"b\"", |e| matches!(
            e,
            Expr::ConcatStr(..)
        )));
        assert!(has("output -1", |e| matches!(e, Expr::NegateInt(..))));
        assert!(has("output -1.0", |e| matches!(e, Expr::NegateFloat(..))));

        assert!(has("output 1 < 2", |e| matches!(e, Expr::CompareInt(..))));
        assert!(has("output 1.0 < 2.0", |e| matches!(
            e,
            Expr::CompareFloat(..)
        )));
        assert!(has("output \"a\" < \"b\"", |e| matches!(
            e,
            Expr::CompareStr(..)
        )));
        assert!(has("output true = false", |e| matches!(
            e,
            Expr::CompareBool(..)
        )));
    }

    /// The compiler never inserts a conversion of its own: a mixed expression is a type
    /// error, and the only `IntToFloat` / `FloatToInt` on the tape are ones the source
    /// asked for.
    #[test]
    fn the_compiler_never_converts_implicitly() {
        let pool = compile("let n := 2; let f := 1.0; output f + Flt(n)");
        assert!(
            pool.exprs.iter().any(|e| matches!(e, Expr::IntToFloat(..))),
            "expected the explicit Flt(..) to emit a conversion"
        );
        assert!(pool
            .exprs
            .iter()
            .any(|e| matches!(e, Expr::BinaryFloat(..))));

        // Without the cast the program must not compile at all.
        let mut scanner = Scanner::new("let n := 2; let f := 1.0; output f + n");
        let mut parser = LanguageParser::new(scanner.tokenize());
        assert!(
            parser.parse_program().is_err(),
            "mixed arithmetic should be rejected, not silently widened"
        );
    }

    /// Converting a literal is done in the constant pool, so a loop never re-converts the
    /// same value.
    #[test]
    fn literal_conversions_are_folded_into_the_constant_pool() {
        let pool = compile("let f := 1.0; for (f < 10.0) { f := f + Flt(1) }");
        assert!(
            !pool.exprs.iter().any(|e| matches!(e, Expr::IntToFloat(..))),
            "a literal was converted at run time instead of in the constant pool"
        );
        assert!(pool
            .exprs
            .iter()
            .any(|e| matches!(e, Expr::BinaryFloat(..))));

        // The same folding applies the other way.
        let pool = compile("let n := 0; for (n < 10) { n := n + Int(1.0) }");
        assert!(!pool.exprs.iter().any(|e| matches!(e, Expr::FloatToInt(..))));
        assert!(pool.exprs.iter().any(|e| matches!(e, Expr::BinaryInt(..))));
    }

    /// A conversion applied to a non-literal still emits a real instruction.
    #[test]
    fn conversions_of_non_literals_emit_an_instruction() {
        let pool = compile("let n := 2; output Flt(n)");
        assert!(pool.exprs.iter().any(|e| matches!(e, Expr::IntToFloat(..))));

        let pool = compile("let f := 2.5; output Int(f)");
        assert!(pool.exprs.iter().any(|e| matches!(e, Expr::FloatToInt(..))));
    }

    // -- slot reuse ----------------------------------------------------------

    /// A long arithmetic chain needs only a couple of live temporaries at a time, so the
    /// frame must not grow with the length of the expression.
    #[test]
    fn temporaries_are_reused_within_an_expression() {
        let short = compile("output 1 + 2").main_frame_size;
        let long = compile("output 1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10").main_frame_size;
        assert_eq!(
            short, long,
            "frame grew from {} to {} slots for a longer expression",
            short, long
        );
    }

    /// Statements release their temporaries, so a long program of simple statements
    /// needs no more registers than a short one.
    #[test]
    fn temporaries_are_reused_across_statements() {
        let one = compile("output 1 + 2").main_frame_size;
        let many = compile("output 1 + 2; output 3 + 4; output 5 + 6; output 7 + 8; output 9 + 10")
            .main_frame_size;
        assert_eq!(one, many);
    }

    /// Blocks give their variables back when they end.
    #[test]
    fn block_locals_are_released_at_the_end_of_the_block() {
        let sequential = compile(
            "if (true) { let a := 1; let b := 2; output a + b };
             if (true) { let c := 1; let d := 2; output c + d }",
        )
        .main_frame_size;
        let single = compile("if (true) { let a := 1; let b := 2; output a + b }").main_frame_size;
        assert_eq!(sequential, single);
    }

    /// A frame is sized by peak live values, not by instruction count.
    #[test]
    fn frames_are_much_smaller_than_the_code_they_run() {
        let pool = compile(
            "func fib(n: Int) -> Int {
                 if (n < 2) { return n };
                 return fib(n: n - 1) + fib(n: n - 2)
             };
             output fib(n: 5)",
        );
        let info = &pool.functions[0];
        let body_length = pool.size() - info.entry as usize;
        assert!(
            (info.frame_size as usize) < body_length,
            "frame is {} slots for a {}-instruction body",
            info.frame_size,
            body_length
        );
        // One parameter plus a handful of temporaries.
        assert!(
            info.frame_size <= 5,
            "fib needs {} slots, expected a handful",
            info.frame_size
        );
    }

    /// Variables declared inside a block must not land on top of a live loop condition.
    #[test]
    fn block_locals_do_not_collide_with_an_enclosing_condition() {
        let pool = compile("let i := 0; for (i < 3) { let shadow := 99; i := i + 1 }");
        // The condition's slot is below the block's locals, so the compare destination
        // must differ from the block variable's slot.
        let cond_dest = pool
            .exprs
            .iter()
            .find_map(|e| match e {
                Expr::CompareInt(_, dest, _, _) | Expr::CompareFloat(_, dest, _, _) => Some(*dest),
                _ => None,
            })
            .expect("expected a comparison");
        let branch_cond = pool
            .exprs
            .iter()
            .find_map(|e| match e {
                Expr::BranchFalse(slot, _) => Some(*slot),
                _ => None,
            })
            .expect("expected a branch");
        assert_eq!(cond_dest, branch_cond);
        // `shadow`'s initialiser must not target the condition's slot.
        let writes_to_cond = pool
            .exprs
            .iter()
            .skip_while(|e| !matches!(e, Expr::BranchFalse(..)));
        for expr in writes_to_cond {
            if let Expr::LoadConst(dest, _) = expr {
                assert_ne!(
                    *dest, cond_dest,
                    "a block local reused the live condition slot"
                );
            }
        }
    }
}
