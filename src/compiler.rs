use crate::token::TokenLocation;

use super::expression::{Expr, ExprRef, ExpressionPool};
use super::parser::ParserState;
use super::symbols::SymbolTable;
use super::token::{LogicalOp, Op, Token, TokenValue};
use super::types::LangType;
use std::fmt;

pub type CompileResult = Result<(ExprRef, LangType), CompilerError>;

const PARSER_DEBUG: bool = false;

// Translates from source tokens to a flat, indexed IR.
pub struct LanguageParser {
    source: ParserState,
    target: ExpressionPool,
    symbols: SymbolTable,
    errors: Vec<CompilerError>,
}

impl LanguageParser {
    fn next_token(&self) -> Token {
        self.source.peek().clone()
    }

    pub fn new(code: Vec<Token>) -> Self {
        Self {
            source: ParserState::new(code),
            target: ExpressionPool::new(),
            symbols: SymbolTable::new(),
            errors: Vec::new(),
        }
    }

    pub fn parse_program(&mut self) -> Result<ExpressionPool, Vec<CompilerError>> {
        while !matches!(self.next_token().value(), TokenValue::Eof) {
            if matches!(self.next_token().value(), TokenValue::RightBrace) {
                let tok = self.next_token();
                let err = syntax_error("Unexpected '}'", tok.location());
                return Err(vec![err]);
            }
            if let Err(e) = self.statement() {
                self.errors.push(e.clone());
                break;
            }
            self.maybe_consume_semicolon();
        }
        self.source.consume(&TokenValue::Eof);
        if self.errors.is_empty() {
            Ok(self.target.clone())
        } else {
            Err(self.errors.clone())
        }
    }

    fn maybe_consume_semicolon(&mut self) {
        if matches!(self.next_token().value(), TokenValue::SemiColon) {
            self.source.advance();
        }
    }

    fn parse_type(&mut self) -> Result<LangType, CompilerError> {
        let tok = self.next_token();
        let ty = match tok.value() {
            TokenValue::Ident(name) => match name.as_str() {
                "Int" | "Int32" | "Integer" => LangType::Integer,
                "Float" | "Flt" => LangType::Float,
                "Str" | "String" => LangType::String,
                "Bool" | "Boolean" => LangType::Boolean,
                "Unit" => LangType::Unit,
                other => {
                    return Err(type_error(
                        &format!("Unknown type '{}'", other),
                        tok.location(),
                    ))
                }
            },
            _ => {
                return Err(type_error(
                    "Expected a type name.",
                    tok.location(),
                ))
            }
        };
        self.source.advance();
        Ok(ty)
    }

    fn statement(&mut self) -> CompileResult {
        let look_ahead = self.next_token();
        match look_ahead.value() {
            TokenValue::Let => self.let_stmt(),
            TokenValue::Ident(name) => {
                let id_tok = look_ahead.clone();
                self.source.advance();
                let after_ident = self.next_token();
                match after_ident.value() {
                    TokenValue::Assign => self.assign_stmt(name, &id_tok),
                    TokenValue::LeftParen => self.call_stmt(name),
                    _ => Err(syntax_error(
                        "Expected ':=' after identifier.",
                        after_ident.location(),
                    )),
                }
            }
            TokenValue::Func => self.func_stmt(),
            TokenValue::Return => self.return_stmt(),
            TokenValue::If => self.if_stmt(),
            TokenValue::For => self.for_stmt(),
            TokenValue::Output => self.output_stmt(),
            TokenValue::LeftBrace => self.parse_block(),
            _ => Err(syntax_error(
                "Parse error on statement.",
                look_ahead.location(),
            )),
        }
    }

    fn parse_block(&mut self) -> CompileResult {
        self.source.consume(&TokenValue::LeftBrace);
        let _ = self
            .target
            .add_with_type(Expr::BlockStart, &LangType::Unit);
        self.symbols.push_scope();
        while !matches!(self.next_token().value(), TokenValue::RightBrace) {
            if matches!(self.next_token().value(), TokenValue::Eof) {
                return Err(syntax_error(
                    "Unterminated block.",
                    self.next_token().location(),
                ));
            }
            self.statement()?;
            self.maybe_consume_semicolon();
        }
        self.source.consume(&TokenValue::RightBrace);
        self.symbols.pop_scope();
        let end = self.target.add_with_type(Expr::BlockEnd, &LangType::Unit);
        Ok((end, LangType::Unit))
    }

    fn let_stmt(&mut self) -> CompileResult {
        self.source.consume(&TokenValue::Let);
        let look_ahead = self.next_token();
        if let TokenValue::Ident(ref name) = look_ahead.value() {
            self.source.advance();
            self.source.consume(&TokenValue::Assign);
            let (value_addr, value_type) = self.logical_expression()?;
            let bind_addr = self.target.add_with_type(
                Expr::Bind {
                    name: name.clone(),
                    value: value_addr,
                    ty: value_type.clone(),
                },
                &value_type,
            );
            self.symbols.bind(name, bind_addr);
            Ok((bind_addr, value_type))
        } else {
            Err(syntax_error("Expected identifier after 'let'.", look_ahead.location()))
        }
    }

    fn assign_stmt(&mut self, identifier: &str, id_token: &Token) -> CompileResult {
        self.source.consume(&TokenValue::Assign);
        let (value_addr, value_type) = self.logical_expression()?;
        if let Some(binding) = self.symbols.resolve(identifier) {
            let target_type = self.target.get_type(binding);
            if !value_type.same_as(&target_type) {
                return Err(type_error(
                    "Type mismatch in assignment.",
                    id_token.location(),
                ));
            }
            let assign_addr = self.target.add_with_type(
                Expr::Assign {
                    target: binding,
                    value: value_addr,
                },
                &LangType::Unit,
            );
            Ok((assign_addr, LangType::Unit))
        } else {
            Err(unknown_identifier_error(
                &format!("Unknown identifier: '{}'", identifier),
                id_token.location(),
            ))
        }
    }

    fn call_stmt(&mut self, func_name: &str) -> CompileResult {
        self.parse_call_with_name(func_name)
    }

    fn func_stmt(&mut self) -> CompileResult {
        self.source.consume(&TokenValue::Func);
        let name_tok = self.next_token();
        let func_name = if let TokenValue::Ident(ref n) = name_tok.value() {
            n.clone()
        } else {
            return Err(syntax_error("Expected function name.", name_tok.location()));
        };
        self.source.advance();
        self.source.consume(&TokenValue::LeftParen);

        let mut param_specs: Vec<(String, LangType)> = Vec::new();
        if !matches!(self.next_token().value(), TokenValue::RightParen) {
            loop {
                let param_tok = self.next_token();
                let param_name = if let TokenValue::Ident(ref n) = param_tok.value() {
                    n.clone()
                } else {
                    return Err(syntax_error(
                        "Expected parameter name.",
                        param_tok.location(),
                    ));
                };
                self.source.advance();
                self.source.consume(&TokenValue::Colon);
                let param_type = self.parse_type()?;
                param_specs.push((param_name, param_type));
                if self.source.matches(&[TokenValue::Comma]) {
                    continue;
                }
                break;
            }
        }
        self.source.consume(&TokenValue::RightParen);

        let return_type = if self.source.matches(&[TokenValue::Arrow]) {
            self.parse_type()?
        } else {
            LangType::Unit
        };

        let func_ref = self.target.add_with_type(
            Expr::Function {
                name: func_name.clone(),
                params: Vec::new(),
                entry: ExprRef(0),
                end: ExprRef(0),
                return_type: return_type.clone(),
            },
            &LangType::Unit,
        );
        self.symbols.bind(&func_name, func_ref);

        let skip_body = self
            .target
            .add_with_type(Expr::Jump { target: ExprRef(0) }, &LangType::Unit);

        self.symbols.push_scope();
        self.source.consume(&TokenValue::LeftBrace);
        let entry = self
            .target
            .add_with_type(Expr::BlockStart, &LangType::Unit);

        let mut params = Vec::new();
        for (name, ty) in param_specs {
            let bind_ref = self.target.add_with_type(
                Expr::Bind {
                    name: name.clone(),
                    value: ExprRef(0),
                    ty: ty.clone(),
                },
                &ty,
            );
            // Parameter bindings read their own slot; update to self-reference.
            self.target.update(
                bind_ref,
                Expr::Bind {
                    name: name.clone(),
                    value: bind_ref,
                    ty: ty.clone(),
                },
            );
            self.symbols.bind(&name, bind_ref);
            params.push(super::expression::FunctionParam {
                name,
                binding: bind_ref,
                ty,
            });
        }

        while !matches!(self.next_token().value(), TokenValue::RightBrace) {
            if matches!(self.next_token().value(), TokenValue::Eof) {
                return Err(syntax_error(
                    "Unterminated function block.",
                    self.next_token().location(),
                ));
            }
            self.statement()?;
            self.maybe_consume_semicolon();
        }
        self.source.consume(&TokenValue::RightBrace);
        let block_end = self
            .target
            .add_with_type(Expr::BlockEnd, &LangType::Unit);
        let ret_expr = self
            .target
            .add_with_type(Expr::Return { value: None }, &return_type);
        self.symbols.pop_scope();

        let after_body = ExprRef(self.target.size() as u32);
        self.target
            .update(skip_body, Expr::Jump { target: after_body });
        self.target.update(
            func_ref,
            Expr::Function {
                name: func_name,
                params,
                entry,
                end: ret_expr,
                return_type,
            },
        );

        Ok((block_end, LangType::Unit))
    }

    fn return_stmt(&mut self) -> CompileResult {
        self.source.consume(&TokenValue::Return);
        let next = self.next_token();
        if matches!(next.value(), TokenValue::SemiColon) || matches!(next.value(), TokenValue::RightBrace) {
            let ret = self
                .target
                .add_with_type(Expr::Return { value: None }, &LangType::Unit);
            Ok((ret, LangType::Unit))
        } else {
            let (value_ref, value_type) = self.logical_expression()?;
            let ret = self.target.add_with_type(
                Expr::Return {
                    value: Some(value_ref),
                },
                &value_type,
            );
            Ok((ret, value_type))
        }
    }

    fn if_stmt(&mut self) -> CompileResult {
        self.source.consume(&TokenValue::If);
        self.source.consume(&TokenValue::LeftParen);
        let (cond_addr, cond_type) = self.logical_expression()?;
        if !matches!(cond_type, LangType::Boolean) {
            return Err(type_error(
                "Condition must be boolean.",
                self.next_token().location(),
            ));
        }
        self.source.consume(&TokenValue::RightParen);

        let if_instr = self.target.add_with_type(
            Expr::JumpIfFalse {
                cond: cond_addr,
                target: ExprRef(0),
            },
            &LangType::Unit,
        );

        let (_then_end, then_type) = self.parse_block()?;
        let mut result_type = then_type.clone();

        if self.source.matches(&[TokenValue::Else]) {
            let jump_over_else = self
                .target
                .add_with_type(Expr::Jump { target: ExprRef(0) }, &LangType::Unit);
            let else_start = ExprRef(self.target.size() as u32);
            self.target.update(
                if_instr,
                Expr::JumpIfFalse {
                    cond: cond_addr,
                    target: else_start,
                },
            );

            let (_else_end, else_type) = self.parse_block()?;
            if !then_type.same_as(&else_type) {
                return Err(type_error(
                    "Type mismatch between 'if' branches.",
                    self.next_token().location(),
                ));
            }
            result_type = else_type;
            let after_else = ExprRef(self.target.size() as u32);
            self.target
                .update(jump_over_else, Expr::Jump { target: after_else });
        } else {
            let after_then = ExprRef(self.target.size() as u32);
            self.target.update(
                if_instr,
                Expr::JumpIfFalse {
                    cond: cond_addr,
                    target: after_then,
                },
            );
        }
        Ok((if_instr, result_type))
    }

    pub fn for_stmt(&mut self) -> CompileResult {
        self.source.consume(&TokenValue::For);
        self.source.consume(&TokenValue::LeftParen);
        let cond_start = self.target.size();
        let (cond_addr, cond_type) = self.logical_expression()?;
        if !matches!(cond_type, LangType::Boolean) {
            return Err(type_error(
                "Loop condition must be boolean.",
                self.next_token().location(),
            ));
        }
        self.source.consume(&TokenValue::RightParen);

        let jmp_false = self.target.add_with_type(
            Expr::JumpIfFalse {
                cond: cond_addr,
                target: ExprRef(0),
            },
            &LangType::Unit,
        );

        let _ = self.parse_block()?;

        let jump_back = Expr::Jump {
            target: ExprRef(cond_start as u32),
        };
        self.target
            .add_with_type(jump_back, &LangType::Unit);

        let end_of_loop = ExprRef(self.target.size() as u32);
        self.target.update(
            jmp_false,
            Expr::JumpIfFalse {
                cond: cond_addr,
                target: end_of_loop,
            },
        );
        Ok((end_of_loop, LangType::Unit))
    }

    fn output_stmt(&mut self) -> CompileResult {
        self.source.consume(&TokenValue::Output);
        let (value_addr, _value_type) = self.logical_expression()?;
        let output_addr = self.target.add_with_type(Expr::Output(value_addr), &LangType::Unit);
        Ok((output_addr, LangType::Unit))
    }

    fn logical_expression(&mut self) -> CompileResult {
        let (lhs_addr, expression_type) = self.expression()?;
        let look_ahead = self.next_token();
        if let TokenValue::LogicalOperator(logical_op) = look_ahead.value() {
            if PARSER_DEBUG {
                println!("Parsing logical operation {:?}", &logical_op);
            }
            self.source.advance();

            let logical_expr_ref = if matches!(logical_op, LogicalOp::Or) {
                let (rhs_addr, rhs_expression_type) = self.logical_expression()?;
                if !LangType::both_boolean(&expression_type, &rhs_expression_type) {
                    let message = format!(
                        "Can't compare arguments to '{}', must be boolean types.",
                        look_ahead.value()
                    );
                    return CompileResult::Err(type_error(
                        &message,
                        look_ahead.location(),
                    ));
                };

                self.target
                    .add_with_type(Expr::Logical(LogicalOp::Or, lhs_addr, rhs_addr), &LangType::Boolean)
            } else {
                let (rhs_addr, rhs_expression_type) = self.logical_expression()?;
                if !LangType::both_boolean(&expression_type, &rhs_expression_type) {
                    let message = format!(
                        "Can't compare arguments to '{}', must be boolean types. LHS type: {}, RHS type {}",
                        look_ahead.value(),
                        &expression_type,
                        &rhs_expression_type
                    );
                    return CompileResult::Err(type_error(
                        &message,
                        look_ahead.location(),
                    ));
                };
                self.target.add_with_type(
                    Expr::Logical(LogicalOp::And, lhs_addr, rhs_addr),
                    &LangType::Boolean,
                )
            };
            Ok((logical_expr_ref, LangType::Boolean))
        } else {
            Ok((lhs_addr, expression_type))
        }
    }

    fn expression(&mut self) -> CompileResult {
        let (lhs_addr, expression_type) = self.simple_expression()?;
        let look_ahead = self.next_token();

        if let TokenValue::CompareOperator(bool_op) = look_ahead.value().clone() {
            if PARSER_DEBUG {
                println!("Parsing compare operation {}", &bool_op);
            }
            self.source.advance();
            let (rhs_addr, rhs_expression_type) = self.simple_expression()?;

            if !LangType::comparable(expression_type.clone(), rhs_expression_type.clone()) {
                let message = format!("Can't compare arguments to '{:?}'", look_ahead.value());
                return Err(type_error(&message, look_ahead.location()));
            }

            let this_address = self.target.add_with_type(
                Expr::Compare(bool_op, lhs_addr, rhs_addr),
                &LangType::Boolean,
            );
            Ok((this_address, LangType::Boolean))
        } else {
            Ok((lhs_addr, expression_type))
        }
    }

    fn simple_expression(&mut self) -> CompileResult {
        let mut leading_op = Op::Add;
        let look_ahead = self.next_token();
        if look_ahead.is_add_op() {
            if let TokenValue::Operator(ref op) = look_ahead.value() {
                if matches!(op, Op::Sub) {
                    leading_op = Op::Sub;
                }
            }
            self.source.advance();
        }

        let (lhs_addr, lhs_type) = self.term()?;
        if matches!(leading_op, Op::Sub) {
            let negator_addr = self
                .target
                .add_with_type(Expr::LiteralInt(-1), &LangType::Integer);
            let reverse_sign_addr = self
                .target
                .add(Expr::Binary(Op::Mul, negator_addr, lhs_addr));
            let (rhs_addr, rhs_type) = self.simple_part(reverse_sign_addr, &LangType::Integer)?;

            if matches!(rhs_type, LangType::Float) || matches!(lhs_type, LangType::Float) {
                Ok((rhs_addr, LangType::Float))
            } else {
                Ok((rhs_addr, LangType::Integer))
            }
        } else {
            let (rhs_addr, rhs_type) = self.simple_part(lhs_addr, &lhs_type)?;
            let simple_part_type = LangType::type_of_expression_parts(&lhs_type, &rhs_type);
            Ok((rhs_addr, simple_part_type))
        }
    }

    fn term(&mut self) -> CompileResult {
        let (lhs_addr, lhs_type) = self.factor()?;
        let (rhs_addr, rhs_type) = self.term_part(lhs_addr, &lhs_type)?;
        let term_type = LangType::type_of_expression_parts(&lhs_type, &rhs_type);
        Ok((rhs_addr, term_type))
    }

    fn term_part(&mut self, lhs_addr: ExprRef, last_factor_type: &LangType) -> CompileResult {
        let look_ahead = self.next_token();
        if look_ahead.is_mul_op() {
            let op = if let TokenValue::Operator(mul_op) = look_ahead.value() {
                mul_op
            } else {
                panic!("Internal error.");
            };
            self.source.advance();

            let (rhs_addr, rhs_type) = self.factor()?;
            let mul_op_addr = self.target.add_with_type(
                Expr::Binary(op.clone(), lhs_addr, rhs_addr),
                &LangType::type_of_expression_parts(last_factor_type, &rhs_type),
            );

            let (next_part_addr, next_part_type) = self.term_part(mul_op_addr, &rhs_type)?;

            if !LangType::both_scalar(&next_part_type, &rhs_type) {
                let msg = format!(
                    "Left and right must be scalar: '{:?}', '{:?}'",
                    &next_part_type, &rhs_type
                );
                return Err(type_error(&msg, look_ahead.location()));
            }
            if matches!(rhs_type, LangType::Float) || matches!(next_part_type, LangType::Float) {
                Ok((next_part_addr, LangType::Float))
            } else {
                Ok((next_part_addr, LangType::Integer))
            }
        } else {
            Ok((lhs_addr, last_factor_type.clone()))
        }
    }

    fn simple_part(&mut self, lhs_addr: ExprRef, last_lhs_type: &LangType) -> CompileResult {
        let look_ahead = self.next_token();
        if look_ahead.is_add_op() {
            if let TokenValue::Operator(ref op) = look_ahead.value() {
                self.source.advance();
                let (rhs_addr, rhs_type) = self.term()?;
                let last_part_type = LangType::type_of_expression_parts(last_lhs_type, &rhs_type);
                let term_addr = self.target.add_with_type(
                    Expr::Binary(op.clone(), lhs_addr, rhs_addr),
                    &last_part_type,
                );

                let (next_part_addr, next_part_type) =
                    self.simple_part(term_addr, &last_part_type)?;
                let simple_part_type =
                    LangType::type_of_expression_parts(&next_part_type, &rhs_type);
                Ok((next_part_addr, simple_part_type))
            } else {
                panic!("Internal parser error.");
            }
        } else {
            Ok((lhs_addr, last_lhs_type.clone()))
        }
    }

    fn parse_call_with_name(&mut self, func_name: &str) -> CompileResult {
        let func_ref = if let Some(binding) = self.symbols.resolve(func_name) {
            binding
        } else {
            return Err(unknown_identifier_error(
                &format!("Unknown function '{}'", func_name),
                self.next_token().location(),
            ));
        };

        let return_type = match self.target.get(func_ref) {
            Expr::Function { return_type, .. } => return_type.clone(),
            _ => LangType::Unresolved,
        };

        self.source.consume(&TokenValue::LeftParen);
        let mut args = Vec::new();
        if !matches!(self.next_token().value(), TokenValue::RightParen) {
            loop {
                let arg_name_tok = self.next_token();
                let arg_name = if let TokenValue::Ident(ref n) = arg_name_tok.value() {
                    n.clone()
                } else {
                    return Err(syntax_error(
                        "Expected argument name.",
                        arg_name_tok.location(),
                    ));
                };
                self.source.advance();
                self.source.consume(&TokenValue::Colon);
                let (arg_expr, _arg_type) = self.logical_expression()?;
                args.push((arg_name, arg_expr));
                if self.source.matches(&[TokenValue::Comma]) {
                    continue;
                }
                break;
            }
        }
        self.source.consume(&TokenValue::RightParen);

        let call_ref = self.target.add_with_type(
            Expr::Call {
                function: func_ref,
                args,
            },
            &return_type,
        );
        Ok((call_ref, return_type))
    }

    fn factor(&mut self) -> CompileResult {
        let look_ahead = self.next_token();
        let result: CompileResult = match look_ahead.value() {
            TokenValue::Float(f) => {
                let expr_addr = self
                    .target
                    .add_with_type(Expr::LiteralFloat(*f), &LangType::Float);
                self.source.advance();
                Ok((expr_addr, LangType::Float))
            }
            TokenValue::Integer(i) => {
                let expr_addr = self
                    .target
                    .add_with_type(Expr::LiteralInt(*i), &LangType::Integer);
                self.source.advance();
                Ok((expr_addr, LangType::Integer))
            }
            TokenValue::Str(s) => {
                let expr_addr = self
                    .target
                    .add_with_type(Expr::LiteralString(s.clone()), &LangType::String);
                self.source.advance();
                Ok((expr_addr, LangType::String))
            }
            TokenValue::Bool(b) => {
                let expr_addr = self
                    .target
                    .add_with_type(Expr::LiteralBool(*b), &LangType::Boolean);
                self.source.advance();
                Ok((expr_addr, LangType::Boolean))
            }
            TokenValue::Ident(name) => {
                self.source.advance();
                if matches!(self.next_token().value(), TokenValue::LeftParen) {
                    self.parse_call_with_name(name)
                } else if let Some(value_storage) = self.symbols.resolve(name) {
                    let declared_type = self.target.get_type(value_storage);
                    Ok((value_storage, declared_type))
                } else {
                    Err(unknown_identifier_error(
                        &format!("Undeclared identifier '{}'", name),
                        look_ahead.location(),
                    ))
                }
            }
            TokenValue::LeftParen => {
                self.source.advance();
                let (expression_addr, expression_type) = self.logical_expression()?;
                if self.source.matches(&[TokenValue::RightParen]) {
                    Ok((expression_addr, expression_type))
                } else {
                    Err(syntax_error("Expected ')'", look_ahead.location()))
                }
            }
            _ => Err(syntax_error(
                &format!(
                    "Unexpected token, not a legal part of a factor: {:?}",
                    &look_ahead.value()
                ),
                look_ahead.location(),
            )),
        };

        result
    }
} // impl

#[derive(Debug, Clone)]
pub enum CompilerError {
    Syntax(String, TokenLocation),
    Type(String, TokenLocation),
    UnknownIdentifier(String, TokenLocation),
}

impl fmt::Display for CompilerError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        use CompilerError::*;

        match self {
            Syntax(err, loc) => write!(f, "Syntax error at {}, {}: {}", loc.column, loc.line, err),
            Type(err, loc) => write!(f, "Type error at {}, {}: {}", loc.column, loc.line, err),
            UnknownIdentifier(err, loc) => write!(
                f,
                "Unknown identifier at {}, {}: {}",
                loc.column, loc.line, err
            ),
        }
    }
}

pub fn syntax_error(msg: &str, loc: &TokenLocation) -> CompilerError {
    CompilerError::Syntax(msg.to_string(), loc.clone())
}

pub fn type_error(msg: &str, loc: &TokenLocation) -> CompilerError {
    CompilerError::Type(msg.to_string(), loc.clone())
}

pub fn unknown_identifier_error(msg: &str, loc: &TokenLocation) -> CompilerError {
    CompilerError::UnknownIdentifier(msg.to_string(), loc.clone())
}

impl std::error::Error for CompilerError {}

#[cfg(test)]
mod test {

    use super::super::expression::*;
    use super::super::token::*;
    use super::super::types::LangType;
    use super::super::*;

    fn program1_tokens() -> Vec<super::Token> {
        vec![
            output_tok(),
            int_tok(5),
            op_tok(Op::Add),
            int_tok(9),
            op_tok(Op::Mul),
            int_tok(55),
            stmt_terminator_tok(),
            output_tok(),
            int_tok(0),
            eof_tok(),
        ]
    }

    #[test]
    fn test_multi_stmt_program() {
        let code = program1_tokens();
        let mut language_parser = LanguageParser::new(code);
        let expr_pool = language_parser
            .parse_program()
            .expect("Error during parsing.");
        assert!(expr_pool.size() > 0);
    }

    #[test]
    fn test_let_stmt() {
        let code = vec![
            let_stmt_tok(),
            ident_tok("a"),
            assign_tok(),
            int_tok(8),
            eof_tok(),
        ];
        let program = try_parsing(code);
        assert!(program.is_ok());
        let exprs = program.unwrap();

        assert_eq!(2, exprs.size());
        assert_eq!(exprs.exprs[0], Expr::LiteralInt(8));
        assert_eq!(
            exprs.exprs[1],
            Expr::Bind {
                name: "a".to_string(),
                value: ExprRef(0),
                ty: LangType::Integer
            }
        );
    }

    #[test]
    fn test_literals() {
        let string_test = vec![output_tok(), str_tok("Hello"), eof_tok()];
        let string_program = try_parsing(string_test);
        assert!(string_program.is_ok());
        let program = string_program.unwrap();
        assert_eq!(2, program.size());

        let string_literal = Expr::LiteralString("Hello".to_string());
        let output_stmt = Expr::Output(ExprRef(0));

        assert_eq!(string_literal, program.expr(0));
        assert_eq!(output_stmt, program.expr(1));

        let integer_test = vec![output_tok(), int_tok(99), eof_tok()];
        let int_program = try_parsing(integer_test);
        assert!(int_program.is_ok());
        let program = int_program.unwrap();
        let int_literal = Expr::LiteralInt(99);
        let output_stmt = Expr::Output(ExprRef(0));
        assert_eq!(int_literal, program.expr(0));
        assert_eq!(output_stmt, program.expr(1));
    }

    fn try_parsing(code: Vec<Token>) -> Result<ExpressionPool, String> {
        let mut language_parser = LanguageParser::new(code);
        let expr_pool = language_parser.parse_program();

        match expr_pool {
            Ok(output) => Ok(output),
            Err(e) => Err(e
                .iter()
                .map(|e| e.to_string())
                .collect::<Vec<String>>()
                .join("\n")),
        }
    }
}
