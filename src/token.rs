//! Tokens, shared by the scanner and the compiler.
//!
//! `Op`, `CompareOp` and `LogicalOp` are reused unchanged inside instructions, so an
//! operator never has to be translated between the two representations.

use std::collections::HashMap;
use std::fmt;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TokenLocation {
    pub line: usize,
    pub column: usize,
    pub column_end: usize,
}

#[derive(Debug, Clone)]
pub struct Token(pub TokenValue, pub TokenLocation);

#[derive(Debug, Clone, PartialEq)]
pub enum TokenValue {
    // user names for things
    Ident(String),

    // Data value literals
    Integer(i64),
    Float(f64),
    Str(String),
    Bool(bool),
    Unit,

    // Any data operations
    Operator(Op),
    CompareOperator(CompareOp),
    LogicalOperator(LogicalOp),

    // Keywords
    Output,
    Input,
    If,
    Else,
    Let,
    Assign,
    For,
    Func,
    Return,

    // Symbols
    Arrow,
    LeftParen,
    RightParen,
    SemiColon,
    Colon,
    At,
    Dot,
    DotDot,
    Comma,
    LeftBrace,
    RightBrace,
    Comment(String),
    Eof,
}

static RESERVED_WORDS: &[TokenValue] = &[
    TokenValue::Output,
    TokenValue::Input,
    TokenValue::If,
    TokenValue::Let,
    TokenValue::Else,
    TokenValue::For,
    TokenValue::Func,
    TokenValue::Return,
];

pub fn reserved_words_lookup() -> HashMap<String, TokenValue> {
    let mut lookup = HashMap::new();
    for tv in RESERVED_WORDS {
        lookup.insert(tv.to_string(), tv.clone());
    }
    lookup
}

// Op is shared between tokens and expressions -- they exactly match token types
// and types of operations in expressions.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Op {
    Add,
    Sub,
    Mul,
    Div,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CompareOp {
    Gt,
    Lt,
    Ne,
    Eq,
    Lte,
    Gte,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LogicalOp {
    And,
    Or,
}

impl fmt::Display for TokenValue {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Self::Ident(n) => write!(f, "{}", n),
            Self::Integer(i) => write!(f, "{}", i),
            Self::Float(flt) => write!(f, "{}", flt),
            Self::Str(s) => write!(f, "\"{}\"", s),
            Self::Bool(b) => write!(f, "{}", b),
            Self::Unit => write!(f, "()"),
            Self::Operator(op) => write!(f, "{}", op),
            Self::CompareOperator(op) => write!(f, "{}", op),
            Self::LogicalOperator(op) => write!(f, "{}", op),
            Self::Output => write!(f, "output"),
            Self::Input => write!(f, "input"),
            Self::If => write!(f, "if"),
            Self::Else => write!(f, "else"),
            Self::Let => write!(f, "let"),
            Self::Assign => write!(f, ":="),
            Self::For => write!(f, "for"),
            Self::Func => write!(f, "func"),
            Self::Return => write!(f, "return"),
            Self::Arrow => write!(f, "->"),
            Self::LeftParen => write!(f, "("),
            Self::RightParen => write!(f, ")"),
            Self::SemiColon => write!(f, ";"),
            Self::Comma => write!(f, ","),
            Self::LeftBrace => write!(f, "{{"),
            Self::RightBrace => write!(f, "}}"),
            Self::At => write!(f, "@"),
            Self::Dot => write!(f, "."),
            Self::DotDot => write!(f, ".."),
            Self::Colon => write!(f, ":"),
            Self::Comment(c) => write!(f, "# {}", c),
            Self::Eof => write!(f, "EOF"),
        }
    }
}

impl Op {
    // Convenience for deciding on classes of operators, mainly for determining precedence.
    pub fn is_mul_op(&self) -> bool {
        matches!(*self, Self::Mul) || matches!(*self, Self::Div)
    }

    pub fn is_add_op(&self) -> bool {
        matches!(*self, Self::Add) || matches!(*self, Self::Sub)
    }
}

impl fmt::Display for Op {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Self::Add => write!(f, "+"),
            Self::Sub => write!(f, "-"),
            Self::Div => write!(f, "/"),
            Self::Mul => write!(f, "*"),
        }
    }
}

impl fmt::Display for CompareOp {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Self::Lt => write!(f, "<"),
            Self::Gt => write!(f, ">"),
            Self::Eq => write!(f, "="),
            Self::Ne => write!(f, "<>"),
            Self::Lte => write!(f, "<="),
            Self::Gte => write!(f, ">="),
        }
    }
}
impl fmt::Display for LogicalOp {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Self::And => write!(f, "and"),
            Self::Or => write!(f, "or"),
        }
    }
}

impl Token {
    pub fn value(&self) -> &TokenValue {
        &self.0
    }

    pub fn location(&self) -> &TokenLocation {
        &self.1
    }

    pub fn same_type(&self, t: &TokenValue) -> bool {
        // Only compare varients, not content of enums
        std::mem::discriminant(self.value()) == std::mem::discriminant(t)
    }

    pub fn is_mul_op(&self) -> bool {
        match self.value() {
            TokenValue::Operator(op) => op.is_mul_op(),
            _ => false,
        }
    }

    pub fn is_add_op(&self) -> bool {
        match self.value() {
            TokenValue::Operator(op) => op.is_add_op(),
            _ => false,
        }
    }
}
