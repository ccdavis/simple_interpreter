//! The token stream: lookahead, matching and error recovery.
//!
//! Deliberately knows nothing about the grammar -- that lives in `compiler`. Keeping the
//! two apart is what lets the compiler read as a description of the language.

use super::compiler::CompilerError;
use super::token::{Token, TokenValue};

pub struct ParserState {
    tokens: Vec<Token>,
    current: usize,
}

impl ParserState {
    // We hope to move the tokens into the ParserState, not borrow them.
    pub fn new(tokens: Vec<Token>) -> Self {
        Self { tokens, current: 0 }
    }

    /// Does the next token have the same variant as `token`?
    ///
    /// Note that this deliberately does *not* short-circuit on EOF. An earlier version
    /// returned `true` once the token stream was exhausted, which made `consume` accept
    /// anything and `matches` match anything at the end of a file -- so a trailing `if`
    /// would speculatively enter a non-existent `else` branch.
    pub fn check(&self, token: &TokenValue) -> bool {
        self.peek().same_type(token)
    }

    /// Conditionally match the next token and consume it. Returns whether it matched.
    pub fn matches(&mut self, types: &[TokenValue]) -> bool {
        let found = types.iter().any(|t| self.check(t));
        if found {
            self.advance();
        }
        found
    }

    /// Consume the next token, or report what was expected and what was actually there.
    pub fn expect(&mut self, wanted: &TokenValue) -> Result<Token, CompilerError> {
        if self.check(wanted) {
            Ok(self.advance().clone())
        } else {
            let found = self.peek().clone();
            Err(CompilerError::Syntax(
                format!("Expected '{}' but found '{}'", wanted, found.value()),
                found.location().clone(),
            ))
        }
    }

    /// Index of the next token. Used to guarantee forward progress during error recovery.
    pub fn position(&self) -> usize {
        self.current
    }

    pub fn is_finished(&self) -> bool {
        matches!(self.peek().value(), &TokenValue::Eof)
    }

    pub fn peek(&self) -> &Token {
        self.tokens
            .get(self.current)
            .expect("Expected an EOF token before reaching the end of the token list.")
    }

    /// The most recently consumed token. Falls back to the current token at the very
    /// start of the stream so this can never index out of bounds.
    pub fn previous(&self) -> &Token {
        if self.current == 0 {
            self.peek()
        } else {
            &self.tokens[self.current - 1]
        }
    }

    pub fn advance(&mut self) -> &Token {
        if !self.is_finished() {
            self.current += 1
        }
        self.previous()
    }

    /// Error recovery: skip tokens until we are positioned at something that plausibly
    /// begins a new statement, so one syntax error doesn't cascade into a hundred.
    pub fn synchronize(&mut self) {
        while !self.is_finished() {
            // A statement separator ends the damaged statement.
            if matches!(self.peek().value(), TokenValue::SemiColon) {
                self.advance();
                return;
            }
            // These begin a statement, so stop *before* consuming them.
            if matches!(
                self.peek().value(),
                TokenValue::Let
                    | TokenValue::If
                    | TokenValue::For
                    | TokenValue::Output
                    | TokenValue::Func
                    | TokenValue::Return
                    | TokenValue::RightBrace
            ) {
                return;
            }
            self.advance();
        }
    }
}
