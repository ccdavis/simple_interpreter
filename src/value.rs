//! Runtime values.
//!
//! This lives in its own module because it is shared vocabulary: the compiler builds a
//! constant pool of `Value`s and the VM loads from it, so neither side should own it.

use std::fmt;
use std::rc::Rc;

/// Errors the VM can raise that the type checker cannot rule out statically.
#[derive(Debug, Clone, PartialEq)]
pub enum RuntimeError {
    DivideByZero,
    /// The type checker is supposed to make this impossible; reaching it is a compiler bug.
    TypeMismatch(&'static str),
    CallStackOverflow,
}

impl fmt::Display for RuntimeError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Self::DivideByZero => write!(f, "Runtime error: division by zero"),
            Self::TypeMismatch(op) => write!(
                f,
                "Internal error: operands of '{}' had the wrong runtime type (the type checker should have caught this)",
                op
            ),
            Self::CallStackOverflow => write!(f, "Runtime error: call stack overflow (infinite recursion?)"),
        }
    }
}

impl std::error::Error for RuntimeError {}

pub type ValueResult = Result<Value, RuntimeError>;

/// String literals are shared rather than copied, so a `Value` clone is always cheap.
#[derive(Clone, Debug, PartialEq)]
pub enum Value {
    Int(i64),
    Flt(f64),
    Str(Rc<String>),
    Bool(bool),
    None,
}

impl Value {
    pub fn str(s: impl Into<String>) -> Self {
        Value::Str(Rc::new(s.into()))
    }

    /// Booleans are the only thing branches test, so this is on the hot path.
    #[inline(always)]
    pub fn as_bool(&self, context: &'static str) -> Result<bool, RuntimeError> {
        match self {
            Value::Bool(b) => Ok(*b),
            _ => Err(RuntimeError::TypeMismatch(context)),
        }
    }
}

impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Self::Int(i) => write!(f, "{}", i),
            Self::Flt(n) => write!(f, "{}", n),
            Self::Str(s) => write!(f, "{}", s),
            Self::None => write!(f, "None"),
            Self::Bool(b) => match *b {
                true => write!(f, "True"),
                false => write!(f, "False"),
            },
        }
    }
}

/// Typed accessors.
///
/// The compiler emits one instruction per operand type, so the VM already knows what a
/// register should hold; these just unwrap it. Each is a single well-predicted branch
/// rather than the multi-armed match on `(lhs, rhs)` that generic operators needed.
/// Reaching an `Err` here means the type checker let something through.
impl Value {
    #[inline(always)]
    pub fn as_int(&self, context: &'static str) -> Result<i64, RuntimeError> {
        match self {
            Value::Int(i) => Ok(*i),
            _ => Err(RuntimeError::TypeMismatch(context)),
        }
    }

    #[inline(always)]
    pub fn as_float(&self, context: &'static str) -> Result<f64, RuntimeError> {
        match self {
            Value::Flt(f) => Ok(*f),
            _ => Err(RuntimeError::TypeMismatch(context)),
        }
    }

    #[inline(always)]
    pub fn as_string(&self, context: &'static str) -> Result<&Rc<String>, RuntimeError> {
        match self {
            Value::Str(s) => Ok(s),
            _ => Err(RuntimeError::TypeMismatch(context)),
        }
    }

    #[inline(always)]
    pub fn concat(lhs: &Rc<String>, rhs: &Rc<String>) -> Value {
        let mut joined = String::with_capacity(lhs.len() + rhs.len());
        joined.push_str(lhs);
        joined.push_str(rhs);
        Value::Str(Rc::new(joined))
    }
}
