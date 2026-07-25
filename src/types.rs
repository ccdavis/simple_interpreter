//! The type system: small enough to fit in a single enum.

use std::fmt;

/// The types a value can have.
///
/// Small and `Copy`, so the compiler can pass types around by value while threading them
/// up through expression parsing. `Unresolved` is the placeholder for an instruction whose
/// result type nothing needs to know.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LangType {
    Integer,
    Float,
    String,
    Boolean,
    Unit,
    Unresolved,
}

impl LangType {
    /// Numbers, the types arithmetic works on.
    pub fn scalar(&self) -> bool {
        matches!(self, LangType::Integer | LangType::Float)
    }

    /// A type whose values can be compared and combined.
    fn concrete(&self) -> bool {
        matches!(
            self,
            LangType::Integer | LangType::Float | LangType::String | LangType::Boolean
        )
    }

    /// Two values may be compared only if they are the same type. There is no implicit
    /// promotion, so comparing an integer with a float needs an explicit `Flt(..)`.
    pub fn comparable(lhs: Self, rhs: Self) -> bool {
        lhs == rhs && lhs.concrete()
    }

    /// The type of `lhs op rhs`.
    ///
    /// Operands must already be the same type: an integer never silently becomes a float.
    /// Mixing them is a type error the programmer resolves with `Flt(..)` or `Int(..)`,
    /// which is what lets the instruction set be type-specialised without the compiler
    /// quietly inserting conversions the source does not show.
    ///
    /// Returns None for a combination the language has no rule for; the caller turns that
    /// into a located type error rather than a panic.
    pub fn type_of_expression_parts(lhs: Self, rhs: Self) -> Option<Self> {
        (lhs == rhs && lhs.concrete()).then_some(lhs)
    }

    /// Resolve a type annotation such as the `Int` in `func f(n: Int) -> Int`.
    ///
    /// The same names are the conversion functions: `Flt(1)`, `Int(2.5)`.
    pub fn from_name(name: &str) -> Option<Self> {
        match name {
            "Int" | "Integer" => Some(LangType::Integer),
            "Flt" | "Float" => Some(LangType::Float),
            "Str" | "String" => Some(LangType::String),
            "Bool" | "Boolean" => Some(LangType::Boolean),
            "Unit" => Some(LangType::Unit),
            _ => None,
        }
    }
}

impl fmt::Display for LangType {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let name = match self {
            Self::Integer => "integer",
            Self::Float => "float",
            Self::Boolean => "boolean",
            Self::String => "string",
            Self::Unit => "unit",
            Self::Unresolved => "UNRESOLVED",
        };
        write!(f, "{}", name)
    }
}
