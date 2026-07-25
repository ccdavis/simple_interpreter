//! Scoped symbol table: names to frame slots.

use super::expression::Slot;
use super::types::LangType;
use std::collections::HashMap;

#[derive(Clone, Debug)]
pub struct Symbol {
    /// The slot the variable lives in.
    pub slot: Slot,
    pub symbol_type: LangType,
}

#[derive(Clone, Debug)]
struct Scope {
    names: HashMap<String, Symbol>,
    /// A function boundary. Name resolution stops here, so a function body can only see
    /// its own parameters and locals -- never a caller's frame or a top-level variable.
    barrier: bool,
}

/// Maps names to slots, with lexical scoping.
///
/// Previously this mapped a name to the address of its `let` instruction, which meant a
/// variable *was* its declaration site. That works only as long as there is exactly one
/// activation of everything, so it had to change before functions could work.
#[derive(Clone, Debug)]
pub struct SymbolTable {
    scopes: Vec<Scope>,
}

impl Default for SymbolTable {
    fn default() -> Self {
        SymbolTable {
            scopes: vec![Scope {
                names: HashMap::new(),
                barrier: true,
            }],
        }
    }
}

impl SymbolTable {
    /// Number of open scopes; the global scope counts as one.
    pub fn depth(&self) -> usize {
        self.scopes.len()
    }

    pub fn enter_scope(&mut self) {
        self.scopes.push(Scope {
            names: HashMap::new(),
            barrier: false,
        });
    }

    /// Open a scope that name resolution will not look past.
    pub fn enter_function_scope(&mut self) {
        self.scopes.push(Scope {
            names: HashMap::new(),
            barrier: true,
        });
    }

    pub fn exit_scope(&mut self) {
        self.scopes.pop();
        debug_assert!(!self.scopes.is_empty(), "popped the global scope");
    }

    pub fn define(&mut self, name: &str, slot: Slot, symbol_type: LangType) {
        let scope = self
            .scopes
            .last_mut()
            .expect("Internal compiler error: no open scope");
        scope
            .names
            .insert(name.to_string(), Symbol { slot, symbol_type });
    }

    /// Look outward through enclosing scopes, stopping at the first function boundary.
    pub fn lookup(&self, name: &str) -> Option<&Symbol> {
        for scope in self.scopes.iter().rev() {
            if let Some(symbol) = scope.names.get(name) {
                return Some(symbol);
            }
            if scope.barrier {
                return None;
            }
        }
        None
    }
}
