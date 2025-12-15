use super::expression::ExprRef;
use std::collections::HashMap;

#[derive(Clone, Debug)]
pub struct SymbolTable(Vec<HashMap<String, ExprRef>>);
const SYM_DEBUG: bool = false;

impl SymbolTable {
    pub fn new() -> Self {
        SymbolTable(vec![HashMap::new()])
    }

    pub fn resolve(&self, name: &str) -> Option<ExprRef> {
        for frame in self.0.iter().rev() {
            if let Some(v) = frame.get(name) {
                return Some(*v);
            }
        }
        None
    }

    pub fn bind(&mut self, name: &str, value: ExprRef) {
        if let Some(frame) = self.0.last_mut() {
            if SYM_DEBUG {
                println!("Symbol '{}' assigned '{:?}'", name, value);
            }
            frame.insert(name.to_string(), value);
        } else {
            panic!("No scope available to bind '{}'", name);
        }
    }

    pub fn push_scope(&mut self) {
        self.0.push(HashMap::new());
    }

    pub fn pop_scope(&mut self) {
        self.0.pop();
    }
}
