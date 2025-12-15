use super::expression::{Expr, ExprRef, ExpressionPool};
use super::types::LangType;
use std::collections::HashMap;
use std::time::Instant;
use super::token::{CompareOp, LogicalOp, Op};

use std::fmt;

const DEBUG: bool = false;

#[derive(Clone, Debug)]
pub enum Value {
    Int(i64),
    Flt(f64),
    Str(String),
    Bool(bool),
    Function(FunctionValue),
    None,
}

#[derive(Clone, Debug)]
pub struct FunctionValue {
    pub name: String,
    pub params: Vec<super::expression::FunctionParam>,
    pub entry: ExprRef,
    pub end: ExprRef,
    pub return_type: LangType,
}

impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Self::Int(i) => write!(f, "{}", i),
            Self::Flt(n) => write!(f, "{}", n),
            Self::Str(s) => write!(f, "{}", &s),
            Self::None => write!(f, "None"),
            Self::Function(func) => write!(f, "<function {}>", func.name),
            Self::Bool(b) => match *b {
                true => write!(f, "True"),
                false => write!(f, "False"),
            }, // bool
        } // match types
    } // fmt()
} // display

impl Value {
    #[inline(always)]
    pub fn add(&self, rhs: &Value) -> Value {
        match (self, rhs) {
            (Value::Int(i), Value::Int(j)) => Value::Int(i.wrapping_add(*j)),
            (Value::Flt(i), Value::Int(j)) => Value::Flt(*i + (*j as f64)),
            (Value::Int(i), Value::Flt(j)) => Value::Flt(*i as f64 + *j),
            (Value::Flt(i), Value::Flt(j)) => Value::Flt(*i + *j),
            (Value::Str(ref s), Value::Str(ref t)) => {
                let mut out = String::with_capacity(s.len() + t.len());
                out.push_str(s);
                out.push_str(t);
                Value::Str(out)
            }
            _ => panic!("Invalid operands for '+'"),
        }
    }

    #[inline(always)]
    pub fn sub(&self, rhs: &Value) -> Value {
        match (self, rhs) {
            (Value::Int(i), Value::Int(j)) => Value::Int(i.wrapping_sub(*j)),
            (Value::Flt(i), Value::Int(j)) => Value::Flt(*i - *j as f64),
            (Value::Int(i), Value::Flt(j)) => Value::Flt(*i as f64 - *j),
            (Value::Flt(i), Value::Flt(j)) => Value::Flt(*i - *j),
            _ => panic!("Invalid operands for '+'"),
        }
    }
    #[inline(always)]
    pub fn div(&self, rhs: &Value) -> Value {
        match (self, rhs) {
            (Value::Int(i), Value::Int(j)) => Value::Int(i.wrapping_div(*j)),
            (Value::Flt(i), Value::Int(j)) => Value::Flt(*i / *j as f64),
            (Value::Int(i), Value::Flt(j)) => Value::Flt(*i as f64 / *j),
            (Value::Flt(i), Value::Flt(j)) => Value::Flt(*i / *j),
            _ => panic!("Invalid operands for '+'"),
        }
    }

    #[inline(always)]
    pub fn mul(&self, rhs: &Value) -> Value {
        match (self, rhs) {
            (Value::Int(i), Value::Int(j)) => Value::Int(i.wrapping_mul(*j)),
            (Value::Flt(i), Value::Int(j)) => Value::Flt(*i * *j as f64),
            (Value::Int(i), Value::Flt(j)) => Value::Flt(*i as f64 * j),
            (Value::Flt(i), Value::Flt(j)) => Value::Flt(*i * j),
            _ => panic!("Invalid operands for '+'"),
        }
    }
    #[inline(always)]
    pub fn less_than(&self, rhs: &Value) -> Value {
        match (self, rhs) {
            (Value::Int(i), Value::Int(j)) => Value::Bool(*i < *j),
            (Value::Flt(i), Value::Int(j)) => Value::Bool(*i < *j as f64),
            (Value::Int(i), Value::Flt(j)) => Value::Bool(*j > *i as f64),
            (Value::Flt(i), Value::Flt(j)) => Value::Bool(*i < *j),
            _ => panic!("Invalid operands for '<': {}, {}", &self, &rhs),
        }
    }

    #[inline(always)]
    pub fn equal(&self, rhs: &Value) -> Value {
        match (self, rhs) {
            (Value::Int(i), Value::Int(j)) => Value::Bool(*i == *j),
            (Value::Flt(i), Value::Int(j)) => Value::Bool(*i == *j as f64),
            (Value::Int(i), Value::Flt(j)) => Value::Bool(*j == *i as f64),
            (Value::Flt(i), Value::Flt(j)) => Value::Bool(*i == *j),
            _ => panic!("Invalid operands for '<'"),
        }
    }

    #[inline(always)]
    pub fn not_equal(&self, rhs: &Value) -> Value {
        match (self, rhs) {
            (Value::Int(i), Value::Int(j)) => Value::Bool(*i != *j),
            (Value::Flt(i), Value::Int(j)) => Value::Bool(*i != *j as f64),
            (Value::Int(i), Value::Flt(j)) => Value::Bool(*j != *i as f64),
            (Value::Flt(i), Value::Flt(j)) => Value::Bool(*i != *j),
            _ => panic!("Invalid operands for '<'"),
        }
    }

    #[inline(always)]
    pub fn greater_than(&self, rhs: &Value) -> Value {
        match (self, rhs) {
            (Value::Int(i), Value::Int(j)) => Value::Bool(*i > *j),
            (Value::Flt(i), Value::Int(j)) => Value::Bool(*i > *j as f64),
            (Value::Int(i), Value::Flt(j)) => Value::Bool(*j < *i as f64),
            (Value::Flt(i), Value::Flt(j)) => Value::Bool(*i > *j),
            _ => panic!("Invalid operands for '<'"),
        }
    }

    #[inline(always)]
    pub fn greater_than_equal(&self, rhs: &Value) -> Value {
        match (self, rhs) {
            (Value::Int(i), Value::Int(j)) => Value::Bool(*i >= *j),
            (Value::Flt(i), Value::Int(j)) => Value::Bool(*i >= *j as f64),
            (Value::Int(i), Value::Flt(j)) => Value::Bool(*j <= *i as f64),
            (Value::Flt(i), Value::Flt(j)) => Value::Bool(*i >= *j),
            _ => panic!("Invalid operands for '<'"),
        }
    }

    #[inline(always)]
    pub fn less_than_equal(&self, rhs: &Value) -> Value {
        match (self, rhs) {
            (Value::Int(i), Value::Int(j)) => Value::Bool(*i <= *j),
            (Value::Flt(i), Value::Int(j)) => Value::Bool(*i <= *j as f64),
            (Value::Int(i), Value::Flt(j)) => Value::Bool(*j >= *i as f64),
            (Value::Flt(i), Value::Flt(j)) => Value::Bool(*i <= *j),
            _ => panic!("Invalid operands for '<'"),
        }
    }
}

pub fn run(pool: &ExpressionPool, _root: ExprRef) -> Value {
    #[derive(Clone)]
    struct Frame {
        ip: usize,
        values: Vec<Value>,
        return_ip: Option<usize>,
        return_slot: Option<usize>,
    }

    fn build_tables(pool: &ExpressionPool) -> (Vec<Value>, Vec<Option<FunctionValue>>) {
        let mut template = vec![Value::None; pool.size()];
        let mut functions: Vec<Option<FunctionValue>> = vec![None; pool.size()];
        for (i, expr) in pool.exprs.iter().enumerate() {
            match expr {
                Expr::LiteralInt(v) => template[i] = Value::Int(*v),
                Expr::LiteralFloat(v) => template[i] = Value::Flt(*v),
                Expr::LiteralString(v) => template[i] = Value::Str(v.clone()),
                Expr::LiteralBool(v) => template[i] = Value::Bool(*v),
                Expr::Function {
                    name,
                    params,
                    entry,
                    end,
                    return_type,
                } => {
                    let f = FunctionValue {
                        name: name.clone(),
                        params: params.clone(),
                        entry: *entry,
                        end: *end,
                        return_type: return_type.clone(),
                    };
                    template[i] = Value::Function(f.clone());
                    functions[i] = Some(f);
                }
                _ => {}
            };
        }
        (template, functions)
    }

    fn alloc_values(template: &[Value], free: &mut Vec<Vec<Value>>) -> Vec<Value> {
        if let Some(mut v) = free.pop() {
            v.clone_from_slice(template);
            v
        } else {
            template.to_vec()
        }
    }

    fn release_values(values: Vec<Value>, free: &mut Vec<Vec<Value>>) {
        free.push(values);
    }

    let (value_template, function_table) = build_tables(pool);
    let profile_enabled = std::env::var_os("PROFILE_RUN").is_some();
    let mut counts = [0u64; 13];
    let start_time = Instant::now();
    let mut free_values: Vec<Vec<Value>> = Vec::new();

    let mut frames: Vec<Frame> = vec![Frame {
        ip: 0,
        values: value_template.clone(),
        return_ip: None,
        return_slot: None,
    }];
    let mut last_value = Value::None;

    if DEBUG {
        pool.debug_dump();
    }

    while !frames.is_empty() {
        let is_root = frames.len() == 1;
        let frame = frames.last_mut().unwrap();
        if frame.ip >= pool.size() {
            if is_root {
                break;
            } else {
                let return_value = Value::None;
                let finished = frames.pop().unwrap();
                release_values(finished.values, &mut free_values);
                if let Some(caller) = frames.last_mut() {
                    if let Some(slot) = finished.return_slot {
                        caller.values[slot] = return_value;
                    }
                    if let Some(ip) = finished.return_ip {
                        caller.ip = ip;
                    }
                }
                continue;
            }
        }

        let expr = &pool.exprs[frame.ip];
        if DEBUG {
            println!("Execute {}: {:?}", frame.ip, &expr);
        }
        let mut next_ip = frame.ip + 1;

        let result = match expr {
            Expr::Unit | Expr::BlockStart | Expr::BlockEnd => {
                if profile_enabled {
                    counts[0] += 1;
                }
                Value::None
            }
            Expr::Output(value_addr) => {
                if profile_enabled {
                    counts[1] += 1;
                }
                let value = &frame.values[value_addr.0 as usize];
                println!("{}", value);
                value.clone()
            }
            Expr::Binary(op, lhs, rhs) => {
                if profile_enabled {
                    counts[2] += 1;
                }
                let lhs = &frame.values[lhs.0 as usize];
                let rhs = &frame.values[rhs.0 as usize];
                match op {
                    Op::Add => lhs.add(rhs),
                    Op::Sub => lhs.sub(rhs),
                    Op::Div => lhs.div(rhs),
                    Op::Mul => lhs.mul(rhs),
                }
            }
            Expr::Compare(op, lhs, rhs) => {
                if profile_enabled {
                    counts[3] += 1;
                }
                let lhs = &frame.values[lhs.0 as usize];
                let rhs = &frame.values[rhs.0 as usize];
                match op {
                    CompareOp::Eq => lhs.equal(rhs),
                    CompareOp::Ne => lhs.not_equal(rhs),
                    CompareOp::Lt => lhs.less_than(rhs),
                    CompareOp::Gt => lhs.greater_than(rhs),
                    CompareOp::Lte => lhs.less_than_equal(rhs),
                    CompareOp::Gte => lhs.greater_than_equal(rhs),
                }
            }
            Expr::Logical(logical_op, lhs, rhs) => {
                if profile_enabled {
                    counts[4] += 1;
                }
                let lhs_value = &frame.values[lhs.0 as usize];
                let rhs_value = &frame.values[rhs.0 as usize];
                if let (Value::Bool(l), Value::Bool(r)) = (lhs_value, rhs_value) {
                    match logical_op {
                        LogicalOp::Or => Value::Bool(*l || *r),
                        LogicalOp::And => Value::Bool(*l && *r),
                    }
                } else {
                    panic!(
                        "Logical operators require boolean operands. ip={} lhs@{}={:?} rhs@{}={:?}",
                        frame.ip,
                        lhs.0,
                        lhs_value,
                        rhs.0,
                        rhs_value
                    );
                }
            }
            Expr::LiteralInt(i) => Value::Int(*i),
            Expr::LiteralFloat(f) => Value::Flt(*f),
            Expr::LiteralString(s) => Value::Str(s.clone()),
            Expr::LiteralBool(b) => Value::Bool(*b),
            Expr::Bind { value, .. } => {
                if profile_enabled {
                    counts[5] += 1;
                }
                frame.values[value.0 as usize].clone()
            }
            Expr::Assign { target, value } => {
                if profile_enabled {
                    counts[6] += 1;
                }
                frame.values[target.0 as usize] = frame.values[value.0 as usize].clone();
                Value::None
            }
            Expr::Function {
                ..
            } => function_table[frame.ip]
                .as_ref()
                .map(|f| Value::Function(f.clone()))
                .unwrap_or(Value::None),
            Expr::Call { function, args } => {
                if profile_enabled {
                    counts[7] += 1;
                }
                let func_val = match &frame.values[function.0 as usize] {
                    Value::Function(f) => f.clone(),
                    Value::None => function_table[function.0 as usize]
                        .clone()
                        .expect("Function definition missing."),
                    other => panic!("Attempted to call non-function: {:?}", other),
                };

                let mut arg_map = HashMap::new();
                for (name, expr_ref) in args {
                    arg_map.insert(
                        name.clone(),
                        frame.values[expr_ref.0 as usize].clone(),
                    );
                }

                let mut callee_values = alloc_values(&value_template, &mut free_values);
                for param in &func_val.params {
                    if let Some(val) = arg_map.remove(&param.name) {
                        callee_values[param.binding.0 as usize] = val;
                    } else {
                        panic!("Missing argument '{}'", param.name);
                    }
                }

                let is_tail_call = matches!(
                    pool.exprs.get(frame.ip + 1),
                    Some(Expr::Return {
                        value: Some(ret_ref)
                    }) if ret_ref.0 as usize == frame.ip
                );

                if is_tail_call {
                    // Reuse current frame for the callee.
                    frame.values = callee_values;
                    frame.ip = func_val.entry.0 as usize;
                    continue;
                } else {
                    let return_ip = frame.ip + 1;
                    let return_slot = frame.ip;
                    frames.push(Frame {
                        ip: func_val.entry.0 as usize,
                        values: callee_values,
                        return_ip: Some(return_ip),
                        return_slot: Some(return_slot),
                    });
                    // Switch to callee immediately
                    continue;
                }
            }
            Expr::Return { value } => {
                if profile_enabled {
                    counts[8] += 1;
                }
                let return_value = if let Some(v) = value {
                    frame.values[v.0 as usize].clone()
                } else {
                    Value::None
                };
                let finished = frames.pop().unwrap();
                release_values(finished.values, &mut free_values);
                if let Some(caller) = frames.last_mut() {
                    if let Some(slot) = finished.return_slot {
                        caller.values[slot] = return_value.clone();
                    }
                    if let Some(ip) = finished.return_ip {
                        caller.ip = ip;
                    }
                } else {
                    return return_value;
                }
                continue;
            }
            Expr::Jump { target } => {
                if profile_enabled {
                    counts[9] += 1;
                }
                next_ip = target.0 as usize;
                Value::None
            }
            Expr::JumpIfFalse { cond, target } => match &frame.values[cond.0 as usize] {
                Value::Bool(false) => {
                    if profile_enabled {
                        counts[10] += 1;
                    }
                    next_ip = target.0 as usize;
                    Value::Bool(false)
                }
                Value::Bool(true) => Value::Bool(true),
                _ => panic!("Conditional must evaluate to bool."),
            },
        };

        frame.values[frame.ip] = result.clone();
        if is_root {
            last_value = result;
        }
        frame.ip = next_ip;
    }

    if profile_enabled {
        let elapsed = start_time.elapsed();
        println!(
            "PROFILE: elapsed_ms={} counts={{noop/block:{}, output:{}, binary:{}, compare:{}, logical:{}, bind:{}, assign:{}, call:{}, ret:{}, jump:{}, jz:{}}}",
            elapsed.as_secs_f64() * 1000.0,
            counts[0],
            counts[1],
            counts[2],
            counts[3],
            counts[4],
            counts[5],
            counts[6],
            counts[7],
            counts[8],
            counts[9],
            counts[10],
        );
    }

    last_value
}

#[cfg(test)]
mod test {
    use super::super::expression::{Expr, ExprRef, ExpressionPool};
    use super::super::interpreter::*;
    use super::super::lex::Scanner;
    use super::super::types::LangType;
    use super::super::LanguageParser;

    #[test]
    fn test_interpret_literal_output() {
        let mut pool = ExpressionPool::new();
        pool.add_with_type(Expr::LiteralInt(99), &LangType::Integer);
        pool.add_with_type(Expr::Output(ExprRef(0)), &LangType::Unit);
        assert_eq!(2, pool.size());
        let result = run(&pool, ExprRef(0));
        assert_eq!("99", &result.to_string());
    }

    #[test]
    fn test_let_and_output() {
        let code = "let a := 5; output a";
        let mut scanner = Scanner::new(code);
        let tokens = scanner.tokenize();
        let mut language_parser = LanguageParser::new(tokens);
        let ir = language_parser.parse_program().expect("parse error");
        let result = run(&ir, ExprRef(0));
        assert_eq!("5", &result.to_string());
    }

    #[test]
    fn test_if_else_branching() {
        let code = "let a := 0; if (1 = 2) { a := -1 } else { a := 1 }; output a";
        let mut scanner = Scanner::new(code);
        let tokens = scanner.tokenize();
        let mut language_parser = LanguageParser::new(tokens);
        let ir = language_parser.parse_program().expect("parse error");
        let result = run(&ir, ExprRef(0));
        assert_eq!("1", &result.to_string());
    }

    #[test]
    fn test_for_loop() {
        let code = "let a := 0; for (a < 3) { a := a + 1 }; output a";
        let mut scanner = Scanner::new(code);
        let tokens = scanner.tokenize();
        let mut language_parser = LanguageParser::new(tokens);
        let ir = language_parser.parse_program().expect("parse error");
        let result = run(&ir, ExprRef(0));
        assert_eq!("3", &result.to_string());
    }

    #[test]
    fn test_function_call() {
        let code = "func add(a: Int, b: Int) -> Int { return a + b }; let result := add(a: 2, b: 3); output result";
        let mut scanner = Scanner::new(code);
        let tokens = scanner.tokenize();
        let mut language_parser = LanguageParser::new(tokens);
        let ir = language_parser.parse_program().expect("parse error");
        let result = run(&ir, ExprRef(0));
        assert_eq!("5", &result.to_string());
    }
}
