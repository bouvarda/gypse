//!
//! Semantic check: verify the types of the whole program before the code generation
//!
//! Any is both the parent of all types and an escape hatch: a value of type Any can be used where
//! another type is expected without any check, because there are no generics (ex: array.get(0)).
//!
//! After an error the type of the expression is unknown, and an unknown type is accepted everywhere
//! to avoid reporting other errors that are only consequences of the first one.
//!
use crate::ast::{Block, Class, Expr, MatchCase, MatchPattern, Method, Op, Program, Statement};
use crate::diagnostics::{CompileError, Diagnostic, Location, Pos};
use crate::stdlib::read_source;
use crate::types::{
    ANY_TYPE, BOOL_TYPE, CTOR_NAME, FLOAT_TYPE, INT_TYPE, MAIN_CLASS, NULL_TYPE, PRIMITIVE_TYPES,
    STRING_TYPE, UNIT_TYPE, UNKNOWN_TYPE,
};
use common::find_syscall;
use std::collections::{HashMap, HashSet};

pub fn check_program(program: &Program) -> Result<(), CompileError> {
    let Some(first_class) = program.classes.first() else {
        return Err(CompileError::from(Diagnostic {
            message: String::from("the program is empty"),
            location: None,
        }));
    };
    let mut checker = TypeChecker {
        program,
        class: first_class,
        pos: Pos::default(),
        scopes: vec![],
        diagnostics: vec![],
    };
    checker.check_hierarchy();
    // the other checks rely on a valid class hierarchy
    if checker.diagnostics.is_empty() {
        for class in &program.classes {
            checker.check_class(class);
        }
    }
    checker.into_result()
}

struct TypeChecker<'a> {
    program: &'a Program,
    class: &'a Class, // current class
    pos: Pos,         // fallback for the expressions without position
    scopes: Vec<HashMap<String, String>>,
    diagnostics: Vec<Diagnostic>,
}

fn is_primitive(t: &str) -> bool {
    PRIMITIVE_TYPES.contains(&t)
}

fn is_number(t: &str) -> bool {
    t == INT_TYPE || t == FLOAT_TYPE
}

fn plural(count: usize, word: &str) -> String {
    format!("{count} {word}{}", if count == 1 { "" } else { "s" })
}

impl<'a> TypeChecker<'a> {
    fn error(&mut self, pos: Pos, message: String) {
        let source = read_source(&self.class.file).unwrap_or_default();
        let diagnostic = Diagnostic {
            message,
            location: Some(Location::new(&self.class.file, &source, pos)),
        };
        // generated code can repeat the same error (ex: constructor arguments)
        if !self.diagnostics.contains(&diagnostic) {
            self.diagnostics.push(diagnostic);
        }
    }

    fn into_result(self) -> Result<(), CompileError> {
        let mut diagnostics = self.diagnostics;
        if diagnostics.is_empty() {
            return Ok(());
        }
        // source order, starting with the main file
        diagnostics.sort_by_key(|d| {
            d.location.as_ref().map(|l| {
                let file_index = self.program.classes.iter().position(|c| c.file == l.file);
                (file_index, l.line, l.column)
            })
        });
        Err(CompileError { diagnostics })
    }

    //
    // Declarations
    //

    fn check_hierarchy(&mut self) {
        let mut names: HashSet<&str> = HashSet::new();
        for class in &self.program.classes {
            self.class = class;
            let name = class.class_type.as_str();
            if is_primitive(name) || name == UNIT_TYPE || name == NULL_TYPE {
                self.error(class.pos, format!("'{name}' is a reserved type name"));
            } else if !names.insert(name) {
                self.error(class.pos, format!("class '{name}' is already defined"));
            }
            self.check_parent(class);
        }

        match self.program.get_class(MAIN_CLASS) {
            Some(main) if !main.ctor_args.is_empty() => {
                self.class = main;
                let message = format!("class '{MAIN_CLASS}' cannot have arguments");
                self.error(main.pos, message);
            }
            Some(_) => {}
            None => self.diagnostics.push(Diagnostic {
                message: format!("the program has no '{MAIN_CLASS}' class"),
                location: None,
            }),
        }
    }

    fn check_parent(&mut self, class: &Class) {
        let name = &class.class_type;
        let mut parent_name = &class.extends;
        let mut visited: HashSet<&String> = HashSet::from([name]);
        while let Some(parent) = parent_name {
            if is_primitive(parent) || parent == STRING_TYPE {
                return self.error(class.pos, format!("cannot extend type '{parent}'"));
            }
            let Some(parent_class) = self.program.get_class(parent) else {
                // reported only once, by the class that declares it
                if Some(parent) == class.extends.as_ref() {
                    self.error(class.pos, format!("cannot find parent class '{parent}'"));
                }
                return;
            };
            if !visited.insert(parent) {
                return self.error(class.pos, format!("class '{name}' extends itself"));
            }
            parent_name = &parent_class.extends;
        }
    }

    fn check_class(&mut self, class: &'a Class) {
        self.class = class;
        self.pos = class.pos;
        let parent = class
            .extends
            .as_ref()
            .and_then(|name| self.program.get_class(name));

        let mut field_names: HashSet<&str> = HashSet::new();
        for field in &class.fields {
            let (name, field_type) = (&field.name, &field.field_type);
            if !field_names.insert(name) {
                self.error(field.pos, format!("field '{name}' is already declared"));
            }
            self.check_declared_type(field_type, field.pos);
            let inherited = parent.and_then(|p| p.find_field(name, self.program));
            if let Some(inherited) = inherited.filter(|i| i.field_type != *field_type) {
                let message = format!(
                    "field '{name}' is inherited with type '{}', it cannot be declared again with type '{field_type}'",
                    inherited.field_type
                );
                self.error(field.pos, message);
            }
        }

        let mut method_names: HashSet<&str> = HashSet::new();
        for method in &class.methods {
            if !method_names.insert(&method.name) {
                let message = format!("method '{}' is already defined", method.name);
                self.error(method.pos, message);
            }
            self.check_override(method, parent);
            self.check_method(method);
        }
    }

    // a method called through its parent class must accept the same arguments
    fn check_override(&mut self, method: &Method, parent: Option<&'a Class>) {
        let mut ancestor = parent;
        while let Some(class) = ancestor {
            let virtual_method = class
                .methods
                .iter()
                .find(|m| m.is_virtual && m.name == method.name);
            if let Some(base) = virtual_method {
                let same_args = base.args.len() == method.args.len()
                    && (base.args.iter().zip(&method.args)).all(|(a, b)| a.arg_type == b.arg_type);
                let same_return = base.return_type == method.return_type
                    || (self.is_reference(&method.return_type)
                        && self.is_reference(&base.return_type)
                        && self.is_assignable(&method.return_type, &base.return_type)
                        && method.return_type != ANY_TYPE);
                if !same_args || !same_return {
                    let message = format!(
                        "method '{}' must have the same argument and return types as the virtual method of class '{}'",
                        method.name, class.class_type
                    );
                    self.error(method.pos, message);
                }
                return;
            }
            ancestor = class
                .extends
                .as_ref()
                .and_then(|name| self.program.get_class(name));
        }
    }

    fn check_method(&mut self, method: &'a Method) {
        self.pos = method.pos;
        self.scopes = vec![HashMap::new()];
        // the constructor is generated, its arguments are already checked as fields
        let is_ctor = method.name == CTOR_NAME;
        for arg in &method.args {
            if !is_ctor {
                self.check_declared_type(&arg.arg_type, method.pos);
            }
            if !self.declare_var(&arg.name, &arg.arg_type) && !is_ctor {
                let message = format!("argument '{}' is already declared", arg.name);
                self.error(method.pos, message);
            }
        }
        if method.return_type != UNIT_TYPE {
            self.check_declared_type(&method.return_type, method.pos);
        }

        if let Expr::Syscall(name) = &method.body {
            if find_syscall(name).is_none() {
                self.error(method.pos, format!("unknown system call '{name}'"));
            }
            return;
        }
        let body_type = self.check_expr(&method.body);
        if method.return_type == UNIT_TYPE {
            return; // the value of the body is ignored
        }
        let description = format!("return value of method '{}'", method.name);
        if body_type == UNIT_TYPE {
            let hint = match &method.body {
                Expr::BlockRef(Block { stmts, return_expr })
                    if **return_expr == Expr::Unit
                        && matches!(stmts.last(), Some(Statement::ExprStmt(_))) =>
                {
                    " (the last expression must not be followed by ';')"
                }
                _ => "",
            };
            let return_type = &method.return_type;
            self.error(
                method.pos,
                format!("{description}: expected '{return_type}', found no value{hint}"),
            );
        } else {
            self.expect_type(&method.body, &body_type, &method.return_type, &description);
        }
    }

    //
    // Types
    //

    fn is_known(&self, t: &str) -> bool {
        is_primitive(t) || self.program.get_class(t).is_some()
    }

    // type of a declaration, its error is already reported if it does not exist
    fn declared_type(&self, t: &str) -> String {
        if self.is_known(t) {
            t.to_string()
        } else {
            UNKNOWN_TYPE.to_string()
        }
    }

    fn check_declared_type(&mut self, t: &str, pos: Pos) {
        if t == UNIT_TYPE {
            self.error(pos, format!("type '{t}' can only be returned by a method"));
        } else if !self.is_known(t) {
            self.error(
                pos,
                format!("cannot find type '{t}' (is an import missing?)"),
            );
        }
    }

    fn is_reference(&self, t: &str) -> bool {
        self.program.get_class(t).is_some()
    }

    fn is_subclass(&self, child: &str, parent: &str) -> bool {
        self.program
            .get_class(child)
            .is_some_and(|c| c.is_subclass_of(parent, self.program))
    }

    fn is_assignable(&self, from: &str, to: &str) -> bool {
        match (from, to) {
            (UNKNOWN_TYPE, _) | (_, UNKNOWN_TYPE) => true,
            (UNIT_TYPE, _) | (_, UNIT_TYPE) => false,
            (ANY_TYPE, _) | (_, ANY_TYPE) => true,
            (INT_TYPE, FLOAT_TYPE) => true,
            (NULL_TYPE, _) => !is_primitive(to),
            _ => from == to || self.is_subclass(from, to),
        }
    }

    fn expect_type(&mut self, expr: &Expr, found: &str, expected: &str, description: &str) {
        let expected = self.declared_type(expected);
        if self.is_assignable(found, &expected) {
            return;
        }
        let hint = if self.is_subclass(&expected, found) {
            format!(" (use 'match' to convert a '{found}' to a '{expected}')")
        } else {
            String::new()
        };
        self.error(
            expr.pos().unwrap_or(self.pos),
            format!("{description}: expected '{expected}', found '{found}'{hint}"),
        );
    }

    //
    // Scopes
    //

    fn declare_var(&mut self, name: &str, var_type: &str) -> bool {
        let var_type = self.declared_type(var_type);
        let scope = self.scopes.last_mut().unwrap();
        scope.insert(name.to_string(), var_type).is_none()
    }

    fn lookup_var(&self, name: &str) -> Option<String> {
        let local = self.scopes.iter().rev().find_map(|s| s.get(name)).cloned();
        local.or_else(|| {
            let field = self.class.find_field(name, self.program)?;
            Some(self.declared_type(&field.field_type))
        })
    }

    //
    // Expressions
    //

    // check an expression that must have a value
    fn check_value(&mut self, expr: &'a Expr) -> String {
        let t = self.check_expr(expr);
        if t == UNIT_TYPE {
            let pos = expr.pos().unwrap_or(self.pos);
            self.error(pos, String::from("a value is expected here"));
            return UNKNOWN_TYPE.to_string();
        }
        t
    }

    fn check_condition(&mut self, expr: &'a Expr) {
        let t = self.check_value(expr);
        self.expect_type(expr, &t, BOOL_TYPE, "condition");
    }

    fn check_block(&mut self, block: &'a Block) -> String {
        self.scopes.push(HashMap::new());
        for stmt in &block.stmts {
            match stmt {
                Statement::VarDeclStmt(name, var_type, expr, pos) => {
                    let previous_pos = std::mem::replace(&mut self.pos, *pos);
                    self.check_declared_type(var_type, *pos);
                    let t = self.check_value(expr);
                    self.expect_type(expr, &t, var_type, &format!("variable '{name}'"));
                    if !self.declare_var(name, var_type) {
                        let message =
                            format!("variable '{name}' is already declared in this block");
                        self.error(*pos, message);
                    }
                    self.pos = previous_pos;
                }
                Statement::ExprStmt(expr) => {
                    self.check_expr(expr);
                }
            }
        }
        let result = self.check_expr(&block.return_expr);
        self.scopes.pop();
        result
    }

    fn check_expr(&mut self, expr: &'a Expr) -> String {
        let pos = expr.pos().unwrap_or(self.pos);
        let previous_pos = std::mem::replace(&mut self.pos, pos);
        let result = match expr {
            Expr::True | Expr::False => BOOL_TYPE.to_string(),
            Expr::Unit => UNIT_TYPE.to_string(),
            Expr::Null => NULL_TYPE.to_string(),
            Expr::StringLiteral(..) => STRING_TYPE.to_string(),
            Expr::IntegerLiteral(..) => INT_TYPE.to_string(),
            Expr::FloatLiteral(..) => FLOAT_TYPE.to_string(),
            Expr::Syscall(_) => UNKNOWN_TYPE.to_string(),
            Expr::This => self.class.class_type.clone(),
            Expr::Super => self.class.super_class_name_or_this(),
            Expr::VarRef(name, _) => self.lookup_var(name).unwrap_or_else(|| {
                self.error(pos, format!("cannot find variable '{name}'"));
                UNKNOWN_TYPE.to_string()
            }),
            Expr::VarAccess(receiver, name, _) => self.check_field_access(receiver, name),
            Expr::New(class_type, args, _) => self.check_new(class_type, args),
            Expr::MethodCall(receiver, name, args, _) => {
                self.check_method_call(receiver, name, args)
            }
            Expr::Not(e) => {
                let t = self.check_value(e);
                self.check_operand("!", t, &[BOOL_TYPE, INT_TYPE])
            }
            Expr::Minus(e) => {
                let t = self.check_value(e);
                self.check_operand("-", t, &[INT_TYPE, FLOAT_TYPE])
            }
            Expr::If(cond, then_expr) => {
                self.check_condition(cond);
                self.check_expr(then_expr);
                UNIT_TYPE.to_string()
            }
            Expr::IfElse(cond, then_expr, else_expr) => {
                self.check_condition(cond);
                let then_type = self.check_expr(then_expr);
                let else_type = self.check_expr(else_expr);
                self.program.common_type(&then_type, &else_type)
            }
            Expr::While(cond, body) => {
                self.check_condition(cond);
                self.check_expr(body);
                UNIT_TYPE.to_string()
            }
            Expr::BlockRef(block) => self.check_block(block),
            Expr::BinaryOp(left, Op::Assign, right, _) => self.check_assign(left, right),
            Expr::BinaryOp(left, op, right, _) => self.check_binary_operator(left, op, right),
            Expr::Match(value, cases, _) => self.check_match(value, cases),
        };
        self.pos = previous_pos;
        result
    }

    fn check_operand(&mut self, operator: &str, t: String, accepted: &[&str]) -> String {
        if t != UNKNOWN_TYPE && !accepted.contains(&t.as_str()) {
            let message = format!(
                "operator '{operator}' cannot be applied to '{t}'{}",
                hint_any(&[&t])
            );
            self.error(self.pos, message);
            return UNKNOWN_TYPE.to_string();
        }
        t
    }

    fn check_assign(&mut self, target: &'a Expr, value: &'a Expr) -> String {
        let target_type = self.check_expr(target);
        let value_type = self.check_value(value);
        let description = match target {
            Expr::VarRef(name, _) => format!("variable '{name}'"),
            Expr::VarAccess(_, name, _) => format!("field '{name}'"),
            _ => {
                let message = String::from("only a variable or a field can be assigned");
                self.error(self.pos, message);
                return UNKNOWN_TYPE.to_string();
            }
        };
        self.expect_type(value, &value_type, &target_type, &description);
        target_type
    }

    fn check_binary_operator(&mut self, left: &'a Expr, op: &Op, right: &'a Expr) -> String {
        let left_type = self.check_value(left);
        let right_type = self.check_value(right);
        let (l, r) = (left_type.as_str(), right_type.as_str());
        let both = |accepted: &[&str]| accepted.contains(&l) && accepted.contains(&r);
        let both_numbers = is_number(l) && is_number(r);

        let (is_valid, result) = if op.is_arithmetic() {
            let has_float = l == FLOAT_TYPE || r == FLOAT_TYPE;
            (both_numbers, if has_float { FLOAT_TYPE } else { INT_TYPE })
        } else if op.is_bitwise() {
            (both(&[INT_TYPE]), INT_TYPE)
        } else if *op == Op::And || *op == Op::Or {
            (both(&[BOOL_TYPE, ANY_TYPE]), BOOL_TYPE)
        } else if *op == Op::Eq || *op == Op::Ne {
            let comparable = self.is_assignable(l, r) || self.is_assignable(r, l);
            (comparable, BOOL_TYPE)
        } else {
            (both_numbers || both(&[INT_TYPE, ANY_TYPE]), BOOL_TYPE)
        };
        if l == UNKNOWN_TYPE || r == UNKNOWN_TYPE {
            // the type is still known for the comparisons
            return if result == BOOL_TYPE {
                result
            } else {
                UNKNOWN_TYPE
            }
            .to_string();
        }
        if !is_valid {
            let symbol = op.symbol();
            let message = format!(
                "operator '{symbol}' cannot be applied to '{l}' and '{r}'{}",
                hint_any(&[l, r])
            );
            self.error(self.pos, message);
            if result != BOOL_TYPE {
                return UNKNOWN_TYPE.to_string();
            }
        }
        result.to_string()
    }

    // class of a receiver, None if an error is reported (or was already)
    fn check_receiver(&mut self, receiver: &'a Expr, member: &str) -> Option<&'a Class> {
        let t = self.check_value(receiver);
        let class = self.program.get_class(&t);
        if class.is_none() && t != UNKNOWN_TYPE {
            self.error(self.pos, format!("type '{t}' has no {member}"));
        }
        class
    }

    fn check_field_access(&mut self, receiver: &'a Expr, name: &str) -> String {
        let Some(class) = self.check_receiver(receiver, &format!("field '{name}'")) else {
            return UNKNOWN_TYPE.to_string();
        };
        match class.find_field(name, self.program) {
            Some(field) => self.declared_type(&field.field_type),
            None => {
                let class_type = &class.class_type;
                let message = format!(
                    "class '{class_type}' has no field '{name}'{}",
                    hint_any(&[class_type])
                );
                self.error(self.pos, message);
                UNKNOWN_TYPE.to_string()
            }
        }
    }

    fn check_new(&mut self, class_type: &str, args: &'a [Expr]) -> String {
        let ctor = self
            .program
            .get_class(class_type)
            .filter(|_| class_type != STRING_TYPE && class_type != MAIN_CLASS)
            .and_then(|c| c.methods.iter().find(|m| m.name == CTOR_NAME));
        match ctor {
            Some(ctor) => {
                self.check_args(&format!("constructor of '{class_type}'"), ctor, args);
                class_type.to_string()
            }
            None => {
                self.check_all_values(args);
                let message = if self.is_known(class_type) {
                    format!("type '{class_type}' cannot be instantiated")
                } else {
                    format!("cannot find class '{class_type}' (is an import missing?)")
                };
                self.error(self.pos, message);
                UNKNOWN_TYPE.to_string()
            }
        }
    }

    fn check_method_call(&mut self, receiver: &'a Expr, name: &str, args: &'a [Expr]) -> String {
        let Some(class) = self.check_receiver(receiver, &format!("method '{name}'")) else {
            self.check_all_values(args);
            return UNKNOWN_TYPE.to_string();
        };
        let class_type = &class.class_type;
        let Some((owner, method)) = class.lookup_method(name, self.program) else {
            self.check_all_values(args);
            let message = format!(
                "class '{class_type}' has no method '{name}'{}",
                hint_any(&[class_type])
            );
            self.error(self.pos, message);
            return UNKNOWN_TYPE.to_string();
        };
        if method.is_private && owner.class_type != self.class.class_type {
            let message = format!("method '{name}' is private in class '{}'", owner.class_type);
            self.error(self.pos, message);
        }
        let description = if name == CTOR_NAME {
            format!("constructor of '{class_type}'")
        } else {
            format!("method '{name}'")
        };
        self.check_args(&description, method, args);
        if method.return_type == UNIT_TYPE {
            UNIT_TYPE.to_string()
        } else {
            self.declared_type(&method.return_type)
        }
    }

    fn check_all_values(&mut self, args: &'a [Expr]) {
        for arg in args {
            self.check_value(arg);
        }
    }

    fn check_args(&mut self, description: &str, method: &Method, args: &'a [Expr]) {
        if method.args.len() != args.len() {
            let expected = plural(method.args.len(), "argument");
            let message = format!("{description} expects {expected}, found {}", args.len());
            self.error(self.pos, message);
            return self.check_all_values(args);
        }
        for (arg, expected) in args.iter().zip(&method.args) {
            let t = self.check_value(arg);
            // the constructor arguments are generated from the fields with an underscore prefix
            let arg_name = match expected.name.strip_prefix('_') {
                Some(field_name) if method.name == CTOR_NAME => field_name,
                _ => &expected.name,
            };
            let arg_description = format!("argument '{arg_name}' of {description}");
            self.expect_type(arg, &t, &expected.arg_type, &arg_description);
        }
    }

    fn check_match(&mut self, value: &'a Expr, cases: &'a [MatchCase]) -> String {
        let value_type = self.check_value(value);
        if is_primitive(&value_type) || value_type == STRING_TYPE {
            let message = format!("cannot use 'match' on a value of type '{value_type}'");
            self.error(self.pos, message);
        }
        if cases.is_empty() {
            self.error(
                self.pos,
                String::from("'match' must have at least one case"),
            );
        }

        let mut result: Option<String> = None;
        for case in cases {
            self.scopes.push(HashMap::new());
            if let MatchPattern::TypePattern(name, case_type) = &case.pattern {
                self.check_case_type(case_type, &value_type, case.pos);
                self.declare_var(name, case_type);
            }
            let case_type = self.check_block(&case.block);
            self.scopes.pop();
            result = Some(match result {
                Some(previous) => self.program.common_type(&previous, &case_type),
                None => case_type,
            });
        }
        result.unwrap_or(UNKNOWN_TYPE.to_string())
    }

    fn check_case_type(&mut self, case_type: &str, value_type: &str, pos: Pos) {
        if is_primitive(case_type) || case_type == STRING_TYPE {
            // these values do not hold their type at runtime
            self.error(pos, format!("cannot match on type '{case_type}'"));
            return;
        }
        self.check_declared_type(case_type, pos);
        if self.is_reference(case_type)
            && self.is_reference(value_type)
            && !self.is_subclass(case_type, value_type)
            && !self.is_subclass(value_type, case_type)
        {
            let message = format!("a '{value_type}' can never match type '{case_type}'");
            self.error(pos, message);
        }
    }
}

// explain how to use a value of type Any
fn hint_any(types: &[&str]) -> &'static str {
    if types.contains(&ANY_TYPE) {
        " (assign the 'Any' value to a variable with the right type first)"
    } else {
        ""
    }
}
