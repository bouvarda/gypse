//!
//! Type inference helpers
//!
use crate::ast::Expr::{BinaryOp, MethodCall, Super, This, VarAccess, VarRef};
use crate::ast::{Block, Class, Expr, MatchPattern, Op, Program, Statement};
use crate::bytecode::Operand;
use crate::scope::Scope;
use crate::types::{BOOL_TYPE, FLOAT_TYPE, INT_TYPE, NULL_TYPE, STRING_TYPE, UNIT_TYPE};

pub struct Inference<'a> {
    program: &'a Program,
    scope: &'a Scope,
}

impl Inference<'_> {
    pub fn new<'a>(program: &'a Program, scope: &'a Scope) -> Inference<'a> {
        Inference { program, scope }
    }

    fn current_class(&self) -> &Class {
        let class_name = self.scope.current_class();
        self.program.find_class(class_name.as_str())
    }

    // the returned expression may refer to the local variables of the block
    fn infer_block_type(&self, block: &Block, extra_var: Option<(&String, &String)>) -> String {
        let mut scope = self.scope.clone();
        let unknown_location = Operand::ImmediateValue(0);
        scope.push_scope();
        if let Some((name, var_type)) = extra_var {
            scope.declare_var(name, var_type, unknown_location.clone());
            scope.push_scope();
        }
        for stmt in &block.stmts {
            if let Statement::VarDeclStmt(name, var_type, _, _) = stmt {
                scope.declare_var(name, var_type, unknown_location.clone());
            }
        }
        Inference::new(self.program, &scope).infer_static_type(&block.return_expr)
    }

    pub fn infer_static_type(&self, expr: &Expr) -> String {
        match expr {
            Expr::True | Expr::False => String::from(BOOL_TYPE),
            Expr::Unit => String::from(UNIT_TYPE),
            Expr::Null => String::from(NULL_TYPE),
            This => self.scope.current_class().clone(),
            Super => self.current_class().super_class_name_or_this().clone(),
            Expr::New(class_type, _, _) => class_type.clone(),
            VarAccess(receiver, var_name, _) => {
                let receiver_type = self.infer_static_type(receiver.as_ref());
                let receiver_class = self.program.find_class(receiver_type.as_str());
                receiver_class
                    .find_field(var_name, self.program)
                    .unwrap_or_else(|| panic!("Field not found: {var_name}"))
                    .field_type
            }
            VarRef(var_name, _) => self.scope.lookup(var_name).unwrap().var_type.clone(),
            Expr::StringLiteral(_, _) => String::from(STRING_TYPE),
            Expr::IntegerLiteral(_, _) => String::from(INT_TYPE),
            Expr::FloatLiteral(_, _) => String::from(FLOAT_TYPE),
            Expr::Not(e) => self.infer_static_type(e), // logical on Bool, bitwise on Int
            Expr::Minus(e) => {
                let t = self.infer_static_type(e);
                if t == FLOAT_TYPE {
                    String::from(FLOAT_TYPE)
                } else {
                    String::from(INT_TYPE)
                }
            }
            Expr::If(_, _) => String::from(UNIT_TYPE),
            Expr::IfElse(_, then_expr, else_expr) => self.program.common_type(
                &self.infer_static_type(then_expr),
                &self.infer_static_type(else_expr),
            ),
            Expr::While(_, _) => String::from(UNIT_TYPE),
            Expr::BlockRef(block) => self.infer_block_type(block, None),
            BinaryOp(left, Op::Assign, _, _) => self.infer_static_type(left),
            BinaryOp(left, op, right, _) => {
                if op.is_arithmetic() {
                    let left_type = self.infer_static_type(left);
                    let right_type = self.infer_static_type(right);
                    if left_type == FLOAT_TYPE || right_type == FLOAT_TYPE {
                        String::from(FLOAT_TYPE)
                    } else {
                        String::from(INT_TYPE)
                    }
                } else if op.is_bitwise() {
                    String::from(INT_TYPE)
                } else {
                    String::from(BOOL_TYPE)
                }
            }
            MethodCall(receiver, method_name, _, _) => {
                let receiver_type = self.infer_static_type(receiver.as_ref());
                let receiver_class = self.program.find_class(receiver_type.as_str());
                let (_, method) = receiver_class
                    .lookup_method(method_name, self.program)
                    .expect("Cannot find method");
                method.return_type.clone()
            }
            Expr::Match(_, cases, _) => {
                let case_types = cases.iter().map(|case| {
                    let pattern_var = match &case.pattern {
                        MatchPattern::TypePattern(name, class_type) => Some((name, class_type)),
                        MatchPattern::NullPattern => None,
                    };
                    self.infer_block_type(&case.block, pattern_var)
                });
                case_types
                    .reduce(|a, b| self.program.common_type(&a, &b))
                    .expect("Match without case")
            }
            Expr::Syscall(_) => String::from(INT_TYPE),
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::ast::{Class, Expr, Field, Method, Program};
    use crate::bytecode::Operand::ImmediateValue;
    use crate::diagnostics::Pos;
    use crate::inference::Inference;
    use crate::parser::Parser;
    use crate::scope::Scope;
    use std::path::PathBuf;

    #[test]
    fn test_infer_static() {
        let program = Program {
            imports: vec![],
            classes: vec![Class {
                file: PathBuf::new(),
                pos: Pos::default(),
                class_type: String::from("A"),
                ctor_args: vec![],
                extends: Some("Any".to_string()),
                extends_args: vec![],
                fields: vec![Field {
                    name: "a".to_string(),
                    field_type: String::from("String"),
                    pos: Pos::default(),
                }],
                methods: vec![Method {
                    is_virtual: false,
                    is_private: false,
                    name: "test_method".to_string(),
                    args: vec![],
                    return_type: String::from("Bool"),
                    body: Expr::True,
                    pos: Pos::default(),
                }],
                init_blocks: vec![],
            }],
        };
        let mut scope = Scope::new();
        scope.set_class("A");
        scope.push_scope();
        scope.declare_var("a", &String::from("String"), ImmediateValue(0));
        scope.push_scope();
        scope.declare_var("b", &String::from("Bool"), ImmediateValue(0));
        let inference = Inference::new(&program, &scope);

        assert_eq!(
            inference.infer_static_type(&Parser::new_from_str("42").read_expr()),
            String::from("Int")
        );
        assert_eq!(
            inference.infer_static_type(&Parser::new_from_str("a").read_expr()),
            String::from("String")
        );
        assert_eq!(
            inference.infer_static_type(&Parser::new_from_str("b").read_expr()),
            String::from("Bool")
        );
        assert_eq!(
            inference.infer_static_type(&Parser::new_from_str("if (b) 1 else 2").read_expr()),
            String::from("Int")
        );
        assert_eq!(
            inference.infer_static_type(&Parser::new_from_str("this").read_expr()),
            String::from("A")
        );
        assert_eq!(
            inference.infer_static_type(&Parser::new_from_str("super").read_expr()),
            String::from("Any")
        );
        assert_eq!(
            inference.infer_static_type(&Parser::new_from_str("this.test_method(0)").read_expr()),
            String::from("Bool")
        );
    }
}
