//!
//! Abstract Syntax Tree type definitions and helpers
//!
use crate::ast::Expr::{BinaryOp, MethodCall, Super, This, VarAccess, VarRef};
use crate::ast::Op::Assign;
use crate::ast::Statement::ExprStmt;
use crate::diagnostics::Pos;
use crate::types::{
    ANY_TYPE, CTOR_NAME, FLOAT_TYPE, INT_TYPE, NULL_TYPE, PRIMITIVE_TYPES, SOURCE_FILE_EXTENSION,
    UNIT_TYPE, UNKNOWN_TYPE,
};
use common::{OBJECT_HEADER_SIZE, WORD_SIZE};

use std::fmt::Debug;
use std::path::PathBuf;

#[derive(PartialEq, Debug, Clone)]
pub struct Program {
    pub imports: Vec<Import>,
    pub classes: Vec<Class>,
}

impl Program {
    pub fn get_class(&self, name: &str) -> Option<&Class> {
        self.classes.iter().find(|c| c.class_type == name)
    }

    /// Find a class that must exist, this is verified by the type checker
    pub fn find_class(&self, name: &str) -> &Class {
        self.get_class(name)
            .unwrap_or_else(|| panic!("Class not found: {name}"))
    }

    /// Type of an expression having several possible results (ex: if-else)
    pub fn common_type(&self, a: &str, b: &str) -> String {
        let is_primitive = |t| PRIMITIVE_TYPES.contains(&t);
        let result = match (a, b) {
            _ if a == b => a,
            (UNKNOWN_TYPE, _) | (_, UNKNOWN_TYPE) => UNKNOWN_TYPE,
            (UNIT_TYPE, _) | (_, UNIT_TYPE) => UNIT_TYPE,
            (INT_TYPE, FLOAT_TYPE) | (FLOAT_TYPE, INT_TYPE) => FLOAT_TYPE,
            (NULL_TYPE, t) | (t, NULL_TYPE) if !is_primitive(t) => t,
            _ => {
                // closest common parent
                let mut ancestor = self.get_class(a);
                while let (Some(class), Some(other)) = (ancestor, self.get_class(b)) {
                    if other.is_subclass_of(&class.class_type, self) {
                        return class.class_type.clone();
                    }
                    ancestor = class.extends.as_ref().and_then(|p| self.get_class(p));
                }
                ANY_TYPE
            }
        };
        result.to_string()
    }
}

#[derive(PartialEq, Debug, Clone, Eq, Hash)]
pub struct Import {
    pub parts: Vec<String>,
    pub pos: Pos,
}

impl Import {
    pub fn new(init: &str) -> Import {
        if init.ends_with(SOURCE_FILE_EXTENSION) {
            Import {
                parts: vec![String::from(
                    init.strip_suffix(SOURCE_FILE_EXTENSION).unwrap(),
                )],
                pos: Pos::default(),
            }
        } else {
            Import {
                parts: vec![String::from(init)],
                pos: Pos::default(),
            }
        }
    }
}

#[derive(PartialEq, Debug, Clone)]
pub struct Class {
    pub file: PathBuf, // where the class is defined
    pub pos: Pos,
    pub class_type: String,
    pub ctor_args: Vec<String>,
    pub extends: Option<String>,
    pub extends_args: Vec<Expr>,
    pub fields: Vec<Field>,
    pub methods: Vec<Method>,
    pub init_blocks: Vec<Block>,
}

impl Class {
    #[allow(dead_code)] // used in tests
    pub fn empty(name: String) -> Class {
        Class {
            file: PathBuf::new(),
            pos: Pos::default(),
            class_type: name.clone(),
            ctor_args: vec![],
            extends: Some(ANY_TYPE.to_string()),
            extends_args: vec![],
            fields: vec![],
            methods: vec![Method {
                is_virtual: false,
                is_private: false,
                name: CTOR_NAME.to_string(),
                args: vec![],
                body: Expr::BlockRef(Block {
                    stmts: vec![],
                    return_expr: Box::from(This),
                }),
                return_type: name.clone(),
                pos: Pos::default(),
            }],
            init_blocks: vec![],
        }
    }

    pub fn new(
        file: PathBuf,
        pos: Pos,
        class_type: String,
        ctor_args: Vec<String>,
        extends: Option<String>,
        extends_args: Vec<Expr>,
        fields: Vec<Field>,
        methods: Vec<Method>,
        init_blocks: Vec<Block>,
    ) -> Class {
        let mut result = Class {
            file,
            pos,
            class_type,
            ctor_args,
            extends,
            extends_args,
            fields,
            methods,
            init_blocks,
        };
        if result.class_type != ANY_TYPE {
            result.methods.push(result.gen_ctor()); // TODO refactor gen_ctor
        }
        result
    }

    pub fn super_class_name_or_this(&self) -> String {
        match &self.extends {
            Some(e) => e.clone(),
            None => self.class_type.clone(),
        }
    }

    /// All the fields of an object, in memory order: the inherited fields come first, so they are
    /// at the same place as in the parent class. A field declared again shares the parent's one.
    pub fn all_fields(&self, program: &Program) -> Vec<Field> {
        let mut fields = match &self.extends {
            Some(parent) => program.find_class(parent).all_fields(program),
            None => vec![],
        };
        for field in &self.fields {
            match fields.iter_mut().find(|f| f.name == field.name) {
                Some(inherited) => *inherited = field.clone(),
                None => fields.push(field.clone()),
            }
        }
        fields
    }

    pub fn find_field(&self, name: &str, program: &Program) -> Option<Field> {
        self.all_fields(program)
            .into_iter()
            .find(|f| f.name == name)
    }

    pub fn find_field_offset(&self, name: &str, program: &Program) -> Option<i16> {
        let index = self
            .all_fields(program)
            .iter()
            .position(|f| f.name == name)?;
        Some(OBJECT_HEADER_SIZE as i16 + index as i16 * WORD_SIZE as i16)
    }

    pub fn is_subclass_of(&self, class_type: &str, program: &Program) -> bool {
        self.class_type == class_type
            || self.extends.as_ref().is_some_and(|parent| {
                program
                    .find_class(parent)
                    .is_subclass_of(class_type, program)
            })
    }

    pub fn lookup_method<'a>(
        &'a self,
        method_name: &str,
        program: &'a Program,
    ) -> Option<(&Class, &Method)> {
        for m in &self.methods {
            if m.name == method_name {
                return Some((self, m));
            }
        }
        match &self.extends {
            Some(extends) => {
                let parent = program.find_class(extends);
                parent.lookup_method(method_name, program)
            }
            None => None,
        }
    }

    fn gen_ctor(&self) -> Method {
        let mut args: Vec<MethodArg> = vec![];
        let mut stmts: Vec<Statement> = vec![];
        // call super ctor
        match &self.extends {
            Some(c) if c != ANY_TYPE => {
                let mut super_args: Vec<Expr> = vec![];
                for super_arg in &self.extends_args {
                    super_args.push(super_arg.clone());
                }
                let super_call = MethodCall(
                    Box::new(Super),
                    "__init__".to_owned(),
                    Box::new(super_args),
                    self.pos,
                );
                // the fields are not assigned yet: expose the arguments as local variables
                let mut args_as_vars: Vec<Statement> = vec![];
                if !self.extends_args.is_empty() {
                    for arg_name in &self.ctor_args {
                        let field = self.fields.iter().find(|f| f.name == *arg_name).unwrap();
                        args_as_vars.push(Statement::VarDeclStmt(
                            arg_name.clone(),
                            field.field_type.clone(),
                            VarRef(format!("_{arg_name}"), field.pos),
                            field.pos,
                        ));
                    }
                }
                stmts.push(ExprStmt(Expr::BlockRef(Block {
                    stmts: args_as_vars,
                    return_expr: Box::new(super_call),
                })));
            }
            _ => {}
        }
        // assign fields with underscore prefix to avoid name shadowing, ex: this.a = _a;  instead of this.a = a;
        for arg_name in &self.ctor_args {
            let field = self.fields.iter().find(|f| f.name == *arg_name).unwrap();

            let mut arg_name_with_prefix = String::new();
            arg_name_with_prefix.push('_');
            arg_name_with_prefix.push_str(arg_name);

            args.push(MethodArg {
                name: arg_name_with_prefix.clone(),
                arg_type: field.field_type.clone(),
            });
            // "this.a = _a;"
            stmts.push(ExprStmt(BinaryOp(
                Box::new(VarAccess(Box::new(This), arg_name.clone(), field.pos)),
                Assign,
                Box::new(VarRef(arg_name_with_prefix, field.pos)),
                field.pos,
            )));
        }
        // inject init block in the constructor
        for block in &self.init_blocks {
            for s in &block.stmts {
                stmts.push(s.clone());
            }
            let return_expr = block.return_expr.as_ref();
            if *return_expr != Expr::Unit {
                // do not retrieve Unit return
                stmts.push(ExprStmt(return_expr.clone()));
            }
        }
        Method {
            is_virtual: false,
            is_private: false,
            name: "__init__".to_owned(),
            args,
            return_type: self.class_type.clone(),
            body: Expr::BlockRef(Block {
                stmts,
                return_expr: Box::new(This),
            }),
            pos: self.pos,
        }
    }
}

#[derive(PartialEq, Debug, Clone)]
pub struct Field {
    pub name: String,
    pub field_type: String,
    pub pos: Pos,
}

#[derive(PartialEq, Debug, Clone)]
pub struct MethodArg {
    pub name: String,
    pub arg_type: String,
}

#[derive(PartialEq, Debug, Clone)]
pub struct Method {
    pub is_virtual: bool,
    pub is_private: bool,
    pub name: String,
    pub args: Vec<MethodArg>,
    pub return_type: String,
    pub body: Expr,
    pub pos: Pos,
}

#[derive(PartialEq, Debug, Clone)]
pub enum Statement {
    VarDeclStmt(String, String, Expr, Pos),
    ExprStmt(Expr),
}

#[derive(PartialEq, Debug, Clone)]
pub struct Block {
    pub stmts: Vec<Statement>,
    pub return_expr: Box<Expr>,
}

#[derive(PartialEq, Debug, Clone)]
pub enum MatchPattern {
    NullPattern,
    TypePattern(String, String),
}

#[derive(PartialEq, Debug, Clone)]
pub struct MatchCase {
    pub pattern: MatchPattern,
    pub block: Block,
    pub pos: Pos,
}

#[derive(PartialEq, Debug, Clone)]
pub enum Op {
    Add,
    Sub,
    Mul,
    Div,
    Gt,
    Ge,
    Lt,
    Le,
    Eq,
    Ne,
    Assign,
    And,
    Or,
    BitwiseAnd,
    BitwiseOr,
    BitwiseXOr,
    LeftShift,
    RightShift,
}

impl Op {
    /// The higher value binds the tighter. Unlike C, bitwise operators bind tighter than
    /// comparisons: "a & 1 == 0" means "(a & 1) == 0"
    pub fn precedence(&self) -> u8 {
        match self {
            Op::Assign => 0,
            Op::Or => 1,
            Op::And => 2,
            Op::Eq | Op::Ne => 3,
            Op::Lt | Op::Le | Op::Gt | Op::Ge => 4,
            Op::BitwiseOr => 5,
            Op::BitwiseXOr => 6,
            Op::BitwiseAnd => 7,
            Op::LeftShift | Op::RightShift => 8,
            Op::Add | Op::Sub => 9,
            Op::Mul | Op::Div => 10,
        }
    }

    pub fn symbol(&self) -> &'static str {
        match self {
            Op::Add => "+",
            Op::Sub => "-",
            Op::Mul => "*",
            Op::Div => "/",
            Op::Gt => ">",
            Op::Ge => ">=",
            Op::Lt => "<",
            Op::Le => "<=",
            Op::Eq => "==",
            Op::Ne => "!=",
            Op::Assign => "=",
            Op::And => "&&",
            Op::Or => "||",
            Op::BitwiseAnd => "&",
            Op::BitwiseOr => "|",
            Op::BitwiseXOr => "^",
            Op::LeftShift => "<<",
            Op::RightShift => ">>",
        }
    }

    pub fn is_arithmetic(&self) -> bool {
        *self == Op::Add || *self == Op::Sub || *self == Op::Mul || *self == Op::Div
    }

    pub fn is_bitwise(&self) -> bool {
        *self == Op::BitwiseAnd
            || *self == Op::BitwiseOr
            || *self == Op::BitwiseXOr
            || *self == Op::LeftShift
            || *self == Op::RightShift
    }

    #[allow(dead_code)]
    pub fn is_compare(&self) -> bool {
        *self == Op::Gt
            || *self == Op::Ge
            || *self == Op::Lt
            || *self == Op::Le
            || *self == Op::Eq
            || *self == Op::Ne
    }
}

#[derive(PartialEq, Debug, Clone)]
pub enum Expr {
    True,
    False,
    Unit,
    Null,
    This,
    Super,
    New(String, Box<Vec<Expr>>, Pos),  // new A(v1, v2)
    VarAccess(Box<Expr>, String, Pos), // this.a
    VarRef(String, Pos),               // a
    StringLiteral(String, Pos),
    IntegerLiteral(i32, Pos),
    FloatLiteral(f32, Pos),
    Not(Box<Expr>),
    Minus(Box<Expr>),
    If(Box<Expr>, Box<Expr>),
    IfElse(Box<Expr>, Box<Expr>, Box<Expr>),
    While(Box<Expr>, Box<Expr>),
    BlockRef(Block),
    BinaryOp(Box<Expr>, Op, Box<Expr>, Pos), // position of the operator
    MethodCall(Box<Expr>, String, Box<Vec<Expr>>, Pos), // position of the method name
    Match(Box<Expr>, Vec<MatchCase>, Pos),
    Syscall(String),
}

impl Expr {
    /// Position in the source, if known
    pub fn pos(&self) -> Option<Pos> {
        match self {
            Expr::New(.., pos)
            | Expr::VarAccess(.., pos)
            | Expr::VarRef(.., pos)
            | Expr::StringLiteral(.., pos)
            | Expr::IntegerLiteral(.., pos)
            | Expr::FloatLiteral(.., pos)
            | Expr::BinaryOp(.., pos)
            | Expr::MethodCall(.., pos)
            | Expr::Match(.., pos) => Some(*pos),
            Expr::Not(e) | Expr::Minus(e) => e.pos(),
            Expr::BlockRef(block) => block.return_expr.pos(),
            _ => None,
        }
    }

    /// True if the evaluation cannot modify any variable
    pub fn has_no_side_effect(&self) -> bool {
        match self {
            Expr::True | Expr::False | Expr::Unit | Expr::Null | Expr::This | Expr::Super => true,
            Expr::StringLiteral(..) | Expr::IntegerLiteral(..) | Expr::FloatLiteral(..) => true,
            Expr::VarRef(..) => true,
            Expr::VarAccess(e, ..) | Expr::Not(e) | Expr::Minus(e) => e.has_no_side_effect(),
            Expr::BinaryOp(left, op, right, _) => {
                *op != Assign && left.has_no_side_effect() && right.has_no_side_effect()
            }
            _ => false,
        }
    }
}
