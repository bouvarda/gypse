//!
//! Parse source file to AST
//!
use crate::ast::Expr::{
    BinaryOp, BlockRef, False, FloatLiteral, If, IfElse, IntegerLiteral, Match, MethodCall, Minus,
    New, Not, Null, StringLiteral, Super, Syscall, This, True, Unit, VarAccess, VarRef, While,
};
use crate::ast::MatchPattern::{NullPattern, TypePattern};
use crate::ast::Op::{Add, And, Assign, Div, Eq, Ge, Gt, Le, Lt, Mul, Ne, Or, Sub};
use crate::ast::Statement::{ExprStmt, VarDeclStmt};
use crate::ast::{
    Block, Class, Expr, Field, Import, MatchCase, Method, MethodArg, Op, Program, Statement,
};
use crate::diagnostics::{Diagnostic, Location, Pos};
use crate::types::{ANY_TYPE, STDLIB_IMPLICIT_IMPORTS, STDLIB_ROOT};
use std::panic::{catch_unwind, resume_unwind, AssertUnwindSafe};
use std::path::{Path, PathBuf};
use std::str::FromStr;
use std::vec;

// names with a special meaning, that cannot be used for a declaration
const KEYWORDS: [&str; 19] = [
    "case", "class", "def", "else", "extends", "false", "if", "import", "match", "new", "null",
    "private", "super", "syscall", "this", "true", "var", "virtual", "while",
];

pub struct Parser {
    file: PathBuf,
    buf: String,
    pos: usize, // in bytes, always at the beginning of a character
}

impl Parser {
    pub fn new(file: PathBuf, buf: String) -> Parser {
        Parser { file, buf, pos: 0 }
    }

    #[cfg(test)]
    pub fn new_from_str(s: &str) -> Parser {
        Parser::new(PathBuf::new(), String::from(s))
    }

    // Stop the parsing at the first syntax error: the diagnostic is thrown up to parse_file.
    // This is not a panic (the panic hook is not called), just a way to leave all the nested calls.
    fn error(&self, pos: usize, message: String) -> ! {
        let location = Location::new(&self.file, &self.buf, Pos(pos));
        resume_unwind(Box::new(Diagnostic {
            message,
            location: Some(location),
        }))
    }

    // description of the next token, for the error messages
    fn next_token(&mut self) -> String {
        let word = self.read_word().to_string();
        if !word.is_empty() {
            format!("'{word}'")
        } else if self.pos < self.buf.len() {
            format!("'{}'", self.char_at(self.pos))
        } else {
            String::from("end of file")
        }
    }

    // position of the next token
    fn next_pos(&mut self) -> Pos {
        self.read_space();
        Pos(self.pos)
    }

    fn error_expected(&mut self, expected: &str) -> ! {
        // show the end of the previous token, it is where something is missing
        let pos = self.buf[..self.pos].trim_end().len();
        let found = self.next_token();
        self.error(pos, format!("expected {expected}, found {found}"))
    }

    fn char_at(&self, index: usize) -> char {
        self.buf[index..]
            .chars()
            .next()
            .unwrap_or_else(|| self.error(index, String::from("unexpected end of file")))
    }

    fn reset(&mut self, p: usize) {
        self.pos = p
    }

    fn read_eol(&mut self) {
        while self.pos < self.buf.len() && self.char_at(self.pos) != '\n' {
            self.pos += self.char_at(self.pos).len_utf8();
        }
        if self.pos < self.buf.len() {
            self.pos += 1;
        }
    }

    fn read_space(&mut self) {
        while self.pos < self.buf.len() {
            let c = self.char_at(self.pos);
            match c {
                ' ' | '\t' | '\r' | '\n' => self.pos += 1,
                '/' => {
                    // read comment
                    if self.pos + 1 < self.buf.len() && self.char_at(self.pos + 1) == '/' {
                        self.read_eol();
                    } else {
                        break;
                    }
                }
                _ => break,
            }
        }
    }

    fn read_char(&mut self, expected_char: char) -> bool {
        self.read_space();
        if self.pos < self.buf.len() {
            let c = self.char_at(self.pos);
            if c == expected_char {
                self.pos += 1;
                true
            } else {
                false
            }
        } else {
            false
        }
    }

    fn read_mandatory_char(&mut self, expected_char: char) {
        if !self.read_char(expected_char) {
            self.error_expected(&format!("'{expected_char}'"));
        }
    }

    // end of a block, after its last expression
    fn read_block_end(&mut self) {
        if !self.read_char('}') {
            self.error_expected("';' or '}'");
        }
    }

    // name of something declared
    fn read_name(&mut self) -> String {
        let start = self.next_pos();
        let name = self.read_word().to_string();
        if name.is_empty() {
            self.error_expected("a name");
        }
        if KEYWORDS.contains(&name.as_str()) {
            self.error(
                start.0,
                format!("'{name}' is a keyword, it cannot be used as a name"),
            );
        }
        name
    }

    fn read_word(&mut self) -> &str {
        self.read_space();
        let start = self.pos;
        while self.pos < self.buf.len() {
            let c = self.char_at(self.pos);
            // digits are allowed everywhere except at the beginning
            if c.is_alphabetic() || c == '_' || (c.is_numeric() && self.pos > start) {
                self.pos += c.len_utf8();
            } else {
                break;
            }
        }
        &self.buf[start..self.pos]
    }

    fn read_field(&mut self) -> Option<Field> {
        let backup_pos = self.pos;
        match self.read_word() {
            "var" => {
                let pos = self.next_pos();
                let name = self.read_name();
                self.read_mandatory_char(':');
                let field_type = self.read_type();
                Some(Field {
                    name,
                    field_type,
                    pos,
                })
            }
            _ => {
                self.reset(backup_pos);
                None
            }
        }
    }

    fn read_integer(&mut self) -> Option<i32> {
        self.read_space();
        let start = self.pos;
        while self.pos < self.buf.len() && self.char_at(self.pos).is_ascii_digit() {
            self.pos += 1
        }
        if self.pos - start > 0 {
            match i32::from_str(&self.buf[start..self.pos]) {
                Ok(i) => Some(i),
                Err(_) => self.error(start, String::from("integer is out of range")),
            }
        } else {
            None
        }
    }

    fn read_string(&mut self) -> Option<String> {
        if self.read_char('"') {
            let mut result = String::new();
            while self.pos < self.buf.len() {
                let c = self.char_at(self.pos);
                if c == '"' {
                    break;
                }
                self.pos += c.len_utf8();
                if c == '\\' {
                    result.push(self.read_escaped_char());
                } else {
                    result.push(c);
                }
            }
            self.read_mandatory_char('"');
            Some(result)
        } else {
            None
        }
    }

    // read the character after a backslash
    fn read_escaped_char(&mut self) -> char {
        let c = self.char_at(self.pos);
        self.pos += c.len_utf8();
        match c {
            'n' => '\n',
            't' => '\t',
            'r' => '\r',
            '"' | '\\' => c,
            _ => self.error(
                self.pos - c.len_utf8() - 1,
                format!("unknown escape sequence '\\{c}'"),
            ),
        }
    }

    fn read_operator(&mut self) -> Option<Op> {
        self.read_space();
        if self.pos >= self.buf.len() {
            return None;
        }
        let c = self.char_at(self.pos);
        self.pos += 1;
        match c {
            '+' => Some(Add),
            '-' => Some(Sub),
            '*' => Some(Mul),
            '/' => Some(Div),
            '<' => {
                if self.pos < self.buf.len() && self.char_at(self.pos) == '=' {
                    self.pos += 1;
                    Some(Le)
                } else if self.pos < self.buf.len() && self.char_at(self.pos) == '<' {
                    self.pos += 1;
                    Some(Op::LeftShift)
                } else {
                    Some(Lt)
                }
            }
            '>' => {
                if self.pos < self.buf.len() && self.char_at(self.pos) == '=' {
                    self.pos += 1;
                    Some(Ge)
                } else if self.pos < self.buf.len() && self.char_at(self.pos) == '>' {
                    self.pos += 1;
                    Some(Op::RightShift)
                } else {
                    Some(Gt)
                }
            }
            '=' => {
                if self.pos < self.buf.len() && self.char_at(self.pos) == '=' {
                    self.pos += 1;
                    Some(Eq)
                } else {
                    Some(Assign)
                }
            }
            '&' => {
                if self.pos < self.buf.len() && self.char_at(self.pos) == '&' {
                    self.pos += 1;
                    Some(And)
                } else {
                    Some(Op::BitwiseAnd)
                }
            }
            '|' => {
                if self.pos < self.buf.len() && self.char_at(self.pos) == '|' {
                    self.pos += 1;
                    Some(Or)
                } else {
                    Some(Op::BitwiseOr)
                }
            }
            '!' => {
                if self.pos < self.buf.len() && self.char_at(self.pos) == '=' {
                    self.pos += 1;
                    Some(Ne)
                } else {
                    None
                }
            }
            '^' => Some(Op::BitwiseXOr),
            _ => {
                self.pos -= 1;
                None
            }
        }
    }

    pub fn read_type(&mut self) -> String {
        let name = self.read_word().to_string();
        if name.is_empty() {
            self.error_expected("a type");
        }
        name
    }

    pub fn read_expr(&mut self) -> Expr {
        self.read_binary_expr(0)
    }

    // precedence climbing: read only the operators that bind at least as tightly as min_precedence
    fn read_binary_expr(&mut self, min_precedence: u8) -> Expr {
        let mut left = self.read_unary_expr();
        loop {
            let backup_pos = self.pos;
            let op_pos = self.next_pos();
            let op = match self.read_operator() {
                Some(op) if op.precedence() >= min_precedence => op,
                _ => {
                    self.pos = backup_pos;
                    return left;
                }
            };
            let right = if op == Assign {
                self.read_binary_expr(op.precedence()) // right-associative
            } else {
                self.read_binary_expr(op.precedence() + 1) // left-associative
            };
            left = BinaryOp(Box::new(left), op, Box::new(right), op_pos);
        }
    }

    fn read_unary_expr(&mut self) -> Expr {
        if self.read_char('!') {
            Not(Box::new(self.read_unary_expr()))
        } else if self.read_char('-') {
            Minus(Box::new(self.read_unary_expr()))
        } else {
            self.read_postfix_expr()
        }
    }

    // method calls, attributes and pattern matching
    fn read_postfix_expr(&mut self) -> Expr {
        let mut expr = self.read_expr_primary();
        loop {
            if let Some(Match(_, cases, pos)) = self.read_match() {
                expr = Match(Box::new(expr), cases, pos);
            } else if self.read_char('.') {
                let pos = self.next_pos();
                let name = self.read_name();
                self.read_space();
                expr = if self.pos < self.buf.len() && self.char_at(self.pos) == '(' {
                    MethodCall(Box::new(expr), name, Box::new(self.read_call_args()), pos)
                } else {
                    VarAccess(Box::new(expr), name, pos)
                };
            } else {
                return expr;
            }
        }
    }

    fn read_expr_primary(&mut self) -> Expr {
        self.read_space();
        let c = self.char_at(self.pos);
        if c == '{' {
            self.pos += 1;
            let block = self.read_block();
            self.read_block_end();
            BlockRef(block)
        } else if c == '(' {
            self.pos += 1;
            self.read_space();
            let c2 = self.char_at(self.pos);
            if c2 == ')' {
                self.pos += 1;
                Unit
            } else {
                let expr = self.read_expr();
                self.read_mandatory_char(')');
                expr
            }
        } else {
            let pos = self.next_pos();
            let w = self.read_word().to_owned();
            let mut e = match w.as_str() {
                "" => None,
                "null" => Some(Null),
                "true" => Some(True),
                "false" => Some(False),
                "this" => Some(This),
                "super" => Some(Super),
                "new" => {
                    let pos = self.next_pos();
                    let class_type = self.read_type();
                    Some(New(class_type, Box::new(self.read_call_args()), pos))
                }
                "if" => {
                    self.read_mandatory_char('(');
                    let cond = self.read_expr();
                    self.read_mandatory_char(')');
                    let then_expr = self.read_expr();

                    let backup_pos = self.pos;
                    if self.read_word() == "else" {
                        let else_expr = self.read_expr();
                        Some(IfElse(
                            Box::new(cond),
                            Box::new(then_expr),
                            Box::new(else_expr),
                        ))
                    } else {
                        self.reset(backup_pos);
                        Some(If(Box::new(cond), Box::new(then_expr)))
                    }
                }
                "while" => {
                    self.read_mandatory_char('(');
                    let cond = self.read_expr();
                    self.read_mandatory_char(')');
                    let body = self.read_expr();
                    Some(While(Box::new(cond), Box::new(body)))
                }
                id => {
                    self.read_space();
                    if self.pos < self.buf.len() && self.char_at(self.pos) == '(' {
                        Some(MethodCall(
                            Box::new(This),
                            w,
                            Box::new(self.read_call_args()),
                            pos,
                        ))
                    } else {
                        Some(VarRef(id.to_string(), pos))
                    }
                }
            };
            if e.is_none() {
                let s = self.read_string();
                if s.is_some() {
                    e = Some(StringLiteral(s.unwrap(), pos));
                }
                let i = self.read_integer();
                if i.is_some() {
                    if self.pos < self.buf.len() && self.char_at(self.pos) == '.' {
                        self.pos += 1;
                        // keep the digits as text, leading zeros are significant
                        let start = self.pos;
                        while self.pos < self.buf.len() && self.char_at(self.pos).is_ascii_digit() {
                            self.pos += 1;
                        }
                        if start == self.pos {
                            self.error_expected("digits after the decimal point");
                        }
                        let float_string = format!("{}.{}", i.unwrap(), &self.buf[start..self.pos]);
                        e = Some(FloatLiteral(
                            f32::from_str(float_string.as_str()).unwrap(),
                            pos,
                        ));
                    } else {
                        e = Some(IntegerLiteral(i.unwrap(), pos));
                    }
                }
            }
            e.unwrap_or(Unit)
        }
    }

    fn read_match(&mut self) -> Option<Expr> {
        let start = self.pos;
        let match_pos = self.next_pos();
        if self.read_word() == "match" {
            let mut cases: Vec<MatchCase> = vec![];
            self.read_mandatory_char('{');
            loop {
                let start = self.pos;
                if self.read_word() != "case" {
                    self.pos = start;
                    break;
                }
                let pos = self.next_pos();
                let pattern = if self.read_word() == "null" {
                    NullPattern
                } else {
                    self.reset(pos.0);
                    let name = self.read_name();
                    self.read_mandatory_char(':');
                    TypePattern(name, self.read_type())
                };
                self.read_space();
                if !self.buf[self.pos..].starts_with("=>") {
                    self.error_expected("'=>'");
                }
                self.pos += 2;
                self.read_space();
                let bracket = self.read_char('{');
                let block = self.read_block();
                if bracket {
                    self.read_block_end();
                }
                cases.push(MatchCase {
                    pattern,
                    block,
                    pos,
                });
            }
            if !self.read_char('}') {
                self.error_expected("'case' or '}'");
            }
            Some(Match(Box::new(Null), cases, match_pos))
        } else {
            self.pos = start;
            None
        }
    }

    fn read_field_with_expr(&mut self) -> Option<(Field, Expr)> {
        let field = self.read_field();
        if field.is_some() {
            self.read_mandatory_char('=');
            let expr = self.read_expr();
            Some((field.unwrap(), expr))
        } else {
            None
        }
    }

    fn read_method(&mut self, class_name: &str) -> Option<Method> {
        let backup_pos = self.pos;
        let mut token = self.read_word();
        let mut is_virtual = false;
        let mut is_private = false;
        if token == "private" {
            is_private = true;
            token = self.read_word();
        }
        if token == "virtual" {
            is_virtual = true;
            token = self.read_word();
        }
        if token == "def" {
            let pos = self.next_pos();
            let name = self.read_name();
            self.read_mandatory_char('(');
            let mut args: Vec<MethodArg> = vec![];
            loop {
                if args.is_empty() && self.read_char(')') {
                    self.pos -= 1; // no argument
                    break;
                }
                let arg_name = self.read_name();
                self.read_mandatory_char(':');
                let field_type = self.read_type();
                args.push(MethodArg {
                    name: arg_name,
                    arg_type: field_type,
                });

                if !self.read_char(',') {
                    break;
                }
            }
            self.read_mandatory_char(')');
            self.read_mandatory_char(':');
            let return_type = self.read_type();
            self.read_mandatory_char('=');

            let backup_body = self.pos;
            let w = self.read_word();
            let expr = if w == "syscall" {
                let mut syscall_name = String::from(class_name);
                syscall_name.push_str("::");
                syscall_name.push_str(name.as_str());
                Syscall(syscall_name)
            } else {
                self.pos = backup_body;
                self.read_expr()
            };
            Some(Method {
                is_virtual,
                is_private,
                name,
                args,
                return_type,
                body: expr,
                pos,
            })
        } else {
            self.reset(backup_pos);
            None
        }
    }

    fn read_block(&mut self) -> Block {
        let mut stmts: Vec<Statement> = vec![];
        loop {
            let backup_index = self.pos;
            let w = self.read_word();
            if w == "var" {
                let pos = self.next_pos();
                let var_name = self.read_name();
                self.read_mandatory_char(':');
                let var_type = self.read_type();
                self.read_mandatory_char('=');
                let e = self.read_expr();
                stmts.push(VarDeclStmt(var_name, var_type, e, pos));
                if !self.read_char(';') {
                    return Block {
                        stmts,
                        return_expr: Box::new(Unit),
                    };
                }
            } else {
                self.pos = backup_index;
                let e = self.read_expr();
                if !self.read_char(';') {
                    return Block {
                        stmts,
                        return_expr: Box::new(e),
                    };
                }
                stmts.push(ExprStmt(e));
            }
        }
    }

    fn read_call_args(&mut self) -> Vec<Expr> {
        let mut args: Vec<Expr> = vec![];
        self.read_mandatory_char('(');
        let mut first: bool = true;
        loop {
            self.read_space();
            let c = self.char_at(self.pos);
            if c == ')' || (!first && c != ',') {
                break;
            }
            if !first {
                self.read_mandatory_char(',');
            }
            args.push(self.read_expr());
            if first {
                first = false;
            }
        }
        self.read_mandatory_char(')');
        args
    }

    fn read_class(&mut self) -> Option<Class> {
        match self.read_word() {
            "class" => {
                let class_pos = self.next_pos();
                let class_type = self.read_name();
                {
                    // read fields
                    self.read_mandatory_char('(');
                    let mut ctor_args: Vec<String> = vec![];
                    let mut fields: Vec<Field> = vec![];
                    while let Some(f) = self.read_field() {
                        ctor_args.push(f.name.clone());
                        fields.push(f);
                        if !self.read_char(',') {
                            break;
                        }
                    }
                    self.read_mandatory_char(')');

                    // read inheritance
                    let mut parent_class: Option<String> = None;
                    let mut parent_call_args: Vec<Expr> = vec![];
                    let extends = self.read_word();
                    if extends == "extends" {
                        parent_class = Some(self.read_type());
                        parent_call_args = self.read_call_args();
                    } else if class_type != ANY_TYPE {
                        parent_class = Some(String::from(ANY_TYPE)) // default inheritance for all classes (except Any)
                    }

                    // read class body
                    self.read_mandatory_char('{');
                    let mut methods: Vec<Method> = vec![];
                    let mut init_blocks: Vec<Block> = vec![];
                    loop {
                        if let Some(m) = self.read_method(class_type.as_str()) {
                            methods.push(m);
                        } else if let Some((f, e)) = self.read_field_with_expr() {
                            init_blocks.push(Block {
                                stmts: vec![ExprStmt(BinaryOp(
                                    Box::new(VarRef(f.name.clone(), f.pos)),
                                    Assign,
                                    Box::new(e),
                                    f.pos,
                                ))],
                                return_expr: Box::new(Unit),
                            });
                            fields.push(f);
                        } else if self.read_char('{') {
                            init_blocks.push(self.read_block());
                            self.read_block_end();
                        } else {
                            break;
                        }
                        self.read_mandatory_char(';');
                    }
                    if !self.read_char('}') {
                        self.error_expected("a field, a method, a '{' block or '}'");
                    }
                    Some(Class::new(
                        self.file.clone(),
                        class_pos,
                        class_type,
                        ctor_args,
                        parent_class,
                        parent_call_args,
                        fields,
                        methods,
                        init_blocks,
                    ))
                }
            }
            _ => None,
        }
    }

    fn read_imports(&mut self) -> Vec<Import> {
        let mut imports: Vec<Import> = vec![];

        // implicit imports
        for implicit_import in STDLIB_IMPLICIT_IMPORTS {
            imports.push(Import {
                parts: vec![String::from(STDLIB_ROOT), String::from(implicit_import)],
                pos: Pos::default(),
            });
        }

        loop {
            let backup = self.pos;
            if self.read_word() == "import" {
                let pos = self.next_pos();
                let mut parts: Vec<String> = vec![];
                let mut value = self.read_word();
                while value.len() > 0 {
                    parts.push(String::from(value));
                    if self.pos < self.buf.len() && self.char_at(self.pos) == '.' {
                        self.pos += 1;
                        value = self.read_word();
                    } else {
                        break;
                    }
                }
                self.read_mandatory_char(';');
                if parts.is_empty() {
                    self.error(pos.0, String::from("expected the name of a file to import"));
                }
                imports.push(Import { parts, pos });
            } else {
                self.reset(backup);
                break;
            }
        }
        imports
    }

    fn read_program(&mut self) -> Program {
        let imports = self.read_imports();
        let mut classes: Vec<Class> = vec![];
        let mut end_of_classes = self.pos;
        while let Some(class) = self.read_class() {
            classes.push(class);
            end_of_classes = self.pos;
        }
        self.reset(end_of_classes);
        if self.next_pos().0 < self.buf.len() {
            self.error_expected("a class");
        }
        Program { imports, classes }
    }
}

pub fn parse_file(file: &Path, source: String) -> Result<Program, Diagnostic> {
    let mut parser = Parser::new(file.to_path_buf(), source);
    catch_unwind(AssertUnwindSafe(|| parser.read_program())).map_err(|payload| {
        match payload.downcast::<Diagnostic>() {
            Ok(diagnostic) => *diagnostic,
            Err(other) => resume_unwind(other), // real panic
        }
    })
}

#[test]
fn test_read_word() {
    assert_eq!(Parser::new_from_str("").read_word(), "");
    assert_eq!(Parser::new_from_str("good123").read_word(), "good123");
    assert_eq!(Parser::new_from_str("123bad").read_word(), "");
    assert_eq!(Parser::new_from_str("a1_b2c = 3").read_word(), "a1_b2c");
    assert_eq!(Parser::new_from_str("_a").read_word(), "_a");
    assert_eq!(Parser::new_from_str("// é à\n été+1").read_word(), "été");
    assert_eq!(Parser::new_from_str("{word}").read_word(), "");
    assert_eq!(
        Parser::new_from_str("  \t class A() { }").read_word(),
        "class"
    );
    assert_eq!(
        Parser::new_from_str("//   class A() { }\n word").read_word(),
        "word"
    );
}

#[test]
fn test_read_integer() {
    assert_eq!(Parser::new_from_str("0").read_integer(), Some(0));
    assert_eq!(Parser::new_from_str(" 1234").read_integer(), Some(1234));
}

#[test]
fn test_read_string() {
    assert_eq!(
        Parser::new_from_str("\"toto à la plage\"").read_string(),
        Some("toto à la plage".to_string())
    );
    assert_eq!(
        Parser::new_from_str("\"str\"").read_string(),
        Some("str".to_string())
    );
    assert_eq!(
        Parser::new_from_str("\"\"").read_string(),
        Some("".to_string())
    );
    assert_eq!(
        Parser::new_from_str(r#""a\nb\t\"c\" \\n""#).read_string(),
        Some("a\nb\t\"c\" \\n".to_string())
    );
}

#[test]
fn test_read_operator() {
    assert_eq!(Parser::new_from_str("").read_operator(), None);
    assert_eq!(Parser::new_from_str("=").read_operator(), Some(Assign));
    assert_eq!(Parser::new_from_str("==").read_operator(), Some(Eq));
    assert_eq!(Parser::new_from_str("<").read_operator(), Some(Lt));
    assert_eq!(Parser::new_from_str("<=").read_operator(), Some(Le));
    assert_eq!(Parser::new_from_str(" * ").read_operator(), Some(Mul));
    assert_eq!(Parser::new_from_str("/").read_operator(), Some(Div));

    assert_eq!(
        Parser::new_from_str("&").read_operator(),
        Some(Op::BitwiseAnd)
    );
    assert_eq!(
        Parser::new_from_str("|").read_operator(),
        Some(Op::BitwiseOr)
    );
    assert_eq!(
        Parser::new_from_str("^").read_operator(),
        Some(Op::BitwiseXOr)
    );
    assert_eq!(
        Parser::new_from_str("<<").read_operator(),
        Some(Op::LeftShift)
    );
    assert_eq!(
        Parser::new_from_str(">>").read_operator(),
        Some(Op::RightShift)
    );
}

#[test]
fn test_read_type() {
    assert_eq!(Parser::new_from_str("Int").read_type(), "Int".to_string());
    assert_eq!(
        Parser::new_from_str("Array").read_type(),
        "Array".to_string()
    );
}

#[test]
fn test_read_class() {
    assert_eq!(
        Parser::new_from_str(" class A() { }").read_class(),
        Some(Class::empty("A".to_string()))
    );
    assert_eq!(Parser::new_from_str("// end").read_class(), None);
    assert_eq!(
        Parser::new_from_str("class A(var a: Int) extends B(a) {}").read_class(),
        Some(Class {
            file: PathBuf::new(),
            pos: Pos::default(),
            class_type: String::from("A"),
            ctor_args: vec!["a".to_string()],
            fields: vec![Field {
                name: "a".to_string(),
                field_type: String::from("Int"),
                pos: Pos::default()
            }],
            extends: Some("B".to_string()),
            extends_args: vec![VarRef("a".to_string(), Pos::default())],
            methods: vec![Method {
                pos: Pos::default(),
                is_virtual: false,
                is_private: false,
                name: crate::types::CTOR_NAME.to_string(),
                args: vec![MethodArg {
                    name: "_a".to_string(),
                    arg_type: "Int".to_string()
                }],
                return_type: "A".to_string(),
                body: BlockRef(Block {
                    stmts: vec![
                        ExprStmt(BlockRef(Block {
                            stmts: vec![VarDeclStmt(
                                "a".to_string(),
                                "Int".to_string(),
                                VarRef("_a".to_string(), Pos::default()),
                                Pos::default()
                            )],
                            return_expr: Box::from(MethodCall(
                                Box::from(Super),
                                "__init__".to_string(),
                                Box::from(vec![VarRef("a".to_string(), Pos::default())]),
                                Pos::default()
                            ))
                        })),
                        ExprStmt(BinaryOp(
                            Box::from(VarAccess(Box::from(This), "a".to_string(), Pos::default())),
                            Assign,
                            Box::from(VarRef("_a".to_string(), Pos::default())),
                            Pos::default()
                        ))
                    ],
                    return_expr: Box::from(This)
                })
            }],
            init_blocks: vec![]
        })
    );
}

#[test]
fn test_read_method() {
    assert_eq!(
        Parser::new_from_str("virtual def get_int(): Int = {}").read_method("A"),
        Some(Method {
            pos: Pos::default(),
            is_virtual: true,
            is_private: false,
            name: "get_int".to_string(),
            args: vec![],
            return_type: String::from("Int"),
            body: BlockRef(Block {
                stmts: vec![],
                return_expr: Box::new(Unit)
            }),
        })
    );
    assert_eq!(
        Parser::new_from_str("def with_args(a: Int, b: Bool): Int = {}").read_method("A"),
        Some(Method {
            pos: Pos::default(),
            is_virtual: false,
            is_private: false,
            name: "with_args".to_string(),
            args: vec![
                MethodArg {
                    name: "a".to_string(),
                    arg_type: String::from("Int")
                },
                MethodArg {
                    name: "b".to_string(),
                    arg_type: String::from("Bool")
                }
            ],
            return_type: String::from("Int"),
            body: BlockRef(Block {
                stmts: vec![],
                return_expr: Box::new(Unit)
            }),
        })
    );
    assert_eq!(
        Parser::new_from_str("private def private_method(): Unit = {}").read_method("A"),
        Some(Method {
            pos: Pos::default(),
            is_virtual: false,
            is_private: true,
            name: "private_method".to_string(),
            args: vec![],
            return_type: String::from("Unit"),
            body: BlockRef(Block {
                stmts: vec![],
                return_expr: Box::new(Unit)
            }),
        })
    );
    assert_eq!(Parser::new_from_str("// end").read_class(), None);
}

#[test]
fn test_read_expr_primary() {
    assert_eq!(
        Parser::new_from_str("12").read_expr(),
        IntegerLiteral(12, Pos::default())
    );
    assert_eq!(
        Parser::new_from_str("\"str\"").read_expr(),
        StringLiteral("str".to_string(), Pos::default())
    );
    assert_eq!(Parser::new_from_str("true").read_expr(), True);
    assert_eq!(Parser::new_from_str("this").read_expr(), This);
    assert_eq!(Parser::new_from_str("null").read_expr(), Null);
    assert_eq!(
        Parser::new_from_str("my_variable").read_expr(),
        VarRef("my_variable".to_string(), Pos::default())
    );
    assert_eq!(
        Parser::new_from_str("((0))").read_expr(),
        IntegerLiteral(0, Pos::default())
    );
    assert_eq!(Parser::new_from_str("()").read_expr(), Unit);
    assert_eq!(
        Parser::new_from_str("new MyClass()").read_expr(),
        New(String::from("MyClass"), Box::from(vec![]), Pos::default())
    );
    assert_eq!(
        Parser::new_from_str("if (a != b) 1 else 0").read_expr(),
        IfElse(
            Box::from(BinaryOp(
                Box::from(VarRef("a".to_string(), Pos::default())),
                Ne,
                Box::from(VarRef("b".to_string(), Pos::default())),
                Pos::default()
            )),
            Box::from(IntegerLiteral(1, Pos::default())),
            Box::from(IntegerLiteral(0, Pos::default()))
        )
    );
    assert_eq!(
        Parser::new_from_str("while (true) { }").read_expr(),
        While(
            Box::from(True),
            Box::from(BlockRef(Block {
                stmts: vec![],
                return_expr: Box::from(Unit)
            }))
        )
    );
    assert_eq!(
        Parser::new_from_str("! true").read_expr(),
        Not(Box::from(True))
    );
    assert_eq!(
        Parser::new_from_str("-10").read_expr(),
        Minus(Box::from(IntegerLiteral(10, Pos::default())))
    );
    assert_eq!(
        Parser::new_from_str("out.print(\"hello\")").read_expr(),
        MethodCall(
            Box::from(VarRef("out".to_string(), Pos::default())),
            "print".to_string(),
            Box::from(vec![StringLiteral("hello".to_string(), Pos::default())]),
            Pos::default()
        )
    );
    assert_eq!(
        Parser::new_from_str("this.my_func(0)").read_expr(),
        MethodCall(
            Box::from(This),
            "my_func".to_string(),
            Box::from(vec![IntegerLiteral(0, Pos::default())]),
            Pos::default()
        )
    );
    assert_eq!(
        Parser::new_from_str("my_func(0)").read_expr(),
        MethodCall(
            Box::from(This),
            "my_func".to_string(),
            Box::from(vec![IntegerLiteral(0, Pos::default())]),
            Pos::default()
        )
    );
    assert_eq!(
        Parser::new_from_str("this.get().func()").read_expr(),
        MethodCall(
            Box::from(MethodCall(
                Box::from(This),
                "get".to_string(),
                Box::from(vec![]),
                Pos::default()
            )),
            "func".to_string(),
            Box::from(vec![]),
            Pos::default()
        )
    );
    assert_eq!(
        Parser::new_from_str("if (stop) exit()").read_expr(),
        If(
            Box::from(VarRef("stop".to_string(), Pos::default())),
            Box::from(MethodCall(
                Box::from(This),
                "exit".to_string(),
                Box::from(vec![]),
                Pos::default()
            ))
        )
    );
}

#[test]
fn test_read_expr_block() {
    assert_eq!(
        Parser::new_from_str("{ 12 }").read_expr(),
        BlockRef(Block {
            stmts: vec![],
            return_expr: Box::from(IntegerLiteral(12, Pos::default()))
        })
    );
    assert_eq!(
        Parser::new_from_str("{ var x: Int = 1; x }").read_expr(),
        BlockRef(Block {
            stmts: vec![VarDeclStmt(
                "x".to_string(),
                String::from("Int"),
                IntegerLiteral(1, Pos::default()),
                Pos::default()
            )],
            return_expr: Box::from(VarRef("x".to_string(), Pos::default()))
        })
    );
}

#[test]
fn test_read_expr_infix() {
    assert_eq!(
        Parser::new_from_str("a + b").read_expr(),
        BinaryOp(
            Box::from(VarRef("a".to_string(), Pos::default())),
            Add,
            Box::from(VarRef("b".to_string(), Pos::default())),
            Pos::default()
        )
    );
    assert_eq!(
        Parser::new_from_str("a <= b").read_expr(),
        BinaryOp(
            Box::from(VarRef("a".to_string(), Pos::default())),
            Le,
            Box::from(VarRef("b".to_string(), Pos::default())),
            Pos::default()
        )
    );
    assert_eq!(
        Parser::new_from_str("a + b + 1").read_expr(),
        BinaryOp(
            Box::from(BinaryOp(
                Box::from(VarRef("a".to_string(), Pos::default())),
                Add,
                Box::from(VarRef("b".to_string(), Pos::default())),
                Pos::default()
            )),
            Add,
            Box::from(IntegerLiteral(1, Pos::default())),
            Pos::default()
        )
    );
    assert_eq!(
        Parser::new_from_str("a + b > 0").read_expr(),
        BinaryOp(
            Box::from(BinaryOp(
                Box::from(VarRef("a".to_string(), Pos::default())),
                Add,
                Box::from(VarRef("b".to_string(), Pos::default())),
                Pos::default()
            )),
            Gt,
            Box::from(IntegerLiteral(0, Pos::default())),
            Pos::default()
        )
    );
    assert_eq!(
        Parser::new_from_str("a = b - 10").read_expr(),
        BinaryOp(
            Box::from(VarRef("a".to_string(), Pos::default())),
            Assign,
            Box::from(BinaryOp(
                Box::from(VarRef("b".to_string(), Pos::default())),
                Sub,
                Box::from(IntegerLiteral(10, Pos::default())),
                Pos::default()
            )),
            Pos::default()
        )
    );
    assert_eq!(
        Parser::new_from_str("a match { case i: Int => i }").read_expr(),
        Match(
            Box::from(VarRef("a".to_string(), Pos::default())),
            vec![MatchCase {
                pos: Pos::default(),
                pattern: TypePattern("i".to_string(), "Int".to_string()),
                block: Block {
                    stmts: vec![],
                    return_expr: Box::new(VarRef("i".to_string(), Pos::default()))
                }
            }],
            Pos::default()
        )
    );
    assert_eq!(
        Parser::new_from_str("(a.get(0)) match { case i: Int => i }").read_expr(),
        Match(
            Box::from(MethodCall(
                Box::from(VarRef("a".to_string(), Pos::default())),
                "get".to_string(),
                Box::new(vec![IntegerLiteral(0, Pos::default())]),
                Pos::default()
            )),
            vec![MatchCase {
                pos: Pos::default(),
                pattern: TypePattern("i".to_string(), "Int".to_string()),
                block: Block {
                    stmts: vec![],
                    return_expr: Box::new(VarRef("i".to_string(), Pos::default()))
                }
            }],
            Pos::default()
        )
    );
    assert_eq!(
        Parser::new_from_str("this.a = a").read_expr(),
        BinaryOp(
            Box::from(VarAccess(Box::from(This), "a".to_string(), Pos::default())),
            Assign,
            Box::from(VarRef("a".to_string(), Pos::default())),
            Pos::default()
        )
    );
    assert_eq!(
        Parser::new_from_str("a.b").read_expr(),
        VarAccess(
            Box::from(VarRef("a".to_string(), Pos::default())),
            "b".to_string(),
            Pos::default()
        )
    );
    assert_eq!(
        Parser::new_from_str("a && b").read_expr(),
        BinaryOp(
            Box::from(VarRef("a".to_string(), Pos::default())),
            And,
            Box::from(VarRef("b".to_string(), Pos::default())),
            Pos::default()
        )
    );
    assert_eq!(
        Parser::new_from_str("a || b").read_expr(),
        BinaryOp(
            Box::from(VarRef("a".to_string(), Pos::default())),
            Or,
            Box::from(VarRef("b".to_string(), Pos::default())),
            Pos::default()
        )
    );
}

#[test]
fn test_read_call_args() {
    assert_eq!(Parser::new_from_str("()").read_call_args(), vec![]);
    assert_eq!(
        Parser::new_from_str("(1)").read_call_args(),
        vec![IntegerLiteral(1, Pos::default())]
    );
    assert_eq!(
        Parser::new_from_str("(a, b, \"c\")").read_call_args(),
        vec![
            VarRef("a".to_string(), Pos::default()),
            VarRef("b".to_string(), Pos::default()),
            StringLiteral("c".to_string(), Pos::default())
        ]
    );
}

#[test]
fn test_match() {
    assert_eq!(Parser::new_from_str("").read_match(), None);
    assert_eq!(
        Parser::new_from_str("match { case i: Int => true case null => false }").read_match(),
        Some(Match(
            Box::from(Null),
            vec![
                MatchCase {
                    pos: Pos::default(),
                    pattern: TypePattern("i".to_string(), "Int".to_string()),
                    block: Block {
                        stmts: vec![],
                        return_expr: Box::from(True)
                    }
                },
                MatchCase {
                    pos: Pos::default(),
                    pattern: NullPattern,
                    block: Block {
                        stmts: vec![],
                        return_expr: Box::from(False)
                    }
                }
            ],
            Pos::default()
        ))
    );
    assert_eq!(
        Parser::new_from_str("match { case s: String => {s} }").read_match(),
        Some(Match(
            Box::from(Null),
            vec![MatchCase {
                pos: Pos::default(),
                pattern: TypePattern("s".to_string(), "String".to_string()),
                block: Block {
                    stmts: vec![],
                    return_expr: Box::from(VarRef("s".to_string(), Pos::default()))
                }
            }],
            Pos::default()
        ))
    );
}

#[test]
fn test_read_condition() {
    assert_eq!(
        Parser::new_from_str("if (has_next()) 1 else -1").read_expr(),
        IfElse(
            Box::new(MethodCall(
                Box::from(This),
                "has_next".to_string(),
                Box::from(vec![]),
                Pos::default()
            )),
            Box::from(IntegerLiteral(1, Pos::default())),
            Box::from(Minus(Box::new(IntegerLiteral(1, Pos::default()))))
        )
    );
}

#[test]
fn test_read_complex_and_or_condition() {
    assert_eq!(
        Parser::new_from_str("((n > 0) && (n < 10)) || (n == -1)").read_expr(),
        BinaryOp(
            Box::from(BinaryOp(
                Box::from(BinaryOp(
                    Box::from(VarRef("n".to_string(), Pos::default())),
                    Gt,
                    Box::from(IntegerLiteral(0, Pos::default())),
                    Pos::default()
                )),
                And,
                Box::from(BinaryOp(
                    Box::from(VarRef("n".to_string(), Pos::default())),
                    Lt,
                    Box::from(IntegerLiteral(10, Pos::default())),
                    Pos::default()
                )),
                Pos::default()
            )),
            Or,
            Box::from(BinaryOp(
                Box::from(VarRef("n".to_string(), Pos::default())),
                Eq,
                Box::from(Minus(Box::from(IntegerLiteral(1, Pos::default())))),
                Pos::default()
            )),
            Pos::default()
        )
    );
}

#[test]
fn test_read_imports() {
    assert_eq!(
        Parser::new_from_str("import std.collection.List;").read_imports(),
        vec![
            Import {
                pos: Pos::default(),
                parts: vec!["std".to_string(), "Any".to_string()]
            },
            Import {
                pos: Pos::default(),
                parts: vec!["std".to_string(), "String".to_string()]
            },
            Import {
                pos: Pos::default(),
                parts: vec![
                    "std".to_string(),
                    "collection".to_string(),
                    "List".to_string()
                ]
            }
        ]
    )
}

#[test]
fn test_operator_precedence() {
    // each expression must be parsed like its fully parenthesized version
    for (expr, expected) in [
        ("a - b - c", "(a - b) - c"),
        ("a - b + c", "(a - b) + c"),
        ("a * b + c", "(a * b) + c"),
        ("a + b * c", "a + (b * c)"),
        ("-a + b", "(-a) + b"),
        ("a * -b.c", "a * (-(b.c))"),
        ("!a && b", "(!a) && b"),
        ("!a.b()", "!(a.b())"),
        (
            "a * a + b * b < 4 && n < m",
            "(((a * a) + (b * b)) < 4) && (n < m)",
        ),
        ("a || b && c", "a || (b && c)"),
        ("a & 1 == 0", "(a & 1) == 0"),
        ("a | b ^ c & d << 1 + e", "a | (b ^ (c & (d << (1 + e))))"),
        ("a = b = c + 1", "a = (b = (c + 1))"),
    ] {
        assert_eq!(
            Parser::new_from_str(expr).read_expr(),
            Parser::new_from_str(expected).read_expr(),
            "{expr}"
        );
    }
}

#[test]
fn test_read_float() {
    for (text, value) in [
        ("0.05", 0.05),
        ("3.1415", 3.1415),
        ("10.0", 10.0),
        ("1.005", 1.005),
    ] {
        assert_eq!(
            Parser::new_from_str(text).read_expr(),
            FloatLiteral(value, Pos::default())
        );
    }
}

#[test]
fn test_syntax_errors() {
    for (source, line, column, message) in [
        (
            "class A() {\n  def f(): Int = 1\n}",
            2,
            19,
            "expected ';', found '}'",
        ),
        (
            "class A() { { f() g() }; }",
            1,
            18,
            "expected ';' or '}', found 'g'",
        ),
        (
            "class A() { { f(1 2) }; }",
            1,
            18,
            "expected ')', found '2'",
        ),
        (
            "class A() { { var x = 1; }; }",
            1,
            20,
            "expected ':', found '='",
        ),
        (
            "class A() { { var if: Int = 1; }; }",
            1,
            19,
            "'if' is a keyword, it cannot be used as a name",
        ),
        (
            "class A() { { \"a\\z\"; }; }",
            1,
            17,
            "unknown escape sequence '\\z'",
        ),
        (
            "class A() { { 99999999999; }; }",
            1,
            15,
            "integer is out of range",
        ),
        (
            "class A() { foo }",
            1,
            12,
            "expected a field, a method, a '{' block or '}', found 'foo'",
        ),
        (
            "class A() {",
            1,
            12,
            "expected a field, a method, a '{' block or '}', found end of file",
        ),
        ("class A() {}\nfoo", 1, 13, "expected a class, found 'foo'"),
        ("class A() { { f(", 1, 17, "unexpected end of file"),
    ] {
        let error = parse_file(Path::new("test.cool"), source.to_string()).unwrap_err();
        let location = error.location.unwrap();
        assert_eq!(
            (error.message.as_str(), location.line, location.column),
            (message, line, column),
            "{source}"
        );
    }
}
