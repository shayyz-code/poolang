//! The v0.2 abstract syntax tree (reference §3–§9).
//!
//! [`parse`](super::parse) builds a [`Program`]. Expressions, statements,
//! blocks, types, identifiers, places and map keys carry the [`Span`] of the
//! source text they came from. A declaration ([`FnDecl`], [`Param`],
//! [`UseDecl`]) is located by the [`Stmt`] that holds it and by its parts.
//!
//! The tree is plain data. The parser bounds its depth (see
//! [`MAX_NESTING`](super::MAX_NESTING)), so code that walks it recursively
//! cannot exhaust the stack.
//!
//! [`Expr::sexpr`], [`Stmt::sexpr`], [`Block::sexpr`] and [`Program::sexpr`]
//! print a compact S-expression, such as `(+ 1 (* 2 3))`, which makes
//! precedence and structure easy to read and to compare in tests.

use crate::diag::Span;
use std::fmt;

/// A whole script: its top-level statements in source order.
#[derive(Debug, Clone, PartialEq)]
pub struct Program {
    pub stmts: Vec<Stmt>,
}

/// A name written in the source, such as a binding, parameter, function,
/// method or path segment.
#[derive(Debug, Clone, PartialEq)]
pub struct Ident {
    pub name: String,
    pub span: Span,
}

/// A type annotation, such as `int`, `vec[str]` or `map[str, any]?`.
#[derive(Debug, Clone, PartialEq)]
pub struct Type {
    pub kind: TypeKind,
    pub span: Span,
}

/// The shape of a [`Type`] (reference §2).
#[derive(Debug, Clone, PartialEq)]
pub enum TypeKind {
    Int,
    Float,
    Bool,
    Str,
    Null,
    Any,
    Range,
    /// `vec[T]`
    Vec(Box<Type>),
    /// `map[K, V]`. The parser accepts any key type; the checker rejects a
    /// key other than `str` (E03xx).
    Map {
        key: Box<Type>,
        value: Box<Type>,
    },
    /// `T?`: `T` or `null`.
    Optional(Box<Type>),
}

/// `{ ... }`: statements in a new scope.
#[derive(Debug, Clone, PartialEq)]
pub struct Block {
    pub stmts: Vec<Stmt>,
    pub span: Span,
}

/// A statement. Its span runs from its first token to its `;` or closing
/// `}`.
#[derive(Debug, Clone, PartialEq)]
pub struct Stmt {
    pub kind: StmtKind,
    pub span: Span,
}

/// The statement forms of §3, §6, §7 and §9.
#[derive(Debug, Clone, PartialEq)]
pub enum StmtKind {
    /// `use a::b::c;` or `use a::b::{c, d};`
    Use(UseDecl),
    /// `poo [mut] name[: T] = value;`
    Let {
        name: Ident,
        mutable: bool,
        ty: Option<Type>,
        value: Expr,
    },
    /// `target op value;`, such as `x = 1;` or `m["k"][0] += 2;`
    Assign {
        target: Place,
        op: AssignOp,
        value: Expr,
    },
    /// An expression followed by `;`, such as `v.push(1);`.
    Expr(Expr),
    /// `if cond { ... } [else ...]`
    If {
        cond: Expr,
        then_block: Block,
        else_branch: Option<Box<Else>>,
    },
    /// `while cond { ... }`
    While { cond: Expr, body: Block },
    /// `for var in iter { ... }`
    For { var: Ident, iter: Expr, body: Block },
    /// `break;`
    Break,
    /// `continue;`
    Continue,
    /// `return;` or `return value;`
    Return(Option<Expr>),
    /// `poof name(params) [-> T] { ... }`, only at the top level.
    Fn(FnDecl),
    /// A block statement: `{` at the start of a statement.
    Block(Block),
}

/// The `else` part of an `if`.
#[derive(Debug, Clone, PartialEq)]
pub enum Else {
    /// `else { ... }`
    Block(Block),
    /// `else if ...`: the statement is always a [`StmtKind::If`].
    If(Stmt),
}

/// `poof name(params) [-> ret] { body }`
#[derive(Debug, Clone, PartialEq)]
pub struct FnDecl {
    pub name: Ident,
    pub params: Vec<Param>,
    /// The declared return type; `None` means the function returns `null`.
    pub ret: Option<Type>,
    pub body: Block,
}

/// `[mut] name: T`. Parameter types are required.
#[derive(Debug, Clone, PartialEq)]
pub struct Param {
    pub name: Ident,
    pub mutable: bool,
    pub ty: Type,
}

/// A `use` declaration.
///
/// `use a::b::c;` has `path` `[a, b, c]` and no `items`.
/// `use a::b::{c, d};` has `path` `[a, b]` and `items` `[c, d]`.
#[derive(Debug, Clone, PartialEq)]
pub struct UseDecl {
    pub path: Vec<Ident>,
    pub items: Option<Vec<Ident>>,
}

/// An assignment target: a binding, optionally followed by index
/// expressions, such as `x`, `v[i]`, `grid[i][j]` or `m["k"]`.
#[derive(Debug, Clone, PartialEq)]
pub struct Place {
    pub root: Ident,
    /// The index expressions, outermost first: `m["a"][0]` has `["a", 0]`.
    pub indices: Vec<Expr>,
    pub span: Span,
}

/// The operator of an assignment statement.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AssignOp {
    /// `=`
    Set,
    /// `+=`
    Add,
    /// `-=`
    Sub,
    /// `*=`
    Mul,
    /// `/=`
    Div,
    /// `%=`
    Rem,
}

impl AssignOp {
    /// The operator as written, such as `+=`.
    pub const fn symbol(self) -> &'static str {
        match self {
            AssignOp::Set => "=",
            AssignOp::Add => "+=",
            AssignOp::Sub => "-=",
            AssignOp::Mul => "*=",
            AssignOp::Div => "/=",
            AssignOp::Rem => "%=",
        }
    }
}

/// An expression.
#[derive(Debug, Clone, PartialEq)]
pub struct Expr {
    pub kind: ExprKind,
    /// The expression's source text, including any parentheses around it.
    pub span: Span,
}

/// The expression forms of §4 and §5.
#[derive(Debug, Clone, PartialEq)]
pub enum ExprKind {
    Null,
    Bool(bool),
    Int(i64),
    Float(f64),
    Str(String),
    /// `[a, b, c]`
    Vec(Vec<Expr>),
    /// `{key: value, "key": value}`, entries in source order.
    Map(Vec<(MapKey, Expr)>),
    /// A name, such as `total`.
    Ident(String),
    /// A module path with two or more segments, such as `std::math::sqrt`.
    Path(Vec<Ident>),
    /// `-x` or `!x`
    Unary {
        op: UnOp,
        expr: Box<Expr>,
    },
    /// `lhs op rhs`
    Binary {
        op: BinOp,
        lhs: Box<Expr>,
        rhs: Box<Expr>,
    },
    /// `start..end`
    Range {
        start: Box<Expr>,
        end: Box<Expr>,
    },
    /// `callee(args)`
    Call {
        callee: Box<Expr>,
        args: Vec<Expr>,
    },
    /// `receiver.name(args)`
    Method {
        receiver: Box<Expr>,
        name: Ident,
        args: Vec<Expr>,
    },
    /// `target[index]`
    Index {
        target: Box<Expr>,
        index: Box<Expr>,
    },
    /// `target.name` without a call. It parses, and the runtime rejects it
    /// (§4.5): maps use `m["name"]`.
    Field {
        target: Box<Expr>,
        name: Ident,
    },
}

/// A map literal key, from a string literal or a bare name. It is never
/// evaluated: `{x: 1}` has the key `"x"` whatever `x` is bound to.
#[derive(Debug, Clone, PartialEq)]
pub struct MapKey {
    pub name: String,
    pub span: Span,
}

/// A prefix operator.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UnOp {
    /// `-`
    Neg,
    /// `!`
    Not,
}

impl UnOp {
    /// The operator as written, such as `!`.
    pub const fn symbol(self) -> &'static str {
        match self {
            UnOp::Neg => "-",
            UnOp::Not => "!",
        }
    }
}

/// A binary operator. Ranges (`..`) are [`ExprKind::Range`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BinOp {
    Add,
    Sub,
    Mul,
    Div,
    Rem,
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
    And,
    Or,
    /// `??`
    Coalesce,
}

impl BinOp {
    /// The operator as written, such as `??`.
    pub const fn symbol(self) -> &'static str {
        match self {
            BinOp::Add => "+",
            BinOp::Sub => "-",
            BinOp::Mul => "*",
            BinOp::Div => "/",
            BinOp::Rem => "%",
            BinOp::Eq => "==",
            BinOp::Ne => "!=",
            BinOp::Lt => "<",
            BinOp::Le => "<=",
            BinOp::Gt => ">",
            BinOp::Ge => ">=",
            BinOp::And => "&&",
            BinOp::Or => "||",
            BinOp::Coalesce => "??",
        }
    }
}

/// The source form of a type, such as `map[str, vec[int]]?`.
impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.kind {
            TypeKind::Int => f.write_str("int"),
            TypeKind::Float => f.write_str("float"),
            TypeKind::Bool => f.write_str("bool"),
            TypeKind::Str => f.write_str("str"),
            TypeKind::Null => f.write_str("null"),
            TypeKind::Any => f.write_str("any"),
            TypeKind::Range => f.write_str("range"),
            TypeKind::Vec(element) => write!(f, "vec[{element}]"),
            TypeKind::Map { key, value } => write!(f, "map[{key}, {value}]"),
            TypeKind::Optional(inner) => write!(f, "{inner}?"),
        }
    }
}

// ---------------------------------------------------------------------------
// S-expressions
// ---------------------------------------------------------------------------

impl Program {
    /// Every statement's [`Stmt::sexpr`], separated by spaces.
    pub fn sexpr(&self) -> String {
        join(self.stmts.iter().map(Stmt::sexpr), " ")
    }
}

impl Block {
    /// `{` and `}` around the statements' S-expressions, such as
    /// `{(poo x 1) (call f x)}`.
    pub fn sexpr(&self) -> String {
        format!("{{{}}}", join(self.stmts.iter().map(Stmt::sexpr), " "))
    }
}

impl Stmt {
    /// A compact S-expression:
    ///
    /// | Statement | S-expression |
    /// |---|---|
    /// | `use std::math::{sqrt, PI};` | `(use std::math::{sqrt PI})` |
    /// | `poo mut x: int = 1;` | `(poo mut x: int 1)` |
    /// | `v[0] += 1;` | `(+= (index v 0) 1)` |
    /// | `f(x);` | `(call f x)` |
    /// | `if a { } else if b { } else { }` | `(if a {} else (if b {} else {}))` |
    /// | `while c { }` | `(while c {})` |
    /// | `for i in 0..n { }` | `(for i (.. 0 n) {})` |
    /// | `break;` / `continue;` | `(break)` / `(continue)` |
    /// | `return x;` | `(return x)` |
    /// | `poof f(mut a: int) -> int { }` | `(poof f (mut a: int) -> int {})` |
    pub fn sexpr(&self) -> String {
        match &self.kind {
            StmtKind::Use(decl) => {
                let path = join(decl.path.iter().map(|ident| ident.name.clone()), "::");
                match &decl.items {
                    None => format!("(use {path})"),
                    Some(items) => {
                        let items = join(items.iter().map(|ident| ident.name.clone()), " ");
                        format!("(use {path}::{{{items}}})")
                    }
                }
            }
            StmtKind::Let {
                name,
                mutable,
                ty,
                value,
            } => {
                let mutable = if *mutable { "mut " } else { "" };
                let ty = ty.as_ref().map_or(String::new(), |ty| format!(": {ty}"));
                format!("(poo {mutable}{}{ty} {})", name.name, value.sexpr())
            }
            StmtKind::Assign { target, op, value } => {
                format!("({} {} {})", op.symbol(), target.sexpr(), value.sexpr())
            }
            StmtKind::Expr(expr) => expr.sexpr(),
            StmtKind::If {
                cond,
                then_block,
                else_branch,
            } => {
                let otherwise = match else_branch.as_deref() {
                    None => String::new(),
                    Some(Else::Block(block)) => format!(" else {}", block.sexpr()),
                    Some(Else::If(stmt)) => format!(" else {}", stmt.sexpr()),
                };
                format!("(if {} {}{otherwise})", cond.sexpr(), then_block.sexpr())
            }
            StmtKind::While { cond, body } => {
                format!("(while {} {})", cond.sexpr(), body.sexpr())
            }
            StmtKind::For { var, iter, body } => {
                format!("(for {} {} {})", var.name, iter.sexpr(), body.sexpr())
            }
            StmtKind::Break => "(break)".to_string(),
            StmtKind::Continue => "(continue)".to_string(),
            StmtKind::Return(None) => "(return)".to_string(),
            StmtKind::Return(Some(value)) => format!("(return {})", value.sexpr()),
            StmtKind::Fn(decl) => {
                let params = join(
                    decl.params.iter().map(|param| {
                        let mutable = if param.mutable { "mut " } else { "" };
                        format!("{mutable}{}: {}", param.name.name, param.ty)
                    }),
                    ", ",
                );
                let ret = decl
                    .ret
                    .as_ref()
                    .map_or(String::new(), |ty| format!(" -> {ty}"));
                format!(
                    "(poof {} ({params}){ret} {})",
                    decl.name.name,
                    decl.body.sexpr()
                )
            }
            StmtKind::Block(block) => block.sexpr(),
        }
    }
}

impl Place {
    /// The target as an S-expression, such as `(index (index m "a") 0)`.
    pub fn sexpr(&self) -> String {
        self.indices
            .iter()
            .fold(self.root.name.clone(), |target, index| {
                format!("(index {target} {})", index.sexpr())
            })
    }
}

impl Expr {
    /// A compact S-expression:
    ///
    /// | Expression | S-expression |
    /// |---|---|
    /// | `1 + 2 * 3` | `(+ 1 (* 2 3))` |
    /// | `-x` | `(- x)` |
    /// | `a ?? b` | `(?? a b)` |
    /// | `0..n` | `(.. 0 n)` |
    /// | `f(1, 2)` | `(call f 1 2)` |
    /// | `v.push(1)` | `(method v push 1)` |
    /// | `v[0]` | `(index v 0)` |
    /// | `a.b` | `(field a b)` |
    /// | `std::math::PI` | `std::math::PI` |
    /// | `[1, 2]` | `[1 2]` |
    /// | `{a: 1, "b c": 2}` | `{a: 1, "b c": 2}` |
    /// | `"hi"`, `2.5`, `null` | `"hi"`, `2.5`, `null` |
    pub fn sexpr(&self) -> String {
        match &self.kind {
            ExprKind::Null => "null".to_string(),
            ExprKind::Bool(value) => value.to_string(),
            ExprKind::Int(value) => value.to_string(),
            ExprKind::Float(value) => format!("{value:?}"),
            ExprKind::Str(value) => format!("{value:?}"),
            ExprKind::Vec(elements) => {
                format!("[{}]", join(elements.iter().map(Expr::sexpr), " "))
            }
            ExprKind::Map(entries) => {
                let entries = entries
                    .iter()
                    .map(|(key, value)| format!("{}: {}", key.sexpr(), value.sexpr()));
                format!("{{{}}}", join(entries, ", "))
            }
            ExprKind::Ident(name) => name.clone(),
            ExprKind::Path(segments) => join(segments.iter().map(|ident| ident.name.clone()), "::"),
            ExprKind::Unary { op, expr } => format!("({} {})", op.symbol(), expr.sexpr()),
            ExprKind::Binary { op, lhs, rhs } => {
                format!("({} {} {})", op.symbol(), lhs.sexpr(), rhs.sexpr())
            }
            ExprKind::Range { start, end } => format!("(.. {} {})", start.sexpr(), end.sexpr()),
            ExprKind::Call { callee, args } => call_sexpr("call", &callee.sexpr(), None, args),
            ExprKind::Method {
                receiver,
                name,
                args,
            } => call_sexpr("method", &receiver.sexpr(), Some(&name.name), args),
            ExprKind::Index { target, index } => {
                format!("(index {} {})", target.sexpr(), index.sexpr())
            }
            ExprKind::Field { target, name } => {
                format!("(field {} {})", target.sexpr(), name.name)
            }
        }
    }
}

impl MapKey {
    /// The key as written in an S-expression: bare if it is an identifier,
    /// quoted otherwise.
    fn sexpr(&self) -> String {
        let mut chars = self.name.chars();
        let bare = chars
            .next()
            .is_some_and(|first| first.is_ascii_alphabetic() || first == '_')
            && chars.all(|ch| ch.is_ascii_alphanumeric() || ch == '_');
        if bare {
            self.name.clone()
        } else {
            format!("{:?}", self.name)
        }
    }
}

/// `(head target [name] args...)`
fn call_sexpr(head: &str, target: &str, name: Option<&str>, args: &[Expr]) -> String {
    let mut out = format!("({head} {target}");
    if let Some(name) = name {
        out.push(' ');
        out.push_str(name);
    }
    for arg in args {
        out.push(' ');
        out.push_str(&arg.sexpr());
    }
    out.push(')');
    out
}

fn join(parts: impl Iterator<Item = String>, separator: &str) -> String {
    parts.collect::<Vec<_>>().join(separator)
}
