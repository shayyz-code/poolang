//! Specs for the v0.2 syntax tree (`spec_ast_*`) and parser (`spec_parser_*`).
//!
//! The v0.2 core is built next to the v0.1 interpreter, whose specs live in
//! `tests/language_specs/` until the cutover. The contract is
//! `docs/src/reference/language.md`, §3 to §9.

use poo::diag::Span;
use poo::syntax::ast::{
    AssignOp, BinOp, Block, Else, Expr, ExprKind, FnDecl, Ident, MapKey, Param, Place, Program,
    Stmt, StmtKind, Type, TypeKind, UnOp, UseDecl,
};

// ---------------------------------------------------------------------------
// AST helpers: nodes built by hand, all at an empty span
// ---------------------------------------------------------------------------

const AT: Span = Span::point(0);

fn e(kind: ExprKind) -> Expr {
    Expr { kind, span: AT }
}

fn b(expr: Expr) -> Box<Expr> {
    Box::new(expr)
}

fn int(value: i64) -> Expr {
    e(ExprKind::Int(value))
}

fn var(name: &str) -> Expr {
    e(ExprKind::Ident(name.to_string()))
}

fn id(name: &str) -> Ident {
    Ident {
        name: name.to_string(),
        span: AT,
    }
}

fn key(name: &str) -> MapKey {
    MapKey {
        name: name.to_string(),
        span: AT,
    }
}

fn ty(kind: TypeKind) -> Type {
    Type { kind, span: AT }
}

fn s(kind: StmtKind) -> Stmt {
    Stmt { kind, span: AT }
}

fn block(stmts: Vec<Stmt>) -> Block {
    Block { stmts, span: AT }
}

fn binary(op: BinOp, lhs: Expr, rhs: Expr) -> Expr {
    e(ExprKind::Binary {
        op,
        lhs: b(lhs),
        rhs: b(rhs),
    })
}

// ---------------------------------------------------------------------------
// AST: S-expressions, type display and operator symbols
// ---------------------------------------------------------------------------

#[test]
fn spec_ast_sexpr_shows_operator_nesting() {
    let expr = binary(BinOp::Add, int(1), binary(BinOp::Mul, int(2), int(3)));

    assert_eq!(expr.sexpr(), "(+ 1 (* 2 3))");
}

#[test]
fn spec_ast_sexpr_covers_every_literal() {
    let cases = [
        (e(ExprKind::Null), "null"),
        (e(ExprKind::Bool(true)), "true"),
        (e(ExprKind::Bool(false)), "false"),
        (int(-7), "-7"),
        (e(ExprKind::Float(2.5)), "2.5"),
        (e(ExprKind::Float(1.0)), "1.0"),
        (e(ExprKind::Str("a \"b\"\n".to_string())), r#""a \"b\"\n""#),
        (e(ExprKind::Vec(vec![])), "[]"),
        (e(ExprKind::Vec(vec![int(1), int(2)])), "[1 2]"),
        (e(ExprKind::Map(vec![])), "{}"),
        (
            e(ExprKind::Map(vec![
                (key("a"), int(1)),
                (key("b c"), int(2)),
            ])),
            r#"{a: 1, "b c": 2}"#,
        ),
    ];

    for (expr, expected) in cases {
        assert_eq!(expr.sexpr(), expected);
    }
}

#[test]
fn spec_ast_sexpr_covers_every_compound_expression() {
    let cases = [
        (var("total"), "total"),
        (
            e(ExprKind::Path(vec![id("std"), id("math"), id("PI")])),
            "std::math::PI",
        ),
        (
            e(ExprKind::Unary {
                op: UnOp::Neg,
                expr: b(var("x")),
            }),
            "(- x)",
        ),
        (
            e(ExprKind::Unary {
                op: UnOp::Not,
                expr: b(var("done")),
            }),
            "(! done)",
        ),
        (binary(BinOp::Coalesce, var("a"), var("b")), "(?? a b)"),
        (
            e(ExprKind::Range {
                start: b(int(0)),
                end: b(var("n")),
            }),
            "(.. 0 n)",
        ),
        (
            e(ExprKind::Call {
                callee: b(var("f")),
                args: vec![int(1), int(2)],
            }),
            "(call f 1 2)",
        ),
        (
            e(ExprKind::Call {
                callee: b(var("f")),
                args: vec![],
            }),
            "(call f)",
        ),
        (
            e(ExprKind::Method {
                receiver: b(var("v")),
                name: id("push"),
                args: vec![int(1)],
            }),
            "(method v push 1)",
        ),
        (
            e(ExprKind::Index {
                target: b(var("v")),
                index: b(int(0)),
            }),
            "(index v 0)",
        ),
        (
            e(ExprKind::Field {
                target: b(var("a")),
                name: id("b"),
            }),
            "(field a b)",
        ),
    ];

    for (expr, expected) in cases {
        assert_eq!(expr.sexpr(), expected);
    }
}

#[test]
fn spec_ast_operators_know_their_symbols() {
    let binary = [
        (BinOp::Add, "+"),
        (BinOp::Sub, "-"),
        (BinOp::Mul, "*"),
        (BinOp::Div, "/"),
        (BinOp::Rem, "%"),
        (BinOp::Eq, "=="),
        (BinOp::Ne, "!="),
        (BinOp::Lt, "<"),
        (BinOp::Le, "<="),
        (BinOp::Gt, ">"),
        (BinOp::Ge, ">="),
        (BinOp::And, "&&"),
        (BinOp::Or, "||"),
        (BinOp::Coalesce, "??"),
    ];
    for (op, symbol) in binary {
        assert_eq!(op.symbol(), symbol);
    }
    assert_eq!(UnOp::Neg.symbol(), "-");
    assert_eq!(UnOp::Not.symbol(), "!");
    let assign = [
        (AssignOp::Set, "="),
        (AssignOp::Add, "+="),
        (AssignOp::Sub, "-="),
        (AssignOp::Mul, "*="),
        (AssignOp::Div, "/="),
        (AssignOp::Rem, "%="),
    ];
    for (op, symbol) in assign {
        assert_eq!(op.symbol(), symbol);
    }
}

#[test]
fn spec_ast_type_displays_in_source_form() {
    let map = ty(TypeKind::Map {
        key: Box::new(ty(TypeKind::Str)),
        value: Box::new(ty(TypeKind::Vec(Box::new(ty(TypeKind::Optional(
            Box::new(ty(TypeKind::Int)),
        )))))),
    });
    let cases = [
        (ty(TypeKind::Int), "int"),
        (ty(TypeKind::Float), "float"),
        (ty(TypeKind::Bool), "bool"),
        (ty(TypeKind::Str), "str"),
        (ty(TypeKind::Null), "null"),
        (ty(TypeKind::Any), "any"),
        (ty(TypeKind::Range), "range"),
        (
            ty(TypeKind::Optional(Box::new(map))),
            "map[str, vec[int?]]?",
        ),
    ];

    for (ty, expected) in cases {
        assert_eq!(ty.to_string(), expected);
    }
}

#[test]
fn spec_ast_stmt_sexpr_covers_every_statement_form() {
    let print_x = s(StmtKind::Expr(e(ExprKind::Call {
        callee: b(var("println")),
        args: vec![var("x")],
    })));
    let cases = [
        (
            s(StmtKind::Use(UseDecl {
                path: vec![id("std"), id("json")],
                items: None,
            })),
            "(use std::json)",
        ),
        (
            s(StmtKind::Use(UseDecl {
                path: vec![id("std"), id("math")],
                items: Some(vec![id("sqrt"), id("PI")]),
            })),
            "(use std::math::{sqrt PI})",
        ),
        (
            s(StmtKind::Let {
                name: id("x"),
                mutable: false,
                ty: None,
                value: int(1),
            }),
            "(poo x 1)",
        ),
        (
            s(StmtKind::Let {
                name: id("best"),
                mutable: true,
                ty: Some(ty(TypeKind::Optional(Box::new(ty(TypeKind::Float))))),
                value: e(ExprKind::Null),
            }),
            "(poo mut best: float? null)",
        ),
        (
            s(StmtKind::Assign {
                target: Place {
                    root: id("m"),
                    indices: vec![e(ExprKind::Str("a".to_string())), int(0)],
                    span: AT,
                },
                op: AssignOp::Add,
                value: int(1),
            }),
            r#"(+= (index (index m "a") 0) 1)"#,
        ),
        (print_x.clone(), "(call println x)"),
        (
            s(StmtKind::If {
                cond: var("a"),
                then_block: block(vec![print_x.clone()]),
                else_branch: Some(Box::new(Else::If(s(StmtKind::If {
                    cond: var("b"),
                    then_block: block(vec![]),
                    else_branch: Some(Box::new(Else::Block(block(vec![s(StmtKind::Break)])))),
                })))),
            }),
            "(if a {(call println x)} else (if b {} else {(break)}))",
        ),
        (
            s(StmtKind::While {
                cond: var("c"),
                body: block(vec![s(StmtKind::Continue)]),
            }),
            "(while c {(continue)})",
        ),
        (
            s(StmtKind::For {
                var: id("i"),
                iter: e(ExprKind::Range {
                    start: b(int(0)),
                    end: b(var("n")),
                }),
                body: block(vec![]),
            }),
            "(for i (.. 0 n) {})",
        ),
        (s(StmtKind::Return(None)), "(return)"),
        (s(StmtKind::Return(Some(var("x")))), "(return x)"),
        (
            s(StmtKind::Fn(FnDecl {
                name: id("add"),
                params: vec![
                    Param {
                        name: id("a"),
                        mutable: true,
                        ty: ty(TypeKind::Int),
                    },
                    Param {
                        name: id("b"),
                        mutable: false,
                        ty: ty(TypeKind::Vec(Box::new(ty(TypeKind::Any)))),
                    },
                ],
                ret: Some(ty(TypeKind::Int)),
                body: block(vec![s(StmtKind::Return(Some(var("a"))))]),
            })),
            "(poof add (mut a: int, b: vec[any]) -> int {(return a)})",
        ),
        (
            s(StmtKind::Fn(FnDecl {
                name: id("greet"),
                params: vec![],
                ret: None,
                body: block(vec![]),
            })),
            "(poof greet () {})",
        ),
        (
            s(StmtKind::Block(block(vec![print_x.clone()]))),
            "{(call println x)}",
        ),
    ];

    for (stmt, expected) in cases {
        assert_eq!(stmt.sexpr(), expected);
    }
}

#[test]
fn spec_ast_program_sexpr_joins_its_statements() {
    let program = Program {
        stmts: vec![
            s(StmtKind::Let {
                name: id("x"),
                mutable: false,
                ty: None,
                value: int(1),
            }),
            s(StmtKind::Return(Some(var("x")))),
        ],
    };

    assert_eq!(program.sexpr(), "(poo x 1) (return x)");
    assert_eq!(Program { stmts: vec![] }.sexpr(), "");
}
