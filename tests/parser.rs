//! Specs for the v0.2 syntax tree (`spec_ast_*`) and parser (`spec_parser_*`).
//!
//! The v0.2 core is built next to the v0.1 interpreter, whose specs live in
//! `tests/language_specs/` until the cutover. The contract is
//! `docs/src/reference/language.md`, §3 to §9.

use poo::diag::{Code, Diagnostic, Span, codes};
use poo::syntax::ast::{
    AssignOp, BinOp, Block, Else, Expr, ExprKind, FnDecl, Ident, MapKey, Param, Place, Program,
    Stmt, StmtKind, Type, TypeKind, UnOp, UseDecl,
};
use poo::syntax::{MAX_NESTING, parse};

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

// ---------------------------------------------------------------------------
// Parser helpers
// ---------------------------------------------------------------------------

/// The program `src`, which must parse.
fn program(src: &str) -> Program {
    parse(src).unwrap_or_else(|error| panic!("{}", error.render(src, "test.poo")))
}

/// The S-expression of the program `src`.
fn sexpr(src: &str) -> String {
    program(src).sexpr()
}

/// The expression `src`, parsed as `return src;` so that `{` starts a map.
fn expr(src: &str) -> Expr {
    let wrapped = format!("return {src};");
    let mut stmts = program(&wrapped).stmts;
    assert_eq!(stmts.len(), 1, "{src}");
    match stmts.pop().map(|stmt| stmt.kind) {
        Some(StmtKind::Return(Some(expr))) => expr,
        other => panic!("expected `return <expr>;`, got {other:?}"),
    }
}

/// The S-expression of the expression `src`.
fn ex(src: &str) -> String {
    expr(src).sexpr()
}

/// The diagnostic for `src`, which must fail to parse.
fn error(src: &str) -> Diagnostic {
    match parse(src) {
        Ok(program) => panic!("expected an error for {src:?}, got {}", program.sexpr()),
        Err(error) => error,
    }
}

/// The source text under `span`.
fn text(src: &str, span: Span) -> &str {
    &src[span.start as usize..span.end as usize]
}

/// The source text under the diagnostic's span.
fn spanned<'a>(src: &'a str, error: &Diagnostic) -> &'a str {
    text(
        src,
        error.span.expect("parser diagnostics always have a span"),
    )
}

fn hint(error: &Diagnostic) -> &str {
    error.hint.as_deref().expect("expected a hint")
}

/// Checks the code and the text under the span of the error for `src`, and
/// returns the error.
#[track_caller]
fn fails(src: &str, code: Code, at: &str) -> Diagnostic {
    let error = error(src);
    assert_eq!(
        error.code,
        code,
        "wrong code for {src:?}: {}",
        error.render(src, "test.poo")
    );
    assert_eq!(
        spanned(src, &error),
        at,
        "wrong span for {src:?}: {}",
        error.render(src, "test.poo")
    );
    error
}

fn only_stmt(src: &str) -> Stmt {
    let mut stmts = program(src).stmts;
    assert_eq!(stmts.len(), 1, "{src}");
    stmts.pop().expect("one statement")
}

// ---------------------------------------------------------------------------
// Diagnostic codes
// ---------------------------------------------------------------------------

#[test]
fn spec_parser_codes_are_in_the_catalogue() {
    let parser_codes = [
        (codes::SLIP_OPERATOR, "E0201"),
        (codes::UNEXPECTED_TOKEN, "E0202"),
        (codes::MISSING_SEMICOLON, "E0203"),
        (codes::SLIP_WORD, "E0204"),
        (codes::SLIP_TYPE_NAME, "E0205"),
        (codes::RESERVED_KEYWORD, "E0206"),
        (codes::NON_ASSOCIATIVE_CHAIN, "E0207"),
        (codes::NESTING_TOO_DEEP, "E0208"),
        (codes::INVALID_ASSIGNMENT_TARGET, "E0209"),
        (codes::MISPLACED_DECLARATION, "E0210"),
        (codes::LOOP_CONTROL_OUTSIDE_LOOP, "E0211"),
        (codes::DUPLICATE_MAP_KEY, "E0212"),
        (codes::TERNARY_OPERATOR, "E0213"),
        (codes::ASSIGNMENT_IN_EXPRESSION, "E0214"),
        (codes::UNKNOWN_TYPE, "E0215"),
    ];

    for (code, text) in parser_codes {
        assert_eq!(code.as_str(), text);
        assert!(codes::ALL.contains(&code), "{text} missing from codes::ALL");
    }
    let all: Vec<&str> = codes::ALL.iter().map(|code| code.as_str()).collect();
    let mut sorted = all.clone();
    sorted.sort_unstable();
    assert_eq!(all, sorted, "codes::ALL must be in numeric order");
}

#[test]
fn spec_parser_lexer_errors_pass_through() {
    let error = fails("x++;", codes::SLIP_OPERATOR, "++");

    assert_eq!(hint(&error), "write `x += 1;` to add one");
    fails("poo s = \"abc", codes::UNTERMINATED_STRING, "\"");
}

// ---------------------------------------------------------------------------
// Programs and literals
// ---------------------------------------------------------------------------

#[test]
fn spec_parser_empty_source_is_an_empty_program() {
    assert_eq!(program(""), Program { stmts: vec![] });
    assert_eq!(
        program("  // only a comment\n/* and a block */\n").stmts,
        []
    );
    assert_eq!(program("\u{FEFF}").stmts, []);
}

#[test]
fn spec_parser_parses_scalar_literals() {
    let cases = [
        ("null", "null"),
        ("true", "true"),
        ("false", "false"),
        ("42", "42"),
        ("1_000", "1000"),
        ("2.5", "2.5"),
        ("1e3", "1000.0"),
        ("\"hi\"", "\"hi\""),
        ("'it\\'s'", "\"it's\""),
    ];

    for (src, expected) in cases {
        assert_eq!(ex(src), expected, "{src}");
    }
}

#[test]
fn spec_parser_parses_vec_literals() {
    assert_eq!(ex("[]"), "[]");
    assert_eq!(ex("[1, 2, 3]"), "[1 2 3]");
    assert_eq!(ex("[1, [2, []], \"x\"]"), "[1 [2 []] \"x\"]");
    assert_eq!(ex("[1 + 2, f(x)]"), "[(+ 1 2) (call f x)]");
}

#[test]
fn spec_parser_parses_map_literals_in_source_order() {
    let parsed = expr("{zeta: 1, \"alpha\": 2, 'mid': 3}");

    let ExprKind::Map(entries) = parsed.kind else {
        panic!("expected a map, got {parsed:?}");
    };
    let keys: Vec<&str> = entries.iter().map(|(key, _)| key.name.as_str()).collect();
    assert_eq!(keys, ["zeta", "alpha", "mid"]);
    assert_eq!(ex("{}"), "{}");
    assert_eq!(ex("{a: {b: [1]}}"), "{a: {b: [1]}}");
}

#[test]
fn spec_parser_map_keys_are_names_or_strings_and_never_evaluated() {
    assert_eq!(ex("{x: x, \"two words\": 2}"), "{x: x, \"two words\": 2}");
    let src = "return {name: 1, \"q\": 2};";
    let StmtKind::Return(Some(Expr {
        kind: ExprKind::Map(entries),
        ..
    })) = only_stmt(src).kind
    else {
        panic!("expected a map");
    };
    let spans: Vec<&str> = entries.iter().map(|(key, _)| text(src, key.span)).collect();
    assert_eq!(spans, ["name", "\"q\""]);
}

#[test]
fn spec_parser_map_keys_may_be_keywords_slip_words_and_type_names() {
    assert_eq!(
        ex("{if: 1, poo: 2, null: 3, true: 4, and: 5, let: 6, map: 7, str: 8}"),
        "{if: 1, poo: 2, null: 3, true: 4, and: 5, let: 6, map: 7, str: 8}"
    );
}

#[test]
fn spec_parser_rejects_duplicate_map_keys() {
    let src = "poo m = {a: 1, b: 2, \"a\": 3};";
    let error = fails(src, codes::DUPLICATE_MAP_KEY, "\"a\"");

    assert!(error.message.contains("`a`"), "{}", error.message);
    assert!(!hint(&error).is_empty());
    fails("return {x: 1, x: 2};", codes::DUPLICATE_MAP_KEY, "x");
    // The same key in two different maps is fine.
    assert_eq!(ex("[{a: 1}, {a: 2}]"), "[{a: 1} {a: 2}]");
}

#[test]
fn spec_parser_rejects_non_string_map_keys() {
    let error = fails("return {1: \"one\"};", codes::UNEXPECTED_TOKEN, "1");

    assert!(hint(&error).contains("\"1\""), "{}", hint(&error));
}

#[test]
fn spec_parser_map_entries_need_a_colon() {
    let error = fails("return {a = 1};", codes::UNEXPECTED_TOKEN, "=");

    assert!(hint(&error).contains("key: value"), "{}", hint(&error));
    fails("return {a, b};", codes::UNEXPECTED_TOKEN, ",");
}

#[test]
fn spec_parser_json_documents_parse_as_literals() {
    let json = r#"{
        "name": "Ada",
        "age": 36,
        "score": -1.5e3,
        "tags": ["x", "yé", []],
        "nested": {"ok": true, "none": null, "empty": {}},
        "list": [1, -2, 3.25, false]
    }"#;

    assert_eq!(
        ex(json),
        "{name: \"Ada\", age: 36, score: (- 1500.0), tags: [\"x\" \"yé\" []], \
         nested: {ok: true, none: null, empty: {}}, list: [1 (- 2) 3.25 false]}"
    );
    assert_eq!(ex("[1, {\"a\": [true]}]"), "[1 {a: [true]}]");
}

// ---------------------------------------------------------------------------
// Expressions: precedence and associativity
// ---------------------------------------------------------------------------

#[test]
fn spec_parser_precedence_follows_the_reference_table() {
    let cases = [
        ("1 + 2 * 3", "(+ 1 (* 2 3))"),
        ("1 * 2 + 3", "(+ (* 1 2) 3)"),
        ("a % b - c / d", "(- (% a b) (/ c d))"),
        ("a + b .. c * d", "(.. (+ a b) (* c d))"),
        ("a < b .. c", "(< a (.. b c))"),
        ("a .. b < c", "(< (.. a b) c)"),
        ("a == b < c", "(== a (< b c))"),
        ("a && b == c", "(&& a (== b c))"),
        ("a || b && c", "(|| a (&& b c))"),
        ("a ?? b || c", "(?? a (|| b c))"),
        ("a || b ?? c", "(?? (|| a b) c)"),
        ("-a * b", "(* (- a) b)"),
        ("!a && b", "(&& (! a) b)"),
        ("!a == b", "(== (! a) b)"),
        ("-x.abs()", "(- (method x abs))"),
        ("-v[0]", "(- (index v 0))"),
        ("!f(x)", "(! (call f x))"),
        ("(1 + 2) * 3", "(* (+ 1 2) 3)"),
        ("-(a + b)", "(- (+ a b))"),
        ("a ?? b ?? c", "(?? (?? a b) c)"),
        (
            "order[\"status\"] == \"paid\" && !(order.get(\"refunded\") ?? false)",
            "(&& (== (index order \"status\") \"paid\") (! (?? (method order get \"refunded\") false)))",
        ),
    ];

    for (src, expected) in cases {
        assert_eq!(ex(src), expected, "{src}");
    }
}

#[test]
fn spec_parser_left_associative_operators_group_to_the_left() {
    let cases = [
        ("1 - 2 - 3", "(- (- 1 2) 3)"),
        ("a / b * c % d", "(% (* (/ a b) c) d)"),
        ("a + b - c + d", "(+ (- (+ a b) c) d)"),
        ("a && b && c", "(&& (&& a b) c)"),
        ("a || b || c", "(|| (|| a b) c)"),
        ("a ?? b ?? c", "(?? (?? a b) c)"),
    ];

    for (src, expected) in cases {
        assert_eq!(ex(src), expected, "{src}");
    }
}

#[test]
fn spec_parser_unary_operators_are_prefix_and_nest() {
    assert_eq!(ex("!!done"), "(! (! done))");
    assert_eq!(ex("- -1"), "(- (- 1))");
    assert_eq!(ex("-!x"), "(- (! x))");
    assert_eq!(ex("-1..5"), "(.. (- 1) 5)");
}

#[test]
fn spec_parser_postfix_operators_chain_left_to_right() {
    let cases = [
        ("f(1)(2)", "(call (call f 1) 2)"),
        ("v[0][1]", "(index (index v 0) 1)"),
        ("a.b(1)[0].c()", "(method (index (method a b 1) 0) c)"),
        (
            "s.trim().split(\",\")",
            "(method (method s trim) split \",\")",
        ),
        ("f()", "(call f)"),
        ("1.to_float()", "(method 1 to_float)"),
        ("(0..10).step(2)", "(method (.. 0 10) step 2)"),
        ("[1, 2].len()", "(method [1 2] len)"),
        ("{a: 1}[\"a\"]", "(index {a: 1} \"a\")"),
        ("\"x\".len()", "(method \"x\" len)"),
    ];

    for (src, expected) in cases {
        assert_eq!(ex(src), expected, "{src}");
    }
}

#[test]
fn spec_parser_field_access_without_a_call_parses() {
    assert_eq!(ex("a.b"), "(field a b)");
    assert_eq!(ex("a.b.c"), "(field (field a b) c)");
    assert_eq!(ex("a.b.c()"), "(method (field a b) c)");
}

#[test]
fn spec_parser_parses_module_paths() {
    assert_eq!(ex("std::math::PI"), "std::math::PI");
    assert_eq!(ex("std::math::sqrt(2.0)"), "(call std::math::sqrt 2.0)");
    assert_eq!(ex("json::parse(text)"), "(call json::parse text)");
    assert_eq!(
        ex("tools::search({q: \"x\"})"),
        "(call tools::search {q: \"x\"})"
    );
    let ExprKind::Path(segments) = expr("std::math::sqrt").kind else {
        panic!("expected a path");
    };
    let names: Vec<&str> = segments.iter().map(|ident| ident.name.as_str()).collect();
    assert_eq!(names, ["std", "math", "sqrt"]);
}

#[test]
fn spec_parser_path_separator_must_follow_a_name() {
    fails("return f()::x;", codes::UNEXPECTED_TOKEN, "::");
    fails("return std::;", codes::UNEXPECTED_TOKEN, ";");
    fails("return std::if;", codes::UNEXPECTED_TOKEN, "if");
}

#[test]
fn spec_parser_parses_ranges() {
    assert_eq!(ex("0..n"), "(.. 0 n)");
    assert_eq!(ex("a + 1..b * 2"), "(.. (+ a 1) (* b 2))");
    assert_eq!(ex("0..n == r"), "(== (.. 0 n) r)");
}

#[test]
fn spec_parser_parentheses_widen_the_span() {
    let src = "return (a + b) * c;";
    let parsed = expr("(a + b) * c");
    let ExprKind::Binary { lhs, .. } = &parsed.kind else {
        panic!("expected a binary expression");
    };

    assert_eq!(text("return (a + b) * c;", parsed.span), "(a + b) * c");
    assert_eq!(text(src, lhs.span), "(a + b)");
}

#[test]
fn spec_parser_expression_spans_cover_their_source() {
    let src = "return f(1, 2) + v[0].len() * -x;";
    let StmtKind::Return(Some(value)) = only_stmt(src).kind else {
        panic!("expected return");
    };
    let ExprKind::Binary { lhs, rhs, .. } = &value.kind else {
        panic!("expected a binary expression");
    };
    let ExprKind::Binary {
        lhs: method,
        rhs: negated,
        ..
    } = &rhs.kind
    else {
        panic!("expected a binary expression");
    };

    assert_eq!(text(src, value.span), "f(1, 2) + v[0].len() * -x");
    assert_eq!(text(src, lhs.span), "f(1, 2)");
    assert_eq!(text(src, method.span), "v[0].len()");
    assert_eq!(text(src, negated.span), "-x");
    let ExprKind::Method { name, .. } = &method.kind else {
        panic!("expected a method call");
    };
    assert_eq!(text(src, name.span), "len");
}

// ---------------------------------------------------------------------------
// Non-associative operators
// ---------------------------------------------------------------------------

#[test]
fn spec_parser_rejects_chained_comparisons() {
    let error = fails(
        "poo ok = a < b < c;",
        codes::NON_ASSOCIATIVE_CHAIN,
        "a < b < c",
    );

    assert_eq!(hint(&error), "split it: `a < b && b < c`");
    assert!(error.message.contains("`a < b < c`"), "{}", error.message);
}

#[test]
fn spec_parser_chain_hint_uses_the_operands() {
    let error = fails(
        "if 0 <= i < n { }",
        codes::NON_ASSOCIATIVE_CHAIN,
        "0 <= i < n",
    );

    assert_eq!(hint(&error), "split it: `0 <= i && i < n`");
}

#[test]
fn spec_parser_chain_keeps_the_whole_right_operand() {
    let error = fails(
        "if 0 <= i < n - 1 { }",
        codes::NON_ASSOCIATIVE_CHAIN,
        "0 <= i < n - 1",
    );
    assert_eq!(hint(&error), "split it: `0 <= i && i < n - 1`");

    let error = fails(
        "return a == b == c + 1;",
        codes::NON_ASSOCIATIVE_CHAIN,
        "a == b == c + 1",
    );
    assert_eq!(hint(&error), "split it: `a == b && b == c + 1`");

    fails(
        "return a < b < c.len() * 2;",
        codes::NON_ASSOCIATIVE_CHAIN,
        "a < b < c.len() * 2",
    );
    fails(
        "return a < b < c..d;",
        codes::NON_ASSOCIATIVE_CHAIN,
        "a < b < c..d",
    );
    fails(
        "return 0..n..m + 1;",
        codes::NON_ASSOCIATIVE_CHAIN,
        "0..n..m + 1",
    );
    // A lower-precedence operator after the chain is not part of it.
    fails(
        "return a < b < c && d;",
        codes::NON_ASSOCIATIVE_CHAIN,
        "a < b < c",
    );
}

#[test]
fn spec_parser_rejects_chained_equality() {
    fails(
        "return a == b == c;",
        codes::NON_ASSOCIATIVE_CHAIN,
        "a == b == c",
    );
    fails(
        "return a == b != c;",
        codes::NON_ASSOCIATIVE_CHAIN,
        "a == b != c",
    );
    fails(
        "return a >= b > c;",
        codes::NON_ASSOCIATIVE_CHAIN,
        "a >= b > c",
    );
}

#[test]
fn spec_parser_rejects_chained_ranges() {
    let error = fails(
        "for i in 0..10..2 { }",
        codes::NON_ASSOCIATIVE_CHAIN,
        "0..10..2",
    );

    assert!(hint(&error).contains(".step(n)"), "{}", hint(&error));
}

#[test]
fn spec_parser_different_levels_and_parentheses_are_not_chains() {
    assert_eq!(ex("a < b == c"), "(== (< a b) c)");
    assert_eq!(ex("(a < b) < c"), "(< (< a b) c)");
    assert_eq!(ex("a == (b == c)"), "(== a (== b c))");
    assert_eq!(ex("a < b && b < c"), "(&& (< a b) (< b c))");
    assert_eq!(ex("(0..1)..2"), "(.. (.. 0 1) 2)");
}

// ---------------------------------------------------------------------------
// Ternaries and assignment in expressions
// ---------------------------------------------------------------------------

#[test]
fn spec_parser_rejects_the_ternary_operator() {
    let error = fails("poo x = ok ? 1 : 2;", codes::TERNARY_OPERATOR, "?");

    // §4.1 gives the hint "use `if`/`else`"; an example may follow.
    assert_eq!(
        hint(&error),
        "use `if`/`else`, such as `poo mut y = b; if c { y = a; }`"
    );
    fails("return a?.b;", codes::TERNARY_OPERATOR, "?");
}

#[test]
fn spec_parser_assignment_is_not_an_expression() {
    let error = fails("poo a = b = 1;", codes::ASSIGNMENT_IN_EXPRESSION, "=");
    assert_eq!(
        error.message,
        "assignment is a statement, not an expression"
    );

    let error = fails("if x = 1 { }", codes::ASSIGNMENT_IN_EXPRESSION, "=");
    assert!(hint(&error).contains("`==`"), "{}", hint(&error));
    fails("while x = 1 { }", codes::ASSIGNMENT_IN_EXPRESSION, "=");
    fails("x = y = 1;", codes::ASSIGNMENT_IN_EXPRESSION, "=");
    fails("f(x = 1);", codes::ASSIGNMENT_IN_EXPRESSION, "=");
    fails("return x += 1;", codes::ASSIGNMENT_IN_EXPRESSION, "+=");
}

// ---------------------------------------------------------------------------
// Bindings and types
// ---------------------------------------------------------------------------

#[test]
fn spec_parser_parses_bindings() {
    assert_eq!(sexpr("poo name = 1;"), "(poo name 1)");
    assert_eq!(sexpr("poo mut count = 0;"), "(poo mut count 0)");
    assert_eq!(sexpr("poo limit: int = 10;"), "(poo limit: int 10)");
    assert_eq!(
        sexpr("poo mut best: float? = null;"),
        "(poo mut best: float? null)"
    );
    assert_eq!(sexpr("poo _ = f();"), "(poo _ (call f))");
}

#[test]
fn spec_parser_binding_fields_and_spans() {
    let src = "poo mut limit: vec[int]? = [];";
    let stmt = only_stmt(src);
    let StmtKind::Let {
        name,
        mutable,
        ty,
        value,
    } = &stmt.kind
    else {
        panic!("expected a binding");
    };

    assert_eq!(text(src, stmt.span), src);
    assert_eq!(text(src, name.span), "limit");
    assert!(*mutable);
    let ty = ty.as_ref().expect("annotated");
    assert_eq!(text(src, ty.span), "vec[int]?");
    assert_eq!(ty.to_string(), "vec[int]?");
    assert_eq!(text(src, value.span), "[]");
}

#[test]
fn spec_parser_parses_every_type() {
    let cases = [
        "int",
        "float",
        "bool",
        "str",
        "null",
        "any",
        "range",
        "vec[int]",
        "vec[vec[str]]",
        "map[str, any]",
        "map[str, map[str, vec[float?]]]",
        "int?",
        "vec[int]?",
        "map[str, int]?",
    ];

    for ty in cases {
        assert_eq!(
            sexpr(&format!("poo x: {ty} = null;")),
            format!("(poo x: {ty} null)")
        );
    }
}

#[test]
fn spec_parser_map_types_keep_their_key_type() {
    let StmtKind::Let { ty: Some(ty), .. } = only_stmt("poo m: map[int, str] = {};").kind else {
        panic!("expected an annotated binding");
    };

    let TypeKind::Map { key, value } = ty.kind else {
        panic!("expected a map type");
    };
    assert_eq!(key.kind, TypeKind::Int);
    assert_eq!(value.kind, TypeKind::Str);
}

#[test]
fn spec_parser_bindings_must_be_initialized() {
    let error = fails("poo x;", codes::UNEXPECTED_TOKEN, ";");

    assert!(hint(&error).contains("poo x = "), "{}", hint(&error));
}

#[test]
fn spec_parser_v01_annotation_gets_a_hint() {
    let error = fails("poo x int = 1;", codes::UNEXPECTED_TOKEN, "int");

    assert!(hint(&error).contains("poo x: int"), "{}", hint(&error));
}

#[test]
fn spec_parser_rejects_destructuring() {
    let error = fails("poo [a, b] = pair;", codes::UNEXPECTED_TOKEN, "[");

    assert!(hint(&error).contains("destructuring"), "{}", hint(&error));
}

#[test]
fn spec_parser_rejects_unknown_types() {
    let error = fails("poo x: foo = 1;", codes::UNKNOWN_TYPE, "foo");
    assert!(hint(&error).contains("`vec[T]`"), "{}", hint(&error));

    let error = fails("poo x: Int = 1;", codes::UNKNOWN_TYPE, "Int");
    assert!(hint(&error).contains("`int`"), "{}", hint(&error));

    let error = fails("poof f(g: poof) { }", codes::UNKNOWN_TYPE, "poof");
    assert!(hint(&error).contains("`any`"), "{}", hint(&error));
}

#[test]
fn spec_parser_vec_and_map_types_need_parameters() {
    let error = fails("poo v: vec = [];", codes::UNEXPECTED_TOKEN, "=");
    assert_eq!(hint(&error), "write `vec[any]`");

    let error = fails("poof f(m: map) { }", codes::UNEXPECTED_TOKEN, ")");
    assert_eq!(hint(&error), "write `map[str, any]`");

    let error = fails("poo v: vec<int> = [];", codes::UNEXPECTED_TOKEN, "<");
    assert!(hint(&error).contains("vec[int]"), "{}", hint(&error));

    let error = fails("poo m: map[str] = {};", codes::UNEXPECTED_TOKEN, "]");
    assert!(hint(&error).contains("map[str, V]"), "{}", hint(&error));
}

#[test]
fn spec_parser_rejects_slip_type_names_with_hints() {
    let cases = [
        ("string", "write `str`"),
        ("char", "write `str`; a character is a one-character `str`"),
        ("i64", "write `int`"),
        ("f64", "write `float`"),
        ("list", "write `vec[T]`, such as `vec[int]`"),
        ("array", "write `vec[T]`, such as `vec[int]`"),
        ("dict", "write `map[str, V]`, such as `map[str, int]`"),
        ("String", "write `str`"),
    ];

    for (name, expected) in cases {
        let src = format!("poo x: {name} = null;");
        let error = fails(&src, codes::SLIP_TYPE_NAME, name);
        assert_eq!(hint(&error), expected, "{name}");
        assert!(
            error.message.contains(&format!("`{name}`")),
            "{}",
            error.message
        );
    }
    let error = fails("poof f() -> void { }", codes::SLIP_TYPE_NAME, "void");
    assert_eq!(
        hint(&error),
        "omit the return type; a function without `->` returns `null`"
    );
    fails("poo v: vec[string] = [];", codes::SLIP_TYPE_NAME, "string");
}

#[test]
fn spec_parser_rejects_slip_words_in_types() {
    let cases = [
        ("poof f() -> None { }", "None", "use `null`"),
        ("poo x: nil = null;", "nil", "use `null`"),
        ("poo x: undefined = null;", "undefined", "use `null`"),
        ("poof f(a: vec[None]) { }", "None", "use `null`"),
        ("poo x: True = null;", "True", "write `bool`"),
        (
            "poo x: class = null;",
            "class",
            "v0.2 has no classes; use a map such as `{x: 1.0, y: 2.0}`",
        ),
    ];
    for (src, word, expected) in cases {
        let error = fails(src, codes::SLIP_WORD, word);
        assert_eq!(hint(&error), expected, "{src}");
        assert!(
            error.message.contains(&format!("`{word}`")),
            "{}",
            error.message
        );
    }

    // Function words keep the function-type hint.
    for word in ["fn", "func", "function", "lambda"] {
        let src = format!("poo f: {word} = g;");
        let error = fails(&src, codes::UNKNOWN_TYPE, word);
        assert_eq!(
            hint(&error),
            "there is no function type annotation; use `any`"
        );
    }
}

#[test]
fn spec_parser_type_names_are_plain_identifiers_in_expressions() {
    assert_eq!(sexpr("poo map = 1;"), "(poo map 1)");
    assert_eq!(ex("int + str"), "(+ int str)");
    assert_eq!(ex("v.map(f)"), "(method v map f)");
}

// ---------------------------------------------------------------------------
// Assignment
// ---------------------------------------------------------------------------

#[test]
fn spec_parser_parses_assignments() {
    let cases = [
        ("x = 1;", "(= x 1)"),
        ("x += 1;", "(+= x 1)"),
        ("x -= 1;", "(-= x 1)"),
        ("x *= 2;", "(*= x 2)"),
        ("x /= 2;", "(/= x 2)"),
        ("x %= 2;", "(%= x 2)"),
        ("v[0] = 1;", "(= (index v 0) 1)"),
        ("grid[i][j] = 0;", "(= (index (index grid i) j) 0)"),
        (
            "totals[customer][\"count\"] += 1;",
            "(+= (index (index totals customer) \"count\") 1)",
        ),
    ];

    for (src, expected) in cases {
        assert_eq!(sexpr(src), expected, "{src}");
    }
}

#[test]
fn spec_parser_assignment_place_fields_and_spans() {
    let src = "m[\"a\"][i + 1] = 2;";
    let stmt = only_stmt(src);
    let StmtKind::Assign { target, op, value } = &stmt.kind else {
        panic!("expected an assignment");
    };

    assert_eq!(*op, AssignOp::Set);
    assert_eq!(target.root.name, "m");
    assert_eq!(text(src, target.root.span), "m");
    let indices: Vec<String> = target.indices.iter().map(Expr::sexpr).collect();
    assert_eq!(indices, ["\"a\"", "(+ i 1)"]);
    assert_eq!(text(src, target.span), "m[\"a\"][i + 1]");
    assert_eq!(text(src, value.span), "2");
    assert_eq!(text(src, stmt.span), src);
}

#[test]
fn spec_parser_rejects_invalid_assignment_targets() {
    let cases = [
        ("f() = 1;", "f()"),
        ("1 = x;", "1"),
        ("-x = 1;", "-x"),
        ("x + 1 = 2;", "x + 1"),
        ("std::math::PI = 3.0;", "std::math::PI"),
        ("f()[0] = 1;", "f()[0]"),
        ("v.pop() = 1;", "v.pop()"),
        ("\"s\" += 1;", "\"s\""),
    ];

    for (src, target) in cases {
        let error = fails(src, codes::INVALID_ASSIGNMENT_TARGET, target);
        assert!(
            error.message.contains(&format!("`{target}`")),
            "{}",
            error.message
        );
    }
}

#[test]
fn spec_parser_field_assignment_hints_at_indexing() {
    let error = fails(
        "point.x = 1.0;",
        codes::INVALID_ASSIGNMENT_TARGET,
        "point.x",
    );

    assert!(hint(&error).contains("point[\"x\"] = "), "{}", hint(&error));
}

// ---------------------------------------------------------------------------
// Statements and semicolons
// ---------------------------------------------------------------------------

#[test]
fn spec_parser_parses_expression_statements() {
    assert_eq!(sexpr("f(x);"), "(call f x)");
    assert_eq!(sexpr("v.push(1);"), "(method v push 1)");
    assert_eq!(sexpr("1 + 2;"), "(+ 1 2)");
}

#[test]
fn spec_parser_missing_semicolon_points_just_after_the_statement() {
    let src = "poo a = 1;\npoo b = 2;\n\npoo total = a + b\nprintln(total);\n";
    let error = error(src);

    assert_eq!(error.code, codes::MISSING_SEMICOLON);
    assert_eq!(error.message, "expected `;` after statement");
    assert_eq!(hint(&error), "add `;`");
    let at = src.find("a + b").unwrap() as u32 + 5;
    assert_eq!(error.span, Some(Span::point(at)));
    assert_eq!(
        error.to_json(src),
        "{\"schema\":\"poo.diagnostic/v1\",\"code\":\"E0203\",\"kind\":\"parse\",\
         \"message\":\"expected `;` after statement\",\
         \"span\":{\"line\":4,\"col\":18,\"end_line\":4,\"end_col\":18},\
         \"hint\":\"add `;`\"}"
    );
}

#[test]
fn spec_parser_every_simple_statement_needs_a_semicolon() {
    let cases = [
        ("poo x = 1", "poo x = 1"),
        ("x = 1", "x = 1"),
        ("x += 1 }", "x += 1"),
        ("f(x)", "f(x)"),
        ("return", "return"),
        ("return 1 + 2", "return 1 + 2"),
        ("while true { break }", "while true { break"),
        ("while true { continue }", "while true { continue"),
        ("use std::json", "use std::json"),
        ("use std::math::{sqrt}", "use std::math::{sqrt}"),
        ("poo x = 1\npoo y = 2;", "poo x = 1"),
    ];

    for (src, before) in cases {
        let error = error(src);
        assert_eq!(error.code, codes::MISSING_SEMICOLON, "{src}: {error:?}");
        assert_eq!(
            error.span,
            Some(Span::point(before.len() as u32)),
            "{src}: {error:?}"
        );
    }
}

#[test]
fn spec_parser_block_statements_take_no_semicolon() {
    let src = "poof f() { }\nif x { } else { }\nwhile y { }\nfor i in v { }\n{ }\nreturn 1;";

    assert_eq!(
        sexpr(src),
        "(poof f () {}) (if x {} else {}) (while y {}) (for i v {}) {} (return 1)"
    );
}

#[test]
fn spec_parser_rejects_a_stray_semicolon() {
    let error = fails("if x { };", codes::UNEXPECTED_TOKEN, ";");
    assert!(hint(&error).contains("remove"), "{}", hint(&error));

    fails(";", codes::UNEXPECTED_TOKEN, ";");
    fails("poo x = 1;;", codes::UNEXPECTED_TOKEN, ";");
}

#[test]
fn spec_parser_brace_at_statement_start_opens_a_block() {
    let stmt = only_stmt("{ poo x = 1; f(x); }");
    let StmtKind::Block(block) = &stmt.kind else {
        panic!("expected a block");
    };

    assert_eq!(block.stmts.len(), 2);
    assert_eq!(sexpr("{}"), "{}");
    assert_eq!(sexpr("{ { } }"), "{{}}");
    // A map at the start of a statement is a block, so this does not parse.
    let error = error("{a: 1};");
    assert!(error.code.as_str().starts_with("E02"), "{error:?}");
}

#[test]
fn spec_parser_brace_in_expression_position_starts_a_map() {
    assert_eq!(sexpr("poo m = {};"), "(poo m {})");
    assert_eq!(sexpr("return {a: 1};"), "(return {a: 1})");
    assert_eq!(sexpr("f({a: 1});"), "(call f {a: 1})");
    assert_eq!(sexpr("m = {};"), "(= m {})");
}

#[test]
fn spec_parser_parses_if_else_chains() {
    assert_eq!(sexpr("if a { f(); }"), "(if a {(call f)})");
    assert_eq!(sexpr("if a { } else { g(); }"), "(if a {} else {(call g)})");
    assert_eq!(
        sexpr("if a { } else if b { } else if c { } else { }"),
        "(if a {} else (if b {} else (if c {} else {})))"
    );
    assert_eq!(sexpr("if (x > 0) { }"), "(if (> x 0) {})");
}

#[test]
fn spec_parser_if_statement_spans_include_the_else_branch() {
    let src = "if a { } else if b { } else { }";
    let stmt = only_stmt(src);
    let StmtKind::If {
        then_block,
        else_branch,
        ..
    } = &stmt.kind
    else {
        panic!("expected if");
    };

    assert_eq!(text(src, stmt.span), src);
    assert_eq!(text(src, then_block.span), "{ }");
    let Some(Else::If(nested)) = else_branch.as_deref() else {
        panic!("expected else if");
    };
    assert_eq!(text(src, nested.span), "if b { } else { }");
}

#[test]
fn spec_parser_conditions_need_braces() {
    let error = fails("if x > 0 println(x);", codes::UNEXPECTED_TOKEN, "println");
    assert!(hint(&error).contains('{'), "{}", hint(&error));

    fails("while i < 3 i += 1;", codes::UNEXPECTED_TOKEN, "i");
    fails("if { x = 1; }", codes::UNEXPECTED_TOKEN, "{");
    fails("if a { } else x", codes::UNEXPECTED_TOKEN, "x");
    fails("else { }", codes::UNEXPECTED_TOKEN, "else");
}

#[test]
fn spec_parser_parses_loops() {
    assert_eq!(
        sexpr("while i < 10 { i += 1; }"),
        "(while (< i 10) {(+= i 1)})"
    );
    assert_eq!(
        sexpr("for n in 0..5 { println(n); }"),
        "(for n (.. 0 5) {(call println n)})"
    );
    assert_eq!(
        sexpr("for n in (0..10).step(2) { }"),
        "(for n (method (.. 0 10) step 2) {})"
    );
    assert_eq!(
        sexpr("for entry in config.entries() { println(entry[0], entry[1]); }"),
        "(for entry (method config entries) {(call println (index entry 0) (index entry 1))})"
    );
}

#[test]
fn spec_parser_for_needs_a_variable_and_in() {
    let error = fails("for i of items { }", codes::UNEXPECTED_TOKEN, "of");
    assert!(hint(&error).contains("for x in"), "{}", hint(&error));

    fails(
        "for (i = 0; i < 3; i += 1) { }",
        codes::UNEXPECTED_TOKEN,
        "(",
    );
    fails("for in v { }", codes::UNEXPECTED_TOKEN, "in");
}

#[test]
fn spec_parser_break_and_continue_inside_loops() {
    let src = "while true { if done { break; } continue; }\n\
               for x in v { while y { break; } if x { continue; } }";

    assert_eq!(
        sexpr(src),
        "(while true {(if done {(break)}) (continue)}) \
         (for x v {(while y {(break)}) (if x {(continue)})})"
    );
}

#[test]
fn spec_parser_rejects_break_and_continue_outside_loops() {
    let error = fails("break;", codes::LOOP_CONTROL_OUTSIDE_LOOP, "break");
    assert!(error.message.contains("`break`"), "{}", error.message);
    assert!(!hint(&error).is_empty());

    fails("continue;", codes::LOOP_CONTROL_OUTSIDE_LOOP, "continue");
    fails("if x { break; }", codes::LOOP_CONTROL_OUTSIDE_LOOP, "break");
    fails(
        "{ continue; }",
        codes::LOOP_CONTROL_OUTSIDE_LOOP,
        "continue",
    );
    fails(
        "poof f() { break; }",
        codes::LOOP_CONTROL_OUTSIDE_LOOP,
        "break",
    );
    fails(
        "while x { } break;",
        codes::LOOP_CONTROL_OUTSIDE_LOOP,
        "break",
    );
}

#[test]
fn spec_parser_parses_return() {
    assert_eq!(sexpr("return;"), "(return)");
    assert_eq!(sexpr("return x + 1;"), "(return (+ x 1))");
    assert_eq!(sexpr("poof f() { return; }"), "(poof f () {(return)})");
}

// ---------------------------------------------------------------------------
// Functions
// ---------------------------------------------------------------------------

#[test]
fn spec_parser_parses_functions() {
    assert_eq!(
        sexpr("poof add(a: int, b: int) -> int { return a + b; }"),
        "(poof add (a: int, b: int) -> int {(return (+ a b))})"
    );
    assert_eq!(
        sexpr("poof greet(name: str) { println(\"hello\", name); }"),
        "(poof greet (name: str) {(call println \"hello\" name)})"
    );
    assert_eq!(
        sexpr("poof with_twice(mut items: vec[int], x: int) -> vec[int] { return items; }"),
        "(poof with_twice (mut items: vec[int], x: int) -> vec[int] {(return items)})"
    );
    assert_eq!(sexpr("poof f() { }"), "(poof f () {})");
}

#[test]
fn spec_parser_function_fields_and_spans() {
    let src = "poof norm(mut p: map[str, float]) -> float? { return null; }";
    let stmt = only_stmt(src);
    let StmtKind::Fn(decl) = &stmt.kind else {
        panic!("expected a function");
    };

    assert_eq!(text(src, stmt.span), src);
    assert_eq!(text(src, decl.name.span), "norm");
    let [param] = decl.params.as_slice() else {
        panic!("expected one parameter");
    };
    assert!(param.mutable);
    assert_eq!(text(src, param.name.span), "p");
    assert_eq!(text(src, param.ty.span), "map[str, float]");
    assert_eq!(
        text(src, decl.ret.as_ref().expect("return type").span),
        "float?"
    );
    assert_eq!(text(src, decl.body.span), "{ return null; }");
}

#[test]
fn spec_parser_parameters_need_types() {
    let error = fails("poof f(a, b: int) { }", codes::UNEXPECTED_TOKEN, ",");

    assert!(hint(&error).contains("`a: T`"), "{}", hint(&error));
    fails("poof f(a) { }", codes::UNEXPECTED_TOKEN, ")");
}

#[test]
fn spec_parser_rejects_default_parameters() {
    let error = fails("poof f(a: int = 1) { }", codes::UNEXPECTED_TOKEN, "=");

    assert!(hint(&error).contains("default"), "{}", hint(&error));
}

#[test]
fn spec_parser_rejects_poof_outside_the_top_level() {
    let cases = [
        "if x { poof f() { } }",
        "while x { poof f() { } }",
        "{ poof f() { } }",
        "poof outer() { poof inner() { } }",
    ];

    for src in cases {
        let error = fails(src, codes::MISPLACED_DECLARATION, "poof");
        assert_eq!(hint(&error), "declare functions at the top level", "{src}");
    }
}

#[test]
fn spec_parser_rejects_anonymous_functions() {
    let error = fails("poo f = poof(x: int) { };", codes::UNEXPECTED_TOKEN, "poof");

    assert!(hint(&error).contains("anonymous"), "{}", hint(&error));
}

#[test]
fn spec_parser_if_is_not_an_expression() {
    let error = fails(
        "poo x = if a { 1 } else { 2 };",
        codes::UNEXPECTED_TOKEN,
        "if",
    );

    assert!(hint(&error).contains("statement"), "{}", hint(&error));
}

// ---------------------------------------------------------------------------
// Modules
// ---------------------------------------------------------------------------

#[test]
fn spec_parser_parses_use_declarations() {
    assert_eq!(sexpr("use std::json;"), "(use std::json)");
    assert_eq!(sexpr("use tools::search;"), "(use tools::search)");
    assert_eq!(
        sexpr("use std::math::{sqrt, PI};"),
        "(use std::math::{sqrt PI})"
    );
    assert_eq!(sexpr("use std::{math};"), "(use std::{math})");

    let src = "use std::math::{sqrt, PI};";
    let StmtKind::Use(UseDecl { path, items }) = only_stmt(src).kind else {
        panic!("expected use");
    };
    let path: Vec<&str> = path.iter().map(|ident| text(src, ident.span)).collect();
    assert_eq!(path, ["std", "math"]);
    let items: Vec<&str> = items
        .expect("items")
        .iter()
        .map(|ident| text(src, ident.span))
        .collect();
    assert_eq!(items, ["sqrt", "PI"]);
}

#[test]
fn spec_parser_use_comes_first_at_the_top_level() {
    assert_eq!(
        sexpr("use std::json;\nuse tools::search;\npoo x = 1;"),
        "(use std::json) (use tools::search) (poo x 1)"
    );

    let error = fails(
        "poo x = 1;\nuse std::json;",
        codes::MISPLACED_DECLARATION,
        "use",
    );
    assert!(hint(&error).contains("top"), "{}", hint(&error));
    fails(
        "poof f() { }\nuse std::json;",
        codes::MISPLACED_DECLARATION,
        "use",
    );
    fails(
        "if x { use std::json; }",
        codes::MISPLACED_DECLARATION,
        "use",
    );
    fails(
        "poof f() { use std::json; }",
        codes::MISPLACED_DECLARATION,
        "use",
    );
}

#[test]
fn spec_parser_rejects_malformed_use_declarations() {
    let error = fails("use std::math::*;", codes::UNEXPECTED_TOKEN, "*");
    assert!(hint(&error).contains("{"), "{}", hint(&error));

    let error = fails("use std::(a, b);", codes::UNEXPECTED_TOKEN, "(");
    assert!(
        hint(&error).contains("use std::{a, b};"),
        "{}",
        hint(&error)
    );

    let error = fails(
        "use std::math::sqrt as root;",
        codes::UNEXPECTED_TOKEN,
        "as",
    );
    assert!(hint(&error).contains("renaming"), "{}", hint(&error));

    fails("use std;", codes::UNEXPECTED_TOKEN, ";");
    fails("use std::math::{};", codes::UNEXPECTED_TOKEN, "}");
    fails("use std::{math::sqrt};", codes::UNEXPECTED_TOKEN, "::");
}

// ---------------------------------------------------------------------------
// Trailing commas
// ---------------------------------------------------------------------------

#[test]
fn spec_parser_allows_trailing_commas() {
    assert_eq!(ex("[1, 2,]"), "[1 2]");
    assert_eq!(ex("{a: 1, b: 2,}"), "{a: 1, b: 2}");
    assert_eq!(ex("f(1, 2,)"), "(call f 1 2)");
    assert_eq!(ex("v.push(1,)"), "(method v push 1)");
    assert_eq!(sexpr("poof f(a: int,) { }"), "(poof f (a: int) {})");
    assert_eq!(
        sexpr("use std::math::{sqrt, PI,};"),
        "(use std::math::{sqrt PI})"
    );
}

#[test]
fn spec_parser_rejects_a_lone_or_doubled_comma() {
    fails("return [,];", codes::UNEXPECTED_TOKEN, ",");
    fails("f(,);", codes::UNEXPECTED_TOKEN, ",");
    fails("return [1,, 2];", codes::UNEXPECTED_TOKEN, ",");
    fails("return {,};", codes::UNEXPECTED_TOKEN, ",");
    fails("poof f(,) { }", codes::UNEXPECTED_TOKEN, ",");
}

// ---------------------------------------------------------------------------
// Slip words and reserved keywords
// ---------------------------------------------------------------------------

const SLIP_WORDS: [(&str, &str); 31] = [
    (
        "let",
        "write `poo x = ...;` (add `mut` to reassign: `poo mut x = ...;`)",
    ),
    (
        "var",
        "write `poo x = ...;` (add `mut` to reassign: `poo mut x = ...;`)",
    ),
    (
        "const",
        "write `poo x = ...;` (add `mut` to reassign: `poo mut x = ...;`)",
    ),
    (
        "fn",
        "declare functions with `poof name(a: T) -> R { ... }`",
    ),
    (
        "def",
        "declare functions with `poof name(a: T) -> R { ... }`",
    ),
    (
        "func",
        "declare functions with `poof name(a: T) -> R { ... }`",
    ),
    (
        "function",
        "declare functions with `poof name(a: T) -> R { ... }`",
    ),
    (
        "lambda",
        "declare functions with `poof name(a: T) -> R { ... }`",
    ),
    ("elif", "write `else if`"),
    ("and", "use `&&`"),
    ("or", "use `||`"),
    ("not", "use `!`"),
    ("None", "use `null`"),
    ("nil", "use `null`"),
    ("undefined", "use `null`"),
    ("True", "use `true` / `false`"),
    ("False", "use `true` / `false`"),
    (
        "class",
        "v0.2 has no classes; use a map such as `{x: 1.0, y: 2.0}`",
    ),
    ("import", "write `use std::module::{a, b};`"),
    ("from", "write `use std::module::{a, b};`"),
    ("match", "use `if` / `else if` chains"),
    ("switch", "use `if` / `else if` chains"),
    ("loop", "write `while true { ... }`"),
    (
        "try",
        "v0.2 has no exceptions; use `fail(\"message\")` to abort",
    ),
    (
        "catch",
        "v0.2 has no exceptions; use `fail(\"message\")` to abort",
    ),
    (
        "throw",
        "v0.2 has no exceptions; use `fail(\"message\")` to abort",
    ),
    (
        "raise",
        "v0.2 has no exceptions; use `fail(\"message\")` to abort",
    ),
    ("pub", "v0.2 has no visibility modifiers; remove `pub`"),
    ("trait", "v0.2 has no traits or inheritance"),
    ("inherits", "v0.2 has no traits or inheritance"),
    ("step", "write `(a..b).step(n)`"),
];

#[test]
fn spec_parser_rejects_slip_words_in_expressions() {
    for (word, expected) in SLIP_WORDS.iter().chain([&("otherwise", "use `??`")]) {
        let src = format!("poo x = {word};");
        let error = fails(&src, codes::SLIP_WORD, word);
        assert_eq!(hint(&error), *expected, "{word}");
        assert!(
            error.message.contains(&format!("`{word}`")),
            "{}",
            error.message
        );
    }
}

#[test]
fn spec_parser_rejects_slip_words_as_names() {
    let cases = [
        ("poo let = 1;", "let"),
        ("poo mut step = 1;", "step"),
        ("poof and() { }", "and"),
        ("poof f(from: int) { }", "from"),
        ("for match in v { }", "match"),
        ("use import::x;", "import"),
    ];

    for (src, word) in cases {
        let error = fails(src, codes::SLIP_WORD, word);
        assert!(error.message.contains("name"), "{}", error.message);
    }
}

#[test]
fn spec_parser_rejects_slip_words_at_statement_start() {
    let cases = [
        ("let x = 1;", "let"),
        ("fn main() { }", "fn"),
        ("def f(): pass", "def"),
        ("class Point { }", "class"),
        ("import json;", "import"),
        ("match x { }", "match"),
        ("loop { }", "loop"),
        ("try { }", "try"),
        ("pub poof f() { }", "pub"),
    ];

    for (src, word) in cases {
        fails(src, codes::SLIP_WORD, word);
    }
}

#[test]
fn spec_parser_rejects_slip_words_in_operator_position() {
    let cases = [
        ("poo ok = x and y;", "and", "use `&&`"),
        ("poo ok = x or y;", "or", "use `||`"),
        ("poo v = x otherwise y;", "otherwise", "use `??`"),
        (
            "for i in 0..10 step 2 { }",
            "step",
            "write `(a..b).step(n)`",
        ),
        ("if a { } elif b { }", "elif", "write `else if`"),
        ("f(a and b);", "and", "use `&&`"),
    ];

    for (src, word, expected) in cases {
        let error = fails(src, codes::SLIP_WORD, word);
        assert_eq!(hint(&error), expected, "{src}");
    }
}

#[test]
fn spec_parser_slip_words_are_fine_as_keys_strings_methods_and_path_items() {
    assert_eq!(ex("{and: 1, \"or\": 2}"), "{and: 1, or: 2}");
    assert_eq!(ex("\"let x = 1\""), "\"let x = 1\"");
    assert_eq!(ex("r.step(2)"), "(method r step 2)");
    assert_eq!(ex("x.match()"), "(method x match)");
    assert_eq!(ex("tools::import(x)"), "(call tools::import x)");
    assert_eq!(sexpr("// let and elif\npoo x = 1;"), "(poo x 1)");
}

#[test]
fn spec_parser_v03_keywords_are_fine_as_map_keys() {
    assert_eq!(
        ex("{self: 1, struct: 2, impl: 3, Self: 4}"),
        "{self: 1, struct: 2, impl: 3, Self: 4}"
    );
    assert_eq!(sexpr("poo x = {self: 1};"), "(poo x {self: 1})");
}

#[test]
fn spec_parser_rejects_v03_keywords_everywhere() {
    let expected = "structs are planned for v0.3; use a map such as `{x: 1.0, y: 2.0}`";
    let cases = [
        ("struct Point { x: float }", "struct"),
        ("impl Point { }", "impl"),
        ("return self.x;", "self"),
        ("return Self::new();", "Self"),
        ("poo self = 1;", "self"),
        ("poof f(self) { }", "self"),
        ("poo p: Self = null;", "Self"),
        ("return v.impl();", "impl"),
        ("return std::self;", "self"),
        ("use std::self;", "self"),
        ("x = struct;", "struct"),
        ("poo x = 1 struct P { }", "struct"),
    ];

    for (src, word) in cases {
        let error = fails(src, codes::RESERVED_KEYWORD, word);
        assert_eq!(hint(&error), expected, "{src}");
        assert!(
            error.message.contains(&format!("`{word}`")),
            "{}",
            error.message
        );
    }
}

// ---------------------------------------------------------------------------
// Unexpected tokens and unclosed delimiters
// ---------------------------------------------------------------------------

#[test]
fn spec_parser_unexpected_token_names_what_was_expected_and_found() {
    let error = fails("poo x = );", codes::UNEXPECTED_TOKEN, ")");
    assert_eq!(error.message, "expected an expression, found `)`");

    let error = fails("poo = 1;", codes::UNEXPECTED_TOKEN, "=");
    assert_eq!(
        error.message,
        "expected a binding name after `poo`, found `=`"
    );

    let error = fails("poo if = 1;", codes::UNEXPECTED_TOKEN, "if");
    assert!(error.message.contains("keyword `if`"), "{}", error.message);

    let error = fails("poo x = 1 +", codes::UNEXPECTED_TOKEN, "");
    assert_eq!(error.message, "expected an expression, found end of input");

    fails("mut x = 0;", codes::UNEXPECTED_TOKEN, "mut");
    fails("return [1 2];", codes::UNEXPECTED_TOKEN, "2");
}

#[test]
fn spec_parser_reports_unclosed_delimiters_at_the_opening() {
    let cases = [
        ("f(1, 2", "("),
        ("poo v = [1, 2", "["),
        ("poo m = {a: 1", "{"),
        ("poo x = (1 + 2", "("),
        ("if x {\n  f();\n", "{"),
        ("poof f() {", "{"),
        ("v[0", "["),
    ];

    for (src, open) in cases {
        let error = fails(src, codes::UNEXPECTED_TOKEN, open);
        assert!(
            error.message.contains("unclosed"),
            "{src}: {}",
            error.message
        );
    }
}

#[test]
fn spec_parser_rejects_empty_parentheses_and_indexes() {
    fails("return ();", codes::UNEXPECTED_TOKEN, ")");
    fails("return v[];", codes::UNEXPECTED_TOKEN, "]");
    let error = fails("return v[1:3];", codes::UNEXPECTED_TOKEN, ":");
    assert!(hint(&error).contains("slice"), "{}", hint(&error));
}

#[test]
fn spec_parser_reports_the_first_error() {
    let error = error("poo x = ;\nlet y = 2;\nbreak;");

    assert_eq!(error.code, codes::UNEXPECTED_TOKEN);
    assert_eq!(error.span, Some(Span::new(8, 9)));
}

// ---------------------------------------------------------------------------
// Nesting limit
// ---------------------------------------------------------------------------

fn nest(open: &str, inner: &str, close: &str, depth: usize) -> String {
    format!("{}{inner}{}", open.repeat(depth), close.repeat(depth))
}

/// Programs nested `depth` levels in every way the parser recurses.
fn nested_programs(depth: usize) -> Vec<(&'static str, String)> {
    vec![
        ("parens", format!("poo x = {};", nest("(", "1", ")", depth))),
        (
            "brackets",
            format!("poo x = {};", nest("[", "1", "]", depth)),
        ),
        (
            "maps",
            format!("poo x = {};", nest("{a: ", "1", "}", depth)),
        ),
        ("calls", format!("poo x = {};", nest("f(", "1", ")", depth))),
        ("indexes", format!("poo x = v{};", "[0]".repeat(depth))),
        ("methods", format!("poo x = v{};", ".m()".repeat(depth))),
        ("blocks", nest("{", "", "}", depth)),
        ("ifs", nest("if true {", "", "}", depth)),
        ("whiles", nest("while true {", "break;", "}", depth)),
        ("fors", nest("for x in v {", "break;", "}", depth)),
        (
            "else_ifs",
            format!("if a {{ }}{} else {{ }}", " else if a { }".repeat(depth)),
        ),
        ("nots", format!("poo x = {}true;", "!".repeat(depth))),
        ("negations", format!("poo x = {}1;", "- ".repeat(depth))),
        ("sums", format!("poo x = 1{};", " + 1".repeat(depth))),
        ("coalesces", format!("poo x = a{};", " ?? a".repeat(depth))),
        (
            "types",
            format!("poo x: {} = [];", nest("vec[", "int", "]", depth)),
        ),
        (
            "mixed",
            format!(
                "poo x = {}1{};",
                "1 ?? 1 || 1 && 1 == 1 < 1 .. 1 + 1 * -(".repeat(depth),
                ")".repeat(depth)
            ),
        ),
    ]
}

#[test]
fn spec_parser_accepts_moderate_nesting() {
    for (name, src) in nested_programs(60) {
        if name == "mixed" {
            continue;
        }
        if let Err(error) = parse(&src) {
            panic!("{name}: {}", error.render(&src, name));
        }
    }
    assert!(parse(&format!("poo x = {}1{};", "-(".repeat(30), ")".repeat(30))).is_ok());
}

#[test]
fn spec_parser_rejects_nesting_beyond_the_limit() {
    assert_eq!(MAX_NESTING, 128);
    for (name, src) in nested_programs(MAX_NESTING as usize + 1) {
        let error = error(&src);
        assert_eq!(
            error.code,
            codes::NESTING_TOO_DEEP,
            "{name}: {}",
            error.render(&src, name)
        );
        assert!(!hint(&error).is_empty(), "{name}");
        assert!(error.message.contains("128"), "{name}: {}", error.message);
    }
}

/// Parses every deeply nested program on a thread with `stack` bytes of
/// stack, expecting a nesting error rather than a stack overflow.
fn deep_inputs_fail_cleanly_with_stack(stack: usize) {
    let worker = std::thread::Builder::new()
        .stack_size(stack)
        .spawn(|| {
            let mut programs = nested_programs(10_000);
            programs.push(("unclosed_parens", "(".repeat(10_000)));
            programs.push(("unclosed_brackets", "[".repeat(10_000)));
            programs.push(("unclosed_blocks", "{".repeat(10_000)));
            programs.push(("unclosed_ifs", "if true {".repeat(10_000)));
            programs.push((
                "unclosed_maps",
                format!("poo x = {}", "{a: ".repeat(10_000)),
            ));
            for (name, src) in programs {
                let error = error(&src);
                assert_eq!(error.code, codes::NESTING_TOO_DEEP, "{name}: {error:?}");
            }
            // The deepest accepted nesting also has to fit.
            for (name, src) in nested_programs(MAX_NESTING as usize / 2) {
                if let Ok(program) = parse(&src) {
                    assert!(!program.sexpr().is_empty(), "{name}");
                }
            }
        })
        .expect("spawn a parser thread");
    worker.join().expect("the parser thread must not panic");
}

#[test]
fn spec_parser_deep_inputs_fail_cleanly_on_a_2_mib_stack() {
    deep_inputs_fail_cleanly_with_stack(2 * 1024 * 1024);
}

#[test]
fn spec_parser_deep_inputs_fail_cleanly_on_an_8_mib_stack() {
    deep_inputs_fail_cleanly_with_stack(8 * 1024 * 1024);
}

// ---------------------------------------------------------------------------
// Whole programs
// ---------------------------------------------------------------------------

#[test]
fn spec_parser_parses_the_reference_example() {
    let src = r#"use tools::fetch_orders;

poof is_billable(order: map[str, any]) -> bool {
    return order["status"] == "paid" && !(order.get("refunded") ?? false);
}

poo orders: vec[map[str, any]] = fetch_orders({region: "eu", limit: 100});
poo mut totals: map[str, map[str, any]] = {};

for order in orders.filter(is_billable) {
    poo customer: str = order["customer"];
    if !totals.has(customer) {
        totals[customer] = {count: 0, amount: 0.0};
    }
    totals[customer]["count"] += 1;
    totals[customer]["amount"] += order["amount"];
}

poo mut report = [];
for customer in totals {
    poo t = totals[customer];
    println(customer, t["count"], t["amount"]);
    report.push({customer: customer, orders: t["count"], total: t["amount"]});
}

return report;
"#;
    let program = program(src);

    let kinds: Vec<&str> = program
        .stmts
        .iter()
        .map(|stmt| match stmt.kind {
            StmtKind::Use(_) => "use",
            StmtKind::Fn(_) => "poof",
            StmtKind::Let { .. } => "poo",
            StmtKind::For { .. } => "for",
            StmtKind::Return(_) => "return",
            _ => "other",
        })
        .collect();
    assert_eq!(
        kinds,
        ["use", "poof", "poo", "poo", "for", "poo", "for", "return"]
    );
    assert_eq!(
        program.stmts[4].sexpr(),
        "(for order (method orders filter is_billable) {\
         (poo customer: str (index order \"customer\")) \
         (if (! (method totals has customer)) {(= (index totals customer) {count: 0, amount: 0.0})}) \
         (+= (index (index totals customer) \"count\") 1) \
         (+= (index (index totals customer) \"amount\") (index order \"amount\"))})"
    );
}

#[test]
fn spec_parser_parses_the_control_flow_examples() {
    let src = r#"
if score >= 90 {
    println("A");
} else if score >= 75 {
    println("B");
} else {
    println("C");
}

poo mut i = 0;
while i < 10 {
    i += 1;
    if i % 2 == 0 { continue; }
    if i > 7 { break; }
}

for n in 0..5 { println(n); }
for key in config { println(key, config[key]); }
"#;

    assert_eq!(
        sexpr(src),
        "(if (>= score 90) {(call println \"A\")} else (if (>= score 75) {(call println \"B\")} \
         else {(call println \"C\")})) \
         (poo mut i 0) \
         (while (< i 10) {(+= i 1) (if (== (% i 2) 0) {(continue)}) (if (> i 7) {(break)})}) \
         (for n (.. 0 5) {(call println n)}) \
         (for key config {(call println key (index config key))})"
    );
}

#[test]
fn spec_parser_messages_shorten_and_escape_user_text() {
    // A long name is cut, so a message stays readable.
    let name = "a".repeat(10_000);
    let long = error(&format!("poof f({name}) {{ }}"));
    assert_eq!(long.code, codes::UNEXPECTED_TOKEN);
    assert!(long.message.len() < 200, "{}", long.message);
    assert!(long.hint.as_deref().is_some_and(|hint| hint.len() < 300));
    assert!(long.message.contains("..."), "{}", long.message);

    // A bidirectional override in a string is escaped, not printed raw.
    let src = "f(\"\u{202e}x\") = 1;";
    let error = error(src);
    assert_eq!(error.code, codes::INVALID_ASSIGNMENT_TARGET);
    assert!(!error.message.contains('\u{202e}'), "{}", error.message);
    assert!(error.message.contains("\\u{202e}"), "{}", error.message);
}

#[test]
fn spec_parser_rejects_unbalanced_closing_delimiters() {
    let cases = [
        ("poo x = f(1));", ")"),
        ("poo x = [1, 2]];", "]"),
        ("f(x));", ")"),
        ("if f(x)) { }", ")"),
        ("while v[0]] { }", "]"),
        ("for x in f(v)) { }", ")"),
        (")", ")"),
        ("poo x = 1;\n]", "]"),
        ("}", "}"),
        ("poo x = 1;\n}", "}"),
        ("if x { }\n}", "}"),
    ];
    for (src, at) in cases {
        let error = fails(src, codes::UNEXPECTED_TOKEN, at);
        assert_eq!(
            hint(&error),
            "remove it, or check that the brackets balance",
            "{src}"
        );
        assert!(
            error.message.starts_with(&format!("unexpected `{at}`")),
            "{}",
            error.message
        );
    }

    // Inside a block, `}` ends the block: a missing `;` is still E0203.
    fails("if x { return }", codes::MISSING_SEMICOLON, "");
}

#[test]
fn spec_parser_commas_between_statements_get_hints() {
    let error = fails("poo x = 1, y = 2;", codes::UNEXPECTED_TOKEN, ",");
    assert_eq!(
        hint(&error),
        "declare one binding per statement, such as `poo x = ...; poo y = ...;`"
    );

    let error = fails("return a, b;", codes::UNEXPECTED_TOKEN, ",");
    assert_eq!(
        hint(&error),
        "a function returns one value; return several in a vec, such as `return [a, b];`"
    );
}

#[test]
fn spec_parser_unclosed_delimiter_hint_names_the_opening() {
    let cases = [
        (
            "poo m = {\"a\": 1, \"b\": 2\npoo n = 1;",
            "add `}` to close the `{` at line 1, column 9",
        ),
        (
            "f(1, 2\npoo n = 1;",
            "add `)` to close the `(` at line 1, column 2",
        ),
        (
            "poo v = [1, 2\npoo n = 1;",
            "add `]` to close the `[` at line 1, column 9",
        ),
        (
            "poo x = (1 + 2\npoo y = 3;",
            "add `)` to close the `(` at line 1, column 9",
        ),
        (
            "poo x = v[1\npoo y = 3;",
            "add `]` to close the `[` at line 1, column 10",
        ),
        (
            "poo x = v.m(1\npoo y = 3;",
            "add `)` to close the `(` at line 1, column 12",
        ),
    ];
    for (src, expected) in cases {
        let error = fails(src, codes::UNEXPECTED_TOKEN, "poo");
        assert_eq!(hint(&error), expected, "{src}");
    }
}

#[test]
fn spec_parser_misplaced_declarations_name_the_open_block() {
    let src = "poof f(x: int) -> int {\n    if x > 0 {\n        return 1;\n\n    return 0;\n}\n\npoof g() { }";
    let error = fails(src, codes::MISPLACED_DECLARATION, "poof");
    assert_eq!(
        error.message,
        "`poof` declarations are only allowed at the top level of a script, but this one is \
         inside the block that opens at line 1"
    );
    assert_eq!(hint(&error), "declare functions at the top level");

    let src = "poof f() {\n    if x {\n    }\nuse std::json;";
    let error = fails(src, codes::MISPLACED_DECLARATION, "use");
    assert_eq!(
        error.message,
        "`use` is only allowed at the top level of a script, but this one is inside the \
         block that opens at line 1"
    );
    assert_eq!(
        hint(&error),
        "move it to the top of the script, before any other statement"
    );
}

#[test]
fn spec_parser_use_after_poof_is_misplaced() {
    fails(
        "poof f() { }\nuse std::json;",
        codes::MISPLACED_DECLARATION,
        "use",
    );
}

#[test]
fn spec_parser_empty_use_list_gets_a_hint() {
    let error = fails("use std::math::{};", codes::UNEXPECTED_TOKEN, "}");
    assert_eq!(
        hint(&error),
        "list at least one item, such as `use std::math::{sqrt};`"
    );
}

#[test]
fn spec_parser_a_range_needs_an_end() {
    for (src, at) in [
        ("for i in 0.. { println(i); }", "{"),
        ("poo r = 0..;", ";"),
        ("f(0..);", ")"),
        ("poo v = [0..];", "]"),
    ] {
        let error = fails(src, codes::UNEXPECTED_TOKEN, at);
        assert_eq!(
            hint(&error),
            "a range needs an end, such as `0..n`",
            "{src}"
        );
    }
}

#[test]
fn spec_parser_maps_may_start_a_condition_operand() {
    assert_eq!(sexpr("for k in {} {}"), "(for k {} {})");
    assert_eq!(sexpr("if {\"a\": 1} == m {}"), "(if (== {a: 1} m) {})");
    assert_eq!(
        sexpr("while {a: 1}.has(k) {}"),
        "(while (method {a: 1} has k) {})"
    );
    assert_eq!(sexpr("if x == {} {}"), "(if (== x {}) {})");

    // A `{` that cannot start a map is a missing condition.
    let error = fails("if { f(); }", codes::UNEXPECTED_TOKEN, "{");
    assert!(hint(&error).contains("if x > 0 {"), "{}", hint(&error));
    fails("while { x = 1; }", codes::UNEXPECTED_TOKEN, "{");
    fails("for x in { f(); }", codes::UNEXPECTED_TOKEN, "{");
}

#[test]
fn spec_parser_python_conditional_expression_gets_a_hint() {
    let error = fails("poo y = a if c else b;", codes::UNEXPECTED_TOKEN, "if");
    assert!(
        hint(&error).starts_with("`if` is a statement, not an expression"),
        "{}",
        hint(&error)
    );

    // An `if` on the next line, or with a block, is a missing `;`.
    fails("poo x = 1\nif y { }", codes::MISSING_SEMICOLON, "");
    fails("poo x = 1 if y { }", codes::MISSING_SEMICOLON, "");
}

#[test]
fn spec_parser_a_type_takes_one_question_mark() {
    let error = fails("poo x: int?? = 1;", codes::UNEXPECTED_TOKEN, "??");
    assert_eq!(hint(&error), "one `?` makes a type optional: write `int?`");

    let error = fails("poo x: vec[str]? ? = [];", codes::UNEXPECTED_TOKEN, "?");
    assert_eq!(
        hint(&error),
        "one `?` makes a type optional: write `vec[str]?`"
    );
}

#[test]
fn spec_parser_rejects_parenthesized_assignment_targets() {
    let error = fails("(x) = 1;", codes::INVALID_ASSIGNMENT_TARGET, "(x)");
    assert!(
        hint(&error).contains("remove the parentheses"),
        "{}",
        hint(&error)
    );
    fails("(v)[0] = 1;", codes::INVALID_ASSIGNMENT_TARGET, "(v)[0]");
    fails("(v[0]) = 1;", codes::INVALID_ASSIGNMENT_TARGET, "(v[0])");
}

#[test]
fn spec_parser_field_assignment_hint_rewrites_every_field() {
    let cases = [
        (
            "config.db.host = \"x\";",
            "config.db.host",
            "config[\"db\"][\"host\"] = ...;",
        ),
        ("p.pos[0] = 1;", "p.pos[0]", "p[\"pos\"][0] = ...;"),
        ("m[k].x += 1;", "m[k].x", "m[k][\"x\"] = ...;"),
    ];
    for (src, at, rewrite) in cases {
        let error = fails(src, codes::INVALID_ASSIGNMENT_TARGET, at);
        assert_eq!(
            hint(&error),
            format!("maps use `m[\"key\"]`, so write `{rewrite}`"),
            "{src}"
        );
    }

    // A call in the chain has no index rewrite.
    let error = fails("f().x = 1;", codes::INVALID_ASSIGNMENT_TARGET, "f().x");
    assert!(!hint(&error).contains("maps use"), "{}", hint(&error));
}

#[test]
fn spec_parser_nesting_errors_explain_long_chains() {
    let src = format!("poo s = a{};", " + a".repeat(200));
    let deep = error(&src);
    assert_eq!(deep.code, codes::NESTING_TOO_DEEP);
    assert!(deep.message.contains("operators"), "{}", deep.message);
    assert!(hint(&deep).contains("parts.join(\"\")"), "{}", hint(&deep));

    let ladder: String = (1..200)
        .map(|i| format!(" else if x == {i} {{ }}"))
        .collect();
    let src = format!("if x == 0 {{ }}{ladder}");
    let deep = error(&src);
    assert_eq!(deep.code, codes::NESTING_TOO_DEEP);
    assert!(deep.message.contains("`else if`"), "{}", deep.message);
    assert!(
        hint(&deep).contains("m.get(k) ?? default"),
        "{}",
        hint(&deep)
    );

    let src = format!("poo v = s{};", ".trim()".repeat(200));
    let deep = error(&src);
    assert_eq!(deep.code, codes::NESTING_TOO_DEEP);
    assert!(deep.message.contains("calls"), "{}", deep.message);

    let src = format!("poo x = {};", nest("(", "1", ")", 200));
    let deep = error(&src);
    assert_eq!(deep.code, codes::NESTING_TOO_DEEP);
    assert!(
        deep.message.contains("nests more than 128 levels"),
        "{}",
        deep.message
    );
}
