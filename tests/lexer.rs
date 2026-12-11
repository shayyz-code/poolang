//! Specs for the v0.2 front end: diagnostics (`spec_diag_*`) and the lexer
//! (`spec_lexer_*`).
//!
//! The v0.2 core is built next to the v0.1 interpreter, whose specs live in
//! `tests/language_specs/` until the cutover. The contract is
//! `docs/src/reference/language.md`: §1 for the lexer and §11 for diagnostics.

use poo::diag::{Diagnostic, Kind, LineIndex, Span, codes};
use poo::syntax::{Token, TokenKind, lex};

// ---------------------------------------------------------------------------
// Spans and line/column conversion
// ---------------------------------------------------------------------------

#[test]
fn spec_diag_span_new_keeps_byte_offsets() {
    let span = Span::new(3, 7);

    assert_eq!((span.start, span.end), (3, 7));
}

#[test]
fn spec_diag_span_point_is_empty_at_offset() {
    assert_eq!(Span::point(5), Span::new(5, 5));
}

#[test]
fn spec_diag_span_to_covers_both_spans() {
    assert_eq!(Span::new(4, 6).to(Span::new(1, 2)), Span::new(1, 6));
    assert_eq!(Span::new(1, 2).to(Span::new(4, 6)), Span::new(1, 6));
}

#[test]
fn spec_diag_line_col_is_one_based() {
    let src = "ab\ncd";
    let index = LineIndex::new(src);

    assert_eq!(index.line_col(src, 0), (1, 1));
    assert_eq!(index.line_col(src, 1), (1, 2));
    assert_eq!(index.line_col(src, 3), (2, 1));
    assert_eq!(index.line_col(src, 5), (2, 3));
}

#[test]
fn spec_diag_line_col_counts_chars_not_bytes() {
    // `é` is 2 bytes and `😀` is 4, but each is one column.
    let src = "é😀x";
    let index = LineIndex::new(src);

    assert_eq!(index.line_col(src, 2), (1, 2));
    assert_eq!(index.line_col(src, 6), (1, 3));
    assert_eq!(index.line_col(src, 7), (1, 4));
}

#[test]
fn spec_diag_line_col_treats_crlf_as_one_line_break() {
    let src = "a\r\nb";
    let index = LineIndex::new(src);

    assert_eq!(index.line_col(src, 3), (2, 1));
}

#[test]
fn spec_diag_line_col_does_not_count_a_leading_bom() {
    let src = "\u{FEFF}poo";
    let index = LineIndex::new(src);

    assert_eq!(index.line_col(src, 3), (1, 1));
    assert_eq!(index.line_col(src, 4), (1, 2));
}

#[test]
fn spec_diag_line_col_clamps_offsets_past_the_end() {
    let src = "ab\ncd";
    let index = LineIndex::new(src);

    assert_eq!(index.line_col(src, 99), (2, 3));
    assert_eq!(index.line_col(src, u32::MAX), (2, 3));
    assert_eq!(LineIndex::new("").line_col("", 7), (1, 1));
}

#[test]
fn spec_diag_line_col_rounds_a_mid_char_offset_down() {
    // Offset 1 is inside the 2-byte `é`.
    let src = "é";
    let index = LineIndex::new(src);

    assert_eq!(index.line_col(src, 1), (1, 1));
}

#[test]
fn spec_diag_line_col_survives_a_mismatched_source() {
    let index = LineIndex::new("a\nb\nc\nd");

    assert_eq!(index.line_col("é", 1), (1, 1));
}

// ---------------------------------------------------------------------------
// Codes and kinds
// ---------------------------------------------------------------------------

#[test]
fn spec_diag_code_kind_comes_from_its_range() {
    assert_eq!(codes::UNEXPECTED_CHARACTER.kind(), Kind::Lex);
    assert_eq!(codes::SLIP_OPERATOR.kind(), Kind::Parse);
    assert_eq!(codes::UNDECLARED_NAME.kind(), Kind::Check);
    assert_eq!(codes::TYPE_MISMATCH.kind(), Kind::Runtime);
    assert_eq!(codes::STEP_LIMIT.kind(), Kind::Budget);
    assert_eq!(codes::UNGRANTED_TOOL.kind(), Kind::Capability);
    assert_eq!(codes::TOOL_FAILED.kind(), Kind::Host);
    assert_eq!(codes::SOURCE_TOO_LARGE.kind(), Kind::Io);
}

#[test]
fn spec_diag_code_displays_as_its_text() {
    assert_eq!(codes::UNTERMINATED_STRING.as_str(), "E0102");
    assert_eq!(codes::UNTERMINATED_STRING.to_string(), "E0102");
}

#[test]
fn spec_diag_kind_as_str_matches_the_json_names() {
    let names: Vec<&str> = [
        Kind::Lex,
        Kind::Parse,
        Kind::Check,
        Kind::Runtime,
        Kind::Budget,
        Kind::Capability,
        Kind::Host,
        Kind::Io,
    ]
    .iter()
    .map(|kind| kind.as_str())
    .collect();

    assert_eq!(
        names,
        [
            "lex",
            "parse",
            "check",
            "runtime",
            "budget",
            "capability",
            "host",
            "io"
        ]
    );
}

#[test]
fn spec_diag_catalogue_is_sorted_unique_well_formed_and_kinded() {
    let ranges = [
        ("E01", Kind::Lex),
        ("E02", Kind::Parse),
        ("E03", Kind::Check),
        ("E04", Kind::Runtime),
        ("E05", Kind::Budget),
        ("E06", Kind::Capability),
        ("E07", Kind::Host),
        ("E08", Kind::Io),
    ];
    let texts: Vec<&str> = codes::ALL.iter().map(|code| code.as_str()).collect();

    for code in codes::ALL {
        let text = code.as_str();
        assert!(
            text.len() == 5
                && text.starts_with('E')
                && text.bytes().skip(1).all(|byte| byte.is_ascii_digit()),
            "{text} is not `E` followed by four digits"
        );
        let range = ranges.iter().find(|(range, _)| text.starts_with(range));
        assert_eq!(
            range.map(|&(_, kind)| kind),
            Some(code.kind()),
            "{text} has the wrong kind for its range"
        );
    }
    for (index, text) in texts.iter().enumerate() {
        assert!(
            !texts[..index].contains(text),
            "duplicate code {text} in codes::ALL"
        );
    }
    assert!(
        texts.windows(2).all(|pair| pair[0] < pair[1]),
        "codes::ALL is not sorted: {texts:?}"
    );
}

#[test]
fn spec_diag_catalogue_lists_every_code() {
    let catalogue = [
        (codes::UNEXPECTED_CHARACTER, "E0101"),
        (codes::UNTERMINATED_STRING, "E0102"),
        (codes::INVALID_ESCAPE, "E0103"),
        (codes::UNTERMINATED_BLOCK_COMMENT, "E0104"),
        (codes::NUMBER_OUT_OF_RANGE, "E0105"),
        (codes::MALFORMED_NUMBER, "E0106"),
        (codes::NON_ASCII_IDENTIFIER, "E0107"),
        (codes::INVALID_UNICODE_ESCAPE, "E0108"),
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
        (codes::UNDECLARED_NAME, "E0301"),
        (codes::REDECLARED_NAME, "E0302"),
        (codes::ASSIGN_TO_IMMUTABLE, "E0303"),
        (codes::MUTATE_IMMUTABLE, "E0304"),
        (codes::FUNCTION_CHANGES_TOP_LEVEL, "E0305"),
        (codes::TYPE_NAME_AS_NAME, "E0306"),
        (codes::UNKNOWN_MODULE_ITEM, "E0307"),
        (codes::WRONG_ARITY, "E0308"),
        (codes::NON_STR_MAP_KEY, "E0309"),
        (codes::TYPE_MISMATCH, "E0401"),
        (codes::INTEGER_OVERFLOW, "E0402"),
        (codes::DIVISION_BY_ZERO, "E0403"),
        (codes::INDEX_OUT_OF_RANGE, "E0404"),
        (codes::MISSING_KEY, "E0405"),
        (codes::INVALID_INDEX, "E0406"),
        (codes::CONDITION_NOT_BOOL, "E0407"),
        (codes::NOT_ITERABLE, "E0408"),
        (codes::ANNOTATION_MISMATCH, "E0409"),
        (codes::MISSING_RETURN, "E0410"),
        (codes::UNKNOWN_METHOD, "E0411"),
        (codes::INVALID_ARGUMENT, "E0412"),
        (codes::NULL_ACCESS, "E0413"),
        (codes::NOT_CALLABLE, "E0414"),
        (codes::DYNAMIC_ARITY, "E0415"),
        (codes::CONVERSION_FAILED, "E0416"),
        (codes::UNINITIALIZED, "E0417"),
        (codes::SCRIPT_FAILED, "E0418"),
        (codes::FIELD_ACCESS, "E0419"),
        (codes::FUNCTION_COMPARISON, "E0420"),
        (codes::JSON_ERROR, "E0421"),
        (codes::STEP_LIMIT, "E0501"),
        (codes::DEPTH_LIMIT, "E0502"),
        (codes::ALLOCATION_LIMIT, "E0503"),
        (codes::DEADLINE, "E0504"),
        (codes::INTERRUPTED, "E0505"),
        (codes::UNGRANTED_TOOL, "E0601"),
        (codes::TOOL_FAILED, "E0701"),
        (codes::TOOL_BAD_VALUE, "E0702"),
        (codes::SOURCE_TOO_LARGE, "E0801"),
        (codes::UNREADABLE_FILE, "E0802"),
        (codes::INVALID_UTF8, "E0803"),
        (codes::BAD_USAGE, "E0804"),
        (codes::ENGINE_UNAVAILABLE, "E0805"),
        (codes::INTERNAL_ERROR, "E0806"),
        (codes::OUTPUT_FAILED, "E0807"),
    ];

    for (code, text) in catalogue {
        assert_eq!(code.as_str(), text);
    }
    let listed: Vec<_> = catalogue.iter().map(|&(code, _)| code).collect();
    assert_eq!(codes::ALL, listed.as_slice());
}

// ---------------------------------------------------------------------------
// Diagnostic construction and display
// ---------------------------------------------------------------------------

fn unterminated() -> Diagnostic {
    Diagnostic::new(codes::UNTERMINATED_STRING, "unterminated string literal")
}

#[test]
fn spec_diag_new_has_no_span_or_hint() {
    let diagnostic = unterminated();

    assert_eq!(diagnostic.code, codes::UNTERMINATED_STRING);
    assert_eq!(diagnostic.message, "unterminated string literal");
    assert_eq!(diagnostic.span, None);
    assert_eq!(diagnostic.hint, None);
}

#[test]
fn spec_diag_builders_set_span_and_hint() {
    let diagnostic = unterminated()
        .with_span(Span::new(8, 9))
        .with_hint("close the string with `\"`");

    assert_eq!(diagnostic.span, Some(Span::new(8, 9)));
    assert_eq!(
        diagnostic.hint.as_deref(),
        Some("close the string with `\"`")
    );
}

#[test]
fn spec_diag_kind_follows_the_code() {
    assert_eq!(unterminated().kind(), Kind::Lex);
    assert_eq!(
        Diagnostic::new(codes::SLIP_OPERATOR, "x").kind(),
        Kind::Parse
    );
}

#[test]
fn spec_diag_diagnostics_compare_by_value() {
    fn assert_eq_trait<T: Eq>() {}
    assert_eq_trait::<Diagnostic>();

    assert_eq!(unterminated(), unterminated());
    assert_ne!(unterminated(), unterminated().with_hint("close it"));
}

#[test]
fn spec_diag_display_is_one_line_with_code_and_message() {
    let diagnostic = unterminated()
        .with_span(Span::new(0, 1))
        .with_hint("close it");

    assert_eq!(
        diagnostic.to_string(),
        "error[E0102]: unterminated string literal"
    );
}

// ---------------------------------------------------------------------------
// Human rendering
// ---------------------------------------------------------------------------

#[test]
fn spec_diag_render_shows_location_source_caret_and_hint() {
    let src = "poo a = 1;\npoo b = 2;\npoo s = \"abc\n";
    let diagnostic = unterminated()
        .with_span(Span::new(30, 31))
        .with_hint("close the string with `\"`");

    assert_eq!(
        diagnostic.render(src, "script.poo"),
        "error[E0102]: unterminated string literal\n \
         --> script.poo:3:9\n  \
         |\n\
         3 | poo s = \"abc\n  \
         |         ^\n  \
         = hint: close the string with `\"`"
    );
}

#[test]
fn spec_diag_render_widens_the_gutter_for_long_line_numbers() {
    let src = format!("{}x", "\n".repeat(11));
    let diagnostic = unterminated().with_span(Span::new(11, 12));

    assert_eq!(
        diagnostic.render(&src, "a.poo"),
        "error[E0102]: unterminated string literal\n  \
         --> a.poo:12:1\n   \
         |\n\
         12 | x\n   \
         | ^"
    );
}

#[test]
fn spec_diag_render_caret_covers_the_span() {
    let src = "poo x = 1 === 2;";
    let diagnostic = Diagnostic::new(codes::SLIP_OPERATOR, "m").with_span(Span::new(10, 13));

    assert!(
        diagnostic
            .render(src, "a.poo")
            .ends_with("\n  |           ^^^"),
        "{}",
        diagnostic.render(src, "a.poo")
    );
}

#[test]
fn spec_diag_render_caret_counts_chars_not_bytes() {
    // `@` is byte 16 but char 12, so the caret follows 12 spaces.
    let src = "poo é = \"😀\" @";
    let diagnostic = Diagnostic::new(codes::UNEXPECTED_CHARACTER, "m").with_span(Span::new(16, 17));
    let rendered = diagnostic.render(src, "a.poo");

    assert!(rendered.contains(" --> a.poo:1:13\n"), "{rendered}");
    assert!(
        rendered.ends_with(&format!("\n  | {}^", " ".repeat(12))),
        "{rendered}"
    );
}

#[test]
fn spec_diag_render_point_span_gets_one_caret() {
    let src = "poo x = 1";
    let diagnostic = Diagnostic::new(codes::SLIP_OPERATOR, "m").with_span(Span::point(9));

    assert!(
        diagnostic
            .render(src, "a.poo")
            .ends_with("\n1 | poo x = 1\n  |          ^"),
        "{}",
        diagnostic.render(src, "a.poo")
    );
}

#[test]
fn spec_diag_render_multi_line_span_stops_at_the_end_of_its_first_line() {
    let src = "/* ab\ncd";
    let diagnostic =
        Diagnostic::new(codes::UNTERMINATED_BLOCK_COMMENT, "m").with_span(Span::new(0, 8));

    assert!(
        diagnostic
            .render(src, "a.poo")
            .ends_with("\n1 | /* ab\n  | ^^^^^"),
        "{}",
        diagnostic.render(src, "a.poo")
    );
}

#[test]
fn spec_diag_render_keeps_tabs_so_the_caret_lines_up() {
    let src = "\tpoo @";
    let diagnostic = Diagnostic::new(codes::UNEXPECTED_CHARACTER, "m").with_span(Span::new(5, 6));

    assert!(
        diagnostic
            .render(src, "a.poo")
            .ends_with("\n1 | \tpoo @\n  | \t    ^"),
        "{:?}",
        diagnostic.render(src, "a.poo")
    );
}

#[test]
fn spec_diag_render_drops_the_carriage_return_of_crlf() {
    let src = "poo x = @;\r\nreturn x;\r\n";
    let diagnostic = Diagnostic::new(codes::UNEXPECTED_CHARACTER, "m").with_span(Span::new(8, 9));

    assert!(
        diagnostic
            .render(src, "a.poo")
            .contains("\n1 | poo x = @;\n"),
        "{:?}",
        diagnostic.render(src, "a.poo")
    );
}

#[test]
fn spec_diag_render_shows_control_characters_as_visible_symbols() {
    let src = "poo x = \u{0}\u{1b}[2J;";
    let diagnostic = Diagnostic::new(codes::UNEXPECTED_CHARACTER, "m").with_span(Span::new(8, 9));
    let rendered = diagnostic.render(src, "a.poo");

    assert!(
        rendered.contains("\n1 | poo x = \u{2400}\u{241b}[2J;\n"),
        "{rendered:?}"
    );
    assert!(!rendered.contains('\u{1b}'), "{rendered:?}");
}

#[test]
fn spec_diag_render_skips_a_leading_bom() {
    let src = "\u{FEFF}@";
    let diagnostic = Diagnostic::new(codes::UNEXPECTED_CHARACTER, "m").with_span(Span::new(3, 4));

    assert!(
        diagnostic
            .render(src, "a.poo")
            .ends_with(" --> a.poo:1:1\n  |\n1 | @\n  | ^"),
        "{:?}",
        diagnostic.render(src, "a.poo")
    );
}

#[test]
fn spec_diag_render_without_span_omits_the_snippet() {
    let diagnostic = Diagnostic::new(codes::SOURCE_TOO_LARGE, "too large").with_hint("split it");

    assert_eq!(
        diagnostic.render("", "a.poo"),
        "error[E0801]: too large\n  = hint: split it"
    );
}

#[test]
fn spec_diag_render_without_hint_omits_the_hint_line() {
    let diagnostic = unterminated().with_span(Span::new(0, 1));

    assert_eq!(
        diagnostic.render("\"", "a.poo"),
        "error[E0102]: unterminated string literal\n \
         --> a.poo:1:1\n  \
         |\n\
         1 | \"\n  \
         | ^"
    );
}

#[test]
fn spec_diag_render_survives_out_of_range_and_mid_char_spans() {
    let src = "é\nx";
    for (start, end) in [(1, 2), (2, 1), (9, 99), (u32::MAX, u32::MAX), (0, u32::MAX)] {
        let rendered = unterminated()
            .with_span(Span::new(start, end))
            .render(src, "a.poo");
        assert!(rendered.contains('^'), "{start}..{end}: {rendered:?}");
    }
}

#[test]
fn spec_diag_render_shows_del_as_a_control_picture() {
    let src = "a\u{7f}b";
    let diagnostic = Diagnostic::new(codes::UNEXPECTED_CHARACTER, "m").with_span(Span::new(1, 2));
    let rendered = diagnostic.render(src, "a.poo");

    assert!(
        rendered.contains("\n1 | a\u{2421}b\n  |  ^"),
        "{rendered:?}"
    );
}

#[test]
fn spec_diag_render_replaces_c1_and_bidi_characters_in_the_source_line() {
    // One replacement character per input character keeps the caret aligned.
    let src = "a\u{85}\u{202e}\u{61c}\u{2066}\u{200f}@";
    let diagnostic = Diagnostic::new(codes::UNEXPECTED_CHARACTER, "m").with_span(Span::new(14, 15));
    let rendered = diagnostic.render(src, "a.poo");

    assert!(
        rendered.ends_with("\n1 | a\u{fffd}\u{fffd}\u{fffd}\u{fffd}\u{fffd}@\n  |       ^"),
        "{rendered:?}"
    );
}

#[test]
fn spec_diag_render_escapes_unsafe_characters_in_message_hint_and_path() {
    let diagnostic = Diagnostic::new(codes::UNEXPECTED_CHARACTER, "bad \u{1b}[2J here")
        .with_span(Span::new(0, 1))
        .with_hint("flip \u{202e} and \u{85} and \u{7f}");
    let rendered = diagnostic.render("@", "dir\u{9b}31m/a\u{2067}.poo");

    assert_eq!(
        rendered,
        "error[E0101]: bad \\u{1b}[2J here\n \
         --> dir\\u{9b}31m/a\\u{2067}.poo:1:1\n  \
         |\n\
         1 | @\n  \
         | ^\n  \
         = hint: flip \\u{202e} and \\u{85} and \\u{7f}"
    );
}

#[test]
fn spec_diag_display_escapes_unsafe_characters() {
    let diagnostic = Diagnostic::new(codes::UNEXPECTED_CHARACTER, "a\u{0}b\u{200e}c\nd");

    assert_eq!(
        diagnostic.to_string(),
        "error[E0101]: a\\u{0}b\\u{200e}c\\u{a}d"
    );
}

/// The snippet line and caret line of a rendering.
fn snippet_lines(rendered: &str) -> (&str, &str) {
    let lines: Vec<&str> = rendered.lines().collect();
    match lines.as_slice() {
        [_, _, _, snippet, carets, ..] => (snippet, carets),
        _ => panic!("no snippet in {rendered:?}"),
    }
}

#[test]
fn spec_diag_render_keeps_a_line_of_120_chars_whole() {
    let src = format!("{}@", "a".repeat(119));
    let diagnostic =
        Diagnostic::new(codes::UNEXPECTED_CHARACTER, "m").with_span(Span::new(119, 120));
    let rendered = diagnostic.render(&src, "a.poo");

    assert_eq!(
        snippet_lines(&rendered),
        (
            format!("1 | {src}").as_str(),
            format!("  | {}^", " ".repeat(119)).as_str()
        )
    );
}

#[test]
fn spec_diag_render_cuts_a_long_line_to_a_window_around_the_span() {
    let src = format!("{}@{}", "a".repeat(200), "b".repeat(99));
    let diagnostic =
        Diagnostic::new(codes::UNEXPECTED_CHARACTER, "m").with_span(Span::new(200, 201));
    let rendered = diagnostic.render(&src, "a.poo");

    assert!(rendered.contains(" --> a.poo:1:201\n"), "{rendered}");
    assert_eq!(
        snippet_lines(&rendered),
        (
            format!("1 | ...{}@{}...", "a".repeat(30), "b".repeat(89)).as_str(),
            format!("  | {}^", " ".repeat(33)).as_str()
        )
    );
}

#[test]
fn spec_diag_render_cuts_only_the_end_of_a_long_line_when_the_span_is_early() {
    let src = format!("@{}", "b".repeat(299));
    let diagnostic = Diagnostic::new(codes::UNEXPECTED_CHARACTER, "m").with_span(Span::new(0, 1));
    let rendered = diagnostic.render(&src, "a.poo");

    assert_eq!(
        snippet_lines(&rendered),
        (format!("1 | @{}...", "b".repeat(119)).as_str(), "  | ^")
    );
}

#[test]
fn spec_diag_render_cuts_only_the_start_of_a_long_line_when_the_span_is_late() {
    let src = format!("{}@", "a".repeat(299));
    let diagnostic =
        Diagnostic::new(codes::UNEXPECTED_CHARACTER, "m").with_span(Span::new(299, 300));
    let rendered = diagnostic.render(&src, "a.poo");

    assert_eq!(
        snippet_lines(&rendered),
        (
            format!("1 | ...{}@", "a".repeat(119)).as_str(),
            format!("  | {}^", " ".repeat(122)).as_str()
        )
    );
}

#[test]
fn spec_diag_render_caps_the_carets_to_the_window() {
    let src = format!("{}{}", "a".repeat(10), "b".repeat(290));
    let diagnostic = Diagnostic::new(codes::UNTERMINATED_STRING, "m").with_span(Span::new(10, 300));
    let rendered = diagnostic.render(&src, "a.poo");

    assert_eq!(
        snippet_lines(&rendered),
        (
            format!("1 | {}{}...", "a".repeat(10), "b".repeat(110)).as_str(),
            format!("  | {}{}", " ".repeat(10), "^".repeat(110)).as_str()
        )
    );
}

// ---------------------------------------------------------------------------
// JSON rendering
// ---------------------------------------------------------------------------

#[test]
fn spec_diag_to_json_follows_the_v1_schema() {
    let src = "poo \"abcd";
    let diagnostic = unterminated()
        .with_span(Span::new(4, 8))
        .with_hint("close the string with `\"`");

    assert_eq!(
        diagnostic.to_json(src),
        r#"{"schema":"poo.diagnostic/v1","code":"E0102","kind":"lex","message":"unterminated string literal","span":{"line":1,"col":5,"end_line":1,"end_col":9},"hint":"close the string with `\"`"}"#
    );
}

#[test]
fn spec_diag_to_json_writes_null_for_a_missing_span_and_hint() {
    let diagnostic = Diagnostic::new(codes::SOURCE_TOO_LARGE, "too large");

    assert_eq!(
        diagnostic.to_json(""),
        r#"{"schema":"poo.diagnostic/v1","code":"E0801","kind":"io","message":"too large","span":null,"hint":null}"#
    );
}

#[test]
fn spec_diag_to_json_escapes_strings() {
    let diagnostic = Diagnostic::new(
        codes::INVALID_ESCAPE,
        "quote \" backslash \\ newline \n tab \t nul \u{0} bell \u{7} sep \u{2028} é",
    );

    let expected = concat!(
        r#""message":"quote \" backslash \\ newline \n tab \t nul "#,
        r#"\u0000 bell \u0007 sep \u"#,
        "2028 é\""
    );

    assert!(
        diagnostic.to_json("").contains(expected),
        "{}",
        diagnostic.to_json("")
    );
}

#[test]
fn spec_diag_to_json_escapes_del_c1_and_bidi_characters() {
    let diagnostic = Diagnostic::new(
        codes::UNEXPECTED_CHARACTER,
        "\u{7f}\u{85}\u{9f}\u{61c}\u{200e}\u{202e}\u{2066}",
    )
    .with_hint("\u{2069}");

    assert_eq!(
        diagnostic.to_json(""),
        concat!(
            r#"{"schema":"poo.diagnostic/v1","code":"E0101","kind":"lex","message":""#,
            r#"\u007f\u0085\u009f\u061c\u200e\u202e\u2066","span":null,"hint":"\u2069"}"#
        )
    );
}

#[test]
fn spec_diag_to_json_span_counts_chars_and_lines() {
    let src = "é\n😀 @@";
    let diagnostic = Diagnostic::new(codes::UNEXPECTED_CHARACTER, "m").with_span(Span::new(8, 10));

    assert!(
        diagnostic
            .to_json(src)
            .contains(r#""span":{"line":2,"col":3,"end_line":2,"end_col":5}"#),
        "{}",
        diagnostic.to_json(src)
    );
}

#[test]
fn spec_diag_to_json_span_end_may_be_on_a_later_line() {
    let src = "/* a\nbc";
    let diagnostic =
        Diagnostic::new(codes::UNTERMINATED_BLOCK_COMMENT, "m").with_span(Span::new(0, 7));

    assert!(
        diagnostic
            .to_json(src)
            .contains(r#""span":{"line":1,"col":1,"end_line":2,"end_col":3}"#),
        "{}",
        diagnostic.to_json(src)
    );
}

// ---------------------------------------------------------------------------
// Lexer helpers
// ---------------------------------------------------------------------------

/// The token kinds of `src`, without the final `Eof`.
fn kinds(src: &str) -> Vec<TokenKind> {
    let tokens = lex(src).unwrap_or_else(|error| panic!("{}", error.render(src, "test.poo")));
    let mut kinds: Vec<TokenKind> = tokens.into_iter().map(|token| token.kind).collect();
    assert_eq!(
        kinds.pop(),
        Some(TokenKind::Eof),
        "the last token must be Eof"
    );
    kinds
}

fn ident(name: &str) -> TokenKind {
    TokenKind::Ident(name.to_string())
}

fn string(value: &str) -> TokenKind {
    TokenKind::Str(value.to_string())
}

/// The diagnostic for `src`, which must fail to lex.
fn lex_error(src: &str) -> Diagnostic {
    match lex(src) {
        Ok(tokens) => panic!("expected a lexical error for {src:?}, got {tokens:?}"),
        Err(error) => error,
    }
}

/// The source text under the diagnostic's span.
fn spanned<'a>(src: &'a str, error: &Diagnostic) -> &'a str {
    let span = error.span.expect("lexer diagnostics always have a span");
    &src[span.start as usize..span.end as usize]
}

fn hint(error: &Diagnostic) -> &str {
    error.hint.as_deref().expect("expected a hint")
}

// ---------------------------------------------------------------------------
// Tokens: end of input, whitespace, comments, BOM
// ---------------------------------------------------------------------------

#[test]
fn spec_lexer_empty_source_is_only_eof() {
    assert_eq!(
        lex("").unwrap(),
        vec![Token {
            kind: TokenKind::Eof,
            span: Span::point(0)
        }]
    );
}

#[test]
fn spec_lexer_eof_is_an_empty_span_at_the_end_of_input() {
    let tokens = lex("x  \n").unwrap();

    assert_eq!(
        tokens.last(),
        Some(&Token {
            kind: TokenKind::Eof,
            span: Span::point(4)
        })
    );
}

#[test]
fn spec_lexer_skips_space_tab_cr_and_lf() {
    assert_eq!(kinds(" \t\r\n x \r\n\ty "), [ident("x"), ident("y")]);
}

#[test]
fn spec_lexer_skips_line_comments() {
    assert_eq!(
        kinds("x // comment ; \"\n// another\ny"),
        [ident("x"), ident("y")]
    );
}

#[test]
fn spec_lexer_line_comment_may_end_the_input() {
    assert_eq!(kinds("x // no newline"), [ident("x")]);
}

#[test]
fn spec_lexer_skips_block_comments_across_lines() {
    assert_eq!(kinds("x /* a\n b ; */ y"), [ident("x"), ident("y")]);
}

#[test]
fn spec_lexer_block_comments_do_not_nest() {
    // The first `*/` closes the comment, so `c */` is left over.
    assert_eq!(
        kinds("/* a /* b */ c */"),
        [ident("c"), TokenKind::Star, TokenKind::Slash]
    );
}

#[test]
fn spec_lexer_comment_markers_inside_strings_are_text() {
    assert_eq!(
        kinds(r#""// not /* a comment""#),
        [string("// not /* a comment")]
    );
}

#[test]
fn spec_lexer_skips_a_leading_bom() {
    let tokens = lex("\u{FEFF}x").unwrap();

    assert_eq!(tokens[0].kind, ident("x"));
    assert_eq!(tokens[0].span, Span::new(3, 4));
}

#[test]
fn spec_lexer_handles_a_mebibyte_of_whitespace() {
    let src = format!("{}x", " \n".repeat(512 * 1024));

    assert_eq!(kinds(&src), [ident("x")]);
}

#[test]
fn spec_lexer_handles_a_mebibyte_of_comments() {
    let src = format!("{}x", "//\n/**/".repeat(1024 * 1024 / 7));

    assert_eq!(kinds(&src), [ident("x")]);
}

// ---------------------------------------------------------------------------
// Tokens: identifiers and keywords
// ---------------------------------------------------------------------------

#[test]
fn spec_lexer_reads_ascii_identifiers() {
    assert_eq!(
        kinds("x snake_case CamelCase _tmp a1 __"),
        [
            ident("x"),
            ident("snake_case"),
            ident("CamelCase"),
            ident("_tmp"),
            ident("a1"),
            ident("__"),
        ]
    );
}

#[test]
fn spec_lexer_single_underscore_is_an_identifier() {
    assert_eq!(kinds("_"), [ident("_")]);
}

#[test]
fn spec_lexer_reads_every_keyword() {
    use TokenKind::*;

    assert_eq!(
        kinds(
            "poo poof mut if else while for in break continue return \
             use true false null struct impl self Self"
        ),
        [
            Poo, Poof, Mut, If, Else, While, For, In, Break, Continue, Return, Use, True, False,
            Null, Struct, Impl, SelfValue, SelfType,
        ]
    );
}

#[test]
fn spec_lexer_keywords_are_case_sensitive() {
    assert_eq!(
        kinds("Poo TRUE Null SELF"),
        [ident("Poo"), ident("TRUE"), ident("Null"), ident("SELF")]
    );
}

#[test]
fn spec_lexer_keyword_prefixes_are_identifiers() {
    assert_eq!(
        kinds("pool poofy iff format"),
        [ident("pool"), ident("poofy"), ident("iff"), ident("format")]
    );
}

#[test]
fn spec_lexer_slip_words_are_identifiers() {
    // The parser reports slip words; the lexer only reads them.
    assert_eq!(
        kinds("let fn elif and pub"),
        [
            ident("let"),
            ident("fn"),
            ident("elif"),
            ident("and"),
            ident("pub")
        ]
    );
}

// ---------------------------------------------------------------------------
// Tokens: numbers
// ---------------------------------------------------------------------------

#[test]
fn spec_lexer_reads_decimal_integers() {
    assert_eq!(
        kinds("0 7 42 1234567890"),
        [
            TokenKind::Int(0),
            TokenKind::Int(7),
            TokenKind::Int(42),
            TokenKind::Int(1_234_567_890)
        ]
    );
}

#[test]
fn spec_lexer_reads_integer_separators() {
    assert_eq!(
        kinds("1_000_000 1_2_3"),
        [TokenKind::Int(1_000_000), TokenKind::Int(123)]
    );
}

#[test]
fn spec_lexer_reads_the_largest_integer() {
    assert_eq!(kinds("9223372036854775807"), [TokenKind::Int(i64::MAX)]);
}

#[test]
fn spec_lexer_reads_floats() {
    assert_eq!(
        kinds("1.0 0.5 12.375 1_000.5 0.000_1"),
        [
            TokenKind::Float(1.0),
            TokenKind::Float(0.5),
            TokenKind::Float(12.375),
            TokenKind::Float(1000.5),
            TokenKind::Float(0.0001),
        ]
    );
}

#[test]
fn spec_lexer_reads_float_exponents() {
    assert_eq!(
        kinds("1e3 2.5E-4 1e+2 0e0 6.02e2_3"),
        [
            TokenKind::Float(1e3),
            TokenKind::Float(2.5e-4),
            TokenKind::Float(1e2),
            TokenKind::Float(0.0),
            TokenKind::Float(6.02e23),
        ]
    );
}

#[test]
fn spec_lexer_reads_the_largest_float() {
    assert_eq!(
        kinds("1.7976931348623157e308"),
        [TokenKind::Float(f64::MAX)]
    );
}

#[test]
fn spec_lexer_float_underflow_rounds_to_zero() {
    assert_eq!(kinds("1e-999"), [TokenKind::Float(0.0)]);
}

#[test]
fn spec_lexer_integer_dot_letter_is_a_method_call() {
    assert_eq!(
        kinds("1.to_float()"),
        [
            TokenKind::Int(1),
            TokenKind::Dot,
            ident("to_float"),
            TokenKind::LParen,
            TokenKind::RParen,
        ]
    );
}

#[test]
fn spec_lexer_integer_dot_underscore_is_member_access() {
    assert_eq!(
        kinds("1._x"),
        [TokenKind::Int(1), TokenKind::Dot, ident("_x")]
    );
}

#[test]
fn spec_lexer_integer_dot_dot_is_a_range() {
    assert_eq!(
        kinds("1..5"),
        [TokenKind::Int(1), TokenKind::DotDot, TokenKind::Int(5)]
    );
}

#[test]
fn spec_lexer_float_may_be_followed_by_a_method_call() {
    assert_eq!(
        kinds("2.5.floor()"),
        [
            TokenKind::Float(2.5),
            TokenKind::Dot,
            ident("floor"),
            TokenKind::LParen,
            TokenKind::RParen,
        ]
    );
}

// ---------------------------------------------------------------------------
// Tokens: strings
// ---------------------------------------------------------------------------

#[test]
fn spec_lexer_reads_double_quoted_strings() {
    assert_eq!(kinds(r#""hello" """#), [string("hello"), string("")]);
}

#[test]
fn spec_lexer_reads_single_quoted_strings() {
    assert_eq!(kinds("'hello' ''"), [string("hello"), string("")]);
}

#[test]
fn spec_lexer_strings_may_contain_the_other_quote() {
    assert_eq!(
        kinds(r#""it's" 'say "hi"'"#),
        [string("it's"), string("say \"hi\"")]
    );
}

#[test]
fn spec_lexer_strings_may_span_lines() {
    assert_eq!(kinds("\"a\nb\""), [string("a\nb")]);
}

#[test]
fn spec_lexer_strings_turn_crlf_into_lf() {
    assert_eq!(kinds("\"a\r\nb\rc\""), [string("a\nb\rc")]);
}

#[test]
fn spec_lexer_strings_keep_non_ascii_text() {
    assert_eq!(kinds("\"မင်္ဂလာပါ 😀\""), [string("မင်္ဂလာပါ 😀")]);
}

#[test]
fn spec_lexer_reads_simple_escapes() {
    assert_eq!(
        kinds(r#""\n\t\r\\\"\'\/\0\b\f""#),
        [string("\n\t\r\\\"'/\0\u{8}\u{c}")]
    );
}

#[test]
fn spec_lexer_single_quoted_strings_read_the_same_escapes() {
    assert_eq!(kinds(r#"'\'\"\n'"#), [string("'\"\n")]);
}

#[test]
fn spec_lexer_reads_braced_unicode_escapes() {
    assert_eq!(
        kinds(r#""\u{41}\u{e9}\u{1F600}\u{0}\u{10FFFF}""#),
        [string("Aé😀\0\u{10FFFF}")]
    );
}

#[test]
fn spec_lexer_reads_json_unicode_escapes() {
    let src = concat!('"', '\\', "u00e9", '\\', "u00C9", '"');

    assert_eq!(kinds(src), [string("éÉ")]);
}

#[test]
fn spec_lexer_combines_a_json_surrogate_pair() {
    let src = concat!('"', '\\', "uD83D", '\\', "uDE00", '"');

    assert_eq!(kinds(src), [string("😀")]);
}

#[test]
fn spec_lexer_reads_json_text_unchanged() {
    let src = r#"{"name": "Ada", "tags": ["a\/b", "\u00e9"], "n": -1.5e3, "ok": true, "x": null}"#;

    assert_eq!(
        kinds(src),
        [
            TokenKind::LBrace,
            string("name"),
            TokenKind::Colon,
            string("Ada"),
            TokenKind::Comma,
            string("tags"),
            TokenKind::Colon,
            TokenKind::LBracket,
            string("a/b"),
            TokenKind::Comma,
            string("é"),
            TokenKind::RBracket,
            TokenKind::Comma,
            string("n"),
            TokenKind::Colon,
            TokenKind::Minus,
            TokenKind::Float(1500.0),
            TokenKind::Comma,
            string("ok"),
            TokenKind::Colon,
            TokenKind::True,
            TokenKind::Comma,
            string("x"),
            TokenKind::Colon,
            TokenKind::Null,
            TokenKind::RBrace,
        ]
    );
}

// ---------------------------------------------------------------------------
// Tokens: punctuation
// ---------------------------------------------------------------------------

#[test]
fn spec_lexer_reads_every_punctuation_token() {
    use TokenKind::*;

    assert_eq!(
        kinds(
            "( ) [ ] { } , ; : :: . .. -> ? = += -= *= /= %= \
             + - * / % ! && || ?? == != < <= > >="
        ),
        [
            LParen,
            RParen,
            LBracket,
            RBracket,
            LBrace,
            RBrace,
            Comma,
            Semi,
            Colon,
            ColonColon,
            Dot,
            DotDot,
            Arrow,
            Question,
            Eq,
            PlusEq,
            MinusEq,
            StarEq,
            SlashEq,
            PercentEq,
            Plus,
            Minus,
            Star,
            Slash,
            Percent,
            Bang,
            AndAnd,
            OrOr,
            QuestionQuestion,
            EqEq,
            BangEq,
            Lt,
            LtEq,
            Gt,
            GtEq,
        ]
    );
}

#[test]
fn spec_lexer_punctuation_uses_the_longest_match() {
    use TokenKind::*;

    assert_eq!(
        kinds("a::b->c<=d!=e??f..g"),
        [
            ident("a"),
            ColonColon,
            ident("b"),
            Arrow,
            ident("c"),
            LtEq,
            ident("d"),
            BangEq,
            ident("e"),
            QuestionQuestion,
            ident("f"),
            DotDot,
            ident("g"),
        ]
    );
}

#[test]
fn spec_lexer_separated_characters_are_separate_tokens() {
    use TokenKind::*;

    assert_eq!(kinds("= = - > : :"), [Eq, Eq, Minus, Gt, Colon, Colon]);
}

#[test]
fn spec_lexer_negative_numbers_are_minus_then_number() {
    assert_eq!(
        kinds("-1 -2.5"),
        [
            TokenKind::Minus,
            TokenKind::Int(1),
            TokenKind::Minus,
            TokenKind::Float(2.5)
        ]
    );
}

// ---------------------------------------------------------------------------
// Tokens: spans and descriptions
// ---------------------------------------------------------------------------

#[test]
fn spec_lexer_spans_are_byte_offsets() {
    // The emoji is 4 bytes, so the string token spans bytes 8..14.
    let src = "poo s = \"😀\";";
    let spans: Vec<(u32, u32)> = lex(src)
        .unwrap()
        .iter()
        .map(|token| (token.span.start, token.span.end))
        .collect();

    assert_eq!(spans, [(0, 3), (4, 5), (6, 7), (8, 14), (14, 15), (15, 15)]);
}

#[test]
fn spec_lexer_token_spans_cover_the_source_text() {
    let src = "poo mut total: int = 1_000 + 2.5e3; // done";
    let texts: Vec<&str> = lex(src)
        .unwrap()
        .iter()
        .map(|token| &src[token.span.start as usize..token.span.end as usize])
        .collect();

    assert_eq!(
        texts,
        [
            "poo", "mut", "total", ":", "int", "=", "1_000", "+", "2.5e3", ";", ""
        ]
    );
}

#[test]
fn spec_lexer_describes_tokens_for_messages() {
    assert_eq!(TokenKind::Semi.describe(), "`;`");
    assert_eq!(TokenKind::ColonColon.describe(), "`::`");
    assert_eq!(ident("foo").describe(), "identifier `foo`");
    assert_eq!(TokenKind::Poof.describe(), "keyword `poof`");
    assert_eq!(TokenKind::SelfType.describe(), "keyword `Self`");
    assert_eq!(TokenKind::Int(42).describe(), "integer `42`");
    assert_eq!(TokenKind::Float(2.5).describe(), "float `2.5`");
    assert_eq!(string("hi\n").describe(), "string \"hi\\n\"");
    assert_eq!(TokenKind::Eof.describe(), "end of input");
}

#[test]
fn spec_lexer_describe_shortens_long_strings() {
    let description = string(&"x".repeat(1000)).describe();

    assert_eq!(description, format!("string \"{}\"...", "x".repeat(32)));
}

#[test]
fn spec_lexer_describe_shortens_long_identifiers() {
    assert_eq!(
        ident(&"a".repeat(32)).describe(),
        format!("identifier `{}`", "a".repeat(32))
    );
    assert_eq!(
        ident(&"a".repeat(1000)).describe(),
        format!("identifier `{}...`", "a".repeat(32))
    );
}

// ---------------------------------------------------------------------------
// E0101: unexpected character
// ---------------------------------------------------------------------------

#[test]
fn spec_lexer_e0101_rejects_an_unexpected_character() {
    let src = "poo x = 1 @ 2;";
    let error = lex_error(src);

    assert_eq!(error.code, codes::UNEXPECTED_CHARACTER);
    assert_eq!(error.kind(), Kind::Lex);
    assert_eq!(error.message, "unexpected character `@`");
    assert_eq!(error.span, Some(Span::new(10, 11)));
}

#[test]
fn spec_lexer_e0101_hints_that_comments_start_with_slashes() {
    let error = lex_error("# comment");

    assert_eq!(error.code, codes::UNEXPECTED_CHARACTER);
    assert!(hint(&error).contains("`//`"), "{error:?}");
}

#[test]
fn spec_lexer_e0101_rejects_a_single_ampersand() {
    let error = lex_error("a & b");

    assert_eq!(error.code, codes::UNEXPECTED_CHARACTER);
    assert_eq!(error.message, "unexpected character `&`");
    assert!(hint(&error).contains("`&&`"), "{error:?}");
}

#[test]
fn spec_lexer_e0101_rejects_a_single_pipe() {
    let error = lex_error("a | b");

    assert_eq!(error.code, codes::UNEXPECTED_CHARACTER);
    assert!(hint(&error).contains("`||`"), "{error:?}");
}

#[test]
fn spec_lexer_e0101_rejects_unicode_whitespace() {
    let src = "poo\u{a0}x = 1;";
    let error = lex_error(src);

    assert_eq!(error.code, codes::UNEXPECTED_CHARACTER);
    assert_eq!(error.message, "unexpected character `\\u{a0}` (U+00A0)");
    assert_eq!(spanned(src, &error), "\u{a0}");
    assert!(hint(&error).contains("space"), "{error:?}");
}

#[test]
fn spec_lexer_e0101_rejects_curly_quotes() {
    let error = lex_error("println(\u{201c}hi\u{201d});");

    assert_eq!(error.code, codes::UNEXPECTED_CHARACTER);
    assert_eq!(error.message, "unexpected character `\u{201c}` (U+201C)");
    assert_eq!(hint(&error), "write the ASCII `\"` instead");
}

#[test]
fn spec_lexer_e0101_suggests_ascii_for_typographic_characters() {
    let cases = [
        ('\u{2192}', "->"),
        ('\u{2212}', "-"),
        ('\u{2264}', "<="),
        ('\u{2265}', ">="),
        ('\u{2260}', "!="),
        ('\u{d7}', "*"),
        ('\u{f7}', "/"),
        ('\u{2026}', ".."),
        ('\u{201c}', "\""),
        ('\u{201d}', "\""),
        ('\u{2018}', "'"),
        ('\u{2019}', "'"),
    ];

    for (typographic, ascii) in cases {
        let src = format!("a {typographic} b");
        let error = lex_error(&src);

        assert_eq!(error.code, codes::UNEXPECTED_CHARACTER, "{src}");
        assert_eq!(spanned(&src, &error), typographic.to_string(), "{src}");
        assert_eq!(hint(&error), format!("write the ASCII `{ascii}` instead"));
    }
}

#[test]
fn spec_lexer_e0101_rejects_a_bom_after_the_start() {
    let error = lex_error("x\u{FEFF}");

    assert_eq!(error.code, codes::UNEXPECTED_CHARACTER);
    assert_eq!(error.span, Some(Span::new(1, 4)));
    assert!(hint(&error).contains("byte-order mark"), "{error:?}");
}

#[test]
fn spec_lexer_e0101_shows_control_characters_escaped() {
    let error = lex_error("x\u{0}");

    assert_eq!(error.code, codes::UNEXPECTED_CHARACTER);
    assert_eq!(error.message, "unexpected character `\\0` (U+0000)");
}

#[test]
fn spec_lexer_e0101_shows_c1_and_bidi_characters_escaped() {
    let cases = [
        ('\u{85}', "`\\u{85}` (U+0085)"),
        ('\u{9b}', "`\\u{9b}` (U+009B)"),
        ('\u{61c}', "`\\u{61c}` (U+061C)"),
        ('\u{200f}', "`\\u{200f}` (U+200F)"),
        ('\u{202e}', "`\\u{202e}` (U+202E)"),
        ('\u{2067}', "`\\u{2067}` (U+2067)"),
    ];

    for (ch, shown) in cases {
        let error = lex_error(&format!("x{ch}"));

        assert_eq!(error.code, codes::UNEXPECTED_CHARACTER);
        assert_eq!(error.message, format!("unexpected character {shown}"));
    }
}

#[test]
fn spec_lexer_e0101_rejects_a_non_letter_symbol() {
    let error = lex_error("a \u{2192} b");

    assert_eq!(error.code, codes::UNEXPECTED_CHARACTER);
    assert_eq!(error.message, "unexpected character `\u{2192}` (U+2192)");
}

// ---------------------------------------------------------------------------
// E0102: unterminated string
// ---------------------------------------------------------------------------

#[test]
fn spec_lexer_e0102_unterminated_string_points_at_the_opening_quote() {
    let src = "poo s = \"abc\nmore";
    let error = lex_error(src);

    assert_eq!(error.code, codes::UNTERMINATED_STRING);
    assert_eq!(error.message, "unterminated string literal `\"abc...`");
    assert_eq!(error.span, Some(Span::new(8, 9)));
    assert_eq!(hint(&error), "close the string with `\"`");
}

#[test]
fn spec_lexer_e0102_message_quotes_the_first_20_chars() {
    let error = lex_error(&format!("'{}", "a".repeat(50)));

    assert_eq!(
        error.message,
        format!("unterminated string literal `'{}...`", "a".repeat(19))
    );
}

#[test]
fn spec_lexer_e0102_hint_uses_the_single_quote() {
    let error = lex_error("'abc");

    assert_eq!(error.code, codes::UNTERMINATED_STRING);
    assert_eq!(hint(&error), "close the string with `'`");
}

#[test]
fn spec_lexer_e0102_other_quote_does_not_close_a_string() {
    let error = lex_error("\"abc'");

    assert_eq!(error.code, codes::UNTERMINATED_STRING);
    assert_eq!(error.span, Some(Span::new(0, 1)));
}

#[test]
fn spec_lexer_e0102_backslash_at_end_of_input() {
    let error = lex_error("\"abc\\");

    assert_eq!(error.code, codes::UNTERMINATED_STRING);
    assert_eq!(error.span, Some(Span::new(0, 1)));
}

#[test]
fn spec_lexer_e0102_escaped_quote_does_not_close_a_string() {
    let error = lex_error(r#""abc\""#);

    assert_eq!(error.code, codes::UNTERMINATED_STRING);
}

#[test]
fn spec_lexer_e0102_renders_for_people() {
    let src = "poo a = 1;\npoo b = 2;\npoo s = \"abc\n";

    assert_eq!(
        lex_error(src).render(src, "script.poo"),
        "error[E0102]: unterminated string literal `\"abc`\n \
         --> script.poo:3:9\n  \
         |\n\
         3 | poo s = \"abc\n  \
         |         ^\n  \
         = hint: close the string with `\"`"
    );
}

// ---------------------------------------------------------------------------
// E0103: invalid escape
// ---------------------------------------------------------------------------

#[test]
fn spec_lexer_e0103_rejects_an_unknown_escape() {
    let src = r#"poo s = "a\qb";"#;
    let error = lex_error(src);

    assert_eq!(error.code, codes::INVALID_ESCAPE);
    assert_eq!(error.message, "invalid escape `\\q` in a string literal");
    assert_eq!(spanned(src, &error), "\\q");
    assert!(hint(&error).contains("`\\\\`"), "{error:?}");
}

#[test]
fn spec_lexer_e0103_suggests_a_unicode_escape_for_hex_escapes() {
    let src = r#""\x41""#;
    let error = lex_error(src);

    assert_eq!(error.code, codes::INVALID_ESCAPE);
    assert_eq!(spanned(src, &error), "\\x41");
    assert!(hint(&error).contains("`\\u{41}`"), "{error:?}");
}

#[test]
fn spec_lexer_e0103_rejects_a_backslash_before_a_line_break() {
    let src = "\"a\\\nb\"";
    let error = lex_error(src);

    assert_eq!(error.code, codes::INVALID_ESCAPE);
    assert_eq!(spanned(src, &error), "\\");
    assert!(hint(&error).contains("span lines"), "{error:?}");
}

// ---------------------------------------------------------------------------
// E0104: unterminated block comment
// ---------------------------------------------------------------------------

#[test]
fn spec_lexer_e0104_unterminated_block_comment_points_at_the_opener() {
    let src = "x /* never\nclosed";
    let error = lex_error(src);

    assert_eq!(error.code, codes::UNTERMINATED_BLOCK_COMMENT);
    assert_eq!(error.message, "unterminated block comment `/* never...`");
    assert_eq!(spanned(src, &error), "/*");
    assert!(hint(&error).contains("`*/`"), "{error:?}");
}

#[test]
fn spec_lexer_e0104_comment_cannot_close_on_its_opening_star() {
    let error = lex_error("/*/");

    assert_eq!(error.code, codes::UNTERMINATED_BLOCK_COMMENT);
}

// ---------------------------------------------------------------------------
// E0105: number out of range
// ---------------------------------------------------------------------------

#[test]
fn spec_lexer_e0105_rejects_an_integer_above_the_maximum() {
    let src = "poo n = 99999999999999999999;";
    let error = lex_error(src);

    assert_eq!(error.code, codes::NUMBER_OUT_OF_RANGE);
    assert_eq!(
        error.message,
        "integer literal `99999999999999999999` is too large for `int`"
    );
    assert_eq!(spanned(src, &error), "99999999999999999999");
    assert!(hint(&error).contains("9223372036854775807"), "{error:?}");
}

#[test]
fn spec_lexer_e0105_points_to_int_min_for_its_magnitude() {
    let error = lex_error("-9223372036854775808");

    assert_eq!(error.code, codes::NUMBER_OUT_OF_RANGE);
    assert!(hint(&error).contains("`std::math::INT_MIN`"), "{error:?}");
}

#[test]
fn spec_lexer_e0105_shortens_a_huge_literal_in_the_message() {
    let error = lex_error(&"9".repeat(100_000));

    assert_eq!(error.code, codes::NUMBER_OUT_OF_RANGE);
    assert!(error.message.len() < 200, "{}", error.message);
}

#[test]
fn spec_lexer_e0105_rejects_a_float_that_overflows() {
    let src = "poo x = 1e999;";
    let error = lex_error(src);

    assert_eq!(error.code, codes::NUMBER_OUT_OF_RANGE);
    assert_eq!(
        error.message,
        "float literal `1e999` is too large for `float`"
    );
    assert_eq!(spanned(src, &error), "1e999");
    assert_eq!(
        hint(&error),
        "the largest finite `float` is `1.7976931348623157e308`"
    );
}

#[test]
fn spec_lexer_e0105_rejects_a_float_just_above_the_maximum() {
    // `1.7976931348623158e308` still rounds down to the largest float.
    assert_eq!(
        kinds("1.7976931348623158e308"),
        [TokenKind::Float(f64::MAX)]
    );
    for src in ["1.8e308", "1.7976931348623159e308", "1_000e306"] {
        assert_eq!(lex_error(src).code, codes::NUMBER_OUT_OF_RANGE, "{src}");
    }
}

// ---------------------------------------------------------------------------
// E0106: malformed number
// ---------------------------------------------------------------------------

#[test]
fn spec_lexer_e0106_rejects_a_leading_zero() {
    let src = "poo n = 007;";
    let error = lex_error(src);

    assert_eq!(error.code, codes::MALFORMED_NUMBER);
    assert_eq!(spanned(src, &error), "007");
    assert!(error.message.contains("`007`"), "{error:?}");
    assert!(hint(&error).contains("`7`"), "{error:?}");
}

#[test]
fn spec_lexer_e0106_rejects_a_trailing_separator() {
    let src = "1_000_";
    let error = lex_error(src);

    assert_eq!(error.code, codes::MALFORMED_NUMBER);
    assert_eq!(spanned(src, &error), "1_000_");
    assert!(hint(&error).contains("`1_000`"), "{error:?}");
}

#[test]
fn spec_lexer_e0106_rejects_a_doubled_separator() {
    let error = lex_error("1__000");

    assert_eq!(error.code, codes::MALFORMED_NUMBER);
    assert!(hint(&error).contains("`1_000`"), "{error:?}");
}

#[test]
fn spec_lexer_e0106_rejects_a_separator_next_to_the_dot() {
    let error = lex_error("1_.5");

    assert_eq!(error.code, codes::MALFORMED_NUMBER);
    assert!(hint(&error).contains("`1.5`"), "{error:?}");
}

#[test]
fn spec_lexer_e0106_rejects_a_trailing_dot() {
    let src = "poo x = 1.;";
    let error = lex_error(src);

    assert_eq!(error.code, codes::MALFORMED_NUMBER);
    assert_eq!(spanned(src, &error), "1.");
    assert!(hint(&error).contains("`1.0`"), "{error:?}");
}

#[test]
fn spec_lexer_e0106_rejects_a_leading_dot() {
    let src = "poo x = .5;";
    let error = lex_error(src);

    assert_eq!(error.code, codes::MALFORMED_NUMBER);
    assert_eq!(spanned(src, &error), ".5");
    assert_eq!(hint(&error), "write `0.5`");
}

#[test]
fn spec_lexer_e0106_leading_dot_hint_drops_a_misplaced_separator() {
    let error = lex_error(".5_");

    assert_eq!(error.code, codes::MALFORMED_NUMBER);
    assert_eq!(hint(&error), "write `0.5`");
}

#[test]
fn spec_lexer_e0106_leading_dot_after_a_value_hints_at_indexing() {
    for (src, index) in [
        ("pair.0", "`[0]`"),
        ("self.1", "`[1]`"),
        ("f().0", "`[0]`"),
        ("xs[0].1", "`[1]`"),
        ("{}.0", "`[0]`"),
        ("\"ab\".0", "`[0]`"),
        ("1.0.5", "`[5]`"),
        ("1e3.2", "`[2]`"),
    ] {
        let error = lex_error(src);

        assert_eq!(error.code, codes::MALFORMED_NUMBER, "{src}");
        assert!(hint(&error).contains(index), "{src}: {error:?}");
    }
}

#[test]
fn spec_lexer_e0106_leading_dot_after_a_space_is_a_float_slip() {
    let error = lex_error("pair .0");

    assert_eq!(hint(&error), "write `0.0`");
}

#[test]
fn spec_lexer_e0106_rejects_an_exponent_without_digits() {
    for src in ["1e", "1e+", "2.5E-x"] {
        let error = lex_error(src);

        assert_eq!(error.code, codes::MALFORMED_NUMBER, "{src}");
        assert!(error.message.contains("exponent"), "{src}: {error:?}");
    }
}

#[test]
fn spec_lexer_e0106_rejects_hexadecimal_literals() {
    let src = "0x1F";
    let error = lex_error(src);

    assert_eq!(error.code, codes::MALFORMED_NUMBER);
    assert_eq!(spanned(src, &error), "0x1F");
    assert!(hint(&error).contains("`31`"), "{error:?}");
}

#[test]
fn spec_lexer_e0106_rejects_binary_and_octal_literals() {
    assert!(hint(&lex_error("0b101")).contains("`5`"));
    assert!(hint(&lex_error("0o17")).contains("`15`"));
}

#[test]
fn spec_lexer_e0106_rejects_a_separator_after_the_exponent_sign() {
    let error = lex_error("1e_5");

    assert_eq!(error.code, codes::MALFORMED_NUMBER);
    assert!(hint(&error).contains("`1e5`"), "{error:?}");
}

#[test]
fn spec_lexer_e0106_rejects_a_suffix() {
    let src = "10px";
    let error = lex_error(src);

    assert_eq!(error.code, codes::MALFORMED_NUMBER);
    assert_eq!(spanned(src, &error), "10px");
    assert_eq!(error.message, "number literal `10` is followed by `px`");
    assert_eq!(
        hint(&error),
        "PooLang numbers have no type suffixes; write `10`, \
         or add an operator, e.g. `10 * px`"
    );
}

#[test]
fn spec_lexer_e0106_rejects_type_suffixes() {
    for (src, number) in [
        ("1.0f", "1.0"),
        ("10u8", "10"),
        ("100L", "100"),
        ("1n", "1"),
        ("2.5e3f32", "2.5e3"),
    ] {
        let error = lex_error(src);

        assert_eq!(error.code, codes::MALFORMED_NUMBER, "{src}");
        assert_eq!(spanned(src, &error), src);
        assert!(
            hint(&error).starts_with(&format!(
                "PooLang numbers have no type suffixes; write `{number}`"
            )),
            "{src}: {error:?}"
        );
    }
}

#[test]
fn spec_lexer_e0106_rejects_a_non_ascii_unit_suffix() {
    let src = "sleep(10\u{b5}s);";
    let error = lex_error(src);

    assert_eq!(error.code, codes::MALFORMED_NUMBER);
    assert_eq!(spanned(src, &error), "10\u{b5}s");
    assert_eq!(
        error.message,
        "number literal `10` is followed by `\u{b5}s`"
    );
}

// ---------------------------------------------------------------------------
// E0107: non-ASCII identifier
// ---------------------------------------------------------------------------

#[test]
fn spec_lexer_e0107_rejects_a_non_ascii_letter_inside_an_identifier() {
    let src = "poo café = 1;";
    let error = lex_error(src);

    assert_eq!(error.code, codes::NON_ASCII_IDENTIFIER);
    assert_eq!(spanned(src, &error), "café");
    assert_eq!(
        error.message,
        "identifier `café` contains the non-ASCII character `é`"
    );
    assert!(
        hint(&error).starts_with("identifiers are ASCII only"),
        "{error:?}"
    );
}

#[test]
fn spec_lexer_e0107_rejects_an_identifier_that_starts_non_ascii() {
    let src = "poo မြန်မာ = 1;";
    let error = lex_error(src);

    assert_eq!(error.code, codes::NON_ASCII_IDENTIFIER);
    assert_eq!(spanned(src, &error), "မြန်မာ");
}

#[test]
fn spec_lexer_e0107_span_counts_columns_in_chars() {
    let src = "\"é\" 名前";
    let error = lex_error(src);

    assert!(
        error
            .to_json(src)
            .contains(r#""span":{"line":1,"col":5,"end_line":1,"end_col":7}"#),
        "{}",
        error.to_json(src)
    );
}

// ---------------------------------------------------------------------------
// E0108: invalid Unicode escape
// ---------------------------------------------------------------------------

/// `"` + `\u` + `rest` + `"`, built without writing `\u` in a literal.
fn unicode_escape(rest: &str) -> String {
    format!("\"\\u{rest}\"")
}

#[test]
fn spec_lexer_e0108_rejects_a_code_point_above_the_maximum() {
    let src = unicode_escape("{110000}");
    let error = lex_error(&src);

    assert_eq!(error.code, codes::INVALID_UNICODE_ESCAPE);
    assert_eq!(spanned(&src, &error), "\\u{110000}");
    assert!(error.message.contains("U+10FFFF"), "{error:?}");
}

#[test]
fn spec_lexer_e0108_rejects_a_braced_surrogate() {
    let src = unicode_escape("{D800}");
    let error = lex_error(&src);

    assert_eq!(error.code, codes::INVALID_UNICODE_ESCAPE);
    assert!(error.message.contains("surrogate"), "{error:?}");
}

#[test]
fn spec_lexer_e0108_rejects_a_lone_high_surrogate() {
    let src = unicode_escape("D83Dx");
    let error = lex_error(&src);

    assert_eq!(error.code, codes::INVALID_UNICODE_ESCAPE);
    assert_eq!(spanned(&src, &error), "\\uD83D");
    assert!(error.message.contains("surrogate"), "{error:?}");
}

#[test]
fn spec_lexer_e0108_rejects_a_high_surrogate_followed_by_a_non_low_one() {
    let src = format!("\"\\uD83D\\u{}\"", "0041");
    let error = lex_error(&src);

    assert_eq!(error.code, codes::INVALID_UNICODE_ESCAPE);
    assert_eq!(spanned(&src, &error), "\\uD83D");
}

#[test]
fn spec_lexer_e0108_rejects_a_lone_low_surrogate() {
    let src = unicode_escape("DE00");
    let error = lex_error(&src);

    assert_eq!(error.code, codes::INVALID_UNICODE_ESCAPE);
    assert!(error.message.contains("surrogate"), "{error:?}");
}

#[test]
fn spec_lexer_e0108_rejects_a_short_json_escape() {
    let src = unicode_escape("12");
    let error = lex_error(&src);

    assert_eq!(error.code, codes::INVALID_UNICODE_ESCAPE);
    assert_eq!(spanned(&src, &error), "\\u12");
    assert!(hint(&error).contains("`\\u{12}`"), "{error:?}");
}

#[test]
fn spec_lexer_e0108_rejects_empty_braces() {
    let error = lex_error(&unicode_escape("{}"));

    assert_eq!(error.code, codes::INVALID_UNICODE_ESCAPE);
}

#[test]
fn spec_lexer_e0108_rejects_more_than_six_hex_digits() {
    let error = lex_error(&unicode_escape("{0000041}"));

    assert_eq!(error.code, codes::INVALID_UNICODE_ESCAPE);
}

#[test]
fn spec_lexer_e0108_rejects_a_non_hex_digit() {
    let error = lex_error(&unicode_escape("{12G}"));

    assert_eq!(error.code, codes::INVALID_UNICODE_ESCAPE);
}

#[test]
fn spec_lexer_e0108_rejects_a_missing_closing_brace() {
    let error = lex_error(&unicode_escape("{41"));

    assert_eq!(error.code, codes::INVALID_UNICODE_ESCAPE);
}

// ---------------------------------------------------------------------------
// E0201: slip operators
// ---------------------------------------------------------------------------

/// Checks that `src` fails on the slip operator `token` with a hint that
/// contains `fix`.
fn assert_slip(src: &str, token: &str, fix: &str) {
    let error = lex_error(src);

    assert_eq!(error.code, codes::SLIP_OPERATOR, "{src}");
    assert_eq!(error.kind(), Kind::Parse, "{src}");
    assert_eq!(spanned(src, &error), token, "{src}");
    assert!(error.message.contains(&format!("`{token}`")), "{error:?}");
    assert!(hint(&error).contains(fix), "{src}: {error:?}");
}

#[test]
fn spec_lexer_e0201_rejects_increment() {
    assert_slip("x++;", "++", "`x += 1;`");
}

#[test]
fn spec_lexer_e0201_rejects_decrement() {
    assert_slip("x--;", "--", "`x -= 1;`");
}

#[test]
fn spec_lexer_e0201_increment_hint_names_the_variable() {
    assert_slip("count++;", "++", "write `count += 1;` to add one");
    assert_slip("++count;", "++", "write `count += 1;` to add one");
    assert_slip("total--;", "--", "write `total -= 1;` to subtract one");
    assert_slip("--total;", "--", "write `total -= 1;` to subtract one");
}

#[test]
fn spec_lexer_e0201_increment_hint_falls_back_to_x() {
    assert_slip("xs[0]++;", "++", "write `x += 1;`");
    assert_slip("++if", "++", "write `x += 1;`");
    assert_slip("a ++ b", "++", "write `x += 1;`");
    assert_slip(&format!("{}++", "n".repeat(100)), "++", "write `x += 1;`");
}

#[test]
fn spec_lexer_e0201_rejects_power() {
    assert_slip("2 ** 8", "**", "`std::math::pow");
}

#[test]
fn spec_lexer_e0201_rejects_strict_equality() {
    assert_slip("a === b", "===", "`==`");
}

#[test]
fn spec_lexer_e0201_rejects_strict_inequality() {
    assert_slip("a !== b", "!==", "`!=`");
}

#[test]
fn spec_lexer_e0201_rejects_fat_arrow() {
    let src = "(x) => x";
    assert_slip(src, "=>", "`poof name(x: T) -> R { ... }`");
    assert_eq!(
        hint(&lex_error(src)),
        "PooLang has no arrow functions; declare a named function with \
         `poof name(x: T) -> R { ... }`"
    );
}

#[test]
fn spec_lexer_e0201_rejects_the_v01_binding_operator() {
    assert_slip("poo x <: 1;", "<:", "`=`");
}

#[test]
fn spec_lexer_e0201_rejects_the_v01_return_arrow() {
    assert_slip("poof f() >> int {}", ">>", "`->`");
}

#[test]
fn spec_lexer_e0201_rejects_inclusive_range() {
    assert_slip("0..=5", "..=", "`a..(b + 1)`");
}

#[test]
fn spec_lexer_e0201_rejects_three_dots() {
    assert_slip("0...5", "...", "ranges are written `a..b`");
    assert_slip("f(xs...)", "...", "ranges are written `a..b`");
}
