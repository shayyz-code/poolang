//! Specs for the v0.2 front end: diagnostics (`spec_diag_*`) and the lexer
//! (`spec_lexer_*`).
//!
//! The v0.2 core is built next to the v0.1 interpreter, whose specs live in
//! `tests/language_specs/` until the cutover. The contract is
//! `docs/src/reference/language.md`: §1 for the lexer and §11 for diagnostics.

use poo::diag::{Diagnostic, Kind, LineIndex, Span, codes};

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
    ];

    for (code, text) in catalogue {
        assert_eq!(code.as_str(), text);
    }
    // E0202 and later parse codes are left to the parser.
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
