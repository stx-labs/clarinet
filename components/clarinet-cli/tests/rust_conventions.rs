//! Enforces the `.agents/rust-conventions.md` rules that clippy has no lint for, across every
//! crate in `components/`.

use std::fs;
use std::path::{Path, PathBuf};

use proc_macro2::{Literal, TokenStream, TokenTree};

const ALLOW_PREFER_INDOC: &str = "// allow(prefer_indoc)";

/// Whether a string literal, as written in the source, spells several lines with `\n` escapes:
/// one `\n` with text on both sides, and at least one more `\n`.
fn spells_lines_with_escapes(literal: &str) -> bool {
    // Raw strings have no escapes, and doc comments tokenize as literals without quotes.
    let Some(body) = literal
        .strip_prefix(['b', 'c'])
        .unwrap_or(literal)
        .strip_prefix('"')
        .and_then(|rest| rest.strip_suffix('"'))
    else {
        return false;
    };

    let mut chars = body.chars().peekable();
    let (mut breaks, mut seen_text, mut break_after_text, mut split) = (0, false, false, false);
    while let Some(c) = chars.next() {
        let escape = if c == '\\' { chars.next() } else { None };
        match escape {
            Some('n') => {
                breaks += 1;
                break_after_text |= seen_text;
            }
            // Wire formats spell their line endings out.
            Some('r') => return false,
            // A line continuation swallows the indentation that follows.
            Some('\n' | '\r') => while chars.next_if(|c| c.is_whitespace()).is_some() {},
            _ => {
                seen_text = true;
                split |= break_after_text;
            }
        }
    }
    breaks >= 2 && split
}

fn collect_rust_files(dir: &Path, files: &mut Vec<PathBuf>) {
    for entry in fs::read_dir(dir).unwrap().map(Result::unwrap) {
        let path = entry.path();
        if entry.file_type().unwrap().is_dir() {
            let skipped = matches!(entry.file_name().to_str(), Some("target" | "node_modules"));
            if !skipped {
                collect_rust_files(&path, files);
            }
        } else if path.extension().is_some_and(|extension| extension == "rs") {
            files.push(path);
        }
    }
}

fn collect_literals(tokens: TokenStream, literals: &mut Vec<Literal>) {
    for token in tokens {
        match token {
            TokenTree::Group(group) => collect_literals(group.stream(), literals),
            TokenTree::Literal(literal) => literals.push(literal),
            _ => {}
        }
    }
}

#[test]
fn multi_line_strings_use_indoc() {
    let components = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    let root = components.parent().unwrap();
    let mut files = Vec::new();
    collect_rust_files(components, &mut files);
    files.sort();

    let mut violations = Vec::new();
    for path in &files {
        let source = fs::read_to_string(path).unwrap();
        let lines: Vec<&str> = source.lines().collect();
        let tokens: TokenStream = source
            .parse()
            .unwrap_or_else(|e| panic!("{}: {e}", path.display()));
        let mut literals = Vec::new();
        collect_literals(tokens, &mut literals);

        for literal in literals {
            let line = literal.span().start().line;
            let allowed = line >= 2 && lines[line - 2].trim() == ALLOW_PREFER_INDOC;
            let flagged = literal
                .span()
                .source_text()
                .is_some_and(|text| spells_lines_with_escapes(&text));
            if flagged && !allowed {
                let path = path.strip_prefix(root).unwrap().display();
                violations.push(format!("{path}:{line}"));
            }
        }
    }

    assert!(
        violations.is_empty(),
        "multi-line strings written with `\\n` escapes, use `indoc!` / `formatdoc!` \
         or put `{ALLOW_PREFER_INDOC}` on the line above:\n{}",
        violations.join("\n")
    );
}

#[test]
fn flags_lines_spelled_with_escapes() {
    for literal in [
        r#""[network]\nname = \"devnet\"\n""#,
        r#""{a}\n{b}\n""#,
        r#""a\n\nb""#,
        r#"b"a\nb\n""#,
        r#""first\n\
            second\n""#,
    ] {
        assert!(spells_lines_with_escapes(literal), "{literal}");
    }
}

#[test]
fn keeps_single_breaks_and_wire_formats() {
    for literal in [
        r#""just one line\n""#,
        r#""error:\n{e}""#,
        r#""\n""#,
        r#""\n\n""#,
        r#""\n\nleading blank lines""#,
        r#""trailing blank line\n\n""#,
        r#""Content-Length: 2\r\n\r\n{}""#,
        r##"r#"a\nb\nc"#"##,
        r"/// a\nb\nc",
    ] {
        assert!(!spells_lines_with_escapes(literal), "{literal}");
    }
}
