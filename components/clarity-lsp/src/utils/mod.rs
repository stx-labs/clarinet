use std::path::PathBuf;

use clarinet_files::paths;
use clarity::vm::diagnostic::{Diagnostic as ClarityDiagnostic, Level as ClarityLevel};
use clarity_repl::analysis::linter::LintName;
use clarity_repl::analysis::LintDiagnostic;
use indoc::formatdoc;
use ls_types::{
    Diagnostic as LspDiagnostic, DiagnosticSeverity, NumberOrString, Position, Range, Uri,
};

#[allow(unused_macros)]
#[cfg(target_arch = "wasm32")]
macro_rules! log {
    ( $( $t:tt )* ) => {
        web_sys::console::log_1(&format!( $( $t )* ).into());
    }
}

#[cfg(target_arch = "wasm32")]
pub(crate) use log;

/// Combine lint diagnostics with extra LSP diagnostics into one list per file,
/// so each file can be published once without one source overwriting the other.
pub fn merge_diagnostics(
    lint_diagnostics: Vec<(PathBuf, Vec<LintDiagnostic>)>,
    lsp_diagnostics: Vec<(PathBuf, Vec<LspDiagnostic>)>,
) -> Vec<(PathBuf, Vec<LspDiagnostic>)> {
    let mut merged: Vec<(PathBuf, Vec<LspDiagnostic>)> = lint_diagnostics
        .into_iter()
        .map(|(location, diags)| {
            let diags = diags
                .iter()
                .map(|ld| clarity_diagnostic_to_lsp_type(&ld.diagnostic, ld.lint_name.as_ref()))
                .collect();
            (location, diags)
        })
        .collect();
    for (location, diags) in lsp_diagnostics {
        match merged
            .iter_mut()
            .find(|(existing, _)| *existing == location)
        {
            Some((_, existing_diags)) => existing_diags.extend(diags),
            None => merged.push((location, diags)),
        }
    }
    merged
}

pub fn clarity_diagnostic_to_lsp_type(
    diagnostic: &ClarityDiagnostic,
    lint_name: Option<&LintName>,
) -> LspDiagnostic {
    let range = match diagnostic.spans.len() {
        0 => Range::default(),
        _ => Range {
            start: Position {
                line: diagnostic.spans[0].start_line - 1,
                character: diagnostic.spans[0].start_column - 1,
            },
            end: Position {
                line: diagnostic.spans[0].end_line - 1,
                character: diagnostic.spans[0].end_column,
            },
        },
    };

    let code = lint_name.map(|name| NumberOrString::String(name.to_string()));

    // TODO(lgalabru): add hint for contracts not found errors
    LspDiagnostic {
        range,
        severity: match diagnostic.level {
            ClarityLevel::Error => Some(DiagnosticSeverity::ERROR),
            ClarityLevel::Warning => Some(DiagnosticSeverity::WARNING),
            ClarityLevel::Note => Some(DiagnosticSeverity::INFORMATION),
        },
        code,
        code_description: None,
        source: Some("clarity".to_string()),
        message: match &diagnostic.suggestion {
            Some(suggestion) => formatdoc! {"
                {}

                {suggestion}",
                diagnostic.message
            },
            None => diagnostic.message.to_string(),
        },
        related_information: None,
        tags: None,
        data: None,
    }
}

pub fn get_manifest_location(text_document_uri: &Uri) -> Option<PathBuf> {
    let uri_string = text_document_uri.to_string();
    if !uri_string.ends_with("Clarinet.toml") {
        return None;
    }
    paths::try_parse_path(&uri_string, None)
}

pub fn get_contract_location(text_document_uri: &Uri) -> Option<PathBuf> {
    let uri_string = text_document_uri.to_string();
    if !uri_string.ends_with(".clar") {
        return None;
    }
    paths::try_parse_path(&uri_string, None)
}
