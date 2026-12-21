//! Lint to warn about usage of `secp256r1-verify`. Cryptographers report that
//! secp256r1 (P-256) may be broken, so steer users toward `secp256k1-verify`.

use clarity::vm::analysis::analysis_db::AnalysisDatabase;
use clarity::vm::analysis::types::ContractAnalysis;
use clarity::vm::diagnostic::{Diagnostic, Level};
use clarity::vm::{ClarityVersion, SymbolicExpression};

use crate::analysis::annotation::{get_index_of_span, Annotation, AnnotationKind, WarningKind};
use crate::analysis::ast_visitor::{traverse, ASTVisitor};
use crate::analysis::cache::AnalysisCache;
use crate::analysis::linter::Lint;
use crate::analysis::{AnalysisPass, AnalysisResult, LintName};

pub struct Secp256r1Verify<'a> {
    clarity_version: ClarityVersion,
    diagnostics: Vec<Diagnostic>,
    annotations: &'a [Annotation],
    level: Level,
    active_annotation: Option<usize>,
}

impl<'a> Secp256r1Verify<'a> {
    fn new(clarity_version: ClarityVersion, annotations: &'a [Annotation], level: Level) -> Self {
        Self {
            clarity_version,
            level,
            diagnostics: Vec::new(),
            annotations,
            active_annotation: None,
        }
    }

    fn run(mut self, contract_analysis: &'a ContractAnalysis) -> AnalysisResult {
        traverse(&mut self, &contract_analysis.expressions);
        Ok(self.diagnostics)
    }

    fn allow(&self) -> bool {
        self.active_annotation
            .map(|idx| Self::match_allow_annotation(&self.annotations[idx]))
            .unwrap_or(false)
    }
}

impl<'a> ASTVisitor<'a> for Secp256r1Verify<'a> {
    fn get_clarity_version(&self) -> &ClarityVersion {
        &self.clarity_version
    }

    fn visit_secp256r1_verify(
        &mut self,
        expr: &'a SymbolicExpression,
        _message_hash: &'a SymbolicExpression,
        _signature: &'a SymbolicExpression,
        _public_key: &'a SymbolicExpression,
    ) -> bool {
        self.active_annotation = get_index_of_span(self.annotations, &expr.span);
        if self.allow() {
            return true;
        }

        self.diagnostics.push(Diagnostic {
            level: self.level.clone(),
            message: "secp256r1 (P-256) is reported to be broken. \
                Prefer `secp256k1-verify` for signature verification."
                .into(),
            spans: vec![expr.span.clone()],
            suggestion: None,
        });

        true
    }
}

impl AnalysisPass for Secp256r1Verify<'_> {
    fn run_pass(
        _analysis_db: &mut AnalysisDatabase,
        analysis_cache: &mut AnalysisCache,
        level: Level,
    ) -> AnalysisResult {
        let checker = Secp256r1Verify::new(
            analysis_cache.contract_analysis.clarity_version,
            analysis_cache.annotations,
            level,
        );
        checker.run(analysis_cache.contract_analysis)
    }
}

impl Lint for Secp256r1Verify<'_> {
    fn get_name() -> LintName {
        LintName::Secp256r1Verify
    }
    fn match_allow_annotation(annotation: &Annotation) -> bool {
        match &annotation.kind {
            AnnotationKind::Allow(warning_kinds) => {
                warning_kinds.contains(&WarningKind::Secp256r1Verify)
            }
            _ => false,
        }
    }
}

#[cfg(test)]
mod tests {
    use clarity::types::StacksEpochId;
    use clarity::vm::diagnostic::Level;
    use indoc::indoc;

    use super::Secp256r1Verify;
    use crate::analysis::linter::Lint;
    use crate::repl::session::Session;
    use crate::repl::SessionSettings;

    fn run_snippet(snippet: String) -> Vec<String> {
        let mut settings = SessionSettings::default();
        settings
            .repl_settings
            .analysis
            .enable_lint(Secp256r1Verify::get_name(), Level::Warning);

        let mut session = Session::new_without_boot_contracts(settings);
        session.update_epoch(StacksEpochId::Epoch33);

        let (output, _result) = session
            .formatted_interpretation(snippet, Some("checker".to_string()), false, None)
            .expect("Invalid code snippet");
        output
    }

    #[test]
    fn warn_secp256r1_verify_usage() {
        #[rustfmt::skip]
        let snippet = indoc!("
            (define-read-only (verify (hash (buff 32)) (sig (buff 64)) (key (buff 33)))
                (secp256r1-verify hash sig key)
            )
        ").to_string();

        let output = run_snippet(snippet);
        assert!(output.iter().any(|line| line.contains("warning[")));
        assert!(output.iter().any(|line| line.contains("secp256k1-verify")));
    }

    #[test]
    fn no_warning_for_secp256k1_verify() {
        #[rustfmt::skip]
        let snippet = indoc!("
            (define-read-only (verify (hash (buff 32)) (sig (buff 65)) (key (buff 33)))
                (secp256k1-verify hash sig key)
            )
        ").to_string();

        let output = run_snippet(snippet);
        assert!(!output.iter().any(|line| line.contains("warning[")));
    }

    #[test]
    fn allow_with_annotation() {
        #[rustfmt::skip]
        let snippet = indoc!("
            (define-read-only (verify (hash (buff 32)) (sig (buff 64)) (key (buff 33)))
                ;; #[allow(secp256r1_verify)]
                (secp256r1-verify hash sig key)
            )
        ").to_string();

        let output = run_snippet(snippet);
        assert!(!output.iter().any(|line| line.contains("warning[")));
    }
}
