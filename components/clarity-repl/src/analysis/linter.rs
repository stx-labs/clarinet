use std::collections::HashMap;

use clarity::vm::diagnostic::Level as ClarityDiagnosticLevel;
#[cfg(feature = "json_schema")]
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use strum::{EnumMessage, EnumString, VariantArray};

use crate::analysis::annotation::Annotation;
use crate::analysis::BoolOr;

/// Represents a single linter pass
#[derive(
    Debug,
    PartialEq,
    Eq,
    Copy,
    Clone,
    Serialize,
    Deserialize,
    Hash,
    VariantArray,
    EnumMessage,
    EnumString,
    strum::Display,
)]
#[cfg_attr(feature = "json_schema", derive(JsonSchema))]
#[serde(rename_all = "snake_case", try_from = "String")]
#[strum(serialize_all = "snake_case")]
pub enum LintName {
    // Keep sorted alphabetically
    /// Warn about usage of deprecated `at-block`
    AtBlock,
    /// Check that calls pass the expected number of arguments
    CallChecker,
    /// Enforce kebab-case for bindings
    CaseBinding,
    /// Enforce SCREAMING_SNAKE_CASE for constants
    CaseConst,
    /// Enforce kebab-case for data variables
    CaseDataVar,
    /// Enforce kebab-case for function names
    CaseFn,
    /// Enforce kebab-case for maps
    CaseMap,
    /// Enforce kebab-case for FT and NFT names
    CaseToken,
    /// Enforce kebab-case for trait names
    CaseTrait,
    /// Check that ERR_ constants are unique and use `(err ...)` values
    ErrorConst,
    /// Suggest flattening nested calls to variadic functions
    FlattenVariadic,
    /// Find expressions that have no effect
    Noop,
    /// Warn about `unwrap-panic` and `unwrap-err-panic`
    Panic,
    /// Warn that a builtin function was renamed in a later Clarity version
    RenamedBuiltin,
    /// Warn about `secp256r1-verify`, as secp256r1 (P-256) is reported to be broken
    Secp256r1Verify,
    /// Find unnecessary `as-max-len?` calls
    UnnecessaryAsMaxLen,
    /// Find public functions that could be read-only
    UnnecessaryPublic,
    /// Find unnecessary single-field tuples
    UnnecessaryTuple,
    /// Find unused variable bindings
    UnusedBinding,
    /// Find unused constants
    UnusedConst,
    /// Find unused data variables
    UnusedDataVar,
    /// Find unused maps
    UnusedMap,
    /// Find unused private functions
    UnusedPrivateFn,
    /// Find unused tokens
    UnusedToken,
    /// Find unused traits
    UnusedTrait,
}

/// `strum` can automatically derive `TryFrom<&str>`, but we need a wrapper to work with `String`s
impl TryFrom<String> for LintName {
    type Error = strum::ParseError;

    fn try_from(s: String) -> Result<LintName, Self::Error> {
        LintName::try_from(s.as_str())
    }
}

/// Represents a set of linter passes
#[derive(
    Debug,
    PartialEq,
    Eq,
    Copy,
    Clone,
    Serialize,
    Deserialize,
    Hash,
    VariantArray,
    EnumMessage,
    EnumString,
    strum::Display,
)]
#[cfg_attr(feature = "json_schema", derive(JsonSchema))]
#[serde(rename_all = "snake_case", try_from = "String")]
#[strum(serialize_all = "snake_case")]
pub enum LintGroup {
    /// All existing lints
    All,
    /// Find code that is certainly wrong. Always rejects the contract; `[linter]` config cannot change these lints
    Correctness,
    /// Find inefficient code
    Perf,
    /// Find code which might not work as user intended
    Safety,
    /// Cosmetic lints like naming conventions
    Style,
    /// Find dead code
    Unused,
}

impl LintGroup {
    /// Find all groups a lint belongs to (excluding `All`)
    pub fn of(lint: &LintName) -> Vec<&'static Self> {
        LintGroup::VARIANTS
            .iter()
            .filter(|g| !matches!(g, LintGroup::All) && g.lints().contains(lint))
            .collect()
    }

    /// Returns lints which belong to group
    pub fn lints(&self) -> &[LintName] {
        use LintGroup::*;

        match self {
            All => LintName::VARIANTS,
            Correctness => &[LintName::CallChecker],
            Perf => &[
                LintName::FlattenVariadic,
                LintName::UnnecessaryAsMaxLen,
                LintName::UnnecessaryPublic,
                LintName::UnnecessaryTuple,
            ],
            Safety => &[
                LintName::AtBlock,
                LintName::ErrorConst,
                LintName::Noop,
                LintName::Panic,
                LintName::RenamedBuiltin,
                LintName::Secp256r1Verify,
            ],
            Style => &[
                LintName::CaseBinding,
                LintName::CaseConst,
                LintName::CaseDataVar,
                LintName::CaseFn,
                LintName::CaseMap,
                LintName::CaseToken,
                LintName::CaseTrait,
            ],
            Unused => &[
                LintName::UnusedConst,
                LintName::UnusedDataVar,
                LintName::UnusedBinding,
                LintName::UnusedMap,
                LintName::UnusedPrivateFn,
                LintName::UnusedToken,
                LintName::UnusedTrait,
            ],
        }
    }

    /// Insert all members into map at given level
    pub fn insert_into<T: Clone>(&self, map: &mut HashMap<LintName, T>, value: T) {
        for lint in self.lints() {
            map.insert(*lint, value.clone());
        }
    }
}

pub type LintMap = HashMap<LintName, ClarityDiagnosticLevel>;

pub struct LintMapBuilder {
    map: LintMap,
}

impl LintMapBuilder {
    pub fn new() -> Self {
        let max_size = LintName::VARIANTS.len();
        let map = HashMap::with_capacity(max_size);

        Self { map }
    }

    pub fn apply_defaults(mut self) -> Self {
        LintGroup::Unused.insert_into(&mut self.map, ClarityDiagnosticLevel::Warning);
        LintGroup::Perf.insert_into(&mut self.map, ClarityDiagnosticLevel::Warning);
        LintGroup::Safety.insert_into(&mut self.map, ClarityDiagnosticLevel::Warning);
        LintGroup::Style.insert_into(&mut self.map, ClarityDiagnosticLevel::Note);
        LintGroup::Correctness.insert_into(&mut self.map, ClarityDiagnosticLevel::Error);

        self
    }

    pub fn build(self) -> LintMap {
        self.map
    }
}

impl Default for LintMapBuilder {
    fn default() -> Self {
        Self::new()
    }
}

/// `strum` can automatically derive `TryFrom<&str>`, but we need a wrapper to work with `String`s
impl TryFrom<String> for LintGroup {
    type Error = strum::ParseError;

    fn try_from(s: String) -> Result<LintGroup, Self::Error> {
        LintGroup::try_from(s.as_str())
    }
}

/// Map user input to `clarity::vm::diagnostic::Level` or ignore
#[derive(Debug, Default, PartialEq, Copy, Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "json_schema", derive(JsonSchema))]
#[serde(rename_all = "snake_case")]
pub enum LintLevel {
    #[default]
    #[serde(alias = "allow", alias = "off", alias = "none")]
    Ignore,
    /// Same as `true`: enable without changing the level of a lint that is
    /// already on, otherwise use its default level
    On,
    #[serde(alias = "note")]
    Notice,
    #[serde(alias = "warn")]
    Warning,
    #[serde(alias = "err")]
    Error,
}

impl LintLevel {
    /// Set the level of `lints` in `map`, falling back on `defaults` for `On`
    pub fn apply_to(self, lints: &[LintName], defaults: &LintMap, map: &mut LintMap) {
        let level = match self {
            Self::Ignore => {
                for lint in lints {
                    map.remove(lint);
                }
                return;
            }
            Self::On => {
                for lint in lints {
                    if let Some(level) = defaults.get(lint) {
                        map.entry(*lint).or_insert_with(|| level.clone());
                    }
                }
                return;
            }
            Self::Notice => ClarityDiagnosticLevel::Note,
            Self::Warning => ClarityDiagnosticLevel::Warning,
            Self::Error => ClarityDiagnosticLevel::Error,
        };
        for lint in lints {
            map.insert(*lint, level.clone());
        }
    }
}

impl From<BoolOr<LintLevel>> for LintLevel {
    fn from(value: BoolOr<LintLevel>) -> Self {
        match value {
            BoolOr::Bool(true) => Self::On,
            BoolOr::Bool(false) => Self::Ignore,
            BoolOr::Value(level) => level,
        }
    }
}

pub trait Lint {
    fn get_name() -> LintName;
    fn match_allow_annotation(annotation: &Annotation) -> bool;
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Check that all lints are in at least one `LintGroup`
    #[test]
    fn all_lints_are_part_of_least_one_group() {
        let mut lints = HashMap::new();

        // Add all groups (except `All`) to the map
        for group in LintGroup::VARIANTS {
            if matches!(group, LintGroup::All) {
                continue;
            }
            group.insert_into(&mut lints, ClarityDiagnosticLevel::Warning);
        }

        for lint in LintName::VARIANTS {
            assert!(
                lints.contains_key(lint),
                "{lint} is not part of any `LintGroup` variant"
            )
        }
    }

    #[test]
    fn all_lints_have_documentation() {
        for lint in LintName::VARIANTS {
            assert!(
                lint.get_documentation().is_some(),
                "LintName::{lint} is missing a doc comment"
            );
        }
    }

    #[test]
    fn all_lint_groups_have_documentation() {
        for group in LintGroup::VARIANTS {
            assert!(
                group.get_documentation().is_some(),
                "LintGroup::{group} is missing a doc comment"
            );
        }
    }
}
