use std::borrow::Cow;
use std::collections::btree_map::Entry;
use std::collections::{BTreeMap, BTreeSet};
use std::path::PathBuf;

use clarity::consts::{CHAIN_ID_MAINNET, CHAIN_ID_TESTNET};
use clarity::types::StacksEpochId;
use clarity::vm::analysis::errors::RuntimeCheckErrorKind;
use clarity::vm::analysis::{AnalysisDatabase, ContractAnalysis};
use clarity::vm::ast::{build_ast, build_ast_with_diagnostics, ContractAST};
use clarity::vm::callables::DefineType;
use clarity::vm::clarity::{
    handle_clarity_analysis_error, handle_clarity_runtime_error, ClarityConnection, ClarityError,
    TransactionConfig, TransactionConnection,
};
use clarity::vm::contexts::{
    CallStack, CalleeFilter, ContractContext, ExecutionState, GlobalContext, InvocationContext,
    LocalContext,
};
use clarity::vm::contracts::Contract;
use clarity::vm::costs::{ExecutionCost, LimitedCostTracker};
use clarity::vm::database::clarity_db::ContractDataVarName;
use clarity::vm::database::{ClarityBackingStore, ClarityDatabase, StoreType};
use clarity::vm::diagnostic::{Diagnostic, Level};
use clarity::vm::errors::{VmExecutionError, VmInternalError};
use clarity::vm::events::*;
use clarity::vm::hooks::EvalHook;
use clarity::vm::representations::Span;
use clarity::vm::representations::SymbolicExpressionType::{Atom, List};
use clarity::vm::resource_limiter::{ResourceBudget, ResourceLimiter};
use clarity::vm::types::BoundedErrorString;
use clarity::vm::{
    eval, eval_all, ClarityVersion, ContractEvaluationResult, CostSynthesis, EvaluationResult,
    ExecutionResult, ParsedContract, SnippetEvaluationResult,
};
use clarity_types::effects::AssetMap;
use clarity_types::types::{
    AssetIdentifier, PrincipalData, QualifiedContractIdentifier, StandardPrincipalData,
};
use clarity_types::Value;
use serde::Serialize;
use stacks_common::bounded_format;

use super::datastore::StacksConstants;
use super::remote_data::HttpClient;
use super::settings::{ApiUrl, RemoteNetworkInfo};
use super::transaction::SimnetTransactionConnection;
use super::ClarityContract;
use crate::analysis::annotation::{Annotation, AnnotationKind};
use crate::analysis::ast_dependency_detector::{ASTDependencyDetector, Dependency};
use crate::analysis::{self, LintDiagnostic};
use crate::repl::datastore::{ClarityDatastore, Datastore};
use crate::repl::post_conditions::PostConditionCheck;
use crate::repl::session::AnnotatedExecutionResult;
use crate::repl::Settings;

/// Whether mainnet includes a failed transaction and consumes its nonce.
/// Classification is delegated to the upstream `clarity` handlers.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BlockInclusion {
    /// The transaction is included: it consumes a nonce even though it failed.
    Included,
    /// The transaction is invalid: nothing happens, and no nonce is consumed.
    Rejected,
}

impl BlockInclusion {
    /// Classify a failure from the execution phase — a contract call, an STX
    /// transfer, or the body of a contract being deployed.
    pub fn from_runtime_error(error: ClarityError, epoch: StacksEpochId) -> Self {
        Self::from(handle_clarity_runtime_error(error, epoch).is_included_in_block())
    }

    /// Classify a failure from a deployment's analysis phase, which never
    /// reaches `handle_clarity_runtime_error` on mainnet: the `SmartContract`
    /// arm matches `ClarityError` directly and decides on `rejectable_in_epoch`.
    pub fn from_analysis_error(error: ClarityError, epoch: StacksEpochId) -> Self {
        Self::from(handle_clarity_analysis_error(error, epoch).is_included_in_block())
    }

    /// Classify a preflight rejection as the equivalent VM error.
    pub fn from_uncallable_function(contract: &str, function: &str, epoch: StacksEpochId) -> Self {
        Self::from_runtime_error(
            ClarityError::Interpreter(VmExecutionError::RuntimeCheck(
                RuntimeCheckErrorKind::NoSuchPublicFunction(
                    contract.to_string(),
                    function.to_string(),
                ),
            )),
            epoch,
        )
    }

    pub fn is_included(self) -> bool {
        self == BlockInclusion::Included
    }
}

impl From<bool> for BlockInclusion {
    fn from(is_included: bool) -> Self {
        if is_included {
            BlockInclusion::Included
        } else {
            BlockInclusion::Rejected
        }
    }
}

/// How an included transaction failed.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
pub enum FailureKind {
    #[serde(rename = "abort_by_response")]
    Response,
    #[serde(rename = "runtime_error")]
    Runtime,
    #[serde(rename = "analysis_error")]
    Analysis,
    #[serde(rename = "abort_by_post_condition")]
    PostCondition,
}

/// What a node's `StacksTransactionReceipt` records for an included transaction
/// that failed.
#[derive(Debug, Clone)]
pub struct FailureReceipt {
    pub kind: FailureKind,
    /// The returned `(err ...)`, the value an aborted call would have returned,
    /// `(ok true)` for an aborted deployment, or `(err none)` when execution
    /// produced no value.
    pub result: Value,
    /// Events emitted before the failure. A post-condition abort's events were
    /// attempted but not committed.
    pub events: Vec<StacksTransactionEvent>,
    pub cost: Option<CostSynthesis>,
}

impl FailureReceipt {
    /// The receipt for a parse or analysis failure, which never executes.
    pub fn analysis(cost: Option<CostSynthesis>) -> Self {
        Self {
            kind: FailureKind::Analysis,
            result: Value::err_none(),
            events: vec![],
            cost,
        }
    }

    /// The receipt for an execution failure that produced no value.
    pub fn runtime(cost: Option<CostSynthesis>) -> Self {
        Self {
            kind: FailureKind::Runtime,
            result: Value::err_none(),
            events: vec![],
            cost,
        }
    }

    /// The receipt for a failure during execution.
    pub fn from_runtime_error(error: &ClarityError, cost: Option<CostSynthesis>) -> Self {
        match error {
            ClarityError::AbortedByCallback {
                output, tx_events, ..
            } => Self {
                kind: FailureKind::PostCondition,
                // Upstream reports no output only for contract initialization.
                result: output.as_deref().cloned().unwrap_or_else(Value::okay_true),
                events: tx_events.clone(),
                cost,
            },
            _ => Self::runtime(cost),
        }
    }
}

/// The nonce charge to include in an execution's database transaction.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub enum NonceCharge {
    /// An operation that does not consume a sender nonce.
    #[default]
    Free,
    /// A transaction sent by this principal, consuming one of its nonces.
    Sender(PrincipalData),
}

impl NonceCharge {
    /// Write the charge into `db`'s open transaction.
    pub(super) fn apply(&self, db: &mut ClarityDatabase) -> Result<(), String> {
        let NonceCharge::Sender(principal) = self else {
            return Ok(());
        };
        let next = db
            .get_account_nonce(principal)
            .map_err(|e| format!("failed to read nonce for {principal}: {e}"))?
            .checked_add(1)
            .ok_or_else(|| format!("nonce overflow for {principal}"))?;
        db.set_account_nonce(principal, next)
            .map_err(|e| format!("failed to set nonce for {principal}: {e}"))
    }
}

/// Transaction-level obligations applied after executing a payload.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct TransactionTerms {
    /// The sender nonce this execution consumes.
    pub charge: NonceCharge,
    /// The constraint on this execution's asset movement.
    pub post_conditions: PostConditionCheck,
}

fn post_condition_abort(
    output: Option<Value>,
    assets_modified: AssetMap,
    tx_events: Vec<StacksTransactionEvent>,
    reason: BoundedErrorString,
) -> ClarityError {
    ClarityError::AbortedByCallback {
        output: output.map(Box::new),
        assets_modified: Box::new(assets_modified),
        tx_events,
        reason,
    }
}

/// Each public function's arguments, rendered as `(name type)`.
pub(super) fn public_function_args(context: &ContractContext) -> BTreeMap<String, Vec<String>> {
    context
        .functions
        .iter()
        .filter(|(_, function)| function.define_type != DefineType::Private)
        .map(|(name, function)| {
            let args = function
                .get_arguments()
                .iter()
                .zip(function.get_arg_types())
                .map(|(name, ty)| format!("({name} {ty})"))
                .collect();
            (name.to_string(), args)
        })
        .collect()
}

/// Report a failed execution to the eval hooks, leaving them installed.
fn notify_hooks_of_failure(global_context: &mut GlobalContext, error: &str) {
    let Some(eval_hooks) = &mut global_context.eval_hooks else {
        return;
    };
    for hook in eval_hooks.iter_mut() {
        hook.did_complete(Err(error.to_string()));
    }
}

/// A failed `ClarityInterpreter::run`.
#[derive(Debug, Clone)]
pub struct ExecutionError {
    /// Everything to report to the user about the failure. Diagnostics that come
    /// from a lint keep their name, so callers can report `error[call_checker]:`
    /// rather than a nameless `error:`.
    pub diagnostics: Vec<LintDiagnostic>,
    /// Whether the operation still counts as a transaction on mainnet.
    pub inclusion: BlockInclusion,
    /// The node's receipt for an included failure, where simnet produced one.
    pub receipt: Option<Box<FailureReceipt>>,
}

impl ExecutionError {
    /// A failure that invalidates the transaction outright. This is the right
    /// default for anything simnet rejects before execution — an unparseable
    /// epoch, a bad contract id — none of which mainnet would include.
    pub fn rejected(diagnostics: Vec<Diagnostic>) -> Self {
        Self {
            diagnostics: diagnostics.into_iter().map(LintDiagnostic::from).collect(),
            inclusion: BlockInclusion::Rejected,
            receipt: None,
        }
    }

    /// Same as [`rejected`](Self::rejected), for diagnostics that a lint produced.
    pub fn rejected_lints(diagnostics: Vec<LintDiagnostic>) -> Self {
        Self {
            diagnostics,
            inclusion: BlockInclusion::Rejected,
            receipt: None,
        }
    }
}

impl From<ExecutionError> for Vec<LintDiagnostic> {
    fn from(e: ExecutionError) -> Self {
        e.diagnostics
    }
}

/// Wrap a failure message the way `ClarityInterpreter::run` has always
/// reported one. Kept in one place because the exact text is asserted by
/// `simnet-usage.test.ts` and matched by the tracer hook.
fn runtime_diagnostic(message: impl std::fmt::Display) -> Diagnostic {
    Diagnostic {
        level: Level::Error,
        message: bounded_format!("Runtime Error: {message}"),
        spans: vec![],
        suggestion: None,
    }
}

/// Reject contract-call arguments this epoch does not support.
///
/// The node applies this to the wire format, which simnet calls skip. Every
/// path that can charge a call without running it has to apply it too.
pub fn validate_call_args_for_epoch(args: &[Value], epoch: StacksEpochId) -> Result<(), String> {
    if epoch.enforces_contract_name_length_limit()
        && args
            .iter()
            .any(|arg| arg.contains_overlong_contract_name().unwrap_or(true))
    {
        return Err(stacks_transactions::OverlongContractName::ContractCallArgument.to_string());
    }
    Ok(())
}

/// A failed contract call and its block-inclusion disposition.
#[derive(Debug, Clone)]
pub struct ContractCallFailure {
    /// What to tell the user went wrong.
    pub error: ContractCallError,
    /// Whether the call still counts as a transaction on mainnet.
    pub inclusion: BlockInclusion,
    /// The node's receipt for an included failure, where simnet produced one.
    pub receipt: Option<Box<FailureReceipt>>,
}

impl std::fmt::Display for ContractCallFailure {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.error.fmt(f)
    }
}

impl std::error::Error for ContractCallFailure {}

/// Why a contract call failed. `Display` is the message shown to the user.
#[derive(Debug, Clone)]
pub enum ContractCallError {
    /// The called contract is not deployed.
    NoSuchContract {
        contract: String,
    },
    /// The contract defines no function by this name.
    NoSuchFunction {
        contract: String,
        function: String,
    },
    /// The function exists but cannot be called from outside the contract.
    PrivateFunction {
        contract: String,
        function: String,
    },
    /// A post-condition rejected the call's asset movement. The message is
    /// already phrased for the user by the upstream checker.
    PostConditionAborted(BoundedErrorString),
    Uncategorized(String),
}

impl ContractCallError {
    /// Classify the typed error; the formatted message may contain unrelated
    /// nested error names, so it is only used when nothing more specific fits.
    fn from_vm_error(
        error: &VmExecutionError,
        contract_id: &QualifiedContractIdentifier,
        message: String,
    ) -> Self {
        match error {
            // `UndefinedFunction` names no contract; the called one is the
            // contract it was looked up on.
            VmExecutionError::RuntimeCheck(RuntimeCheckErrorKind::UndefinedFunction(function)) => {
                ContractCallError::NoSuchFunction {
                    contract: contract_id.to_string(),
                    function: function.clone(),
                }
            }

            VmExecutionError::RuntimeCheck(RuntimeCheckErrorKind::NoSuchPublicFunction(
                contract,
                function,
            )) => ContractCallError::PrivateFunction {
                contract: contract.clone(),
                function: function.clone(),
            },

            VmExecutionError::RuntimeCheck(RuntimeCheckErrorKind::NoSuchContract(contract)) => {
                ContractCallError::NoSuchContract {
                    contract: contract.clone(),
                }
            }

            _ if is_missing_contract_metadata(error) => ContractCallError::NoSuchContract {
                contract: contract_id.to_string(),
            },

            _ => ContractCallError::Uncategorized(message),
        }
    }
}

/// Detect simnet's internal-error representation of a missing contract.
fn is_missing_contract_metadata(error: &VmExecutionError) -> bool {
    matches!(
        error,
        VmExecutionError::Internal(VmInternalError::Expect(e))
            if e.starts_with("Failed to read non-consensus contract metadata")
    )
}

impl ContractCallFailure {
    /// Classify simnet's missing-contract internal error as the equivalent
    /// `NoSuchContract`, preserving upstream's epoch-dependent disposition.
    fn from_vm_error(
        error: VmExecutionError,
        message: String,
        contract_id: &QualifiedContractIdentifier,
        epoch: StacksEpochId,
    ) -> Self {
        let kind = ContractCallError::from_vm_error(&error, contract_id, message);
        let as_mainnet_raised_it = if is_missing_contract_metadata(&error) {
            VmExecutionError::RuntimeCheck(RuntimeCheckErrorKind::NoSuchContract(
                contract_id.to_string(),
            ))
        } else {
            error
        };
        Self {
            error: kind,
            inclusion: BlockInclusion::from_runtime_error(
                ClarityError::Interpreter(as_mainnet_raised_it),
                epoch,
            ),
            receipt: None,
        }
    }
}

impl std::fmt::Display for ContractCallError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ContractCallError::NoSuchContract { contract } => {
                write!(f, "Contract '{contract}' does not exist")
            }
            ContractCallError::NoSuchFunction { contract, function } => {
                write!(
                    f,
                    "Function '{function}' does not exist on contract '{contract}'"
                )
            }
            ContractCallError::PrivateFunction { contract, function } => {
                write!(
                    f,
                    "Function '{function}' on contract '{contract}' is not public"
                )
            }
            ContractCallError::PostConditionAborted(reason) => reason.fmt(f),
            ContractCallError::Uncategorized(message) => message.fmt(f),
        }
    }
}

impl std::error::Error for ContractCallError {}

pub const BLOCK_LIMIT_MAINNET: ExecutionCost = ExecutionCost {
    write_length: 15_000_000,
    write_count: 15_000,
    read_length: 100_000_000,
    read_count: 15_000,
    runtime: 5_000_000_000,
};

/// The memo of a `transferSTX` call. stacks-core's `TokenTransferMemo([u8; 34])`
/// always passes all 34 bytes, zeroed when the sender gave no memo.
const EMPTY_TOKEN_TRANSFER_MEMO: [u8; 34] = [0; 34];

#[derive(Clone)]
pub struct ClarityInterpreter {
    pub clarity_datastore: ClarityDatastore,
    pub datastore: Datastore,
    pub repl_settings: Settings,
    remote_network_info: Option<RemoteNetworkInfo>,
    tx_sender: StandardPrincipalData,
    accounts: BTreeSet<String>,
    tokens: BTreeMap<String, BTreeMap<String, u128>>,
}

#[derive(Debug)]
pub struct Txid(pub [u8; 32]);

impl ClarityInterpreter {
    pub fn new(
        tx_sender: StandardPrincipalData,
        repl_settings: Settings,
        cache_location: Option<PathBuf>,
    ) -> Self {
        let remote_data_settings = repl_settings.remote_data.clone();

        let client = HttpClient::new(ApiUrl(remote_data_settings.api_url.to_string()));
        let remote_network_info = if remote_data_settings.enabled {
            Some(
                remote_data_settings
                    .get_initial_remote_network_info(&client, cache_location)
                    .unwrap(),
            )
        } else {
            None
        };

        let clarity_datastore = ClarityDatastore::new(remote_network_info.clone(), client.clone());
        let datastore = Datastore::new(&clarity_datastore, StacksConstants::default(), client);

        Self {
            tx_sender,
            repl_settings,
            remote_network_info,
            clarity_datastore,
            datastore,
            accounts: BTreeSet::new(),
            tokens: BTreeMap::new(),
        }
    }

    /// Execute `contract` without consuming anyone's nonce.
    ///
    /// For bare snippets, genesis initialization, and function-argument evaluation.
    /// Deployments use [`Self::run_with_terms`]; native transfers use [`Self::stx_transfer`].
    pub fn run(
        &mut self,
        contract: &ClarityContract,
        cached_ast: Option<&ContractAST>,
        cost_track: bool,
        eval_hooks: Option<Vec<&mut dyn EvalHook>>,
    ) -> Result<AnnotatedExecutionResult, ExecutionError> {
        self.run_with_terms(
            contract,
            cached_ast,
            cost_track,
            eval_hooks,
            &TransactionTerms::default(),
        )
    }

    /// Deploy `contract` when transaction terms are supplied, or evaluate it
    /// as a nonce-free snippet/genesis contract when the terms are default.
    /// Transactional deployments use the upstream initializer even when the
    /// source contains no definitions.
    pub fn run_with_terms(
        &mut self,
        contract: &ClarityContract,
        cached_ast: Option<&ContractAST>,
        cost_track: bool,
        eval_hooks: Option<Vec<&mut dyn EvalHook>>,
        terms: &TransactionTerms,
    ) -> Result<AnnotatedExecutionResult, ExecutionError> {
        // Reject unsupported post-conditions before execution.
        if let Err(e) = terms
            .post_conditions
            .validate_for_epoch(contract.epoch.resolve())
        {
            return Err(ExecutionError::rejected(vec![runtime_diagnostic(e)]));
        }

        if terms != &TransactionTerms::default() {
            let id = contract.expect_resolved_contract_identifier(Some(&self.tx_sender));
            let exists = self
                .has_contract(&id)
                .map_err(|error| ExecutionError::rejected(vec![runtime_diagnostic(error)]))?;
            if exists {
                // stacks-node rejects duplicate names before parsing or analysis.
                return Err(ExecutionError::rejected(vec![runtime_diagnostic(format!(
                    "Duplicate contract '{id}'"
                ))]));
            }
        }

        let (ast, mut diagnostics, success) = match cached_ast {
            Some(ast) => (Cow::Borrowed(ast), vec![], true),
            None => {
                let (ast, diagnostics, success) = self.build_ast(contract);
                (Cow::Owned(ast), diagnostics, success)
            }
        };

        let code_source = contract.expect_in_memory_code_source();

        let (annotations, mut annotation_diagnostics) = self.collect_annotations(code_source);
        diagnostics.append(&mut annotation_diagnostics);

        // Mainnet checks parsing before analysis. Their inclusion verdicts can
        // differ, so analysing a partial AST first could incorrectly charge a
        // nonce for a transaction rejected during parsing.
        if !success {
            let inclusion = self.classify_parse_failure(contract);
            return Err(self.fail_before_execution(diagnostics, vec![], inclusion, terms));
        }

        let (analysis, lint_diagnostics) = match self.run_analysis(contract, &ast, &annotations) {
            Ok((analysis, lint_diags)) => (analysis, lint_diags),
            Err(analysis_failure) => {
                return Err(self.fail_before_execution(
                    diagnostics,
                    analysis_failure.diagnostics,
                    analysis_failure.inclusion,
                    terms,
                ));
            }
        };

        let execution = if terms != &TransactionTerms::default() {
            self.execute_deployment(
                contract,
                ast,
                analysis,
                cost_track,
                eval_hooks.unwrap_or_default(),
                terms,
            )
        } else {
            self.execute(contract, &ast, analysis, cost_track, eval_hooks)
        };
        let mut result = match execution {
            Ok(result) => result,
            Err(runtime_failure) => {
                let mut diagnostics: Vec<LintDiagnostic> =
                    diagnostics.into_iter().map(LintDiagnostic::from).collect();
                diagnostics.extend(runtime_failure.diagnostics);
                return Err(ExecutionError {
                    diagnostics,
                    inclusion: runtime_failure.inclusion,
                    receipt: runtime_failure.receipt,
                });
            }
        };

        result.diagnostics = diagnostics;
        Ok(AnnotatedExecutionResult {
            execution_result: result,
            lint_diagnostics,
        })
    }

    /// Charge an included parse or analysis failure, for which no VM state exists.
    fn fail_before_execution(
        &mut self,
        diagnostics: Vec<Diagnostic>,
        lint_diagnostics: Vec<LintDiagnostic>,
        inclusion: BlockInclusion,
        terms: &TransactionTerms,
    ) -> ExecutionError {
        let mut diagnostics: Vec<LintDiagnostic> =
            diagnostics.into_iter().map(LintDiagnostic::from).collect();
        diagnostics.extend(lint_diagnostics);

        if let (BlockInclusion::Included, NonceCharge::Sender(principal)) =
            (inclusion, &terms.charge)
        {
            if let Err(e) = self.increment_nonce(&principal.clone()) {
                diagnostics.push(LintDiagnostic::from(runtime_diagnostic(e)));
                return ExecutionError::rejected_lints(diagnostics);
            }
        }
        ExecutionError {
            diagnostics,
            inclusion,
            receipt: inclusion
                .is_included()
                .then(|| Box::new(FailureReceipt::analysis(None))),
        }
    }

    pub fn detect_dependencies(
        &mut self,
        contract: &ClarityContract,
    ) -> Result<Vec<Dependency>, String> {
        let contract_id = contract.expect_resolved_contract_identifier(Some(&self.tx_sender));
        let (ast, _, success) = self.build_ast(contract);
        if !success {
            return Err("error parsing source".to_string());
        }

        let mut contract_map = BTreeMap::new();
        contract_map.insert(contract_id.clone(), (contract.clarity_version, ast));
        let mut all_dependencies =
            match ASTDependencyDetector::detect_dependencies(&contract_map, &BTreeMap::new()) {
                Ok(dependencies) => dependencies,
                Err((_, unresolved)) => {
                    return Err(format!(
                        "unresolved dependency(ies): {}",
                        unresolved
                            .iter()
                            .map(|contract_id| contract_id.to_string())
                            .collect::<Vec<String>>()
                            .join(",")
                    ));
                }
            };
        let mut dependencies = vec![];
        if let Some(dependencies_set) = all_dependencies.remove(&contract_id) {
            dependencies.extend(dependencies_set.set);
        }
        Ok(dependencies)
    }

    pub fn build_ast(&self, contract: &ClarityContract) -> (ContractAST, Vec<Diagnostic>, bool) {
        let source_code = contract.expect_in_memory_code_source();
        let contract_id = contract.expect_resolved_contract_identifier(Some(&self.tx_sender));
        build_ast_with_diagnostics(
            &contract_id,
            source_code,
            &mut (),
            contract.clarity_version,
            contract.epoch.resolve(),
        )
    }

    /// Recover the typed parse error discarded by the diagnostic AST builder
    /// and ask upstream whether it is rejectable in this epoch.
    fn classify_parse_failure(&self, contract: &ClarityContract) -> BlockInclusion {
        let epoch = contract.epoch.resolve();
        let contract_id = contract.expect_resolved_contract_identifier(Some(&self.tx_sender));
        match build_ast(
            &contract_id,
            contract.expect_in_memory_code_source(),
            &mut (),
            contract.clarity_version,
            epoch,
        ) {
            Err(e) => BlockInclusion::from_analysis_error(ClarityError::Parse(Box::new(e)), epoch),
            // The diagnostic pass found a problem the typed pass did not, so
            // there is no error to classify. Stay conservative.
            Ok(_) => BlockInclusion::Rejected,
        }
    }

    pub fn collect_annotations(&self, code_source: &str) -> (Vec<Annotation>, Vec<Diagnostic>) {
        let mut annotations = vec![];
        let mut diagnostics = vec![];
        for (n, line) in code_source.lines().enumerate() {
            if let Some(comment) = line.trim().strip_prefix(";;") {
                if comment.trim().starts_with("#[") {
                    let span = Span {
                        start_line: (n + 1) as u32,
                        start_column: (line.find('#').unwrap_or(0) + 1) as u32,
                        end_line: (n + 1) as u32,
                        end_column: line.len() as u32,
                    };
                    let kind: AnnotationKind = match comment.trim().parse() {
                        Ok(kind) => kind,
                        Err(e) => {
                            diagnostics.push(Diagnostic {
                                level: Level::Warning,
                                message: BoundedErrorString::from_display(&e),
                                spans: vec![span],
                                suggestion: None,
                            });
                            continue;
                        }
                    };
                    annotations.push(Annotation { kind, span });
                }
            } else if let Some(comment_pos) = line.find(";;") {
                let comment = &line[comment_pos + 2..];
                if let Some(rest) = comment.trim().strip_prefix("#[") {
                    if rest.contains(']') {
                        diagnostics.push(Diagnostic {
                            level: Level::Warning,
                            message: "annotation at end of line will be ignored".into(),
                            spans: vec![Span {
                                start_line: (n + 1) as u32,
                                start_column: (comment_pos + 1) as u32,
                                end_line: (n + 1) as u32,
                                end_column: line.len() as u32,
                            }],
                            suggestion: None,
                        });
                    }
                }
            }
        }
        (annotations, diagnostics)
    }

    pub fn run_analysis(
        &mut self,
        contract: &ClarityContract,
        contract_ast: &ContractAST,
        annotations: &[Annotation],
    ) -> Result<(ContractAnalysis, Vec<LintDiagnostic>), ExecutionError> {
        // Extract the lint level before borrowing self.clarity_datastore via analysis_db.
        // Only bother if skip_analysis is false; boot contracts and similar skip lints entirely.
        let renamed_builtin_level = if !contract.skip_analysis {
            self.repl_settings
                .analysis
                .lints()
                .get(&analysis::linter::LintName::RenamedBuiltin)
                .cloned()
        } else {
            None
        };

        let mut analysis_db = AnalysisDatabase::new(&mut self.clarity_datastore);
        let contract_id = contract.expect_resolved_contract_identifier(Some(&self.tx_sender));

        // Run standard clarity analyses
        let mut contract_analysis = clarity::vm::analysis::run_analysis(
            &contract_id,
            &contract_ast.expressions,
            &mut analysis_db,
            false,
            LimitedCostTracker::new_free(),
            contract.epoch.resolve(),
            contract.clarity_version,
            true,
            ResourceLimiter::unlimited(),
        )
        .map_err(|boxed_error| {
            let mut diagnostics: Vec<LintDiagnostic> = renamed_builtin_level
                .as_ref()
                .map(|level| {
                    analysis::lints::check_renamed_builtin(
                        &contract_ast.expressions,
                        contract.clarity_version,
                        annotations,
                        level.clone(),
                    )
                    .into_iter()
                    .map(|diagnostic| LintDiagnostic {
                        lint_name: Some(analysis::linter::LintName::RenamedBuiltin),
                        diagnostic,
                    })
                    .collect()
                })
                .unwrap_or_default();
            let static_check_error = boxed_error.0;
            diagnostics.push(LintDiagnostic::from(static_check_error.diagnostic.clone()));
            ExecutionError {
                diagnostics,
                inclusion: BlockInclusion::from_analysis_error(
                    ClarityError::StaticCheck(Box::new(static_check_error)),
                    contract.epoch.resolve(),
                ),
                receipt: None,
            }
        })?;

        // Run REPL-only analyses (the linter). These are
        // clarinet's own lints, not consensus rules, so a mainnet node would
        // never see them — they can only reject an operation here.
        let lint_diagnostics = if !contract.skip_analysis {
            analysis::run_analysis(
                &mut contract_analysis,
                &mut analysis_db,
                annotations,
                &self.repl_settings.analysis,
            )
            .map_err(ExecutionError::rejected_lints)?
        } else {
            vec![]
        };

        Ok((contract_analysis, lint_diagnostics))
    }

    pub fn get_block_time(&mut self) -> u64 {
        let block_height = self.get_block_height();
        let mut conn = ClarityDatabase::new(
            &mut self.clarity_datastore,
            &self.datastore,
            &self.datastore,
        );
        conn.get_block_time(block_height)
            .expect("unable to get block time")
    }

    pub fn get_data_var(
        &mut self,
        contract_id: &QualifiedContractIdentifier,
        var_name: &str,
    ) -> Option<String> {
        let key = ClarityDatabase::make_key_for_trip(contract_id, StoreType::Variable, var_name);
        let value_hex = self
            .clarity_datastore
            .get_data(&key)
            .expect("failed to get key from datastore")?;
        Some(format!("0x{value_hex}"))
    }

    pub fn get_map_entry(
        &mut self,
        contract_id: &QualifiedContractIdentifier,
        map_name: &str,
        map_key: &Value,
    ) -> Option<String> {
        let key =
            ClarityDatabase::make_key_for_data_map_entry(contract_id, map_name, map_key).unwrap();
        let value_hex = self
            .clarity_datastore
            .get_data(&key)
            .expect("failed to get map entry from datastore")?;
        Some(format!("0x{value_hex}"))
    }

    pub fn get_contract_source(
        &mut self,
        contract_id: &QualifiedContractIdentifier,
    ) -> Result<Option<String>, String> {
        let key = ClarityDatabase::make_metadata_key(
            StoreType::Contract,
            ContractDataVarName::ContractSrc.as_str(),
        );
        self.clarity_datastore
            .get_metadata(contract_id, &key)
            .map_err(|e| format!("failed to fetch contract source for {contract_id}: {e}"))
    }

    pub fn get_contract_analysis(
        &mut self,
        contract_id: &QualifiedContractIdentifier,
    ) -> Result<Option<ContractAnalysis>, String> {
        let key = AnalysisDatabase::storage_key();
        let raw = self
            .clarity_datastore
            .get_metadata(contract_id, key)
            .map_err(|e| format!("failed to fetch contract analysis for {contract_id}: {e}"))?;
        raw.map(|s| {
            serde_json::from_str(&s)
                .map_err(|e| format!("failed to parse contract analysis for {contract_id}: {e}"))
        })
        .transpose()
    }

    /// Whether this session's chain state is mainnet-flavored.
    ///
    /// Only a remote session backed by a *mainnet* node is. Plain simnet and a
    /// remote session backed by testnet are both testnet-flavored, which is
    /// what `GlobalContext::mainnet` — and therefore stacks-core's PoX handler
    /// — sees. `remote_data.enabled` is *not* a substitute: it only says the
    /// session is remote, not which chain it follows.
    pub fn is_mainnet(&self) -> bool {
        self.remote_network_info
            .as_ref()
            .is_some_and(|data| data.is_mainnet)
    }

    pub(super) fn transaction_config(&self, epoch: StacksEpochId) -> TransactionConfig {
        let mainnet = self.is_mainnet();
        let chain_id = if mainnet {
            CHAIN_ID_MAINNET
        } else {
            CHAIN_ID_TESTNET
        };

        TransactionConfig {
            mainnet,
            chain_id,
            epoch,
        }
    }

    /// Open the database at `config.epoch`, with a cost tracker for it.
    ///
    /// Takes the datastores rather than `self`, so the connection can also
    /// borrow `datastore` for switching database views.
    fn open_database<'db>(
        clarity_datastore: &'db mut ClarityDatastore,
        datastore: &'db Datastore,
        config: TransactionConfig,
        cost_track: bool,
    ) -> Result<(ClarityDatabase<'db>, LimitedCostTracker), String> {
        let mut db = ClarityDatabase::new(clarity_datastore, datastore, datastore);
        db.begin();
        db.set_clarity_epoch_version(config.epoch)
            .map_err(|e| e.to_string())?;
        db.commit().map_err(|e| e.to_string())?;
        let cost_tracker = if cost_track {
            LimitedCostTracker::new(
                config.mainnet,
                config.chain_id,
                BLOCK_LIMIT_MAINNET.clone(),
                &mut db,
                config.epoch,
            )
            .map_err(|e| format!("failed to initialize cost tracker: {e}"))?
        } else {
            LimitedCostTracker::new_free()
        };
        Ok((db, cost_tracker))
    }

    pub(super) fn get_transaction_connection<'db, 'hooks>(
        &'db mut self,
        epoch: StacksEpochId,
        cost_track: bool,
        hooks: Vec<&'hooks mut dyn EvalHook>,
    ) -> Result<SimnetTransactionConnection<'db, 'hooks>, String> {
        let config = self.transaction_config(epoch);
        let (db, cost_tracker) = Self::open_database(
            &mut self.clarity_datastore,
            &self.datastore,
            config,
            cost_track,
        )?;
        Ok(SimnetTransactionConnection::new(
            db,
            cost_tracker,
            config,
            hooks,
            &self.datastore,
        ))
    }

    pub fn get_global_context(
        &mut self,
        epoch: StacksEpochId,
        cost_track: bool,
    ) -> Result<GlobalContext<'_, '_>, String> {
        let config = self.transaction_config(epoch);
        let (db, cost_tracker) = Self::open_database(
            &mut self.clarity_datastore,
            &self.datastore,
            config,
            cost_track,
        )?;
        Ok(GlobalContext::new(
            config.mainnet,
            config.chain_id,
            db,
            cost_tracker,
            epoch,
        ))
    }

    fn execute(
        &mut self,
        contract: &ClarityContract,
        contract_ast: &ContractAST,
        analysis: ContractAnalysis,
        cost_track: bool,
        eval_hooks: Option<Vec<&mut dyn EvalHook>>,
    ) -> Result<ExecutionResult, ExecutionError> {
        let contract_id = contract.expect_resolved_contract_identifier(Some(&self.tx_sender));
        let snippet = contract.expect_in_memory_code_source();
        let mut contract_context =
            ContractContext::new(contract_id.clone(), contract.clarity_version);

        #[cfg(not(target_arch = "wasm32"))]
        let show_timings = self.repl_settings.show_timings;

        let tx_sender: PrincipalData = self.tx_sender.clone().into();

        let epoch = contract.epoch.resolve();
        // Failing to stand up the VM is a simnet problem, not a transaction
        // outcome — mainnet would never have accepted the transaction at all.
        let mut global_context = self
            .get_global_context(epoch, cost_track)
            .map_err(|e| ExecutionError::rejected(vec![runtime_diagnostic(e)]))?;

        if let Some(in_hooks) = eval_hooks {
            let mut hooks: Vec<&mut dyn EvalHook> = Vec::new();
            for hook in in_hooks {
                hooks.push(hook);
            }
            global_context.eval_hooks = Some(hooks);
        }

        global_context.begin();
        let result = global_context.execute(|g| {
            if contract_ast.expressions.len() == 1 && !snippet.contains("(define-") {
                let context = LocalContext::new();
                let mut call_stack = CallStack::new();
                let invoke_ctx = InvocationContext {
                    contract_context: &contract_context,
                    sender: Some(tx_sender.clone()),
                    caller: Some(tx_sender),
                    sponsor: None,
                };
                let mut env = ExecutionState {
                    global_context: g,
                    call_stack: &mut call_stack,
                };

                // call a function
                if let List(expression) = &contract_ast.expressions[0].expr {
                    if let Atom(name) = &expression[0].expr {
                        if name.to_string() == "contract-call?" {
                            let Ok(PrincipalData::Contract(contract_id)) = expression[1]
                                .match_literal_value()
                                .unwrap()
                                .clone()
                                .expect_principal()
                            else {
                                unreachable!();
                            };
                            let method = expression[2].match_atom().unwrap().to_string();
                            let mut args = vec![];
                            for arg in expression[3..].iter() {
                                let evaluated_arg = eval(arg, &mut env, &invoke_ctx, &context)
                                    .and_then(|v| v.clone_with_cost(&mut env))?;
                                args.push(evaluated_arg);
                            }

                            #[cfg(not(target_arch = "wasm32"))]
                            let start = std::time::Instant::now();

                            let res = env.execute_contract(
                                &invoke_ctx,
                                &contract_id,
                                &method,
                                args,
                                CalleeFilter::PublicOrReadOnly,
                            )?;

                            #[cfg(not(target_arch = "wasm32"))]
                            if show_timings {
                                println!("execution time: {:?}", start.elapsed());
                            }

                            return Ok(Some(res));
                        }
                    }
                };

                #[cfg(not(target_arch = "wasm32"))]
                let start = std::time::Instant::now();

                let result = eval(
                    &contract_ast.expressions[0],
                    &mut env,
                    &invoke_ctx,
                    &context,
                )
                .and_then(|v| v.clone_with_cost(&mut env));

                #[cfg(not(target_arch = "wasm32"))]
                if show_timings {
                    println!("execution time: {:?}", start.elapsed());
                }

                return result.map(Some);
            }

            // deploy a contract
            eval_all(&contract_ast.expressions, &mut contract_context, g, None)
        });

        let value = match result {
            Ok(value) => value,
            Err(e) => {
                let err = format!("Runtime error while interpreting {contract_id}: {e:?}");
                notify_hooks_of_failure(&mut global_context, &err);
                let inclusion =
                    BlockInclusion::from_runtime_error(ClarityError::Interpreter(e), epoch);
                let mut diagnostics = vec![runtime_diagnostic(err)];

                if let Err(error) = global_context.roll_back() {
                    diagnostics.push(runtime_diagnostic(error.to_string()));
                    return Err(ExecutionError::rejected(diagnostics));
                }
                return Err(ExecutionError {
                    diagnostics: diagnostics.into_iter().map(LintDiagnostic::from).collect(),
                    inclusion,
                    receipt: None,
                });
            }
        };

        let cost = cost_track.then(|| CostSynthesis::from_cost_tracker(&global_context.cost_track));

        let mut emitted_events = global_context
            .event_batches
            .iter()
            .flat_map(|b| b.0.events.clone())
            .collect::<Vec<_>>();

        let contract_saved =
            !contract_context.functions.is_empty() || !contract_context.defined_traits.is_empty();

        let eval_result = if contract_saved {
            let parsed_contract = ParsedContract {
                contract_identifier: contract_id.to_string(),
                code: snippet.to_string(),
                function_args: public_function_args(&contract_context),
                ast: contract_ast.clone(),
                analysis: analysis.clone(),
            };

            global_context
                .database
                .insert_contract_hash(&contract_id, snippet)
                .unwrap();
            let contract = Contract::from(contract_context);
            global_context
                .database
                .insert_contract(&contract_id, contract)
                .expect("failed to insert contract");
            global_context
                .database
                .set_contract_data_size(&contract_id, 0)
                .unwrap();

            EvaluationResult::Contract(ContractEvaluationResult {
                result: value,
                contract: parsed_contract,
            })
        } else {
            let result = value.unwrap_or_else(Value::none);
            EvaluationResult::Snippet(SnippetEvaluationResult { result })
        };

        global_context.commit().map_err(|error| {
            ExecutionError::rejected(vec![runtime_diagnostic(error.to_string())])
        })?;

        let (events, accounts_to_credit, accounts_to_debit) =
            Self::process_events(&mut emitted_events);

        let mut execution_result = ExecutionResult {
            result: eval_result,
            events,
            cost,
            diagnostics: Vec::new(),
        };

        if let Some(mut eval_hooks) = global_context.eval_hooks {
            for hook in eval_hooks.iter_mut() {
                hook.did_complete(Ok(&mut execution_result));
            }
        }

        for (account, token, value) in accounts_to_credit {
            self.credit_token(account, token, value);
        }

        for (account, token, value) in accounts_to_debit {
            self.debit_token(account, token, value);
        }

        if contract_saved {
            let mut analysis_db = AnalysisDatabase::new(&mut self.clarity_datastore);
            analysis_db
                .execute(|db| db.insert_contract(&contract_id, &analysis))
                .expect("Unable to save data");
        }

        Ok(execution_result)
    }

    fn execute_deployment(
        &mut self,
        contract: &ClarityContract,
        ast: Cow<'_, ContractAST>,
        analysis: ContractAnalysis,
        track_costs: bool,
        hooks: Vec<&mut dyn EvalHook>,
        terms: &TransactionTerms,
    ) -> Result<ExecutionResult, ExecutionError> {
        let id = contract.expect_resolved_contract_identifier(Some(&self.tx_sender));
        let source = contract.expect_in_memory_code_source();
        self.execute_transaction_payload(
            &id,
            contract.epoch.resolve(),
            track_costs,
            hooks,
            terms,
            |connection, callback| {
                let (_, events) = connection.initialize_smart_contract(
                    &id,
                    contract.clarity_version,
                    &ast,
                    source,
                    None,
                    callback,
                    &ResourceBudget::unlimited(),
                )?;
                let stored = connection.with_clarity_db_readonly(|db| db.get_contract(&id))?;
                let functions = public_function_args(&stored);
                // Like stacks-node, save analysis in the same outer frame as the deployment.
                connection
                    .save_analysis(&id, &analysis)
                    .expect("Unable to save contract analysis");
                let parsed = ParsedContract {
                    contract_identifier: id.to_string(),
                    code: source.to_string(),
                    function_args: functions,
                    ast: ast.into_owned(),
                    analysis,
                };
                Ok((
                    EvaluationResult::Contract(ContractEvaluationResult {
                        // StacksTransactionReceipt::from_smart_contract uses this value,
                        // not the initializer's final expression.
                        result: Some(Value::okay_true()),
                        contract: parsed,
                    }),
                    events,
                ))
            },
        )
        .map_err(|failure| ExecutionError {
            diagnostics: vec![LintDiagnostic::from(runtime_diagnostic(&failure.error))],
            inclusion: failure.inclusion,
            receipt: failure.receipt,
        })
    }

    pub fn stx_transfer(
        &mut self,
        amount: u64,
        recipient: PrincipalData,
        hooks: Vec<&mut dyn EvalHook>,
    ) -> Result<ExecutionResult, ExecutionError> {
        let epoch = self.datastore.get_current_epoch();
        if epoch.enforces_contract_name_length_limit() && recipient.has_overlong_contract_name() {
            return Err(ExecutionError::rejected(vec![runtime_diagnostic(
                stacks_transactions::OverlongContractName::TokenTransferRecipient,
            )]));
        }
        let sender: PrincipalData = self.tx_sender.clone().into();
        if recipient == sender {
            return Err(ExecutionError::rejected(vec![runtime_diagnostic(
                "Invalid TokenTransfer: address tried to send to itself",
            )]));
        }
        if amount == 0 {
            return Err(ExecutionError::rejected(vec![runtime_diagnostic(
                "Invalid TokenTransfer: amount must be positive",
            )]));
        }
        let terms = TransactionTerms {
            charge: NonceCharge::Sender(sender.clone()),
            post_conditions: PostConditionCheck::Unchecked,
        };
        let id = QualifiedContractIdentifier::transient();
        self.execute_transaction_payload(&id, epoch, false, hooks, &terms, |connection, _| {
            let (value, _, events) = match connection.run_stx_transfer(
                &sender,
                &recipient,
                amount.into(),
                &clarity_types::types::BuffData {
                    data: EMPTY_TOKEN_TRANSFER_MEMO.to_vec(),
                },
            ) {
                Ok(result) => result,
                Err(error) => {
                    // The upstream payload frame has already rolled back.
                    // Convert before settlement so hooks see the final response.
                    let reason = match error {
                        ClarityError::Interpreter(VmExecutionError::Internal(
                            VmInternalError::InsufficientBalance,
                        )) => {
                            format!("insufficient unlocked balance to send {amount} uSTX")
                        }
                        error => error.to_string(),
                    };
                    return Err(ClarityError::BadTransaction(format!(
                        "Invalid TokenTransfer: {reason}"
                    )));
                }
            };
            Ok((
                EvaluationResult::Snippet(SnippetEvaluationResult { result: value }),
                events,
            ))
        })
        .map_err(|failure| ExecutionError {
            diagnostics: vec![LintDiagnostic::from(runtime_diagnostic(&failure.error))],
            inclusion: failure.inclusion,
            receipt: failure.receipt,
        })
    }

    /// Execute one payload inside an outer frame that owns the nonce charge.
    fn execute_transaction_payload<F>(
        &mut self,
        contract_id: &QualifiedContractIdentifier,
        epoch: StacksEpochId,
        track_costs: bool,
        hooks: Vec<&mut dyn EvalHook>,
        terms: &TransactionTerms,
        payload: F,
    ) -> Result<ExecutionResult, ContractCallFailure>
    where
        F: FnOnce(
            &mut SimnetTransactionConnection,
            &mut dyn FnMut(&AssetMap, &mut ClarityDatabase) -> Option<BoundedErrorString>,
        ) -> Result<(EvaluationResult, Vec<StacksTransactionEvent>), ClarityError>,
    {
        let rejected = |error| ContractCallFailure {
            error: ContractCallError::Uncategorized(error),
            inclusion: BlockInclusion::Rejected,
            receipt: None,
        };
        let mut connection = self
            .get_transaction_connection(epoch, track_costs, hooks)
            .map_err(rejected)?;
        connection.begin();
        let mut callback_error = None;
        let mut callback = terms
            .post_conditions
            .abort_callback(epoch, &mut callback_error);
        let result = payload(&mut connection, &mut callback);
        drop(callback);
        let result = if let Some(error) = callback_error {
            Err(rejected(error))
        } else {
            result.map_err(|error| {
                let cost = track_costs
                    .then(|| CostSynthesis::from_cost_tracker(connection.cost_tracker()));
                let receipt = FailureReceipt::from_runtime_error(&error, cost);
                let mut failure = match error {
                    ClarityError::Interpreter(error) => {
                        let message =
                            format!("Runtime error while interpreting {contract_id}: {error:?}");
                        ContractCallFailure::from_vm_error(error, message, contract_id, epoch)
                    }
                    error => {
                        let kind = match &error {
                            ClarityError::AbortedByCallback { reason, .. } => {
                                ContractCallError::PostConditionAborted(reason.clone())
                            }
                            // Already phrased for the user by the payload.
                            ClarityError::BadTransaction(message) => {
                                ContractCallError::Uncategorized(message.clone())
                            }
                            _ => ContractCallError::Uncategorized(format!(
                                "Runtime error while interpreting {contract_id}: {error:?}"
                            )),
                        };
                        ContractCallFailure {
                            error: kind,
                            inclusion: BlockInclusion::from_runtime_error(error, epoch),
                            receipt: None,
                        }
                    }
                };
                if failure.inclusion.is_included() {
                    failure.receipt = Some(Box::new(receipt));
                }
                failure
            })
        };
        let inclusion = result
            .as_ref()
            .err()
            .map_or(BlockInclusion::Included, |failure| failure.inclusion);
        if let Err(error) = connection.settle(&terms.charge, inclusion) {
            connection.did_complete(Err(error.clone()));
            return Err(rejected(error));
        }
        let (result, mut emitted_events) = match result {
            Ok(result) => result,
            Err(failure) => {
                connection.did_complete(Err(failure.error.to_string()));
                return Err(failure);
            }
        };
        let cost = track_costs.then(|| CostSynthesis::from_cost_tracker(connection.cost_tracker()));
        let (events, credits, debits) = Self::process_events(&mut emitted_events);
        let mut execution = ExecutionResult {
            result,
            events,
            cost,
            diagnostics: vec![],
        };
        connection.did_complete(Ok(&mut execution));
        drop(connection);
        for (account, token, amount) in credits {
            self.credit_token(account, token, amount);
        }
        for (account, token, amount) in debits {
            self.debit_token(account, token, amount);
        }
        Ok(execution)
    }

    #[allow(clippy::too_many_arguments)]
    pub fn call_contract_fn(
        &mut self,
        contract_id: &QualifiedContractIdentifier,
        method: &str,
        args: Vec<Value>,
        epoch: StacksEpochId,
        clarity_version: ClarityVersion,
        track_costs: bool,
        allow_private: bool,
        eval_hooks: Vec<&mut dyn EvalHook>,
        terms: &TransactionTerms,
    ) -> Result<ExecutionResult, ContractCallFailure> {
        if terms == &TransactionTerms::default() {
            return self.call_contract_fn_unframed(
                contract_id,
                method,
                args,
                epoch,
                clarity_version,
                track_costs,
                allow_private,
                eval_hooks,
            );
        }
        let rejected = |error| ContractCallFailure {
            error: ContractCallError::Uncategorized(error),
            inclusion: BlockInclusion::Rejected,
            receipt: None,
        };
        // Deployments check this before parsing, and transfers carry no post-conditions.
        terms
            .post_conditions
            .validate_for_epoch(epoch)
            .map_err(rejected)?;
        validate_call_args_for_epoch(&args, epoch).map_err(rejected)?;
        let sender: PrincipalData = self.tx_sender.clone().into();
        self.execute_transaction_payload(
            contract_id,
            epoch,
            track_costs,
            eval_hooks,
            terms,
            |connection, callback| {
                let (value, _, events) = if allow_private {
                    connection
                        .with_abort_callback(
                            |env| {
                                env.execute_in_env(
                                    sender,
                                    None,
                                    Some(ContractContext::new(
                                        contract_id.clone(),
                                        clarity_version,
                                    )),
                                    |state, context| {
                                        state.execute_contract_allow_private(
                                            context,
                                            contract_id,
                                            method,
                                            args,
                                        )
                                    },
                                )
                                .map_err(ClarityError::from)
                            },
                            callback,
                        )
                        .and_then(|(value, assets, events, reason)| match reason {
                            Some(reason) => {
                                Err(post_condition_abort(Some(value), assets, events, reason))
                            }
                            None => Ok((value, assets, events)),
                        })?
                } else {
                    connection.run_contract_call(
                        sender,
                        None,
                        contract_id.clone(),
                        method,
                        args,
                        callback,
                        &ResourceBudget::unlimited(),
                    )?
                };
                Ok((
                    EvaluationResult::Snippet(SnippetEvaluationResult { result: value }),
                    events,
                ))
            },
        )
    }

    /// Execute read-only queries and explicitly nonce-free internal calls.
    /// These operations do not enter the transaction settlement path.
    #[allow(clippy::too_many_arguments)]
    fn call_contract_fn_unframed(
        &mut self,
        contract_id: &QualifiedContractIdentifier,
        method: &str,
        args: Vec<Value>,
        epoch: StacksEpochId,
        clarity_version: ClarityVersion,
        track_costs: bool,
        allow_private: bool,
        eval_hooks: Vec<&mut dyn EvalHook>,
    ) -> Result<ExecutionResult, ContractCallFailure> {
        let tx_sender: PrincipalData = self.tx_sender.clone().into();

        // Failing to stand up the VM is a simnet problem, not a transaction
        // outcome — mainnet would never have accepted the transaction at all.
        let mut global_context =
            self.get_global_context(epoch, track_costs)
                .map_err(|e| ContractCallFailure {
                    // Not a VM error, so there is nothing to classify.
                    error: ContractCallError::Uncategorized(e),
                    inclusion: BlockInclusion::Rejected,
                    receipt: None,
                })?;

        let mut hooks: Vec<&mut dyn EvalHook> = Vec::new();
        for hook in eval_hooks {
            hooks.push(hook);
        }
        if !hooks.is_empty() {
            global_context.eval_hooks = Some(hooks);
        }

        let contract_context = ContractContext::new(contract_id.clone(), clarity_version);

        global_context.begin();
        let result = global_context.execute(|g| {
            let mut call_stack = CallStack::new();
            let invoke_ctx = InvocationContext {
                contract_context: &contract_context,
                sender: Some(tx_sender.clone()),
                caller: Some(tx_sender),
                sponsor: None,
            };
            let mut env = ExecutionState {
                global_context: g,
                call_stack: &mut call_stack,
            };

            match allow_private {
                true => env.execute_contract_allow_private(&invoke_ctx, contract_id, method, args),
                false => env.execute_contract(
                    &invoke_ctx,
                    contract_id,
                    method,
                    args,
                    CalleeFilter::PublicOrReadOnly,
                ),
            }
        });

        let value = result.map_err(|e| {
            let err = format!("Runtime error while interpreting {contract_id}: {e:?}");
            notify_hooks_of_failure(&mut global_context, &err);
            ContractCallFailure::from_vm_error(e, err, contract_id, epoch)
        });

        let cost =
            track_costs.then(|| CostSynthesis::from_cost_tracker(&global_context.cost_track));

        let mut emitted_events = global_context
            .event_batches
            .iter()
            .flat_map(|b| b.0.events.clone())
            .collect::<Vec<_>>();

        let value = match value {
            Ok(value) => value,
            Err(failure) => {
                global_context
                    .roll_back()
                    .map_err(|error| ContractCallFailure {
                        error: ContractCallError::Uncategorized(error.to_string()),
                        inclusion: BlockInclusion::Rejected,
                        receipt: None,
                    })?;
                return Err(failure);
            }
        };
        let eval_result = EvaluationResult::Snippet(SnippetEvaluationResult { result: value });
        global_context
            .commit()
            .map_err(|error| ContractCallFailure {
                error: ContractCallError::Uncategorized(error.to_string()),
                inclusion: BlockInclusion::Rejected,
                receipt: None,
            })?;

        let (events, accounts_to_credit, accounts_to_debit) =
            Self::process_events(&mut emitted_events);

        let mut execution_result = ExecutionResult {
            result: eval_result,
            events,
            cost,
            diagnostics: Vec::new(),
        };

        if let Some(mut eval_hooks) = global_context.eval_hooks {
            for hook in eval_hooks.iter_mut() {
                hook.did_complete(Ok(&mut execution_result));
            }
        }

        for (account, token, value) in accounts_to_credit {
            self.credit_token(account, token, value);
        }

        for (account, token, value) in accounts_to_debit {
            self.debit_token(account, token, value);
        }

        Ok(execution_result)
    }

    pub(super) fn process_events(
        emitted_events: &mut Vec<StacksTransactionEvent>,
    ) -> (
        Vec<StacksTransactionEvent>,
        Vec<(String, String, u128)>,
        Vec<(String, String, u128)>,
    ) {
        let mut events = vec![];
        let mut accounts_to_debit = vec![];
        let mut accounts_to_credit = vec![];
        for event in emitted_events.drain(..) {
            match event {
                StacksTransactionEvent::STXEvent(STXEventType::STXTransferEvent(
                    ref event_data,
                )) => {
                    accounts_to_debit.push((
                        event_data.sender.to_string(),
                        "STX".to_string(),
                        event_data.amount,
                    ));
                    accounts_to_credit.push((
                        event_data.recipient.to_string(),
                        "STX".to_string(),
                        event_data.amount,
                    ));
                }
                StacksTransactionEvent::STXEvent(STXEventType::STXMintEvent(ref event_data)) => {
                    accounts_to_credit.push((
                        event_data.recipient.to_string(),
                        "STX".to_string(),
                        event_data.amount,
                    ));
                }
                StacksTransactionEvent::STXEvent(STXEventType::STXBurnEvent(ref event_data)) => {
                    accounts_to_debit.push((
                        event_data.sender.to_string(),
                        "STX".to_string(),
                        event_data.amount,
                    ));
                }
                StacksTransactionEvent::FTEvent(FTEventType::FTTransferEvent(ref event_data)) => {
                    accounts_to_credit.push((
                        event_data.recipient.to_string(),
                        event_data.asset_identifier.sugared(),
                        event_data.amount,
                    ));
                    accounts_to_debit.push((
                        event_data.sender.to_string(),
                        event_data.asset_identifier.sugared(),
                        event_data.amount,
                    ));
                }
                StacksTransactionEvent::FTEvent(FTEventType::FTMintEvent(ref event_data)) => {
                    accounts_to_credit.push((
                        event_data.recipient.to_string(),
                        event_data.asset_identifier.sugared(),
                        event_data.amount,
                    ));
                }
                StacksTransactionEvent::FTEvent(FTEventType::FTBurnEvent(ref event_data)) => {
                    accounts_to_debit.push((
                        event_data.sender.to_string(),
                        event_data.asset_identifier.sugared(),
                        event_data.amount,
                    ));
                }
                StacksTransactionEvent::NFTEvent(NFTEventType::NFTTransferEvent(
                    ref event_data,
                )) => {
                    accounts_to_credit.push((
                        event_data.recipient.to_string(),
                        event_data.asset_identifier.sugared(),
                        1,
                    ));
                    accounts_to_debit.push((
                        event_data.sender.to_string(),
                        event_data.asset_identifier.sugared(),
                        1,
                    ));
                }
                StacksTransactionEvent::NFTEvent(NFTEventType::NFTMintEvent(ref event_data)) => {
                    accounts_to_credit.push((
                        event_data.recipient.to_string(),
                        event_data.asset_identifier.sugared(),
                        1,
                    ));
                }
                StacksTransactionEvent::NFTEvent(NFTEventType::NFTBurnEvent(ref event_data)) => {
                    accounts_to_debit.push((
                        event_data.sender.to_string(),
                        event_data.asset_identifier.sugared(),
                        1,
                    ));
                }
                _ => {}
            };
            events.push(event);
        }
        (events, accounts_to_credit, accounts_to_debit)
    }

    pub fn save_genesis_accounts(&mut self, addresses: Vec<StandardPrincipalData>) {
        self.clarity_datastore.save_local_account(addresses);
    }

    pub fn mint_stx_balance(
        &mut self,
        recipient: PrincipalData,
        amount: u64,
    ) -> Result<String, String> {
        let final_balance = {
            let epoch = self.datastore.get_current_epoch();
            let mut global_context = self.get_global_context(epoch, false)?;

            global_context.begin();
            let mut cur_balance = global_context
                .database
                .get_stx_balance_snapshot(&recipient)
                .expect("failed to get balance snapshot");
            cur_balance
                .credit(amount as u128)
                .expect("failed to credit balance");
            let final_balance = cur_balance
                .get_available_balance()
                .expect("failed to get balance");
            cur_balance.save().expect("failed to save balance");
            global_context
                .database
                .increment_ustx_liquid_supply(amount as u128)
                .unwrap();
            global_context.commit().unwrap();
            final_balance
        };
        self.credit_token(recipient.to_string(), "STX".to_string(), amount.into());
        Ok(format!("→ {recipient}: {final_balance} µSTX"))
    }

    pub fn mint_ft_balance(
        &mut self,
        asset_identifier: &AssetIdentifier,
        recipient: &PrincipalData,
        amount: u128,
    ) -> Result<String, String> {
        let contract_identifier = &asset_identifier.contract_identifier;
        let token_name: &str = &asset_identifier.asset_name;
        let final_balance = {
            let epoch = self.datastore.get_current_epoch();
            let mut global_context = self.get_global_context(epoch, false)?;

            global_context.begin();

            let metadata = global_context
                .database
                .load_ft(contract_identifier, token_name)
                .map_err(|e| {
                    format!("failed to load_ft for {contract_identifier}.{token_name}: {e:?}")
                })?;

            let cur_balance = global_context
                .database
                .get_ft_balance(contract_identifier, token_name, recipient, Some(&metadata))
                .map_err(|e| format!("failed to get_ft_balance for {contract_identifier}.{token_name} {recipient}: {e:?}"))?;

            let final_balance = cur_balance.checked_add(amount).ok_or_else(|| {
                format!("balance overflow for {contract_identifier}.{token_name} {recipient}")
            })?;

            global_context.database.set_ft_balance(
                contract_identifier,
                token_name,
                recipient,
                final_balance,
            ).map_err(|e| format!("failed to set_ft_balance for {contract_identifier}.{token_name} {recipient}: {e:?}"))?;

            global_context
                .database
                .checked_increase_token_supply(contract_identifier, token_name, amount, &metadata)
                .map_err(|e| format!("failed to increase token supply for {contract_identifier}.{token_name}: {e:?}"))?;

            global_context
                .commit()
                .map_err(|e| format!("failed to commit ctx: {e:?}"))?;
            final_balance
        };
        self.credit_token(recipient.to_string(), asset_identifier.sugared(), amount);
        Ok(format!("→ {recipient}: {final_balance} {token_name}"))
    }

    pub fn set_tx_sender(&mut self, tx_sender: StandardPrincipalData) {
        self.tx_sender = tx_sender;
    }

    pub fn get_tx_sender(&self) -> StandardPrincipalData {
        self.tx_sender.clone()
    }

    pub fn set_current_epoch(&mut self, epoch: StacksEpochId) {
        self.datastore
            .set_current_epoch(&mut self.clarity_datastore, epoch);
    }

    pub fn advance_burn_chain_tip(&mut self, count: u32) -> u32 {
        let new_height = self
            .datastore
            .advance_burn_chain_tip(&mut self.clarity_datastore, count);
        self.set_tenure_height();
        new_height
    }

    pub fn advance_stacks_chain_tip(&mut self, count: u32) -> Result<u32, String> {
        let current_epoch = self.datastore.get_current_epoch();
        if current_epoch < StacksEpochId::Epoch30 {
            Err("only burn chain height can be advanced in epoch lower than 3.0".to_string())
        } else {
            Ok(self
                .datastore
                .advance_stacks_chain_tip(&mut self.clarity_datastore, count))
        }
    }

    pub fn set_tenure_height(&mut self) {
        let mut conn = ClarityDatabase::new(
            &mut self.clarity_datastore,
            &self.datastore,
            &self.datastore,
        );
        conn.begin();
        conn.put_data(
            "_stx-data::tenure_height",
            &self.datastore.get_current_tenure(),
        )
        .expect("failed set tenure height");
        conn.commit().expect("failed to commit");
    }

    pub fn get_block_height(&mut self) -> u32 {
        self.datastore.get_current_stacks_block_height()
    }

    pub fn get_burn_block_height(&mut self) -> u32 {
        self.datastore.get_current_burn_block_height()
    }

    pub(super) fn credit_token(&mut self, account: String, token: String, value: u128) {
        self.accounts.insert(account.clone());
        match self.tokens.entry(token) {
            Entry::Occupied(balances) => {
                balances
                    .into_mut()
                    .entry(account)
                    .and_modify(|e| *e += value)
                    .or_insert(value);
            }
            Entry::Vacant(v) => {
                let mut balances = BTreeMap::new();
                balances.insert(account, value);
                v.insert(balances);
            }
        };
    }

    pub(super) fn debit_token(&mut self, account: String, token: String, value: u128) {
        self.accounts.insert(account.clone());
        match self.tokens.entry(token) {
            Entry::Occupied(balances) => {
                balances
                    .into_mut()
                    .entry(account)
                    .and_modify(|e| *e -= value)
                    .or_insert(value);
            }
            Entry::Vacant(v) => {
                let mut balances = BTreeMap::new();
                balances.insert(account, value);
                v.insert(balances);
            }
        };
    }

    pub(super) fn set_stx_reporting_balance(&mut self, account: String, balance: u128) {
        self.accounts.insert(account.clone());
        self.tokens
            .entry("STX".into())
            .or_default()
            .insert(account, balance);
    }

    pub fn get_assets_maps(&self) -> BTreeMap<String, BTreeMap<String, u128>> {
        self.tokens.clone()
    }

    pub fn get_tokens(&self) -> Vec<String> {
        self.tokens.keys().cloned().collect()
    }

    pub fn get_accounts(&self) -> Vec<String> {
        self.accounts.iter().cloned().collect()
    }

    pub fn get_balance_for_account(&self, account: &str, token: &str) -> u128 {
        match self.tokens.get(token) {
            Some(balances) => match balances.get(account) {
                Some(value) => *value,
                _ => 0,
            },
            _ => 0,
        }
    }

    /// Whether `contract_id` is deployed.
    pub fn has_contract(
        &mut self,
        contract_id: &QualifiedContractIdentifier,
    ) -> Result<bool, String> {
        let mut conn = ClarityDatabase::new(
            &mut self.clarity_datastore,
            &self.datastore,
            &self.datastore,
        );
        conn.begin();
        let exists = conn.has_contract(contract_id);
        conn.roll_back()
            .map_err(|e| format!("failed to roll back contract lookup for {contract_id}: {e}"))?;
        Ok(exists)
    }

    /// Read the transaction nonce of `principal`.
    ///
    /// Stored in the `ClarityBackingStore`, so transaction rollback also rolls
    /// back its nonce. The mutable borrow is required because remote reads may
    /// populate the local cache.
    pub fn get_nonce(&mut self, principal: &PrincipalData) -> Result<u64, String> {
        let mut conn = ClarityDatabase::new(
            &mut self.clarity_datastore,
            &self.datastore,
            &self.datastore,
        );
        // Reads through the rollback wrapper require a nested context.
        conn.begin();
        let nonce = conn
            .get_account_nonce(principal)
            .map_err(|e| format!("failed to read nonce for {principal}: {e}"));
        // Discard rather than commit: a read must not leave anything behind.
        conn.roll_back()
            .map_err(|e| format!("failed to roll back nonce read for {principal}: {e}"))?;
        nonce
    }

    /// Increment `principal`'s nonce, returning an error on overflow.
    pub fn increment_nonce(&mut self, principal: &PrincipalData) -> Result<u64, String> {
        let mut conn = ClarityDatabase::new(
            &mut self.clarity_datastore,
            &self.datastore,
            &self.datastore,
        );
        conn.begin();
        let next = conn
            .get_account_nonce(principal)
            .map_err(|e| format!("failed to read nonce for {principal}: {e}"))?
            .checked_add(1)
            .ok_or_else(|| format!("nonce overflow for {principal}"))?;
        conn.set_account_nonce(principal, next)
            .map_err(|e| format!("failed to set nonce for {principal}: {e}"))?;
        conn.commit()
            .map_err(|e| format!("failed to commit nonce for {principal}: {e}"))?;
        Ok(next)
    }

    /// Set a nonce directly so tests can exercise overflow handling.
    #[cfg(test)]
    pub(crate) fn force_nonce(&mut self, principal: &PrincipalData, nonce: u64) {
        let mut conn = ClarityDatabase::new(
            &mut self.clarity_datastore,
            &self.datastore,
            &self.datastore,
        );
        conn.begin();
        conn.set_account_nonce(principal, nonce).unwrap();
        conn.commit().unwrap();
    }
}

#[cfg(test)]
mod tests {
    use clarinet_defaults::DEFAULT_EPOCH;
    use clarity::types::chainstate::StacksAddress;
    use clarity::types::Address;
    use clarity::util::hash::hex_bytes;
    use clarity::vm::{self, ClarityName, ClarityVersion, ContractName};
    use clarity_types::types::TupleData;
    use indoc::{formatdoc, indoc};

    use super::*;
    use crate::analysis::Settings as AnalysisSettings;
    use crate::repl::settings::RemoteDataSettings;
    use crate::test_fixtures::clarity_contract::ClarityContractBuilder;

    #[track_caller]
    fn get_interpreter(settings: Option<Settings>) -> ClarityInterpreter {
        ClarityInterpreter::new(
            StandardPrincipalData::transient(),
            settings.unwrap_or_default(),
            None,
        )
    }

    #[test]
    fn shared_frame_separates_payload_rollback_from_outer_settlement() {
        use std::cell::RefCell;
        use std::rc::Rc;

        use clarity::vm::hooks::ExecutionOutcome;

        struct Hook(Rc<RefCell<Vec<&'static str>>>);
        impl EvalHook for Hook {
            fn will_begin_execution(&mut self) {
                self.0.borrow_mut().push("begin");
            }
            fn did_finish_execution(&mut self, outcome: ExecutionOutcome) {
                self.0.borrow_mut().push(match outcome {
                    ExecutionOutcome::Success => "success",
                    ExecutionOutcome::Failure => "failure",
                });
            }
        }
        #[derive(Clone, Copy, PartialEq)]
        enum Payload {
            Succeeds,
            AbortedByCallback,
            Fails,
        }
        use Payload::*;

        // Successful, callback-aborted, and failed payloads can all be inside
        // an accepted or rejected outer transaction.
        for payload in [Succeeds, AbortedByCallback, Fails] {
            for inclusion in [BlockInclusion::Rejected, BlockInclusion::Included] {
                let included = inclusion.is_included();
                let mut interpreter = get_interpreter(None);
                let origin: PrincipalData = StandardPrincipalData::transient().into();
                let payload_account =
                    PrincipalData::parse("ST000000000000000000002AMW42H").unwrap();
                let log = Rc::new(RefCell::new(vec![]));
                let mut hook = Hook(log.clone());
                let mut connection = interpreter
                    .get_transaction_connection(DEFAULT_EPOCH, false, vec![&mut hook])
                    .unwrap();
                connection.begin();
                connection.db().set_account_nonce(&origin, 7).unwrap();
                let result: Result<_, VmExecutionError> = connection.with_abort_callback(
                    |env| {
                        env.execute_in_env(origin.clone(), None, None, |state, _| {
                            state
                                .global_context
                                .database
                                .set_account_nonce(&payload_account, 9)?;
                            if payload == Fails {
                                return Err(
                                    VmInternalError::Expect("payload failure".into()).into()
                                );
                            }
                            Ok(())
                        })
                    },
                    |_, _| {
                        log.borrow_mut().push("callback");
                        (payload == AbortedByCallback).then(|| "abort payload".into())
                    },
                );
                assert_eq!(result.is_err(), payload == Fails);
                // Panics unless the tracker is recovered on every outcome.
                connection.cost_tracker();
                assert_eq!(
                    connection.db().get_account_nonce(&payload_account).unwrap(),
                    if payload == Succeeds { 9 } else { 0 }
                );
                connection
                    .settle(&NonceCharge::Sender(origin.clone()), inclusion)
                    .unwrap();
                drop(connection);
                assert_eq!(
                    interpreter.get_nonce(&origin).unwrap(),
                    if included { 8 } else { 0 }
                );
                assert_eq!(
                    interpreter.get_nonce(&payload_account).unwrap(),
                    if included && payload == Succeeds {
                        9
                    } else {
                        0
                    }
                );
                assert_eq!(
                    *log.borrow(),
                    if payload == Fails {
                        vec!["begin", "failure"]
                    } else {
                        vec!["begin", "success", "callback"]
                    }
                );
            }
        }
    }

    #[test]
    fn deployment_uses_node_result_and_stores_contracts_without_functions() {
        let mut interpreter = get_interpreter(None);
        let sender: PrincipalData = interpreter.get_tx_sender().into();
        let terms = TransactionTerms {
            charge: NonceCharge::Sender(sender.clone()),
            post_conditions: PostConditionCheck::Unchecked,
        };
        let contract = ClarityContractBuilder::default()
            .code_source(
                "(define-data-var answer uint u42) (define-constant payload 0x1234) u123".into(),
            )
            .build();
        let id = contract.expect_resolved_contract_identifier(Some(&interpreter.get_tx_sender()));
        let result = interpreter
            .run_with_terms(&contract, None, false, None, &terms)
            .unwrap();
        let EvaluationResult::Contract(deployment) = result.execution_result.result else {
            panic!()
        };
        assert_eq!(deployment.result, Some(Value::okay_true()));
        assert_eq!(interpreter.get_nonce(&sender).unwrap(), 1);
        let mut context = interpreter
            .get_global_context(contract.epoch.resolve(), false)
            .unwrap();
        context.begin();
        assert!(context.database.has_contract(&id));
        assert!(context.database.get_contract(&id).unwrap().data_size > 0);
        context.roll_back().unwrap();
        drop(context);
        // A bare snippet still exposes its evaluated value and consumes no nonce.
        let snippet = ClarityContractBuilder::default()
            .code_source("u123".into())
            .build();
        let result = interpreter.run(&snippet, None, false, None).unwrap();
        let EvaluationResult::Snippet(value) = result.execution_result.result else {
            panic!()
        };
        assert_eq!(value.result, Value::UInt(123));
        assert_eq!(interpreter.get_nonce(&sender).unwrap(), 1);
    }

    #[test]
    fn transfer_completion_hooks_observe_rejection_and_settlement() {
        #[derive(Default)]
        struct Hook(Vec<bool>);
        impl EvalHook for Hook {
            fn did_complete(&mut self, result: Result<&mut ExecutionResult, String>) {
                self.0.push(result.is_ok());
            }
        }
        for nonce in [0, u64::MAX] {
            for amount in [1, 101] {
                let mut interpreter = get_interpreter(None);
                let sender: PrincipalData = interpreter.get_tx_sender().into();
                let recipient = PrincipalData::parse("ST000000000000000000002AMW42H").unwrap();
                interpreter.mint_stx_balance(sender.clone(), 100).unwrap();
                interpreter.force_nonce(&sender, nonce);
                let mut hook = Hook::default();
                let result = interpreter.stx_transfer(amount, recipient.clone(), vec![&mut hook]);
                let transferred = nonce == 0 && amount == 1;
                assert_eq!(hook.0, vec![transferred]);
                if transferred {
                    let execution = result.unwrap();
                    let EvaluationResult::Snippet(snippet) = execution.result else {
                        panic!()
                    };
                    assert_eq!(snippet.result, Value::okay_true());
                    assert_eq!(execution.events.len(), 1);
                } else {
                    assert_eq!(result.unwrap_err().inclusion, BlockInclusion::Rejected);
                }
                assert_eq!(
                    interpreter.get_nonce(&sender).unwrap(),
                    if transferred { 1 } else { nonce }
                );
                assert_eq!(
                    interpreter.get_balance_for_account(&sender.to_string(), "STX"),
                    if transferred { 99 } else { 100 }
                );
                assert_eq!(
                    interpreter.get_balance_for_account(&recipient.to_string(), "STX"),
                    u128::from(transferred)
                );
            }
        }
    }

    #[test]
    fn framed_deployment_hooks_distinguish_execution_from_commit() {
        use clarity::vm::hooks::ExecutionOutcome;
        use stacks_codec::transaction::TransactionPostConditionMode;
        struct Hook(Vec<&'static str>);
        impl EvalHook for Hook {
            fn will_begin_execution(&mut self) {
                self.0.push("begin");
            }
            fn did_finish_execution(&mut self, result: ExecutionOutcome) {
                self.0.push(match result {
                    ExecutionOutcome::Success => "executed",
                    ExecutionOutcome::Failure => "execution failed",
                });
            }
            fn did_complete(&mut self, result: Result<&mut ExecutionResult, String>) {
                self.0.push(if result.is_ok() {
                    "committed"
                } else {
                    "not committed"
                });
            }
        }
        #[derive(Clone, Copy, PartialEq)]
        enum Deployment {
            Commits,
            AbortedByPostCondition,
            Fails,
        }
        use Deployment::*;

        for deployment in [Commits, AbortedByPostCondition, Fails] {
            let mut interpreter = get_interpreter(None);
            let sender: PrincipalData = interpreter.get_tx_sender().into();
            interpreter.mint_stx_balance(sender.clone(), 100).unwrap();
            let source = if deployment == Fails {
                "(/ u1 u0)"
            } else {
                "(stx-transfer? u1 tx-sender 'ST000000000000000000002AMW42H)"
            };
            let contract = ClarityContractBuilder::default()
                .code_source(source.into())
                .build();
            let terms = TransactionTerms {
                charge: NonceCharge::Sender(sender.clone()),
                post_conditions: if deployment == AbortedByPostCondition {
                    PostConditionCheck::Checked {
                        conditions: vec![],
                        mode: TransactionPostConditionMode::Deny,
                        origin: sender.clone(),
                    }
                } else {
                    PostConditionCheck::Unchecked
                },
            };
            let mut hook = Hook(vec![]);
            let result =
                interpreter.run_with_terms(&contract, None, false, Some(vec![&mut hook]), &terms);
            assert_eq!(result.is_ok(), deployment == Commits);
            assert_eq!(interpreter.get_nonce(&sender).unwrap(), 1);
            assert_eq!(
                interpreter.get_balance_for_account(&sender.to_string(), "STX"),
                if deployment == Commits { 99 } else { 100 }
            );
            assert_eq!(
                hook.0,
                match deployment {
                    Commits => vec!["begin", "executed", "committed"],
                    AbortedByPostCondition => vec!["begin", "executed", "not committed"],
                    Fails => vec!["begin", "execution failed", "not committed"],
                }
            );
        }
    }

    #[test]
    fn shared_connection_keeps_attempted_output_and_events_in_typed_aborts() {
        for deploy in [false, true] {
            let mut interpreter = get_interpreter(None);
            let sender: PrincipalData = interpreter.get_tx_sender().into();
            interpreter.mint_stx_balance(sender.clone(), 100).unwrap();
            let source = "(define-public (send) (begin
                (try! (stx-transfer? u10 tx-sender 'ST000000000000000000002AMW42H))
                (ok u7)))";
            let contract = ClarityContractBuilder::default()
                .code_source(source.into())
                .build();
            let id =
                contract.expect_resolved_contract_identifier(Some(&interpreter.get_tx_sender()));
            deploy_contract(&mut interpreter, &contract).unwrap();
            let attempted = ClarityContractBuilder::default()
                .name("aborted")
                .code_source("(stx-transfer? u10 tx-sender 'ST000000000000000000002AMW42H)".into())
                .build();
            let attempted_id =
                attempted.expect_resolved_contract_identifier(Some(&interpreter.get_tx_sender()));
            let (ast, _, _) = interpreter.build_ast(&attempted);
            let mut connection = interpreter
                .get_transaction_connection(contract.epoch.resolve(), false, vec![])
                .unwrap();
            connection.begin();
            let error = if deploy {
                connection
                    .initialize_smart_contract(
                        &attempted_id,
                        attempted.clarity_version,
                        &ast,
                        attempted.expect_in_memory_code_source(),
                        None,
                        |_, _| Some("abort".into()),
                        &ResourceBudget::unlimited(),
                    )
                    .unwrap_err()
            } else {
                connection
                    .run_contract_call(
                        sender.clone(),
                        None,
                        id,
                        "send",
                        vec![],
                        |_, _| Some("abort".into()),
                        &ResourceBudget::unlimited(),
                    )
                    .unwrap_err()
            };
            let ClarityError::AbortedByCallback {
                output,
                assets_modified,
                tx_events,
                reason,
            } = &error
            else {
                panic!("{error:?}")
            };
            assert_eq!(
                output.as_deref().cloned(),
                if deploy {
                    None
                } else {
                    Some(Value::okay(Value::UInt(7)).unwrap())
                }
            );
            assert_ne!(assets_modified.as_ref(), &AssetMap::new());
            assert_eq!(tx_events.len(), 1);
            assert_eq!(reason, "abort");
            assert!(!connection.db().has_contract(&attempted_id));
            let inclusion = BlockInclusion::from_runtime_error(error, contract.epoch.resolve());
            assert_eq!(inclusion, BlockInclusion::Included);
            connection
                .settle(&NonceCharge::Sender(sender.clone()), inclusion)
                .unwrap();
            drop(connection);
            assert_eq!(interpreter.get_nonce(&sender).unwrap(), 1);
            // The typed abort describes the attempt, while the database kept its balance.
            let mut context = interpreter
                .get_global_context(contract.epoch.resolve(), false)
                .unwrap();
            context.begin();
            assert_eq!(
                context
                    .database
                    .get_stx_balance_snapshot(&sender)
                    .unwrap()
                    .get_available_balance()
                    .unwrap(),
                100
            );
            context.roll_back().unwrap();
        }
    }

    /// `mint_ft_balance` takes the full `u128` range, so a second mint can
    /// exceed what the balance can hold. It must fail without writing.
    #[test]
    fn minting_ft_past_u128_leaves_the_balance_untouched() {
        let mut interpreter = get_interpreter(None);
        let recipient = PrincipalData::Standard(StandardPrincipalData::transient());
        let token_name = "ctb";

        let contract = ClarityContractBuilder::default()
            .code_source(format!("(define-fungible-token {token_name})"))
            .build();
        deploy_contract(&mut interpreter, &contract).expect("the fixture deploys");
        let asset_identifier = AssetIdentifier {
            contract_identifier: contract
                .expect_resolved_contract_identifier(Some(&interpreter.get_tx_sender())),
            asset_name: ClarityName::try_from(token_name).unwrap(),
        };

        interpreter
            .mint_ft_balance(&asset_identifier, &recipient, u128::MAX)
            .expect("the first mint fits");

        let error = interpreter
            .mint_ft_balance(&asset_identifier, &recipient, 1)
            .expect_err("the second mint overflows");
        assert!(error.contains("balance overflow"), "{error}");

        // Neither the datastore nor the tracked asset map moved.
        assert_eq!(
            interpreter
                .get_balance_for_account(&recipient.to_string(), &asset_identifier.sugared()),
            u128::MAX
        );
        let mut global_context = interpreter
            .get_global_context(DEFAULT_EPOCH, false)
            .unwrap();
        global_context.begin();
        let metadata = global_context
            .database
            .load_ft(&asset_identifier.contract_identifier, token_name)
            .unwrap();
        let balance = global_context
            .database
            .get_ft_balance(
                &asset_identifier.contract_identifier,
                token_name,
                &recipient,
                Some(&metadata),
            )
            .unwrap();
        assert_eq!(balance, u128::MAX);
    }

    /// `credit` consolidates locked STX against the v2/v3/v4 unlock heights,
    /// and those are gated on the epoch the mint runs at. Pinning a fixed
    /// epoch would apply the wrong unlock rules to a session below it.
    #[test]
    fn minting_stx_runs_at_the_session_epoch() {
        use clarity::vm::database::ClarityBackingStore;

        let mut interpreter = get_interpreter(None);
        let epoch = StacksEpochId::Epoch25;
        assert_ne!(epoch, DEFAULT_EPOCH, "epoch must differ to be meaningful");
        interpreter
            .datastore
            .set_current_epoch(&mut interpreter.clarity_datastore, epoch);

        let recipient = PrincipalData::Standard(StandardPrincipalData::transient());
        interpreter.mint_stx_balance(recipient, 1_000).unwrap();

        assert_eq!(
            interpreter
                .clarity_datastore
                .get_data("vm-epoch::epoch-version"),
            Ok(Some(format!("{:08x}", epoch as u32)))
        );
    }

    #[test]
    fn post_condition_abort_uses_the_mainnet_error_shape() {
        let output = Value::UInt(7);
        let error = post_condition_abort(
            Some(output.clone()),
            AssetMap::new(),
            vec![],
            "condition failed".into(),
        );

        match &error {
            ClarityError::AbortedByCallback {
                output: actual_output,
                assets_modified,
                tx_events,
                reason,
            } => {
                assert_eq!(actual_output.as_deref(), Some(&output));
                assert_eq!(assets_modified.as_ref(), &AssetMap::new());
                assert!(tx_events.is_empty());
                assert_eq!(reason, "condition failed");
            }
            other => panic!("expected AbortedByCallback, got {other:?}"),
        }
        assert_eq!(
            BlockInclusion::from_runtime_error(error, StacksEpochId::Epoch33),
            BlockInclusion::Included
        );
    }

    #[track_caller]
    fn deploy_contract(
        interpreter: &mut ClarityInterpreter,
        contract: &ClarityContract,
    ) -> Result<ExecutionResult, ExecutionError> {
        let source = contract.expect_in_memory_code_source();
        let (ast, ..) = interpreter.build_ast(contract);
        let (annotations, _) = interpreter.collect_annotations(source);

        let (analysis, _) = interpreter
            .run_analysis(contract, &ast, &annotations)
            .unwrap();

        let result = interpreter.execute(contract, &ast, analysis, false, None);
        assert!(result.is_ok());
        result
    }

    // Generic over the error so it serves both `execute` (`ExecutionError`)
    // and `call_contract_fn` (`ContractCallFailure`).
    #[track_caller]
    fn get_evaluation_result<E: std::fmt::Debug>(result: Result<ExecutionResult, E>) -> Value {
        let result = result.expect("execution should succeed");
        match result.result {
            EvaluationResult::Contract(_) => unreachable!(),
            EvaluationResult::Snippet(res) => res.result,
        }
    }

    #[track_caller]
    fn assert_execution_result_value<E: std::fmt::Debug>(
        result: Result<ExecutionResult, E>,
        expected_value: Value,
    ) {
        let result = get_evaluation_result(result);
        assert_eq!(result, expected_value);
    }

    #[track_caller]
    fn run_snippet(
        interpreter: &mut ClarityInterpreter,
        snippet: &str,
        clarity_version: ClarityVersion,
    ) -> Value {
        let contract = ClarityContractBuilder::new()
            .code_source(snippet.to_string())
            .epoch(interpreter.datastore.get_current_epoch())
            .clarity_version(clarity_version)
            .build();
        let deploy_result = deploy_contract(interpreter, &contract);
        assert!(deploy_result.is_ok());
        get_evaluation_result(deploy_result)
    }

    #[test]
    fn test_get_tx_sender() {
        let mut interpreter = get_interpreter(None);
        let tx_sender = StandardPrincipalData::transient();
        interpreter.set_tx_sender(tx_sender.clone());
        assert_eq!(interpreter.get_tx_sender(), tx_sender);
    }

    #[test]
    fn test_set_tx_sender() {
        let mut interpreter = get_interpreter(None);

        let addr = StacksAddress::from_string("ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5").unwrap();
        let tx_sender = StandardPrincipalData::from(addr);
        interpreter.set_tx_sender(tx_sender.clone());
        assert_eq!(interpreter.get_tx_sender(), tx_sender);
    }

    #[test]
    fn test_get_block_time() {
        let mut interpreter = get_interpreter(None);
        let bt = interpreter.get_block_time();
        assert_ne!(bt, 0); // TODO placeholder
    }

    #[test]
    fn test_get_block_height() {
        let mut interpreter = get_interpreter(None);
        assert_eq!(interpreter.get_block_height(), 0);
    }

    #[test]
    fn test_advance_stacks_chain_tip_pre_epoch_3() {
        let mut interpreter = get_interpreter(None);
        interpreter.set_current_epoch(StacksEpochId::Epoch2_05);
        let count = 5;
        let initial_block_height = interpreter.get_burn_block_height();
        assert_ne!(interpreter.advance_stacks_chain_tip(count), Ok(count));
        assert_eq!(interpreter.get_burn_block_height(), initial_block_height);
        assert_eq!(interpreter.get_block_height(), initial_block_height);
    }

    #[test]
    fn test_advance_stacks_chain_tip() {
        let wasm_settings = Settings {
            analysis: AnalysisSettings::default(),
            remote_data: RemoteDataSettings::default(),
            show_timings: false,
            ..Default::default()
        };
        let mut interpreter = get_interpreter(Some(wasm_settings));
        interpreter.set_current_epoch(StacksEpochId::Epoch30);
        interpreter.advance_burn_chain_tip(1);
        let count = 5;
        let initial_block_height = interpreter.get_block_height();

        let result = interpreter.advance_stacks_chain_tip(count);
        assert_eq!(result, Ok(initial_block_height + count));

        assert_eq!(interpreter.get_burn_block_height(), initial_block_height);
        assert_eq!(interpreter.get_block_height(), initial_block_height + count);
    }

    #[test]
    fn test_advance_chain_tip_pre_epoch3() {
        let mut interpreter = get_interpreter(None);
        interpreter.set_current_epoch(StacksEpochId::Epoch2_05);
        let count = 5;
        let initial_block_height = interpreter.get_block_height();
        interpreter.advance_burn_chain_tip(count);
        assert_eq!(interpreter.get_block_height(), initial_block_height + count);
        assert_eq!(
            interpreter.get_burn_block_height(),
            initial_block_height + count
        );
    }

    #[test]
    fn test_advance_chain_tip() {
        let mut interpreter = get_interpreter(None);
        interpreter.set_current_epoch(StacksEpochId::Epoch30);
        let count = 5;
        let initial_block_height = interpreter.get_block_height();
        interpreter.advance_burn_chain_tip(count);
        assert_eq!(interpreter.get_block_height(), initial_block_height + count);
        assert_eq!(
            interpreter.get_burn_block_height(),
            initial_block_height + count
        );
    }

    #[test]
    fn test_get_assets_maps() {
        let mut interpreter = get_interpreter(None);
        let addr = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let amount = 1000;
        interpreter.credit_token(addr.into(), "STX".into(), amount);

        let assets = interpreter.get_assets_maps();
        assert!(assets.contains_key("STX"));

        let stx = assets.get("STX").unwrap();
        assert!(stx.contains_key(addr));

        let balance = stx.get(addr).unwrap();
        assert_eq!(balance, &amount)
    }

    #[test]
    fn test_get_tokens() {
        let mut interpreter = get_interpreter(None);
        let addr = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        interpreter.credit_token(addr.into(), "STX".into(), 1000);

        let tokens = interpreter.get_tokens();
        assert_eq!(tokens, ["STX"]);
    }

    #[test]
    fn test_get_accounts() {
        let mut interpreter = get_interpreter(None);
        let addr = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        interpreter.credit_token(addr.into(), "STX".into(), 1000);

        let accounts = interpreter.get_accounts();
        assert_eq!(accounts, ["ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5"]);
    }

    #[test]
    fn test_get_balance_for_account() {
        let mut interpreter = get_interpreter(None);

        let addr = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let amount = 1000;
        interpreter.credit_token(addr.into(), "STX".into(), amount);

        let balance = interpreter.get_balance_for_account(addr, "STX");
        assert_eq!(balance, amount);
    }

    #[track_caller]
    fn principal(addr: &str) -> PrincipalData {
        PrincipalData::parse_standard_principal(addr)
            .expect("valid principal")
            .into()
    }

    #[test]
    fn contract_call_errors_are_classified_by_type_not_message() {
        use clarity::vm::errors::RuntimeError;

        let contract_id = QualifiedContractIdentifier::transient();

        // An unrelated failure whose text merely mentions `UndefinedFunction`
        // must not be reported as a missing function.
        let misleading =
            VmExecutionError::Runtime(RuntimeError::Arithmetic("UndefinedFunction".into()), None);
        assert!(matches!(
            ContractCallError::from_vm_error(&misleading, &contract_id, "UndefinedFunction".into()),
            ContractCallError::Uncategorized(_)
        ));

        // A genuinely undefined function is still classified as one.
        let undefined =
            VmExecutionError::RuntimeCheck(RuntimeCheckErrorKind::UndefinedFunction("no".into()));
        let error = ContractCallError::from_vm_error(&undefined, &contract_id, "message".into());
        assert!(matches!(error, ContractCallError::NoSuchFunction { .. }));
        assert_eq!(
            error.to_string(),
            format!("Function 'no' does not exist on contract '{contract_id}'")
        );

        // An existing function that is not public is reported as such, naming
        // the contract upstream looked it up on.
        let private = VmExecutionError::RuntimeCheck(RuntimeCheckErrorKind::NoSuchPublicFunction(
            "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.other".into(),
            "hidden".into(),
        ));
        assert_eq!(
            ContractCallError::from_vm_error(&private, &contract_id, "message".into()).to_string(),
            "Function 'hidden' on contract 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.other' is not public"
        );

        // As is the internal-expectation route simnet takes to a contract that
        // does not exist.
        let missing_contract = VmExecutionError::Internal(VmInternalError::Expect(
            "Failed to read non-consensus contract metadata, even though contract exists in MARF."
                .into(),
        ));
        assert_eq!(
            ContractCallError::from_vm_error(&missing_contract, &contract_id, "message".into())
                .to_string(),
            format!("Contract '{contract_id}' does not exist")
        );
    }

    #[test]
    fn failure_receipts_report_results_like_stacks_node() {
        let aborted = |output: Option<Value>| ClarityError::AbortedByCallback {
            output: output.map(Box::new),
            assets_modified: Box::default(),
            tx_events: vec![],
            reason: "aborted".into(),
        };

        let call = FailureReceipt::from_runtime_error(&aborted(Some(Value::UInt(1))), None);
        assert_eq!(call.kind, FailureKind::PostCondition);
        assert_eq!(call.result, Value::UInt(1));

        // Upstream reports no output only for contract initialization.
        let deployment = FailureReceipt::from_runtime_error(&aborted(None), None);
        assert_eq!(deployment.result, Value::okay_true());

        let runtime = FailureReceipt::from_runtime_error(
            &ClarityError::Interpreter(VmExecutionError::RuntimeCheck(
                RuntimeCheckErrorKind::UndefinedFunction("missing".into()),
            )),
            None,
        );
        assert_eq!(runtime.kind, FailureKind::Runtime);
        assert_eq!(runtime.result, Value::err_none());

        let analysis = FailureReceipt::analysis(None);
        assert_eq!(analysis.kind, FailureKind::Analysis);
        assert_eq!(analysis.result, Value::err_none());
    }

    #[test]
    fn block_inclusion_delegates_to_clarity() {
        // Cover both classifier outcomes; end-to-end tests cannot easily
        // provoke rejected cost/resource failures from contract source.
        use clarity::vm::analysis::errors::{StaticCheckError, StaticCheckErrorKind};
        use clarity::vm::errors::{RuntimeError, VmExecutionError};

        let epoch = StacksEpochId::latest();

        // Included: an ordinary runtime failure is mined, and pays for itself.
        assert!(BlockInclusion::from_runtime_error(
            ClarityError::Interpreter(VmExecutionError::Runtime(
                RuntimeError::ArithmeticOverflow,
                None
            )),
            epoch,
        )
        .is_included());

        // Rejected: a cost overrun would invalidate the block, so the
        // transaction never lands and consumes nothing.
        assert!(!BlockInclusion::from_runtime_error(
            ClarityError::CostError(ExecutionCost::ZERO, ExecutionCost::max_value()),
            epoch,
        )
        .is_included());

        // Included: an ordinary type error is mined as a failed deploy.
        assert!(BlockInclusion::from_analysis_error(
            ClarityError::StaticCheck(Box::new(StaticCheckError::new(
                StaticCheckErrorKind::UnknownFunction("no-such-fn".into())
            ))),
            epoch,
        )
        .is_included());

        // Rejected: analysis that exhausts its resource budget is not mineable.
        assert!(!BlockInclusion::from_analysis_error(
            ClarityError::AnalysisResourceBudgetExceeded("too slow".into()),
            epoch,
        )
        .is_included());
    }

    #[test]
    fn test_nonce_starts_at_zero() {
        let mut interpreter = get_interpreter(None);
        let addr = principal("ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5");

        assert_eq!(interpreter.get_nonce(&addr).unwrap(), 0);
    }

    #[test]
    fn test_increment_nonce() {
        let mut interpreter = get_interpreter(None);
        let addr = principal("ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5");

        assert_eq!(interpreter.increment_nonce(&addr).unwrap(), 1);
        assert_eq!(interpreter.get_nonce(&addr).unwrap(), 1);

        assert_eq!(interpreter.increment_nonce(&addr).unwrap(), 2);
        assert_eq!(interpreter.get_nonce(&addr).unwrap(), 2);
    }

    #[test]
    fn a_nonce_at_the_maximum_fails_instead_of_repeating_itself() {
        let mut interpreter = get_interpreter(None);
        let addr = principal("ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5");

        interpreter.force_nonce(&addr, u64::MAX - 1);

        assert_eq!(interpreter.increment_nonce(&addr).unwrap(), u64::MAX);

        // Saturating here would report success and hand the same nonce to
        // every later transaction.
        let err = interpreter
            .increment_nonce(&addr)
            .expect_err("a nonce past u64::MAX has nowhere to go");
        assert!(err.contains("overflow"), "got: {err}");
        assert_eq!(interpreter.get_nonce(&addr).unwrap(), u64::MAX);
    }

    #[test]
    fn test_nonces_are_tracked_per_principal() {
        let mut interpreter = get_interpreter(None);
        let addr_1 = principal("ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5");
        let addr_2 = principal("ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG");

        interpreter.increment_nonce(&addr_1).unwrap();
        interpreter.increment_nonce(&addr_1).unwrap();

        assert_eq!(interpreter.get_nonce(&addr_1).unwrap(), 2);
        assert_eq!(interpreter.get_nonce(&addr_2).unwrap(), 0);
    }

    #[test]
    fn test_reading_a_nonce_does_not_bump_it() {
        let mut interpreter = get_interpreter(None);
        let addr = principal("ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5");

        interpreter.increment_nonce(&addr).unwrap();
        for _ in 0..3 {
            assert_eq!(interpreter.get_nonce(&addr).unwrap(), 1);
        }
    }

    #[test]
    fn test_credit_any_token() {
        let mut interpreter = get_interpreter(None);

        let addr = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let amount = 1000;
        interpreter.credit_token(addr.into(), "MIA".into(), amount);

        let balance = interpreter.get_balance_for_account(addr, "MIA");
        assert_eq!(balance, amount);
    }

    #[test]
    fn test_mint_stx_balance() {
        let mut interpreter = get_interpreter(None);
        let recipient = PrincipalData::Standard(StandardPrincipalData::transient());
        let amount = 1000;

        let result = interpreter.mint_stx_balance(recipient.clone(), amount);
        assert!(result.is_ok());

        let balance = interpreter.get_balance_for_account(&recipient.to_string(), "STX");
        assert_eq!(balance, amount.into());
    }

    #[test]
    fn test_mint_ft_balance() {
        let mut interpreter = get_interpreter(None);
        let recipient = PrincipalData::Standard(StandardPrincipalData::transient());
        let token_name = "ctb";
        let src = formatdoc!(
            r#"
            (define-fungible-token {token_name})
            (define-private (test-mint)
                (ft-mint? ctb u100 tx-sender))
            (define-private (test-burn)
                (ft-burn? ctb u10 tx-sender))
            (define-private (test-transfer)
                (ft-transfer? ctb u10 tx-sender current-contract))
            (define-private (test-burn-1000)
                (ft-burn? ctb u1000 tx-sender))
            (define-private (test-transfer-1000)
                (ft-transfer? ctb u1000 tx-sender current-contract))
            (test-mint)
            (test-burn)
            (test-transfer)
            (test-burn-1000)
            (test-transfer-1000)"#
        );

        let contract = ClarityContractBuilder::default().code_source(src).build();
        let deploy_result = deploy_contract(&mut interpreter, &contract);
        assert!(deploy_result.is_ok());
        let ExecutionResult {
            diagnostics,
            events,
            result,
            ..
        } = deploy_result.unwrap();
        assert!(diagnostics.is_empty());
        assert_eq!(events.len(), 3);
        assert!(matches!(
            events[0],
            StacksTransactionEvent::FTEvent(FTEventType::FTMintEvent(_))
        ));
        assert!(matches!(
            events[1],
            StacksTransactionEvent::FTEvent(FTEventType::FTBurnEvent(_))
        ));
        assert!(matches!(
            events[2],
            StacksTransactionEvent::FTEvent(FTEventType::FTTransferEvent(_))
        ));

        let contract_identifier_string =
            if let EvaluationResult::Contract(contract_evaluation_result) = result {
                contract_evaluation_result.contract.contract_identifier
            } else {
                panic!("didn't get EvaluationResult::Contract");
            };

        let contract_identifier =
            QualifiedContractIdentifier::parse(&contract_identifier_string).unwrap();
        let asset_identifier = AssetIdentifier {
            contract_identifier: contract_identifier.clone(),
            asset_name: ClarityName::try_from(token_name).unwrap(),
        };

        let amount = 1000;

        let result = interpreter.mint_ft_balance(&asset_identifier, &recipient, amount);
        assert!(result.is_ok());

        // in the contract we minted 100, burned 10, then transferred 10 to as-contract
        // in the interpreter we minted 1000
        // this should leave 1080 for recipient
        let balance = interpreter
            .get_balance_for_account(&recipient.to_string(), &asset_identifier.sugared());
        assert_eq!(balance, 1080);

        let mut global_context = interpreter
            .get_global_context(DEFAULT_EPOCH, false)
            .unwrap();

        global_context.begin();

        let supply = global_context
            .database
            .get_ft_supply(&contract_identifier, token_name)
            .expect("failed to get ft supply");

        // in the contract we minted 100 and burned 10
        // in the interpreter we minted 1000
        // this should leave 1090 total supply
        assert_eq!(supply, 1090);

        // if we used the correct token names everywhere the interpreter and db
        // balances should match
        let db_balance = global_context
            .database
            .get_ft_balance(&contract_identifier, token_name, &recipient, None)
            .expect("failed to get ft balance");

        assert_eq!(balance, db_balance);

        global_context.commit().unwrap();
    }

    #[test]
    fn test_run_valid_contract() {
        let mut interpreter = get_interpreter(None);
        let contract = ClarityContract::fixture();
        let result = interpreter.run(&contract, None, false, None);
        assert!(result.is_ok());
        assert!(result.unwrap().diagnostics.is_empty());
    }

    #[test]
    fn test_run_invalid_contract() {
        let mut interpreter = get_interpreter(None);

        let snippet = "(define-public (add) (ok (+ u1 1)))";
        //                                            ^ should be uint
        let contract = ClarityContractBuilder::default()
            .code_source(snippet.into())
            .build();
        let result = interpreter.run(&contract, None, false, None);
        assert!(result.is_err());
        let diagnostics = result.unwrap_err().diagnostics;
        assert_eq!(diagnostics.len(), 1);
    }

    #[test]
    fn test_run_runtime_error() {
        let mut interpreter = get_interpreter(None);

        let snippet = "(/ u1 u0)";
        let contract = ClarityContractBuilder::default()
            .code_source(snippet.into())
            .build();
        let result = interpreter.run(&contract, None, false, None);
        assert!(result.is_err());

        let diagnostics = result.unwrap_err().diagnostics;
        assert_eq!(diagnostics.len(), 1);

        let message = bounded_format!("Runtime Error: Runtime error while interpreting {}.{}: Runtime(DivisionByZero, Some([FunctionIdentifier {{ identifier: \"_native_:native_div\" }}]))", StandardPrincipalData::transient(), contract.name);
        assert_eq!(
            diagnostics[0],
            LintDiagnostic::from(Diagnostic {
                level: vm::diagnostic::Level::Error,
                message,
                spans: vec![],
                suggestion: None
            })
        );
    }

    #[test]
    fn test_build_ast() {
        let interpreter = get_interpreter(None);
        let contract = ClarityContract::fixture();
        let (_ast, diagnostics, success) = interpreter.build_ast(&contract);
        assert!(success);
        assert!(diagnostics.is_empty());
    }

    #[test]
    fn test_execute() {
        let mut interpreter = get_interpreter(None);

        let contract = ClarityContract::fixture();
        let result = deploy_contract(&mut interpreter, &contract);

        let ExecutionResult {
            diagnostics,
            events,
            ..
        } = result.unwrap();
        assert!(diagnostics.is_empty());
        assert!(events.is_empty());
    }

    #[test]
    fn test_call_contract_fn() {
        let mut interpreter = get_interpreter(None);

        let contract = ClarityContract::fixture();
        let source = contract.expect_in_memory_code_source();
        let (ast, ..) = interpreter.build_ast(&contract);
        let (annotations, _) = interpreter.collect_annotations(source);

        let (analysis, _) = interpreter
            .run_analysis(&contract, &ast, &annotations)
            .unwrap();

        let result = interpreter.execute(&contract, &ast, analysis, false, None);
        assert!(result.is_ok());
        let ExecutionResult {
            diagnostics,
            events,
            ..
        } = result.unwrap();
        assert!(diagnostics.is_empty());
        assert!(events.is_empty());
    }

    #[test]
    fn test_run_both() {
        let mut interpreter = get_interpreter(None);

        let contract = ClarityContract::fixture();
        let _ = deploy_contract(&mut interpreter, &contract);

        let call_contract = ClarityContractBuilder::default()
            .code_source("(contract-call? .contract incr)".to_owned())
            .build();
        let _ = interpreter.run(&call_contract, None, false, None);
    }

    #[test]
    fn test_get_data_var() {
        let mut interpreter = get_interpreter(None);
        let contract = ClarityContractBuilder::default()
            .code_source(["(define-data-var count uint u9)"].join("\n"))
            .build();

        let deploy = deploy_contract(&mut interpreter, &contract);
        assert!(deploy.is_ok());

        let contract_id = QualifiedContractIdentifier {
            issuer: StandardPrincipalData::transient(),
            name: ContractName::from_literal("contract"),
        };
        let count = interpreter.get_data_var(&contract_id, "count");

        assert_eq!(
            count,
            Some("0x0100000000000000000000000000000009".to_owned())
        )
    }

    #[test]
    fn test_get_map_entry() {
        let mut interpreter = get_interpreter(None);
        let contract = ClarityContractBuilder::default()
            .code_source(
                [
                    "(define-map people uint (string-ascii 10))",
                    "(map-insert people u0 \"satoshi\")",
                ]
                .join("\n"),
            )
            .build();

        let deploy = deploy_contract(&mut interpreter, &contract);
        assert!(deploy.is_ok());

        let contract_id = QualifiedContractIdentifier {
            issuer: StandardPrincipalData::transient(),
            name: ContractName::from_literal("contract"),
        };
        let name = interpreter.get_map_entry(&contract_id, "people", &Value::UInt(0));
        assert_eq!(name, Some("0x0a0d000000077361746f736869".to_owned()));
        let no_name = interpreter.get_map_entry(&contract_id, "people", &Value::UInt(404));
        assert_eq!(no_name, None);
    }

    #[test]
    fn test_execute_stx_events() {
        let mut interpreter = get_interpreter(None);
        let account = PrincipalData::parse("S1G2081040G2081040G2081040G208105NK8PE5").unwrap();
        let _ = interpreter.mint_stx_balance(account, 100000);

        let contract = ClarityContractBuilder::default()
            .code_source(
                [
                    "(define-public (test-transfer)",
                    "  (ok (stx-transfer? u10 tx-sender current-contract)))",
                    "(define-public (test-burn)",
                    "  (ok (stx-burn? u10 tx-sender)))",
                    "(test-transfer)",
                    "(test-burn)",
                ]
                .join("\n"),
            )
            .build();

        let account =
            PrincipalData::parse_standard_principal("S1G2081040G2081040G2081040G208105NK8PE5")
                .unwrap();
        let balance = interpreter.get_balance_for_account(&account.to_string(), "STX");
        assert_eq!(balance, 100000);

        let result = deploy_contract(&mut interpreter, &contract);
        assert!(result.is_ok());

        let ExecutionResult {
            diagnostics,
            events,
            ..
        } = result.unwrap();
        assert!(diagnostics.is_empty());
        assert_eq!(events.len(), 2);

        let balance = interpreter.get_balance_for_account(&account.to_string(), "STX");
        assert_eq!(balance, 99980);

        assert!(matches!(
            events[0],
            StacksTransactionEvent::STXEvent(STXEventType::STXTransferEvent(_))
        ));
        assert!(matches!(
            events[1],
            StacksTransactionEvent::STXEvent(STXEventType::STXBurnEvent(_))
        ));
    }

    #[test]
    fn test_execute_ft_events() {
        let mut interpreter = get_interpreter(None);

        let contract = ClarityContractBuilder::default()
            .code_source(
                [
                    "(define-fungible-token ctb)",
                    "(define-private (test-mint)",
                    "  (ft-mint? ctb u100 tx-sender))",
                    "(define-private (test-burn)",
                    "  (ft-burn? ctb u10 tx-sender))",
                    "(define-private (test-transfer)",
                    "  (ft-transfer? ctb u10 tx-sender current-contract))",
                    "(test-mint)",
                    "(test-burn)",
                    "(test-transfer)",
                ]
                .join("\n"),
            )
            .build();

        let result = deploy_contract(&mut interpreter, &contract);
        assert!(result.is_ok());
        let ExecutionResult {
            diagnostics,
            events,
            ..
        } = result.unwrap();
        assert!(diagnostics.is_empty());
        assert_eq!(events.len(), 3);
        assert!(matches!(
            events[0],
            StacksTransactionEvent::FTEvent(FTEventType::FTMintEvent(_))
        ));
        assert!(matches!(
            events[1],
            StacksTransactionEvent::FTEvent(FTEventType::FTBurnEvent(_))
        ));
        assert!(matches!(
            events[2],
            StacksTransactionEvent::FTEvent(FTEventType::FTTransferEvent(_))
        ));
    }

    #[test]
    fn test_execute_nft_events() {
        let mut interpreter = get_interpreter(None);

        let contract = ClarityContractBuilder::default()
            .code_source(
                [
                    "(define-non-fungible-token nftest uint)",
                    "(nft-mint? nftest u1 tx-sender)",
                    "(nft-mint? nftest u2 tx-sender)",
                    "(define-private (test-burn)",
                    "  (nft-burn? nftest u1 tx-sender))",
                    "(define-private (test-transfer)",
                    "  (nft-transfer? nftest u2 tx-sender current-contract))",
                    "(test-burn)",
                    "(test-transfer)",
                ]
                .join("\n"),
            )
            .build();

        let result = deploy_contract(&mut interpreter, &contract);
        assert!(result.is_ok());
        let ExecutionResult {
            diagnostics,
            events,
            ..
        } = result.unwrap();
        assert!(diagnostics.is_empty());
        assert_eq!(events.len(), 4);
        assert!(matches!(
            events[0],
            StacksTransactionEvent::NFTEvent(NFTEventType::NFTMintEvent(_))
        ));
        assert!(matches!(
            events[1],
            StacksTransactionEvent::NFTEvent(NFTEventType::NFTMintEvent(_))
        ));
        assert!(matches!(
            events[2],
            StacksTransactionEvent::NFTEvent(NFTEventType::NFTBurnEvent(_))
        ));
        assert!(matches!(
            events[3],
            StacksTransactionEvent::NFTEvent(NFTEventType::NFTTransferEvent(_))
        ));
    }

    #[test]
    fn block_height_support_in_clarity2_epoch2() {
        let mut interpreter = get_interpreter(None);

        let snippet = [
            "(define-read-only (get-height)",
            "  { block-height: block-height }",
            ")",
            "(define-read-only (get-info (h uint))",
            "  { time: (get-block-info? time h) }",
            ")",
        ]
        .join("\n");
        let contract = ClarityContractBuilder::new()
            .code_source(snippet)
            .epoch(StacksEpochId::Epoch25)
            .clarity_version(ClarityVersion::Clarity2)
            .build();

        let deploy = deploy_contract(&mut interpreter, &contract);
        assert!(deploy.is_ok());

        let contract_id =
            contract.expect_resolved_contract_identifier(Some(&StandardPrincipalData::transient()));

        let result = interpreter.call_contract_fn(
            &contract_id,
            "get-height",
            vec![],
            StacksEpochId::Epoch25,
            ClarityVersion::Clarity2,
            false,
            false,
            vec![],
            &TransactionTerms::default(),
        );
        assert_execution_result_value(
            result,
            Value::Tuple(
                TupleData::from_data(vec![(
                    ClarityName::from_literal("block-height"),
                    Value::UInt(0),
                )])
                .unwrap(),
            ),
        );

        interpreter.advance_burn_chain_tip(10);

        let result = interpreter.call_contract_fn(
            &contract_id,
            "get-height",
            vec![],
            StacksEpochId::Epoch25,
            ClarityVersion::Clarity2,
            false,
            false,
            vec![],
            &TransactionTerms::default(),
        );
        assert_execution_result_value(
            result,
            Value::Tuple(
                TupleData::from_data(vec![(
                    ClarityName::from_literal("block-height"),
                    Value::UInt(10),
                )])
                .unwrap(),
            ),
        );

        let call_contract = ClarityContractBuilder::default()
            .code_source("(contract-call? .contract get-info u1)".into())
            .epoch(StacksEpochId::Epoch25)
            .clarity_version(ClarityVersion::Clarity2)
            .build();
        assert!(interpreter.run(&call_contract, None, false, None).is_ok());
    }

    #[test]
    fn block_height_support_in_clarity2_epoch3() {
        let mut interpreter = get_interpreter(None);

        interpreter.advance_burn_chain_tip(1);

        let snippet = [
            "(define-read-only (get-height)",
            "  { block-height: block-height }",
            ")",
            "(define-read-only (get-info (h uint))",
            "  { time: (get-block-info? time h) }",
            ")",
        ]
        .join("\n");
        let contract = ClarityContractBuilder::new()
            .code_source(snippet)
            .epoch(StacksEpochId::Epoch30)
            .clarity_version(ClarityVersion::Clarity2)
            .build();

        let deploy_result = deploy_contract(&mut interpreter, &contract);
        assert!(deploy_result.is_ok());

        let contract_id =
            contract.expect_resolved_contract_identifier(Some(&StandardPrincipalData::transient()));

        let result = interpreter.call_contract_fn(
            &contract_id,
            "get-height",
            vec![],
            StacksEpochId::Epoch30,
            ClarityVersion::Clarity2,
            false,
            false,
            vec![],
            &TransactionTerms::default(),
        );
        assert_execution_result_value(
            result,
            Value::Tuple(
                TupleData::from_data(vec![(
                    ClarityName::from_literal("block-height"),
                    Value::UInt(1),
                )])
                .unwrap(),
            ),
        );

        let call_contract = ClarityContractBuilder::default()
            .code_source("(contract-call? .contract get-info u1)".into())
            .epoch(StacksEpochId::Epoch30)
            .clarity_version(ClarityVersion::Clarity3)
            .build();
        assert!(interpreter.run(&call_contract, None, false, None).is_ok());
    }

    #[test]
    fn block_height_support_in_clarity3_epoch3() {
        let mut interpreter = get_interpreter(None);

        interpreter.advance_burn_chain_tip(1);

        let snippet = [
            "(define-read-only (get-height)",
            "  {",
            "    stacks-block-height: stacks-block-height,",
            "    tenure-height: tenure-height,",
            "  }",
            ")",
            "(define-read-only (get-info (h uint))",
            "  {",
            "    stacks-time: (get-stacks-block-info? time h),",
            "    stacks-id-header-hash: (get-stacks-block-info? id-header-hash h),",
            "    stacks-header-hash: (get-stacks-block-info? header-hash h),",
            "    tenure-time: (get-tenure-info? time h),",
            "    tenure-miner-address: (get-tenure-info? miner-address h),",
            "  }",
            ")",
        ]
        .join("\n");
        let contract = ClarityContractBuilder::new()
            .code_source(snippet)
            .epoch(StacksEpochId::Epoch30)
            .clarity_version(ClarityVersion::Clarity3)
            .build();

        let deploy_result = deploy_contract(&mut interpreter, &contract);
        assert!(deploy_result.is_ok());

        let contract_id =
            contract.expect_resolved_contract_identifier(Some(&StandardPrincipalData::transient()));

        let result = interpreter.call_contract_fn(
            &contract_id,
            "get-height",
            vec![],
            StacksEpochId::Epoch30,
            ClarityVersion::Clarity3,
            false,
            false,
            vec![],
            &TransactionTerms::default(),
        );
        assert_execution_result_value(
            result,
            Value::Tuple(
                TupleData::from_data(vec![
                    (
                        ClarityName::from_literal("stacks-block-height"),
                        Value::UInt(1),
                    ),
                    (ClarityName::from_literal("tenure-height"), Value::UInt(1)),
                ])
                .unwrap(),
            ),
        );

        interpreter.advance_burn_chain_tip(10);

        let result = interpreter.call_contract_fn(
            &contract_id,
            "get-height",
            vec![],
            StacksEpochId::Epoch30,
            ClarityVersion::Clarity3,
            false,
            false,
            vec![],
            &TransactionTerms::default(),
        );
        assert_execution_result_value(
            result,
            Value::Tuple(
                TupleData::from_data(vec![
                    (
                        ClarityName::from_literal("stacks-block-height"),
                        Value::UInt(11),
                    ),
                    (ClarityName::from_literal("tenure-height"), Value::UInt(11)),
                ])
                .unwrap(),
            ),
        );

        let call_contract = ClarityContractBuilder::default()
            .code_source("(contract-call? .contract get-info u1)".into())
            .epoch(StacksEpochId::Epoch30)
            .clarity_version(ClarityVersion::Clarity3)
            .build();
        assert!(interpreter.run(&call_contract, None, false, None).is_ok());
    }

    #[test]
    fn burn_block_time_is_realistic_in_epoch_3_0() {
        let mut interpreter = get_interpreter(None);

        interpreter.set_current_epoch(StacksEpochId::Epoch30);
        interpreter.advance_burn_chain_tip(3);

        let snippet_1 = run_snippet(
            &mut interpreter,
            "(get-tenure-info? time u2)",
            ClarityVersion::Clarity3,
        );
        let Ok(Some(Value::UInt(time_block_1))) = snippet_1.expect_optional() else {
            panic!("Unexpected result");
        };

        let snippet_2 = run_snippet(
            &mut interpreter,
            "(get-tenure-info? time u3)",
            ClarityVersion::Clarity3,
        );
        let Ok(Some(Value::UInt(time_block_2))) = snippet_2.expect_optional() else {
            panic!("Unexpected result");
        };
        assert_eq!(time_block_2 - time_block_1, 600);
    }

    #[test]
    fn first_stacks_block_time_in_a_tenure() {
        let mut interpreter = get_interpreter(None);

        interpreter.set_current_epoch(StacksEpochId::Epoch30);
        let _ = interpreter.advance_burn_chain_tip(2);

        let snippet_1 = run_snippet(
            &mut interpreter,
            "(get-tenure-info? time (- stacks-block-height u1))",
            ClarityVersion::Clarity3,
        );
        let Ok(Some(Value::UInt(last_tenure_time))) = snippet_1.expect_optional() else {
            panic!("Unexpected result");
        };

        let snippet_2 = run_snippet(
            &mut interpreter,
            "(get-stacks-block-info? time (- stacks-block-height u1))",
            ClarityVersion::Clarity3,
        );
        let Ok(Some(Value::UInt(last_stacks_block_time))) = snippet_2.expect_optional() else {
            panic!("Unexpected result");
        };
        assert_eq!((last_stacks_block_time) - (last_tenure_time), 10);
    }

    #[test]
    fn stacks_block_time_is_realistic_in_epoch_3_0() {
        let mut interpreter = get_interpreter(None);

        interpreter.set_current_epoch(StacksEpochId::Epoch30);
        let _ = interpreter.advance_stacks_chain_tip(3);

        let snippet_1 = run_snippet(
            &mut interpreter,
            "(get-stacks-block-info? time u2)",
            ClarityVersion::Clarity3,
        );
        let Ok(Some(Value::UInt(time_block_1))) = snippet_1.expect_optional() else {
            panic!("Unexpected result");
        };

        let snippet_2 = run_snippet(
            &mut interpreter,
            "(get-stacks-block-info? time u3)",
            ClarityVersion::Clarity3,
        );
        let Ok(Some(Value::UInt(time_block_2))) = snippet_2.expect_optional() else {
            panic!("Unexpected result");
        };
        assert_eq!(time_block_2 - time_block_1, 10);
    }

    #[test]
    fn burn_block_time_after_many_stacks_blocks_is_realistic_in_epoch_3_0() {
        let mut interpreter = get_interpreter(None);

        interpreter.set_current_epoch(StacksEpochId::Epoch30);
        // by advancing stacks_chain_tip by 101, we are getting a tenure of more than 600 seconds
        // the next burn block should happen after the last stacks block
        let stacks_block_height = interpreter.advance_stacks_chain_tip(101).unwrap();
        assert_eq!(stacks_block_height, 102);

        let snippet_1 = run_snippet(
            &mut interpreter,
            "(get-stacks-block-info? time u1)",
            ClarityVersion::Clarity3,
        );
        let Ok(Some(Value::UInt(stacks_block_time_1))) = snippet_1.expect_optional() else {
            panic!("Unexpected result");
        };

        let snippet_2 = run_snippet(
            &mut interpreter,
            "(get-stacks-block-info? time u101)",
            ClarityVersion::Clarity3,
        );
        let Ok(Some(Value::UInt(stacks_block_time_2))) = snippet_2.expect_optional() else {
            panic!("Unexpected result");
        };
        assert_eq!(stacks_block_time_2 - stacks_block_time_1, 1000);

        let _ = interpreter.advance_burn_chain_tip(1);
        let _ = interpreter.advance_stacks_chain_tip(1);

        let snippet_3 = run_snippet(
            &mut interpreter,
            "(get-tenure-info? time u4)",
            ClarityVersion::Clarity3,
        );
        let Ok(Some(Value::UInt(tenure_height_1))) = snippet_3.expect_optional() else {
            panic!("Unexpected result");
        };

        let snippet_4 = run_snippet(
            &mut interpreter,
            "(get-tenure-info? time (- stacks-block-height u1))",
            ClarityVersion::Clarity3,
        );
        let Ok(Some(Value::UInt(tenure_height_2))) = snippet_4.expect_optional() else {
            panic!("Unexpected result");
        };

        assert_eq!(1030, tenure_height_2 - tenure_height_1);
    }

    #[test]
    fn can_call_a_public_function() {
        let mut interpreter = get_interpreter(None);

        let contract = ClarityContractBuilder::default()
            .code_source("(define-public (public-func) (ok true))".into())
            .build();
        let _ = deploy_contract(&mut interpreter, &contract);

        let allow_private = false;
        let result = interpreter.call_contract_fn(
            &contract
                .expect_resolved_contract_identifier(Some(&StandardPrincipalData::transient())),
            "public-func",
            vec![],
            StacksEpochId::Epoch24,
            ClarityVersion::Clarity2,
            false,
            allow_private,
            vec![],
            &TransactionTerms::default(),
        );

        assert!(result.is_ok());
        let ExecutionResult { result, .. } = result.unwrap();

        assert!(
            matches!(result, EvaluationResult::Snippet(SnippetEvaluationResult { result }) if result == Value::okay_true())
        );
    }

    #[test]
    fn can_report_contract_call_errors() {
        let mut interpreter = get_interpreter(None);

        let contract = ClarityContractBuilder::default()
            .code_source("(define-public (public-func) (ok true))".into())
            .build();
        let _ = deploy_contract(&mut interpreter, &contract);

        let result = interpreter.call_contract_fn(
            &contract
                .expect_resolved_contract_identifier(Some(&StandardPrincipalData::transient())),
            "undefined-function",
            vec![],
            StacksEpochId::Epoch24,
            ClarityVersion::Clarity2,
            false,
            false,
            vec![],
            &TransactionTerms::default(),
        );

        let failure = result.expect_err("calling an undefined function must fail");
        assert!(
            matches!(failure.error, ContractCallError::NoSuchFunction { .. }),
            "got: {:?}",
            failure.error
        );
        // This non-rejectable runtime check is included from epoch 2.1 onward.
        assert!(failure.inclusion.is_included());

        let result = interpreter.call_contract_fn(
            &QualifiedContractIdentifier {
                issuer: StandardPrincipalData::transient(),
                name: ContractName::from_literal("unexisting"),
            },
            "undefined-function",
            vec![],
            StacksEpochId::Epoch24,
            ClarityVersion::Clarity2,
            false,
            false,
            vec![],
            &TransactionTerms::default(),
        );

        let failure = result.expect_err("calling a missing contract must fail");
        assert!(
            matches!(failure.error, ContractCallError::NoSuchContract { .. }),
            "got: {:?}",
            failure.error
        );
        assert!(failure.inclusion.is_included());
    }

    #[test]
    fn a_missing_contract_is_included_only_from_epoch_2_1() {
        // Pin both sides of upstream's epoch gate for non-rejectable runtime checks.
        let missing = QualifiedContractIdentifier {
            issuer: StandardPrincipalData::transient(),
            name: ContractName::from_literal("unexisting"),
        };

        for (epoch, expected_included) in [
            (StacksEpochId::Epoch20, false),
            (StacksEpochId::Epoch2_05, false),
            (StacksEpochId::Epoch21, true),
            (StacksEpochId::Epoch24, true),
        ] {
            let mut interpreter = get_interpreter(None);
            let failure = interpreter
                .call_contract_fn(
                    &missing,
                    "whatever",
                    vec![],
                    epoch,
                    ClarityVersion::Clarity1,
                    false,
                    false,
                    vec![],
                    &TransactionTerms::default(),
                )
                .expect_err("calling a missing contract must fail");

            assert!(
                matches!(failure.error, ContractCallError::NoSuchContract { .. }),
                "{epoch}: got {:?}",
                failure.error
            );
            assert_eq!(
                failure.inclusion.is_included(),
                expected_included,
                "{epoch} disagrees with the mainnet gate"
            );
        }
    }

    #[test]
    fn can_call_a_private_function() {
        let mut interpreter = get_interpreter(None);

        let contract = ClarityContractBuilder::default()
            .code_source("(define-private (private-func) true)".into())
            .build();
        let _ = deploy_contract(&mut interpreter, &contract);

        let allow_private = true;
        let result = interpreter.call_contract_fn(
            &contract
                .expect_resolved_contract_identifier(Some(&StandardPrincipalData::transient())),
            "private-func",
            vec![],
            StacksEpochId::Epoch24,
            ClarityVersion::Clarity2,
            false,
            allow_private,
            vec![],
            &TransactionTerms::default(),
        );

        assert!(result.is_ok());
        let ExecutionResult { result, .. } = result.unwrap();

        assert!(
            matches!(result, EvaluationResult::Snippet(SnippetEvaluationResult { result }) if result == Value::Bool(true))
        );
    }

    #[test]
    fn can_not_call_a_private_function_without_allow_private() {
        let mut interpreter = get_interpreter(None);

        let contract = ClarityContractBuilder::default()
            .code_source("(define-private (private-func) true)".into())
            .build();
        let _ = deploy_contract(&mut interpreter, &contract);

        let allow_private = false;
        let result = interpreter.call_contract_fn(
            &contract
                .expect_resolved_contract_identifier(Some(&StandardPrincipalData::transient())),
            "private-func",
            vec![],
            StacksEpochId::Epoch24,
            ClarityVersion::Clarity2,
            false,
            allow_private,
            vec![],
            &TransactionTerms::default(),
        );

        assert!(result.is_err());
        let err = result.unwrap_err().error;
        match err {
            ContractCallError::PrivateFunction { ref function, .. } => {
                assert_eq!(function, "private-func");
            }
            _ => panic!("Expected PrivateFunction error, got {err:?}"),
        }
    }

    #[test]
    fn can_call_clarity_4_contract_hash() {
        let mut interpreter = get_interpreter(None);
        interpreter.set_current_epoch(StacksEpochId::Epoch34);

        let dummy_contract = ClarityContractBuilder::default()
            .name("dummy-contract")
            .code_source("(define-read-only (oktrue) (ok true))".into())
            .epoch(StacksEpochId::Epoch34)
            .clarity_version(ClarityVersion::Clarity5)
            .build();
        let _ = deploy_contract(&mut interpreter, &dummy_contract);

        let contract = ClarityContractBuilder::default()
            .code_source("(define-read-only (get-hash) (contract-hash? .dummy-contract))".into())
            .epoch(StacksEpochId::Epoch34)
            .clarity_version(ClarityVersion::Clarity5)
            .build();
        let _ = deploy_contract(&mut interpreter, &contract);

        let get_hash_result = interpreter.call_contract_fn(
            &contract
                .expect_resolved_contract_identifier(Some(&StandardPrincipalData::transient())),
            "get-hash",
            vec![],
            StacksEpochId::Epoch34,
            ClarityVersion::Clarity5,
            false,
            false,
            vec![],
            &TransactionTerms::default(),
        );

        // this hash changes if the contract id or the block height at which it is deployed changes
        let expected_hex = "ac2f50c3295fb458c70e141eaa36a3a4020fac270afd1504c475a48ab398545f";
        let expected_bytes = hex_bytes(expected_hex).unwrap();
        assert_execution_result_value(
            get_hash_result,
            Value::okay(Value::buff_from(expected_bytes).unwrap()).unwrap(),
        );
    }

    #[test]
    fn can_call_clarity_4_block_time() {
        let mut interpreter = get_interpreter(None);
        interpreter.set_current_epoch(StacksEpochId::Epoch33);
        let _ = interpreter.advance_stacks_chain_tip(2);

        let src = indoc!(
            r#"(define-read-only (get-time) {
                previous: (get-stacks-block-info? time (- stacks-block-height u1)),
                current: stacks-block-time,
            })"#
        );
        let contract = ClarityContractBuilder::default()
            .code_source(src.into())
            .epoch(StacksEpochId::Epoch33)
            .clarity_version(ClarityVersion::Clarity4)
            .build();
        let _ = deploy_contract(&mut interpreter, &contract);

        let get_time = interpreter.call_contract_fn(
            &contract
                .expect_resolved_contract_identifier(Some(&StandardPrincipalData::transient())),
            "get-time",
            vec![],
            StacksEpochId::Epoch33,
            ClarityVersion::Clarity4,
            false,
            false,
            vec![],
            &TransactionTerms::default(),
        );

        let value = get_evaluation_result(get_time).expect_tuple().unwrap();
        let previous = value
            .data_map
            .get("previous")
            .and_then(|v| v.clone().expect_optional().unwrap())
            .and_then(|v| v.expect_u128().ok())
            .expect("previous to be (some uint)");
        let current = value
            .data_map
            .get("current")
            .and_then(|v| v.clone().expect_u128().ok())
            .expect("current to be uint");
        assert_eq!(previous + 10, current);
    }

    #[test]
    fn can_call_clarity_4_current_contract() {
        let mut interpreter = get_interpreter(None);
        interpreter.set_current_epoch(StacksEpochId::Epoch33);

        let contract = ClarityContractBuilder::default()
            .name("my-contract")
            .code_source("(define-read-only (gcc) current-contract)".into())
            .epoch(StacksEpochId::Epoch33)
            .clarity_version(ClarityVersion::Clarity4)
            .build();
        let _ = deploy_contract(&mut interpreter, &contract);

        let result = interpreter.call_contract_fn(
            &contract
                .expect_resolved_contract_identifier(Some(&StandardPrincipalData::transient())),
            "gcc",
            vec![],
            StacksEpochId::Epoch33,
            ClarityVersion::Clarity4,
            false,
            false,
            vec![],
            &TransactionTerms::default(),
        );

        assert_execution_result_value(
            result,
            Value::Principal(PrincipalData::Contract(QualifiedContractIdentifier {
                issuer: StandardPrincipalData::transient(),
                name: ContractName::from_literal("my-contract"),
            })),
        );
    }

    #[test]
    fn eol_annotation_produces_ignored_warning() {
        let interpreter = get_interpreter(None);
        let source = indoc!(
            r#"
            (define-read-only (get-owner) ;; #[allow(unchecked_data)]
                (ok tx-sender)
            )
            "#
        );

        let (annotations, diagnostics) = interpreter.collect_annotations(source);
        assert!(annotations.is_empty());
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(
            diagnostics[0].message,
            "annotation at end of line will be ignored"
        );
    }

    #[test]
    fn annotation_missing_closing_bracket() {
        let interpreter = get_interpreter(None);
        let source = ";; #[allow(unchecked_data)";

        let (annotations, diagnostics) = interpreter.collect_annotations(source);
        assert!(annotations.is_empty());
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(
            diagnostics[0].message,
            "malformed annotation: expected #[...]"
        );
    }

    #[test]
    fn annotation_unrecognized_kind() {
        let interpreter = get_interpreter(None);
        let source = ";; #[foo(bar)]";

        let (annotations, diagnostics) = interpreter.collect_annotations(source);
        assert!(annotations.is_empty());
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(diagnostics[0].message, "unrecognized annotation");
    }

    #[test]
    fn annotation_allow_missing_value() {
        let interpreter = get_interpreter(None);
        let source = ";; #[allow()]";

        let (annotations, diagnostics) = interpreter.collect_annotations(source);
        assert!(annotations.is_empty());
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(
            diagnostics[0].message,
            "missing value for 'allow' annotation"
        );
    }

    #[test]
    fn annotation_env_bad_environment() {
        let interpreter = get_interpreter(None);
        let source = ";; #[env(foo)]";

        let (annotations, diagnostics) = interpreter.collect_annotations(source);
        assert!(annotations.is_empty());
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(
            diagnostics[0].message,
            "bad environment foo for 'env' annotation"
        );
    }

    #[test]
    fn annotation_env_onchain_rejected() {
        let interpreter = get_interpreter(None);
        let source = ";; #[env(onchain)]";

        let (annotations, diagnostics) = interpreter.collect_annotations(source);
        assert!(annotations.is_empty());
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(
            diagnostics[0].message,
            "'onchain' is not a valid environment for 'env' annotation"
        );
    }

    #[test]
    fn legacy_check_checker_annotations_produce_no_diagnostics() {
        let interpreter = get_interpreter(None);
        let source = indoc!(
            "
            ;; #[filter]
            ;; #[filter(a, b)]
            ;; #[allow(unchecked_data, unchecked_params)]
            "
        );

        let (annotations, diagnostics) = interpreter.collect_annotations(source);
        assert_eq!(annotations.len(), 3);
        assert!(diagnostics.is_empty());
    }

    #[test]
    fn valid_annotation_produces_no_diagnostics() {
        let interpreter = get_interpreter(None);
        let source = ";; #[allow(unused_const)]";

        let (annotations, diagnostics) = interpreter.collect_annotations(source);
        assert_eq!(annotations.len(), 1);
        assert!(diagnostics.is_empty());
    }
}
