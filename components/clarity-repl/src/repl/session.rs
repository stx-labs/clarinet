use std::collections::BTreeMap;
use std::fmt;
use std::fmt::Write as _;
use std::num::ParseIntError;
use std::rc::Rc;

use clarity::codec::StacksMessageCodec;
use clarity::types::StacksEpochId;
use clarity::vm::ast::ContractAST;
use clarity::vm::contexts::TRANSIENT_CONTRACT_NAME;
use clarity::vm::diagnostic::{Diagnostic, Level};
use clarity::vm::hooks::EvalHook;
use clarity::vm::types::BoundedErrorString;
use clarity::vm::{
    ClarityName, ClarityVersion, CostSynthesis, EvaluationResult, ExecutionResult, ParsedContract,
};
use clarity_types::types::{AssetIdentifier, PrincipalData, QualifiedContractIdentifier};
use clarity_types::Value;
use colored::Colorize;
use comfy_table::Table;
use serde::Serialize;
use stacks_common::bounded_format;

use super::contract_name::DeployableContractName;
use super::diagnostic::output_diagnostic;
use super::hooks::logger::LoggerHook;
use super::hooks::perf::{CostField, PerfHook};
use super::interpreter::{ContractCallError, ExecutionError, NonceCharge, TransactionTerms};
use super::post_conditions::PostConditionCheck;
use super::{
    ClarityCodeSource, ClarityContract, ClarityInterpreter, ContractDeployer, Epoch,
    SessionSettings,
};
use crate::analysis::coverage::CoverageHook;
use crate::analysis::LintDiagnostic;
use crate::repl::boot;
use crate::repl::clarity_values::value_to_string;
#[cfg(not(target_arch = "wasm32"))]
use crate::repl::docs;
use crate::repl::hooks::tracer::TracerHook;
use crate::repl::settings::{Account, LogPrintEvents};
use crate::utils::serialize_event;

/// Wraps an `ExecutionResult` with structured lint diagnostics.
///
/// `execution_result.diagnostics` contains only non-lint diagnostics (parse
/// errors, annotations, etc.), while `lint_diagnostics` carries the lint
/// diagnostics with their structured `LintName`.
#[derive(Debug, Clone)]
pub struct AnnotatedExecutionResult {
    pub execution_result: ExecutionResult,
    pub lint_diagnostics: Vec<LintDiagnostic>,
}

impl std::ops::Deref for AnnotatedExecutionResult {
    type Target = ExecutionResult;
    fn deref(&self) -> &ExecutionResult {
        &self.execution_result
    }
}

pub type ExecutionResultMap =
    BTreeMap<QualifiedContractIdentifier, Result<AnnotatedExecutionResult, Vec<LintDiagnostic>>>;

#[derive(Clone, Debug, Serialize)]
pub struct CostsReport {
    pub test_name: String,
    pub contract_id: String,
    pub method: String,
    pub args: Vec<String>,
    pub cost_result: CostSynthesis,
}

#[derive(Clone, Debug, PartialEq)]
pub enum AssetIdentifierParseError {
    NoPeriod,
    EndsWithPeriod,
    ContractIdentifierParseError,
    NoPrefixPeriod,
    InvalidAssetName,
}

impl std::fmt::Display for AssetIdentifierParseError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::NoPeriod => write!(f, "no period"),
            Self::EndsWithPeriod => write!(f, "ends with period"),
            Self::ContractIdentifierParseError => write!(f, "error parsing ContractIdentifier"),
            Self::NoPrefixPeriod => write!(f, "no period in the prefix of the asset name"),
            Self::InvalidAssetName => write!(f, "invalid asset name"),
        }
    }
}

fn set_up_accounts(accounts: &[Account], interpreter: &mut ClarityInterpreter) {
    for account in accounts {
        let Ok(recipient) = PrincipalData::parse(&account.address) else {
            ueprint!("{}", "Unable to parse address to credit".red());
            continue;
        };
        let _ = interpreter
            .mint_stx_balance(recipient, account.balance)
            .inspect_err(|e| ueprint!("{}", e.red()));
    }
}

fn deploy_boot_contracts(
    settings: &SessionSettings,
    interpreter: &mut ClarityInterpreter,
    max_epoch: Option<StacksEpochId>,
) -> ExecutionResultMap {
    if settings.repl_settings.remote_data.enabled {
        return BTreeMap::new();
    }
    let mut boot_contracts = BTreeMap::new();

    // Deploy sbtc boot contracts first so that pox-5 can resolve
    for (contract_id, (contract, ast)) in boot::SBTC_BOOT_CONTRACTS.iter() {
        if let Some(max_ep) = max_epoch {
            // Derive the epoch from the contract itself so this stays correct
            // if SBTC_BOOT_CONTRACTS ever gains contracts at different epochs.
            let (sbtc_epoch, _) =
                boot::get_boot_contract_epoch_and_clarity_version(contract_id.name.as_str());
            if sbtc_epoch > max_ep {
                continue;
            }
        }
        let result = interpreter.run(contract, Some(ast.as_ref()), false, None);
        if let Err(errs) = &result {
            for e in &errs.diagnostics {
                ueprint!(
                    "Error deploying sbtc boot contract {contract_id}: {}",
                    e.diagnostic.message
                );
            }
        }
        boot_contracts.insert(contract_id.clone(), result.map_err(Vec::from));
    }

    // Load boot contracts (with custom overrides if specified)
    let boot_contracts_data =
        boot::get_boot_contracts_data_with_overrides(&settings.override_boot_contracts_source);

    for (contract_id, (contract, ast)) in boot_contracts_data.iter() {
        if let Some(max_ep) = max_epoch {
            let (contract_epoch, _) =
                boot::get_boot_contract_epoch_and_clarity_version(&contract.name);
            if contract_epoch > max_ep {
                continue;
            }
        }
        let result = interpreter.run(contract, Some(ast.as_ref()), false, None);
        if let Err(errs) = &result {
            for e in &errs.diagnostics {
                ueprint!(
                    "Error deploying boot contract {contract_id}: {}",
                    e.diagnostic.message
                );
            }
        }
        boot_contracts.insert(contract_id.clone(), result.map_err(Vec::from));
    }
    boot_contracts
}

/// Deploy boot contracts whose associated epoch is in (from_epoch, to_epoch].
/// Used by `update_epoch` to install contracts when transitioning between epochs.
/// Returns the newly deployed contracts so the caller can merge them into
/// its tracking map, preventing redeploys on repeated epoch transitions.
fn deploy_boot_contracts_for_range(
    from_epoch: StacksEpochId,
    to_epoch: StacksEpochId,
    settings: &SessionSettings,
    interpreter: &mut ClarityInterpreter,
    already_deployed: &ExecutionResultMap,
) -> ExecutionResultMap {
    let mut newly_deployed = BTreeMap::new();

    if from_epoch >= to_epoch {
        return newly_deployed; // no transition, nothing to deploy
    }

    // Deploy sbtc boot contracts if they fall in the range.
    // Derive the epoch per-contract so this stays correct if SBTC_BOOT_CONTRACTS
    // ever gains contracts at different epochs.
    for (contract_id, (contract, ast)) in boot::SBTC_BOOT_CONTRACTS.iter() {
        let (sbtc_epoch, _) =
            boot::get_boot_contract_epoch_and_clarity_version(contract_id.name.as_str());
        if sbtc_epoch <= from_epoch || sbtc_epoch > to_epoch {
            continue;
        }
        if already_deployed.contains_key(contract_id) || newly_deployed.contains_key(contract_id) {
            continue;
        }
        let result = interpreter.run(contract, Some(ast.as_ref()), false, None);
        if let Err(errs) = &result {
            for e in &errs.diagnostics {
                ueprint!(
                    "Error deploying sbtc boot contract {contract_id}: {}",
                    e.diagnostic.message
                );
            }
        }
        newly_deployed.insert(contract_id.clone(), result.map_err(Vec::from));
    }

    // Deploy regular boot contracts that fall in the range
    let boot_contracts_data =
        boot::get_boot_contracts_data_with_overrides(&settings.override_boot_contracts_source);

    for (contract_id, (contract, ast)) in boot_contracts_data.iter() {
        let (contract_epoch, _) = boot::get_boot_contract_epoch_and_clarity_version(&contract.name);
        if contract_epoch > from_epoch && contract_epoch <= to_epoch {
            // Skip if already deployed (e.g., deployed at session creation)
            if already_deployed.contains_key(contract_id)
                || newly_deployed.contains_key(contract_id)
            {
                continue;
            }
            let result = interpreter.run(contract, Some(ast.as_ref()), false, None);
            if let Err(errs) = &result {
                for e in &errs.diagnostics {
                    ueprint!(
                        "Error deploying boot contract {contract_id}: {}",
                        e.diagnostic.message
                    );
                }
            }
            newly_deployed.insert(contract_id.clone(), result.map_err(Vec::from));
        }
    }

    newly_deployed
}

impl AnnotatedExecutionResult {
    /// Extract the inner `ExecutionResult`, discarding lint metadata.
    pub fn into_inner(self) -> ExecutionResult {
        self.execution_result
    }
}

/// Whether a [`Session::call_contract_fn`] consumes a sender nonce.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CallKind {
    /// A transaction sent by `sender`, consuming one of its nonces.
    Transaction,
    /// Not a transaction, so no nonce moves: a read-only query, or session
    /// setup that stands in for genesis state rather than for something
    /// anyone sent.
    NonceFree,
}

#[derive(Clone)]
pub struct Session {
    pub settings: SessionSettings,
    /// Shared, not owned: ~36 MB of sources, ASTs and analyses that only
    /// `update_epoch` mutates, against a clone per LSP save.
    pub boot_contracts: Rc<ExecutionResultMap>,
    pub contracts: BTreeMap<QualifiedContractIdentifier, ParsedContract>,
    pub interpreter: ClarityInterpreter,
    pub show_costs: bool,
    pub last_contract_call_trace: Option<String>,
    /// Snippets that ran definitions without defining a function or trait. They
    /// are not stored as contracts, yet their data vars, maps and tokens are
    /// written under the name they ran as, so that name cannot be handed out again.
    unsaved_definition_snippets: usize,

    hooks: SessionHooks,
    pub(crate) mempool: super::mempool::Mempool,
}

/// The optional hooks a session attaches to every evaluation.
#[derive(Clone, Default)]
struct SessionHooks {
    coverage: Option<CoverageHook>,
    logger: Option<LoggerHook>,
    perf: Option<PerfHook>,
}

impl SessionHooks {
    /// Borrows only the hooks, so callers can still use the interpreter.
    fn enabled(&mut self) -> Vec<&mut dyn EvalHook> {
        [
            self.coverage.as_mut().map(|hook| hook as &mut dyn EvalHook),
            self.logger.as_mut().map(|hook| hook as &mut dyn EvalHook),
            self.perf.as_mut().map(|hook| hook as &mut dyn EvalHook),
        ]
        .into_iter()
        .flatten()
        .collect()
    }
}

impl Session {
    pub fn new(settings: SessionSettings) -> Self {
        Self::inner_new(settings, true)
    }

    /// Many unit tests don't need the boot contracts, and skipping them makes the tests run significantly faster
    pub fn new_without_boot_contracts(settings: SessionSettings) -> Self {
        Self::inner_new(settings, false)
    }

    fn inner_new(settings: SessionSettings, with_boot_contracts: bool) -> Self {
        let mut interpreter = ClarityInterpreter::new(
            settings.get_default_sender(),
            settings.repl_settings.clone(),
            settings.cache_location.clone(),
        );

        // If a specific starting epoch is requested, override the datastore default.
        if let Some(epoch) = settings.epoch_id {
            interpreter.set_current_epoch(epoch);
        }

        set_up_accounts(&settings.initial_accounts, &mut interpreter);
        let boot_contracts = Rc::new(if with_boot_contracts {
            // Deploy all boot contracts whose epoch <= the interpreter's current epoch.
            let initial_epoch = interpreter.datastore.get_current_epoch();
            deploy_boot_contracts(&settings, &mut interpreter, Some(initial_epoch))
        } else {
            BTreeMap::new()
        });

        Self {
            interpreter,
            boot_contracts,
            contracts: BTreeMap::new(),
            show_costs: false,
            settings,
            last_contract_call_trace: None,
            unsaved_definition_snippets: 0,
            hooks: SessionHooks::default(),
            mempool: super::mempool::Mempool::default(),
        }
    }

    pub fn enable_coverage_hook(&mut self) {
        self.hooks.coverage = Some(CoverageHook::new());
    }

    pub fn enable_logger_hook(&mut self) {
        let mode = self.settings.repl_settings.log_print_events;
        if mode != LogPrintEvents::None {
            self.hooks.logger = Some(LoggerHook::new(mode));
        }
    }

    pub fn enable_performance(&mut self, cost_field: CostField) {
        self.hooks.perf = Some(PerfHook::new(cost_field));
    }

    pub fn set_test_name(&mut self, name: String) {
        if let Some(coverage_hook) = &mut self.hooks.coverage {
            coverage_hook.set_current_test_name(name);
        }
    }

    pub fn collect_lcov_content(
        &mut self,
        asts: &BTreeMap<QualifiedContractIdentifier, ContractAST>,
        contract_paths: &BTreeMap<String, String>,
    ) -> String {
        if let Some(coverage_hook) = &mut self.hooks.coverage {
            coverage_hook.collect_lcov_content(asts, contract_paths)
        } else {
            "".to_string()
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub fn process_console_input(&mut self, command: &str) -> (bool, Vec<String>) {
        let mut output = Vec::<String>::new();

        let mut reload = false;
        match command {
            #[cfg(not(target_arch = "wasm32"))]
            cmd if cmd.starts_with("::reload") => reload = true,
            #[cfg(not(target_arch = "wasm32"))]
            cmd if cmd.starts_with("::read") => self.read(&mut output, cmd),
            #[cfg(not(target_arch = "wasm32"))]
            cmd if cmd.starts_with("::debug") => self.debug(&mut output, cmd),
            #[cfg(not(target_arch = "wasm32"))]
            cmd if cmd.starts_with("::trace") => {
                if let Err(errors) = self.trace(&mut output, cmd) {
                    output.extend(errors);
                }
            }
            #[cfg(not(target_arch = "wasm32"))]
            cmd if cmd.starts_with("::perf") => {
                if let Err(errors) = self.perf(&mut output, cmd) {
                    output.extend(errors);
                }
            }
            #[cfg(not(target_arch = "wasm32"))]
            cmd if cmd.starts_with("::get_costs") => {
                if let Err(errors) = self.get_costs(&mut output, cmd) {
                    output.extend(errors);
                }
            }

            cmd if cmd.starts_with("::") => {
                output.push(self.handle_command(cmd));
            }

            snippet => {
                let _ = self.run_snippet(&mut output, self.show_costs, snippet);
                return (false, output);
            }
        }

        (reload, output)
    }

    pub fn handle_command(&mut self, command: &str) -> String {
        self.handle_command_result(command)
            .unwrap_or_else(|error| error)
    }

    pub(crate) fn handle_command_result(&mut self, command: &str) -> Result<String, String> {
        match command {
            "::help" => Ok(self.display_help()),

            #[cfg(not(target_arch = "wasm32"))]
            cmd if cmd.split_whitespace().next() == Some("::functions") => display_index(
                cmd,
                "::functions",
                "Native functions",
                docs::functions_index,
            ),
            #[cfg(not(target_arch = "wasm32"))]
            cmd if cmd.split_whitespace().next() == Some("::keywords") => {
                display_index(cmd, "::keywords", "Keywords", docs::keywords_index)
            }
            #[cfg(not(target_arch = "wasm32"))]
            cmd if cmd.starts_with("::describe") => self.display_doc(cmd),
            #[cfg(not(target_arch = "wasm32"))]
            cmd if cmd.starts_with("::toggle_costs") => Ok(self.toggle_costs()),
            #[cfg(not(target_arch = "wasm32"))]
            cmd if cmd.starts_with("::toggle_timings") => Ok(self.toggle_timings()),

            cmd if cmd.starts_with("::mint_stx") => self.mint_stx(cmd),
            cmd if cmd.starts_with("::mint_ft") => self.mint_ft(cmd),
            cmd if cmd.starts_with("::set_tx_sender") => self.parse_and_set_tx_sender(cmd),
            cmd if cmd.starts_with("::get_assets_maps") => Ok(self
                .get_accounts()
                .unwrap_or_else(|| "No account found".into())),
            cmd if cmd.starts_with("::get_contracts") => Ok(self
                .get_contracts()
                .unwrap_or_else(|| "No contract found".into())),
            cmd if cmd.starts_with("::get_burn_block_height") => Ok(self.get_burn_block_height()),
            cmd if cmd.starts_with("::get_stacks_block_height") => Ok(self.get_block_height()),
            cmd if cmd.starts_with("::get_block_height") => Ok(self.get_block_height()),
            cmd if cmd.starts_with("::advance_chain_tip") => self.parse_and_advance_chain_tip(cmd),
            cmd if cmd.starts_with("::advance_stacks_chain_tip") => {
                self.parse_and_advance_stacks_chain_tip(cmd)
            }
            cmd if cmd.starts_with("::advance_burn_chain_tip") => {
                self.parse_and_advance_burn_chain_tip(cmd)
            }
            cmd if cmd.starts_with("::get_epoch") => Ok(self.get_epoch()),
            cmd if cmd.starts_with("::set_epoch") => self.set_epoch_result(cmd),
            cmd if cmd.starts_with("::encode") => self.encode_result(cmd),
            cmd if cmd.starts_with("::decode") => self.decode_result(cmd),

            _ => Err("Invalid command. Try `::help`".yellow().to_string()),
        }
    }

    pub fn desugar_contract_id(
        default_deployer: &str,
        contract: &str,
    ) -> Result<QualifiedContractIdentifier, String> {
        let parts_count = contract.split('.').count();
        if contract.is_empty() || parts_count > 2 {
            return Err(format!("Invalid contract identifier: {contract}"));
        }

        let is_qualified = parts_count == 2 && !contract.starts_with('.');
        let contract_id = if is_qualified {
            contract.to_string()
        } else if !contract.starts_with('.') {
            format!("{}.{}", default_deployer, contract,)
        } else {
            format!("{}{}", default_deployer, contract,)
        };

        QualifiedContractIdentifier::parse(&contract_id).map_err(|e| e.to_string())
    }
    #[cfg(not(target_arch = "wasm32"))]
    fn contract_successfully_stored(&self, output: &mut Vec<String>, contract: &ParsedContract) {
        // Handle the successful storage of the contract
        let snippet = green!(
            "→ {} contract successfully stored.",
            contract.contract_identifier
        );
        output.push(snippet.to_string());
        let public_functions: Vec<_> = contract.analysis.public_function_types.keys().collect();
        let read_only_functions: Vec<_> =
            contract.analysis.read_only_function_types.keys().collect();
        if !(public_functions.is_empty() && read_only_functions.is_empty()) {
            output.push(
                "Use (contract-call? ...) for invoking the public and read-only functions:"
                    .to_string(),
            );
        }

        if !public_functions.is_empty() {
            output.push("  Public functions:".to_string());
            for func in &public_functions {
                output.push(format!("    - {func}"));
            }
        }
        if !read_only_functions.is_empty() {
            output.push("  Read-only functions:".to_string());
            for func in &read_only_functions {
                output.push(format!("    - {func}"));
            }
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn run_snippet(
        &mut self,
        output: &mut Vec<String>,
        cost_track: bool,
        cmd: &str,
    ) -> Result<AnnotatedExecutionResult, Vec<LintDiagnostic>> {
        let cmd = self.remap_user_snippet(cmd.to_string());
        let (mut result, cost, execution_result) =
            match self.formatted_interpretation(cmd, None, cost_track, None) {
                Ok((mut output, result)) => {
                    if let EvaluationResult::Contract(contract_result) = result.result.clone() {
                        self.contract_successfully_stored(&mut output, &contract_result.contract);
                    };
                    (output, result.cost.clone(), Ok(result))
                }
                Err((err_output, diagnostics)) => (err_output, None, Err(diagnostics)),
            };

        if let Some(cost) = cost {
            output.push(Self::cost_table(&cost));
        }
        output.append(&mut result);
        execution_result
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn cost_table(cost: &CostSynthesis) -> String {
        let mut table = comfy_table::Table::new();
        table.add_row(["", "Consumed", "Limit", "Percentage"]);
        for (name, consumed, limit) in [
            ("Runtime", cost.total.runtime, cost.limit.runtime),
            ("Read count", cost.total.read_count, cost.limit.read_count),
            (
                "Read length (bytes)",
                cost.total.read_length,
                cost.limit.read_length,
            ),
            (
                "Write count",
                cost.total.write_count,
                cost.limit.write_count,
            ),
            (
                "Write length (bytes)",
                cost.total.write_length,
                cost.limit.write_length,
            ),
        ] {
            table.add_row([
                name.to_string(),
                consumed.to_string(),
                limit.to_string(),
                Self::get_costs_percentage(&consumed, &limit),
            ]);
        }
        table.to_string()
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn get_costs_percentage(consumed: &u64, limit: &u64) -> String {
        let calc = (*consumed as f64 / *limit as f64) * 100_f64;

        format!("{calc:.2} %")
    }

    pub fn formatted_interpretation(
        &mut self,
        snippet: String,
        name: Option<String>,
        cost_track: bool,
        eval_hooks: Option<Vec<&mut dyn EvalHook>>,
    ) -> Result<(Vec<String>, AnnotatedExecutionResult), (Vec<String>, Vec<LintDiagnostic>)> {
        let result = self.eval_with_hooks(snippet.to_string(), eval_hooks, cost_track);
        let mut output = Vec::<String>::new();
        let formatted_lines: Vec<String> = snippet.lines().map(|l| l.to_string()).collect();
        let contract_name = name.unwrap_or_else(|| "<stdin>".to_string());

        match result {
            Ok(result) => {
                for d in result.diagnostics.iter() {
                    output.append(&mut output_diagnostic(
                        &LintDiagnostic::from(d.clone()),
                        &contract_name,
                        &formatted_lines,
                    ));
                }
                for ld in &result.lint_diagnostics {
                    output.append(&mut output_diagnostic(ld, &contract_name, &formatted_lines));
                }
                if !result.events.is_empty() {
                    output.push(black!("Events emitted").to_string());
                    for event in result.events.iter() {
                        output.push(black!("{}", serialize_event(event)).to_string());
                    }
                }
                match &result.result {
                    EvaluationResult::Contract(contract_result) => {
                        if let Some(value) = &contract_result.result {
                            output.push(format!("{value}").green().to_string());
                        }
                    }
                    EvaluationResult::Snippet(snippet_result) => {
                        output.push(value_to_string(&snippet_result.result).green().to_string())
                    }
                }
                Ok((output, result))
            }
            Err(diagnostics) => {
                for diagnostic in &diagnostics {
                    output.append(&mut output_diagnostic(
                        diagnostic,
                        &contract_name,
                        &formatted_lines,
                    ));
                }
                Err((output, diagnostics))
            }
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub fn debug(&mut self, output: &mut Vec<String>, cmd: &str) {
        use crate::repl::debug::cli::CLIDebugger;

        let Some((_, snippet)) = cmd.split_once(' ') else {
            return output.push("Usage: ::debug <expr>".red().to_string());
        };

        // The rewrite is length-preserving, so the debugger's source mapping
        // stays valid — and it must debug the code that actually runs.
        let snippet = &self.remap_user_snippet(snippet.to_string());
        let mut debugger = CLIDebugger::new(&QualifiedContractIdentifier::transient(), snippet);

        let mut result = match self.formatted_interpretation(
            snippet.to_string(),
            None,
            true,
            Some(vec![&mut debugger]),
        ) {
            Ok((mut output, result)) => {
                if let EvaluationResult::Contract(contract_result) = &result.result {
                    self.contract_successfully_stored(&mut output, &contract_result.contract);
                };
                output
            }
            Err((result, _)) => result,
        };
        output.append(&mut result);
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub fn trace(&mut self, output: &mut Vec<String>, cmd: &str) -> Result<(), Vec<String>> {
        use super::hooks::tracer::TracerHook;

        let Some((_, snippet)) = cmd.split_once(' ') else {
            return Err(vec!["Usage: ::trace <expr>".red().to_string()]);
        };
        let snippet = &self.remap_user_snippet(snippet.to_string());

        let mut tracer = TracerHook::new();

        let result = self
            .eval_with_hooks(snippet.to_string(), Some(vec![&mut tracer]), false)
            .map_err(|diagnostics| {
                let formatted_lines = snippet.lines().map(String::from).collect::<Vec<_>>();
                diagnostics
                    .iter()
                    .flat_map(|diagnostic| {
                        output_diagnostic(diagnostic, "<snippet>", &formatted_lines)
                    })
                    .collect()
            });
        output.push(format!("{}  {}", snippet, black!("<console>")));
        output.push(tracer.output.join("\n"));
        result.map(|_| ())
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub fn perf(&mut self, output: &mut Vec<String>, cmd: &str) -> Result<(), Vec<String>> {
        use super::hooks::perf::{CostField, PerfHook};

        let parts: Vec<&str> = cmd.split_whitespace().collect();
        if parts.len() < 3 {
            return Err(vec!["Usage: ::perf <cost_field> <expr>".red().to_string()]);
        }

        let cost_field_str = parts[1];
        let snippet = self.remap_user_snippet(parts[2..].join(" "));

        let cost_field = CostField::from(cost_field_str);

        let mut perf = PerfHook::new(cost_field);

        match self.eval_with_hooks(snippet.to_string(), Some(vec![&mut perf]), true) {
            Ok(_) => {
                output.push(
                    format!(
                        "Performance data written to perf.data (tracking {})",
                        cost_field.name()
                    )
                    .green()
                    .to_string(),
                );
            }
            Err(diagnostics) => {
                let mut errors = vec![];
                let lines = snippet.lines();
                let formatted_lines: Vec<String> = lines.map(|l| l.to_string()).collect();
                for d in diagnostics {
                    errors.append(&mut output_diagnostic(&d, "<snippet>", &formatted_lines));
                }
                return Err(errors);
            }
        };
        Ok(())
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub fn read(&mut self, output: &mut Vec<String>, cmd: &str) {
        let Some((_, filename)) = cmd.split_once(' ') else {
            return output.push("Usage: ::read <filename>".red().to_string());
        };

        match std::fs::read_to_string(filename) {
            Ok(snippet) => {
                let _ = self.run_snippet(output, self.show_costs, &snippet);
            }
            Err(err) => output.push(
                format!("unable to read {filename}: {err}")
                    .red()
                    .to_string(),
            ),
        };
    }

    pub fn stx_transfer(
        &mut self,
        amount: u64,
        recipient: &str,
        post_conditions: PostConditionCheck,
    ) -> Result<AnnotatedExecutionResult, Vec<LintDiagnostic>> {
        // stacks-core rejects TokenTransfer payloads with post-conditions
        // before execution. Keep simnet aligned with mainnet/testnet here.
        if post_conditions.has_conditions() {
            return Err(vec![LintDiagnostic::from(Diagnostic {
                level: Level::Error,
                message: "Invalid Stacks transaction: TokenTransfer transactions do not support post-conditions".into(),
                spans: vec![],
                suggestion: None,
            })]);
        }

        // TokenTransfer payloads do not run the post-condition checker. The
        // mode is still part of the transaction wire and must be valid for the
        // current epoch, but it has no effect when the condition list is empty.
        let current_epoch = self.interpreter.datastore.get_current_epoch();
        if let Err(message) = post_conditions.validate_for_epoch(current_epoch) {
            return Err(vec![LintDiagnostic::from(Diagnostic {
                level: Level::Error,
                message: BoundedErrorString::from_display(&message),
                spans: vec![],
                suggestion: None,
            })]);
        }

        let recipient = PrincipalData::parse(recipient).map_err(|error| {
            vec![LintDiagnostic::from(Diagnostic {
                level: Level::Error,
                message: bounded_format!("Invalid transfer recipient: {error}"),
                spans: vec![],
                suggestion: None,
            })]
        })?;
        self.interpreter
            .stx_transfer(amount, recipient, self.hooks.enabled())
            .map(|execution_result| AnnotatedExecutionResult {
                execution_result,
                lint_diagnostics: vec![],
            })
            .map_err(Vec::from)
    }

    /// Mine a block only if the signed transaction is included.
    pub fn execute_raw_transaction_in_next_block(
        &mut self,
        raw_hex: &str,
    ) -> super::raw_transaction::RawTransactionOutcome {
        let undo = self
            .interpreter
            .datastore
            .checkpoint_next_block(&self.interpreter.clarity_datastore);
        self.interpreter.clarity_datastore.begin_write_journal();
        self.advance_chain_tip(1);
        let outcome = self.execute_raw_transaction(raw_hex);
        self.interpreter
            .clarity_datastore
            .finish_write_journal(outcome.is_included());
        if !outcome.is_included() {
            undo.restore(
                &mut self.interpreter.clarity_datastore,
                &mut self.interpreter.datastore,
            );
        }
        outcome
    }

    pub fn execute_raw_transaction(
        &mut self,
        raw_hex: &str,
    ) -> super::raw_transaction::RawTransactionOutcome {
        self.execute_raw_transaction_with_hooks(raw_hex, vec![])
    }

    pub fn execute_raw_transaction_with_hooks(
        &mut self,
        raw_hex: &str,
        hooks: Vec<&mut dyn EvalHook>,
    ) -> super::raw_transaction::RawTransactionOutcome {
        use super::raw_transaction::{decode, RawTransactionOutcome};

        match decode(raw_hex) {
            Ok(tx) => self.execute_transaction_with_hooks(&tx, hooks),
            Err(error) => RawTransactionOutcome::Rejected {
                metadata: None,
                error: error.to_string(),
            },
        }
    }

    pub fn execute_transaction(
        &mut self,
        tx: &stacks_codec::transaction::StacksTransaction,
    ) -> super::raw_transaction::RawTransactionOutcome {
        self.execute_transaction_with_hooks(tx, vec![])
    }

    pub fn execute_transaction_with_hooks(
        &mut self,
        tx: &stacks_codec::transaction::StacksTransaction,
        mut external_hooks: Vec<&mut dyn EvalHook>,
    ) -> super::raw_transaction::RawTransactionOutcome {
        use super::interpreter::FailureKind;
        use super::raw_transaction::{RawTransactionOutcome, RawTransactionResult};
        let mut tracer = TracerHook::new();
        let mut hooks: Vec<&mut dyn EvalHook> = vec![&mut tracer];
        hooks.extend(self.hooks.enabled());
        for hook in &mut external_hooks {
            hooks.push(&mut **hook);
        }
        let outcome = self.interpreter.execute_transaction(tx, hooks);
        let metadata = match &outcome {
            RawTransactionOutcome::Included { metadata, .. } => Some(metadata),
            RawTransactionOutcome::Rejected { metadata, .. } => metadata.as_ref(),
        };
        if metadata.is_some_and(|metadata| metadata.contract_call.is_some()) {
            let trace = tracer.output.join("\n");
            // An err response is a normal return, as with convenience calls.
            if matches!(
                &outcome,
                RawTransactionOutcome::Included {
                    result: RawTransactionResult::Failure { receipt, .. },
                    ..
                } if receipt.kind != FailureKind::Response
            ) {
                ueprint!("{trace}");
                if let Some(error) = tracer.error {
                    ueprint!("{error}");
                }
            }
            self.last_contract_call_trace = Some(trace);
        }
        if let RawTransactionOutcome::Included {
            result: RawTransactionResult::Success(execution),
            ..
        } = &outcome
        {
            if let EvaluationResult::Contract(result) = &execution.result {
                self.contracts.insert(
                    result.contract.analysis.contract_identifier.clone(),
                    result.contract.clone(),
                );
            }
        }
        outcome
    }

    pub fn deploy_contract(
        &mut self,
        contract: &ClarityContract,
        cost_track: bool,
        ast: Option<&ContractAST>,
        post_conditions: PostConditionCheck,
    ) -> Result<AnnotatedExecutionResult, Vec<LintDiagnostic>> {
        self.deploy_contract_with_inclusion(contract, cost_track, ast, post_conditions, None)
            .map_err(Vec::from)
    }

    /// Deploy while preserving the VM classification of a failed transaction.
    pub fn deploy_contract_with_inclusion(
        &mut self,
        contract: &ClarityContract,
        cost_track: bool,
        ast: Option<&ContractAST>,
        post_conditions: PostConditionCheck,
        eval_hooks: Option<Vec<&mut dyn EvalHook>>,
    ) -> Result<AnnotatedExecutionResult, ExecutionError> {
        let current_epoch = self.interpreter.datastore.get_current_epoch();
        if contract.epoch.resolve() != current_epoch {
            let diagnostic = Diagnostic {
                level: Level::Error,
                message: bounded_format!(
                    "contract epoch ({}) does not match current epoch ({})",
                    contract.epoch,
                    current_epoch
                ),
                spans: vec![],
                suggestion: None,
            };
            return Err(ExecutionError::rejected(vec![diagnostic]));
        }

        if !super::is_deployable_clarity_version(contract.clarity_version, current_epoch) {
            let diagnostic = Diagnostic {
                level: Level::Error,
                message: bounded_format!(
                    "Contract `{}`: {} can not be used with epoch {}",
                    contract.name,
                    contract.clarity_version,
                    current_epoch
                ),
                spans: vec![],
                suggestion: None,
            };
            return Err(ExecutionError::rejected(vec![diagnostic]));
        }

        // A publish under any other name can't be serialized, in any epoch.
        let name = contract.published_name().map_err(|error| {
            ExecutionError::rejected(vec![Diagnostic {
                level: Level::Error,
                message: BoundedErrorString::from_display(&error),
                spans: vec![],
                suggestion: None,
            }])
        })?;

        if current_epoch.rejects_transient_contracts() && name.as_str() == TRANSIENT_CONTRACT_NAME {
            let diagnostic = Diagnostic {
                level: Level::Error,
                message: bounded_format!(
                    "Transient contract not supported in Epoch {}",
                    current_epoch
                ),
                spans: vec![],
                suggestion: None,
            };
            return Err(ExecutionError::rejected(vec![diagnostic]));
        }

        let contract_id =
            contract.expect_resolved_contract_identifier(Some(&self.interpreter.get_tx_sender()));

        let initial_tx_sender = self.get_tx_sender();
        self.set_tx_sender(&contract_id.issuer.to_string());

        let mut hooks = self.hooks.enabled();
        let mut eval_hooks = eval_hooks.unwrap_or_default();
        for hook in &mut eval_hooks {
            hooks.push(&mut **hook);
        }

        // Boot contracts bypass this transaction path because they are genesis
        // state and consume no nonce.
        let terms = TransactionTerms {
            charge: NonceCharge::Sender(contract_id.issuer.clone().into()),
            post_conditions,
        };
        let result =
            self.interpreter
                .run_with_terms(contract, ast, cost_track, Some(hooks), &terms);
        self.set_tx_sender(&initial_tx_sender);

        result.inspect(|result| {
            if let EvaluationResult::Contract(contract_result) = &result.result {
                self.contracts
                    .insert(contract_id.clone(), contract_result.contract.clone());
            }
        })
    }

    /// Resolve a user-supplied contract reference to the contract this session
    /// will actually use.
    ///
    /// Desugars the reference, then redirects a mainnet boot contract to its
    /// testnet twin. Simnet deploys every boot contract under both addresses,
    /// but its chain state is testnet-flavored: stacks-core's PoX handler keys
    /// off `GlobalContext::mainnet`, so `stack-stx` through `SP000....pox-N`
    /// never locked any STX.
    ///
    /// Every entry point that turns a `&str` into a contract id — calls *and*
    /// reads alike — must go through here, so that what a caller reads back is
    /// the contract its calls executed against. Rewriting only the call target
    /// would leave `getContractSource` reporting the mainnet `pox-3`
    /// (`REWARD_CYCLE_LENGTH u2100`) for a call that behaved per the testnet
    /// one (`u1050`) — the reported-vs-executed split this redirect exists to
    /// avoid.
    ///
    /// Skipped only against a *mainnet* remote node, which holds the real
    /// mainnet contracts and has no testnet twin. A remote session backed by
    /// testnet is testnet-flavored like simnet, so it needs the same redirect
    /// — `SP000....pox-N` does not exist on testnet at all.
    pub fn resolve_contract_id(
        &self,
        default_deployer: &str,
        contract: &str,
    ) -> Result<QualifiedContractIdentifier, String> {
        let contract_id = Self::desugar_contract_id(default_deployer, contract)?;
        if self.interpreter.is_mainnet() {
            return Ok(contract_id);
        }
        Ok(boot::remap_mainnet_boot_contract_id(&contract_id).unwrap_or(contract_id))
    }

    /// Rewrite a user-typed snippet so mainnet boot references reach the
    /// contract simnet actually executes.
    ///
    /// The source-level counterpart of [`Session::resolve_contract_id`], for
    /// the surfaces that take Clarity *code* rather than a contract id: the
    /// console and the SDK's `execute`. Without it,
    /// `(contract-call? 'SP000....pox-3 ...)` typed at the console reaches the
    /// dead mainnet twin and reports mainnet constants.
    ///
    /// Deliberately **not** applied inside [`Session::eval`].
    /// `clarinet-deployments::onchain` evaluates plan values through `eval` to
    /// coerce contract-call arguments for real devnet, testnet and mainnet
    /// deployments, where a mainnet boot principal is a value that has to
    /// survive untouched.
    pub fn remap_user_snippet(&self, snippet: String) -> String {
        if self.interpreter.is_mainnet() {
            return snippet;
        }
        boot::remap_mainnet_boot_principals(&snippet).unwrap_or(snippet)
    }

    /// Call `method` on `contract` as `sender`.
    ///
    /// `kind` controls whether the call consumes a nonce. The nonce and call
    /// state share one database transaction.
    #[allow(clippy::too_many_arguments)]
    pub fn call_contract_fn(
        &mut self,
        contract: &str,
        method: &str,
        args: Vec<Value>,
        sender: &str,
        allow_private: bool,
        track_costs: bool,
        kind: CallKind,
        post_conditions: PostConditionCheck,
    ) -> Result<ExecutionResult, ExecutionError> {
        self.call_contract_fn_with_hooks(
            contract,
            method,
            args,
            sender,
            allow_private,
            track_costs,
            kind,
            post_conditions,
            None,
        )
    }

    /// Call with additional hooks, preserving transaction settlement and tracing.
    #[allow(clippy::too_many_arguments)]
    pub fn call_contract_fn_with_hooks(
        &mut self,
        contract: &str,
        method: &str,
        args: Vec<Value>,
        sender: &str,
        allow_private: bool,
        track_costs: bool,
        kind: CallKind,
        post_conditions: PostConditionCheck,
        eval_hooks: Option<Vec<&mut dyn EvalHook>>,
    ) -> Result<ExecutionResult, ExecutionError> {
        let initial_tx_sender = self.get_tx_sender();

        // The redirect below moves boot asset movement onto the testnet twin,
        // so conditions naming the mainnet spelling have to move with it or
        // they could never match. Gated identically to `resolve_contract_id`.
        let post_conditions = if self.interpreter.is_mainnet() {
            post_conditions
        } else {
            post_conditions.remap_mainnet_boot_principals()
        };

        // An unresolvable contract id never became a transaction at all, nor
        // did a call to a name that can't be serialized.
        let contract_id = self
            .resolve_contract_id(&initial_tx_sender, contract)
            .and_then(|contract_id| {
                if kind == CallKind::Transaction {
                    DeployableContractName::try_from(&contract_id.name)?;
                }
                Ok(contract_id)
            })
            .map_err(|e| {
                ExecutionError::rejected(vec![Diagnostic {
                    level: Level::Error,
                    message: BoundedErrorString::from_display(&e),
                    spans: vec![],
                    suggestion: None,
                }])
            })?;

        self.set_tx_sender(sender);

        let mut tracer_hook = TracerHook::new();
        let mut hooks: Vec<&mut dyn EvalHook> = vec![&mut tracer_hook];
        hooks.extend(self.hooks.enabled());
        let mut eval_hooks = eval_hooks.unwrap_or_default();
        for hook in &mut eval_hooks {
            hooks.push(&mut **hook);
        }

        // Taken from the interpreter rather than re-parsed, so the principal
        // charged is exactly the one the call runs as.
        let terms = TransactionTerms {
            charge: match kind {
                CallKind::Transaction => {
                    NonceCharge::Sender(self.interpreter.get_tx_sender().into())
                }
                CallKind::NonceFree => NonceCharge::Free,
            },
            post_conditions,
        };

        let current_epoch = self.interpreter.datastore.get_current_epoch();
        let contract_call_result = self.interpreter.call_contract_fn(
            &contract_id,
            method,
            args,
            current_epoch,
            ClarityVersion::default_for_epoch(current_epoch),
            track_costs,
            allow_private,
            hooks,
            &terms,
        );
        self.set_tx_sender(&initial_tx_sender);
        self.last_contract_call_trace = Some(tracer_hook.output.join("\n"));

        contract_call_result.map_err(|failure| {
            ueprint!("{}", tracer_hook.output.join("\n"));
            if let Some(traced_error) = tracer_hook.error {
                ueprint!("{}", traced_error);
            }
            let message = match failure.error {
                ContractCallError::Uncategorized(message) => {
                    bounded_format!("Error calling contract function '{method}': {message}")
                }
                // The other variants are already phrased for the user.
                error => BoundedErrorString::from_display(&error),
            };
            ExecutionError {
                diagnostics: vec![LintDiagnostic::from(Diagnostic {
                    level: Level::Error,
                    message,
                    spans: vec![],
                    suggestion: None,
                })],
                inclusion: failure.inclusion,
                receipt: failure.receipt,
            }
        })
    }

    /// Run a snippet as a contract deployment
    pub fn eval(
        &mut self,
        snippet: String,
        cost_track: bool,
    ) -> Result<AnnotatedExecutionResult, Vec<LintDiagnostic>> {
        let current_epoch = self.interpreter.datastore.get_current_epoch();
        let contract = ClarityContract {
            code_source: ClarityCodeSource::ContractInMemory(snippet),
            name: self.next_snippet_contract_name(),
            deployer: ContractDeployer::DefaultDeployer,
            clarity_version: ClarityVersion::default_for_epoch(current_epoch),
            epoch: Epoch::Specific(current_epoch),
            skip_analysis: false,
        };
        let contract_identifier =
            contract.expect_resolved_contract_identifier(Some(&self.interpreter.get_tx_sender()));

        let hooks = self.hooks.enabled();
        let result = self
            .interpreter
            .run(&contract, None, cost_track, Some(hooks));

        result
            .inspect(|result| self.record_snippet_result(contract_identifier, result))
            .map_err(Vec::from)
    }

    /// Evaluate a Clarity snippet in order to use it as Clarity function arguments
    pub fn eval_clarity_string(&mut self, snippet: &str) -> Value {
        let eval_result = self.eval(snippet.to_string(), false);
        match eval_result.unwrap().execution_result.result {
            EvaluationResult::Contract(_) => unreachable!(),
            EvaluationResult::Snippet(snippet_result) => snippet_result.result,
        }
    }

    pub fn eval_with_hooks(
        &mut self,
        snippet: String,
        eval_hooks: Option<Vec<&mut dyn EvalHook>>,
        cost_track: bool,
    ) -> Result<AnnotatedExecutionResult, Vec<LintDiagnostic>> {
        let current_epoch = self.interpreter.datastore.get_current_epoch();
        let contract = ClarityContract {
            code_source: ClarityCodeSource::ContractInMemory(snippet),
            name: self.next_snippet_contract_name(),
            deployer: ContractDeployer::DefaultDeployer,
            clarity_version: ClarityVersion::default_for_epoch(current_epoch),
            epoch: Epoch::Specific(current_epoch),
            skip_analysis: false,
        };
        let contract_identifier =
            contract.expect_resolved_contract_identifier(Some(&self.interpreter.get_tx_sender()));

        let result = self
            .interpreter
            .run(&contract, None, cost_track, eval_hooks);

        result
            .inspect(|result| self.record_snippet_result(contract_identifier, result))
            .map_err(Vec::from)
    }

    fn next_snippet_contract_name(&self) -> DeployableContractName {
        format!(
            "contract-{}",
            self.contracts.len() + self.unsaved_definition_snippets
        )
        .parse()
        .expect("snippet contract names are deployable")
    }

    fn record_snippet_result(
        &mut self,
        contract_identifier: QualifiedContractIdentifier,
        result: &ExecutionResult,
    ) {
        match &result.result {
            EvaluationResult::Contract(contract_result) => {
                self.contracts
                    .insert(contract_identifier, contract_result.contract.clone());
            }
            // A snippet that defined a data var, map or token has written it under
            // this name, so the name cannot be handed out again.
            EvaluationResult::Snippet(_)
                if self
                    .interpreter
                    .clarity_datastore
                    .has_local_metadata(&contract_identifier) =>
            {
                self.unsaved_definition_snippets += 1;
            }
            EvaluationResult::Snippet(_) => {}
        }
    }

    fn display_help(&self) -> String {
        let mut output: Vec<String> = vec![];

        #[cfg(not(target_arch = "wasm32"))]
        output.push(format!(
            "{}",
            "::functions [version|all]\t\tDisplay the native functions available in a Clarity version".yellow()
        ));
        #[cfg(not(target_arch = "wasm32"))]
        output.push(format!(
            "{}",
            "::keywords [version|all]\t\tDisplay the native keywords available in a Clarity version".yellow()
        ));
        #[cfg(not(target_arch = "wasm32"))]
        output.push(format!(
            "{}",
                "::describe <function> | <keyword>\tDisplay documentation for a given native function or keyword".yellow()
        ));
        #[cfg(not(target_arch = "wasm32"))]
        output.push(format!(
            "{}",
            "::toggle_costs\t\t\t\tDisplay cost analysis after every expression".yellow()
        ));
        #[cfg(not(target_arch = "wasm32"))]
        output.push(format!(
            "{}",
            "::toggle_timings\t\t\tDisplay the execution duration".yellow()
        ));

        output.push(format!(
            "{}",
            "::mint_stx <principal> <amount>\t\tMint STX balance for a given principal".yellow()
        ));
        output.push(format!(
            "{}",
            "::mint_ft <asset identifier> <principal> <amount>\t\tMint FT balance for a given asset (CONTRACT_IDENTIFIER.ASSET_NAME) and principal".yellow()
        ));
        output.push(format!(
            "{}",
            "::set_tx_sender <principal>\t\tSet tx-sender variable to principal".yellow()
        ));
        output.push(format!(
            "{}",
            "::get_assets_maps\t\t\tGet assets maps for active accounts".yellow()
        ));
        output.push(format!(
            "{}",
            "::get_contracts\t\t\t\tGet contracts".yellow()
        ));
        output.push(format!(
            "{}",
            "::get_block_height\t\t\tGet current block height".yellow()
        ));
        output.push(format!(
            "{}",
            "::advance_chain_tip <count>\t\tSimulate mining of <count> blocks".yellow()
        ));
        output.push(format!(
            "{}",
            "::advance_stacks_chain_tip <count>\tSimulate mining of <count> stacks blocks".yellow()
        ));
        output.push(format!(
            "{}",
            "::advance_burn_chain_tip <count>\tSimulate mining of <count> burnchain blocks"
                .yellow()
        ));
        output.push(format!(
            "{}",
            "::set_epoch <epoch>\t\t\tUpdate the current epoch".yellow()
        ));
        output.push(format!(
            "{}",
            "::get_epoch\t\t\t\tGet current epoch".yellow()
        ));

        #[cfg(not(target_arch = "wasm32"))]
        output.push(format!(
            "{}",
            "::debug <expr>\t\t\t\tStart an interactive debug session executing <expr>".yellow()
        ));
        #[cfg(not(target_arch = "wasm32"))]
        output.push(format!(
            "{}",
            "::trace <expr>\t\t\t\tGenerate an execution trace for <expr>".yellow()
        ));
        #[cfg(not(target_arch = "wasm32"))]
        output.push(format!(
            "{}",
            "::perf <cost_field> <expr>\t\tGenerate performance data tracking specific cost field"
                .yellow()
        ));
        #[cfg(not(target_arch = "wasm32"))]
        output.push(format!(
            "{}",
            "::get_costs <expr>\t\t\tDisplay the cost analysis".yellow()
        ));
        #[cfg(not(target_arch = "wasm32"))]
        output.push(format!(
            "{}",
            "::reload \t\t\t\tReload the existing contract(s) in the session".yellow()
        ));
        #[cfg(not(target_arch = "wasm32"))]
        output.push(format!(
            "{}",
            "::read <filename>\t\t\tRead expressions from a file".yellow()
        ));

        output.push(format!(
            "{}",
            "::encode <expr>\t\t\t\tEncode an expression to a Clarity Value bytes representation"
                .yellow()
        ));
        output.push(format!(
            "{}",
            "::decode <bytes>\t\t\tDecode a Clarity Value bytes representation".yellow()
        ));

        output.join("\n")
    }

    fn parse_and_advance_chain_tip(&mut self, command: &str) -> Result<String, String> {
        let args: Vec<_> = command.split(' ').skip(1).collect();
        let Ok(count) = args.first().unwrap_or(&"1").parse::<u32>() else {
            return Err(format!("{}", "Unable to parse count".red()));
        };

        let _ = self.advance_chain_tip(count);
        Ok(format!(
            "new burn height: {}\nnew stacks height: {}",
            self.interpreter.datastore.get_current_burn_block_height(),
            self.interpreter.datastore.get_current_stacks_block_height(),
        )
        .green()
        .to_string())
    }

    fn parse_and_advance_burn_chain_tip(&mut self, command: &str) -> Result<String, String> {
        let args: Vec<_> = command.split(' ').skip(1).collect();
        let Ok(count) = args.first().unwrap_or(&"1").parse::<u32>() else {
            return Err(format!("{}", "Unable to parse count".red()));
        };

        let _ = self.advance_burn_chain_tip(count);
        Ok(format!(
            "new burn height: {}\nnew stacks height: {}",
            self.interpreter.datastore.get_current_burn_block_height(),
            self.interpreter.datastore.get_current_stacks_block_height(),
        )
        .green()
        .to_string())
    }

    fn parse_and_advance_stacks_chain_tip(&mut self, command: &str) -> Result<String, String> {
        let args: Vec<_> = command.split(' ').skip(1).collect();
        let Ok(count) = args.first().unwrap_or(&"1").parse::<u32>() else {
            return Err(format!("{}", "Unable to parse count".red()));
        };

        match self.advance_stacks_chain_tip(count) {
            Ok(_) => Ok(format!(
                "new burn height: {}\nnew stacks height: {}",
                self.interpreter.datastore.get_current_burn_block_height(),
                self.interpreter.datastore.get_current_stacks_block_height(),
            )
            .green()
            .to_string()),
            Err(_) => Err(format!(
                "{}",
                "advance_stacks_chain_tip can't be called in epoch lower than 3.0".red()
            )),
        }
    }

    pub fn advance_chain_tip(&mut self, count: u32) -> u32 {
        let current_epoch = self.interpreter.datastore.get_current_epoch();
        if current_epoch < StacksEpochId::Epoch30 {
            self.advance_burn_chain_tip(count)
        } else {
            self.advance_stacks_chain_tip(count)
                .expect("Epoch checked already")
        }
    }

    pub fn advance_burn_chain_tip(&mut self, count: u32) -> u32 {
        self.interpreter.advance_burn_chain_tip(count)
    }

    pub fn advance_stacks_chain_tip(&mut self, count: u32) -> Result<u32, String> {
        self.interpreter.advance_stacks_chain_tip(count)
    }

    fn parse_and_set_tx_sender(&mut self, command: &str) -> Result<String, String> {
        let args: Vec<_> = command.split(' ').filter(|&s| !s.is_empty()).collect();

        if args.len() != 2 {
            return Err(format!("{}", "Usage: ::set_tx_sender <address>".red()));
        }

        let tx_sender = args[1];

        match PrincipalData::parse_standard_principal(args[1]) {
            Ok(address) => {
                self.interpreter.set_tx_sender(address);
                Ok(format!("tx-sender switched to {tx_sender}"))
            }
            _ => Err(format!("{}", "Unable to parse the address".red())),
        }
    }

    pub fn set_tx_sender(&mut self, address: &str) {
        let tx_sender =
            PrincipalData::parse_standard_principal(address).expect("Unable to parse address");
        self.interpreter.set_tx_sender(tx_sender)
    }

    pub fn get_tx_sender(&self) -> String {
        self.interpreter.get_tx_sender().to_address()
    }

    fn get_block_height(&mut self) -> String {
        let height = self.interpreter.get_block_height();
        format!("Current height: {height}")
    }

    fn get_burn_block_height(&mut self) -> String {
        let height = self.interpreter.get_burn_block_height();
        format!("Current height: {height}")
    }

    fn get_account_name(&self, address: &str) -> Option<&str> {
        for account in self.settings.initial_accounts.iter() {
            if account.address == address {
                return Some(&account.name);
            }
        }
        None
    }

    pub fn get_assets_maps(&self) -> BTreeMap<String, BTreeMap<String, u128>> {
        self.interpreter.get_assets_maps()
    }

    /// Read the transaction nonce of `principal`. Unknown principals are at 0.
    pub fn get_nonce(&mut self, principal: &PrincipalData) -> Result<u64, String> {
        self.interpreter.get_nonce(principal)
    }

    /// Charge an included transaction rejected before VM execution.
    pub fn charge_nonce_without_execution(
        &mut self,
        principal: PrincipalData,
    ) -> Result<u64, String> {
        self.interpreter.increment_nonce(&principal)
    }

    pub fn get_contract_ast(
        &mut self,
        contract_id: &QualifiedContractIdentifier,
    ) -> Result<ContractAST, String> {
        let source = self
            .interpreter
            .get_contract_source(contract_id)?
            .ok_or_else(|| format!("contract source not found for {contract_id}"))?;
        let analysis = self
            .interpreter
            .get_contract_analysis(contract_id)?
            .ok_or_else(|| format!("contract analysis not found for {contract_id}"))?;
        clarity::vm::ast::build_ast(
            contract_id,
            &source,
            &mut (),
            analysis.clarity_version,
            analysis.epoch,
        )
        .map_err(|e| e.to_string())
    }

    pub fn toggle_costs(&mut self) -> String {
        self.show_costs = !self.show_costs;
        format!("Always show costs: {}", self.show_costs)
    }

    pub fn toggle_timings(&mut self) -> String {
        self.interpreter.repl_settings.show_timings = !self.interpreter.repl_settings.show_timings;
        format!(
            "Always show timings: {}",
            self.interpreter.repl_settings.show_timings
        )
        .green()
        .to_string()
    }

    pub fn get_epoch(&mut self) -> String {
        let current_epoch = self.interpreter.datastore.get_current_epoch();
        format!("Current epoch: {current_epoch}")
    }

    pub fn set_epoch(&mut self, cmd: &str) -> String {
        self.set_epoch_result(cmd).unwrap_or_else(|error| error)
    }

    fn set_epoch_result(&mut self, cmd: &str) -> Result<String, String> {
        let epoch = match cmd.split_once(' ').and_then(|(_, epoch)| super::epoch_from_str(epoch)) {
            Some(epoch) => epoch,
            None => {
                return Err("Usage: ::set_epoch 2.0 | 2.05 | 2.1 | 2.2 | 2.3 | 2.4 | 2.5 | 3.0 | 3.1 | 3.2 | 3.3 | 3.4 | 4.0 | 4.1"
                    .red()
                    .to_string())
            }
        };
        self.update_epoch(epoch);
        Ok(format!("Epoch updated to: {epoch}").green().to_string())
    }

    pub fn update_epoch(&mut self, epoch: StacksEpochId) {
        // deploys contracts with epochs between the current epoch
        // and the target epoch (exclusive of current, inclusive of target).
        let current = self.interpreter.datastore.get_current_epoch();

        // Set the epoch first so boot contracts are deployed at the correct
        // interpreter epoch (e.g. Clarity3 contracts must deploy at Epoch30+).
        self.interpreter.set_current_epoch(epoch);
        if epoch >= StacksEpochId::Epoch30 {
            self.interpreter.set_tenure_height();
        }

        let newly_deployed = deploy_boot_contracts_for_range(
            current,
            epoch,
            &self.settings,
            &mut self.interpreter,
            &self.boot_contracts,
        );
        // Guarded so a no-op transition doesn't fork the map away from the
        // sessions sharing it.
        if !newly_deployed.is_empty() {
            Rc::make_mut(&mut self.boot_contracts).extend(newly_deployed);
        }
    }

    pub fn encode(&mut self, cmd: &str) -> String {
        self.encode_result(cmd).unwrap_or_else(|error| error)
    }

    fn encode_result(&mut self, cmd: &str) -> Result<String, String> {
        let Some((_, snippet)) = cmd.split_once(' ') else {
            return Err("Usage: ::encode <expr>".red().to_string());
        };

        // `::encode` serializes what the expression evaluates to, so it has to
        // evaluate the code simnet actually runs — otherwise it encodes the
        // dead mainnet twin's values.
        // The rewrite is length-preserving, so the diagnostic spans below stay
        // valid.
        let snippet = &self.remap_user_snippet(snippet.to_string());

        let result = self.eval(snippet.to_string(), false);
        match result {
            Ok(annotated) => {
                let mut tx_bytes = vec![];
                let value = match annotated.into_inner().result {
                    EvaluationResult::Contract(contract_result) => {
                        if let Some(value) = contract_result.result {
                            value
                        } else {
                            return Ok("No value".to_string());
                        }
                    }
                    EvaluationResult::Snippet(snippet_result) => snippet_result.result,
                };
                if let Err(e) = value.consensus_serialize(&mut tx_bytes) {
                    return Err(format!("{e}").red().to_string());
                };
                let mut s = String::with_capacity(2 * tx_bytes.len());
                for byte in tx_bytes {
                    write!(s, "{byte:02x}").unwrap();
                }
                Ok(s.green().to_string())
            }
            Err(diagnostics) => {
                let lines: Vec<String> = snippet.split('\n').map(String::from).collect();
                let mut output: Vec<String> = diagnostics
                    .into_iter()
                    .flat_map(|d| output_diagnostic(&d, "encode", &lines))
                    .collect();
                output.push("encoding failed".into());
                Err(output.join("\n"))
            }
        }
    }

    pub fn decode(&mut self, cmd: &str) -> String {
        self.decode_result(cmd).unwrap_or_else(|error| error)
    }

    fn decode_result(&self, cmd: &str) -> Result<String, String> {
        let Some((_, byte_string)) = cmd.split_once(' ') else {
            return Err("Usage: ::decode <hex-bytes>".red().to_string());
        };
        let tx_bytes = match decode_hex(byte_string) {
            Ok(tx_bytes) => tx_bytes,
            Err(e) => return Err(format!("Parsing error: {e}").red().to_string()),
        };

        let value = match Value::consensus_deserialize(&mut &tx_bytes[..]) {
            Ok(value) => value,
            Err(e) => return Err(format!("{e}").red().to_string()),
        };

        Ok(format!("{}", value_to_string(&value).green()))
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub fn get_costs(&mut self, output: &mut Vec<String>, cmd: &str) -> Result<(), Vec<String>> {
        let Some((_, expr)) = cmd.split_once(' ') else {
            return Err(vec!["Usage: ::get_costs <expr>".red().to_string()]);
        };

        self.run_snippet(output, true, expr)
            .map(|_| ())
            .map_err(|_| std::mem::take(output))
    }

    pub fn get_accounts(&self) -> Option<String> {
        let accounts = self.interpreter.get_accounts();
        if accounts.is_empty() {
            return None;
        }

        let tokens = self.interpreter.get_tokens();
        let mut headers = vec!["Address".to_string()];
        for token in tokens.iter() {
            if token == "STX" {
                headers.push(String::from("uSTX"));
            } else {
                headers.push(String::from(token));
            }
        }

        let mut table = Table::new();
        table.add_row(headers);
        for account in accounts.iter() {
            let mut cells = vec![];

            if let Some(name) = self.get_account_name(account) {
                cells.push(format!("{account} ({name})"));
            } else {
                cells.push(account.to_string());
            }

            for token in tokens.iter() {
                let balance = self.interpreter.get_balance_for_account(account, token);
                cells.push(balance.to_string());
            }
            table.add_row(cells);
        }
        Some(table.to_string())
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub fn get_contracts(&self) -> Option<String> {
        use super::boot::{BOOT_MAINNET_ADDRESS, BOOT_TESTNET_ADDRESS, SBTC_MAINNET_ADDRESS};

        let contracts: Vec<_> = self
            .contracts
            .iter()
            .filter(|(contract_id, _)| {
                let contract_id_str = contract_id.to_string();
                !contract_id_str.starts_with(BOOT_TESTNET_ADDRESS)
                    && !contract_id_str.starts_with(BOOT_MAINNET_ADDRESS)
                    && !contract_id_str.starts_with(SBTC_MAINNET_ADDRESS)
            })
            .map(|(contract_id, contract)| {
                let contract_id_str = contract_id.to_string();
                let mut formatted_methods = vec![];
                for (method_name, method_args) in contract.function_args.iter() {
                    let formatted_args = if method_args.is_empty() {
                        String::new()
                    } else if method_args.len() == 1 {
                        format!(" {}", method_args.join(" "))
                    } else {
                        format!("\n    {}", method_args.join("\n    "))
                    };
                    formatted_methods.push(format!("({method_name}{formatted_args})"));
                }
                let formatted_spec = formatted_methods.join("\n");

                [contract_id_str, formatted_spec]
            })
            .collect();

        if contracts.is_empty() {
            return None;
        }

        let mut table = Table::new();
        table.add_row(["Contract identifier", "Public functions"]);
        table.add_rows(contracts);
        Some(table.to_string())
    }

    #[cfg(target_arch = "wasm32")]
    fn get_contracts(&self) -> Option<String> {
        if self.contracts.is_empty() {
            return None;
        }
        Some(
            self.contracts
                .keys()
                .map(|contract_id| contract_id.to_string())
                .collect::<Vec<String>>()
                .join("\n"),
        )
    }

    fn mint_stx(&mut self, command: &str) -> Result<String, String> {
        let args: Vec<_> = command.split(' ').collect();

        if args.len() != 3 {
            return Err("Usage: ::mint_stx <recipient address> <amount>"
                .red()
                .to_string());
        }

        let Ok(recipient) = PrincipalData::parse(args[1]) else {
            return Err("Unable to parse the address".red().to_string());
        };

        let Ok(amount) = args[2].parse::<u64>() else {
            return Err("Unable to parse the balance".red().to_string());
        };

        match self.interpreter.mint_stx_balance(recipient, amount) {
            Ok(msg) => Ok(msg.green().to_string()),
            Err(err) => Err(err.red().to_string()),
        }
    }

    pub fn parse_asset_identifier(
        default_deployer: &str,
        identifier: &str,
    ) -> Result<AssetIdentifier, AssetIdentifierParseError> {
        // parse asset identifier `contract_identifier.asset_name` into it's parts
        let Some(index) = identifier.rfind('.') else {
            return Err(AssetIdentifierParseError::NoPeriod);
        };

        if index == identifier.len() - 1 {
            return Err(AssetIdentifierParseError::EndsWithPeriod);
        }

        let (contract_identifier_str, asset_name_str) = identifier.split_at(index);

        let Ok(contract_identifier) =
            Self::desugar_contract_id(default_deployer, contract_identifier_str)
        else {
            return Err(AssetIdentifierParseError::ContractIdentifierParseError);
        };

        let Some(asset_name) = asset_name_str.strip_prefix('.') else {
            return Err(AssetIdentifierParseError::NoPrefixPeriod);
        };

        Ok(AssetIdentifier {
            contract_identifier,
            asset_name: ClarityName::try_from(asset_name)
                .map_err(|_| AssetIdentifierParseError::InvalidAssetName)?,
        })
    }

    /// Resolve a user-supplied asset identifier to the asset this session will
    /// actually move.
    ///
    /// The asset counterpart of [`Session::resolve_contract_id`]: minting
    /// `SP000....cost-voting.cost-vote-token` has to credit the same contract
    /// that a call through that spelling executes against, or the balance is
    /// credited to the dead twin and no call can observe it.
    pub fn resolve_asset_identifier(
        &self,
        default_deployer: &str,
        identifier: &str,
    ) -> Result<AssetIdentifier, AssetIdentifierParseError> {
        let mut asset = Self::parse_asset_identifier(default_deployer, identifier)?;
        if !self.interpreter.is_mainnet() {
            if let Some(remapped) = boot::remap_mainnet_boot_contract_id(&asset.contract_identifier)
            {
                asset.contract_identifier = remapped;
            }
        }
        Ok(asset)
    }

    fn mint_ft(&mut self, command: &str) -> Result<String, String> {
        let args: Vec<_> = command.split(' ').collect();

        if args.len() != 4 {
            return Err(
                "Usage: ::mint_ft <asset identifier> <recipient address> <amount>"
                    .red()
                    .to_string(),
            );
        }

        let asset_identifier = match self.resolve_asset_identifier(&self.get_tx_sender(), args[1]) {
            Ok(asset_identifier) => asset_identifier,
            Err(err) => {
                return Err(format!("Unable to parse the asset identifier: {err:?}")
                    .red()
                    .to_string())
            }
        };

        let Ok(recipient) = PrincipalData::parse(args[2]) else {
            return Err("Unable to parse the recipient address".red().to_string());
        };

        let Ok(amount) = args[3].parse::<u128>() else {
            return Err("Unable to parse the amount".red().to_string());
        };

        match self
            .interpreter
            .mint_ft_balance(&asset_identifier, &recipient, amount)
        {
            Ok(msg) => Ok(msg.green().to_string()),
            Err(err) => Err(err.red().to_string()),
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn display_doc(&self, command: &str) -> Result<String, String> {
        let keyword = command.trim_start_matches("::describe").trim();
        match docs::describe(keyword) {
            Some(doc) => Ok(doc.as_str().yellow().to_string()),
            None => Err("It looks like there aren't matches for your search"
                .red()
                .to_string()),
        }
    }

    pub fn get_performance_data(&self) -> Option<String> {
        if let Some(perf_hook) = &self.hooks.perf {
            perf_hook.get_buffer_data()
        } else {
            None
        }
    }

    pub fn clear_performance_buffer(&mut self) {
        if let Some(perf_hook) = &mut self.hooks.perf {
            perf_hook.clear_buffer();
        }
    }
}

#[cfg(not(target_arch = "wasm32"))]
fn display_index<I: Iterator<Item = &'static str>>(
    command: &str,
    prefix: &str,
    title: &str,
    index: fn(docs::ClarityVersions) -> I,
) -> Result<String, String> {
    let versions = match command.strip_prefix(prefix).unwrap_or_default().trim() {
        "" => docs::ClarityVersions::default(),
        args => args.parse().map_err(|err: String| err.red().to_string())?,
    };
    let names: Vec<_> = index(versions).collect();
    Ok(format!(
        "{title} in {versions} (`{prefix} <version|all>` to list another version)\n{}",
        names.join("\n").yellow()
    ))
}

#[derive(Debug, PartialEq)]
enum DecodeHexError {
    ParseError(ParseIntError),
    OddLength,
}

impl fmt::Display for DecodeHexError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            DecodeHexError::ParseError(e) => write!(f, "{e}"),
            DecodeHexError::OddLength => write!(f, "odd number of hex digits"),
        }
    }
}

impl From<ParseIntError> for DecodeHexError {
    fn from(err: ParseIntError) -> Self {
        DecodeHexError::ParseError(err)
    }
}

fn decode_hex(byte_string: &str) -> Result<Vec<u8>, DecodeHexError> {
    let byte_string_filtered: String = byte_string
        .trim_prefix("0x")
        .chars()
        .filter(|c| !c.is_whitespace())
        .collect();
    if !byte_string_filtered.len().is_multiple_of(2) {
        return Err(DecodeHexError::OddLength);
    }
    let result: Result<Vec<u8>, ParseIntError> = (0..byte_string_filtered.len())
        .step_by(2)
        .map(|i| u8::from_str_radix(&byte_string_filtered[i..i + 2], 16))
        .collect();
    match result {
        Ok(result) => Ok(result),
        Err(e) => Err(DecodeHexError::ParseError(e)),
    }
}

#[allow(clippy::items_after_test_module)]
#[cfg(test)]
mod tests {
    use clarinet_defaults::DEFAULT_EPOCH;
    use clarity::util::hash::hex_bytes;
    use clarity_types::types::TupleData;
    use indoc::{formatdoc, indoc};
    use stacks_codec::transaction::{
        FungibleConditionCode, PostConditionPrincipal, TransactionPostCondition,
        TransactionPostConditionMode,
    };

    use super::*;
    use crate::repl::boot::{BOOT_MAINNET_ADDRESS, BOOT_TESTNET_ADDRESS};
    use crate::repl::settings::Account;
    use crate::test_fixtures::clarity_contract::ClarityContractBuilder;

    #[test]
    fn lint_diagnostics_not_duplicated_in_execution_result() {
        use crate::analysis::linter::LintName;

        let mut settings = SessionSettings::default();
        settings
            .repl_settings
            .analysis
            .enable_lint(LintName::UnusedConst, Level::Warning);

        let mut session = Session::new_without_boot_contracts(settings);
        let snippet = "(define-constant UNUSED u1) (define-read-only (f) (ok u1))";
        let result = session.eval(snippet.into(), false).expect("valid contract");

        // The lint should fire
        assert!(!result.lint_diagnostics.is_empty());
        // Lint diagnostics should NOT be duplicated in execution_result.diagnostics
        assert!(result.diagnostics.is_empty());
    }

    #[test]
    fn a_data_var_defined_in_a_snippet_can_be_defined_again() {
        let mut session = Session::new_without_boot_contracts(SessionSettings::default());
        session
            .eval("(define-data-var my-number uint u0)".into(), false)
            .unwrap();
        session
            .eval("(define-data-var my-number uint u1)".into(), false)
            .expect("each snippet runs under its own contract name");
    }

    #[test]
    fn a_data_var_defined_in_a_snippet_does_not_block_a_contract_using_the_name() {
        let mut session = Session::new_without_boot_contracts(SessionSettings::default());
        session
            .eval("(define-data-var n uint u0)".into(), false)
            .unwrap();

        let snippet = "(define-data-var n uint u5) (define-read-only (get-n) (var-get n))";
        let deployed = session
            .eval(snippet.into(), false)
            .expect("contract deploys");
        let EvaluationResult::Contract(contract) = deployed.into_inner().result else {
            panic!("expected a contract");
        };
        let id = contract.contract.contract_identifier;
        assert_eq!(
            run_session_snippet(&mut session, &format!("(contract-call? '{id} get-n)")),
            Value::UInt(5)
        );
    }

    #[test]
    fn snippets_without_definitions_keep_the_contract_numbering() {
        let mut session = Session::new_without_boot_contracts(SessionSettings::default());
        run_session_snippet(&mut session, "(+ 1 2)");

        let deployed = session
            .eval("(define-read-only (f) u1)".into(), false)
            .unwrap();
        let EvaluationResult::Contract(contract) = deployed.into_inner().result else {
            panic!("expected a contract");
        };
        assert!(contract
            .contract
            .contract_identifier
            .ends_with(".contract-0"));
    }

    #[test]
    fn snippets_mentioning_define_in_strings_or_comments_keep_the_contract_numbering() {
        let mut session = Session::new_without_boot_contracts(SessionSettings::default());
        run_session_snippet(&mut session, "(print \"(define-\")");
        run_session_snippet(&mut session, ";; (define-data-var x uint u0)\n(+ 1 2)");

        let deployed = session
            .eval("(define-read-only (f) u1)".into(), false)
            .unwrap();
        let EvaluationResult::Contract(contract) = deployed.into_inner().result else {
            panic!("expected a contract");
        };
        assert!(contract
            .contract
            .contract_identifier
            .ends_with(".contract-0"));
    }

    #[track_caller]
    fn run_session_snippet(session: &mut Session, snippet: &str) -> Value {
        let annotated = session.eval(snippet.to_string(), false).unwrap();
        let res = match annotated.into_inner().result {
            EvaluationResult::Contract(_) => unreachable!(),
            EvaluationResult::Snippet(res) => res,
        };
        res.result
    }

    #[track_caller]
    fn assert_execution_result_value<E: std::fmt::Debug>(
        result: &Result<ExecutionResult, E>,
        expected_value: Value,
    ) {
        assert!(result.is_ok());
        let result = result.as_ref().unwrap();
        let result = match &result.result {
            EvaluationResult::Contract(_) => unreachable!(),
            EvaluationResult::Snippet(res) => res,
        };
        assert_eq!(result.result, expected_value);
    }

    #[test]
    fn initial_accounts() {
        let address = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let session = Session::new(SessionSettings {
            initial_accounts: vec![Account {
                address: address.to_owned(),
                balance: 1000000,
                name: "wallet_1".to_owned(),
            }],
            ..Default::default()
        });
        let balance = session.interpreter.get_balance_for_account(address, "STX");
        assert_eq!(balance, 1000000);
    }

    #[test]
    fn epoch_switch() {
        let mut session = Session::new(SessionSettings::default());
        session.update_epoch(StacksEpochId::Epoch20);
        let diags = session
            .eval("(slice? \"blockstack\" u5 u10)".into(), false)
            .unwrap_err();
        assert_eq!(
            diags[0].diagnostic.message,
            "use of unresolved function 'slice?'"
        );
        session.update_epoch(StacksEpochId::Epoch21);
        let annotated = session
            .eval("(slice? \"blockstack\" u5 u10)".into(), false)
            .unwrap();
        let res = match annotated.into_inner().result {
            EvaluationResult::Contract(_) => unreachable!(),
            EvaluationResult::Snippet(res) => res,
        };
        assert_eq!(
            res.result,
            Value::some(Value::string_ascii_from_bytes(b"stack".to_vec()).unwrap()).unwrap()
        );
    }

    #[test]
    fn test_parse_and_advance_stacks_chain_tip() {
        let mut session = Session::new(SessionSettings::default());
        let result = session.handle_command("::advance_stacks_chain_tip 1");
        assert_eq!(
            result,
            "advance_stacks_chain_tip can't be called in epoch lower than 3.0"
                .to_string()
                .red()
                .to_string()
        );
        session.handle_command("::set_epoch 3.0");
        let _ = session.handle_command("::advance_stacks_chain_tip 1");
        let new_height = session.handle_command("::get_stacks_block_height");
        assert_eq!(new_height, "Current height: 2");
    }

    #[test]
    fn test_parse_and_advance_burn_chain_tip_pre_epoch3() {
        let mut session = Session::new(SessionSettings::default());
        let result = session.handle_command("::advance_burn_chain_tip 1");
        assert_eq!(
            result,
            "new burn height: 1\nnew stacks height: 1"
                .to_string()
                .green()
                .to_string()
        );
        // before epoch 3 this acts the same as burn_chain_tip
        let result = session.handle_command("::advance_chain_tip 1");
        assert_eq!(
            result,
            "new burn height: 2\nnew stacks height: 2"
                .to_string()
                .green()
                .to_string()
        );
    }

    #[test]
    fn test_parse_and_advance_burn_chain_tip_epoch3() {
        let mut session = Session::new(SessionSettings::default());
        session.handle_command("::set_epoch 3.0");
        let result = session.handle_command("::advance_burn_chain_tip 1");
        assert_eq!(
            result,
            "new burn height: 2\nnew stacks height: 2"
                .to_string()
                .green()
                .to_string()
        );
        let new_height = session.handle_command("::get_stacks_block_height");
        assert_eq!(new_height, "Current height: 2");
        // advance_chain_tip will only affect stacks height in epoch 3 or greater
        let _ = session.handle_command("::advance_chain_tip 1");
        let new_height = session.handle_command("::get_stacks_block_height");
        assert_eq!(new_height, "Current height: 3");
        let new_height = session.handle_command("::get_burn_block_height");
        assert_eq!(new_height, "Current height: 2");
    }

    #[test]
    fn set_epoch_command() {
        let mut session = Session::new(SessionSettings::default());
        let initial_block_height = session.interpreter.get_block_height();
        let initial_epoch = session.handle_command("::get_epoch");
        assert_eq!(initial_epoch, "Current epoch: 2.05");

        // it can be lowered to 2.0
        // it's possible that in the future we want to start from 2.0 and forbid lowering the epoch
        // this test would have to be updated
        session.handle_command("::set_epoch 2.0");
        let current_epoch = session.handle_command("::get_epoch");
        assert_eq!(current_epoch, "Current epoch: 2.0");

        session.handle_command("::set_epoch 2.4");
        let current_epoch = session.handle_command("::get_epoch");
        assert_eq!(current_epoch, "Current epoch: 2.4");

        // changing epoch in 2.x does not impact the block height
        assert_eq!(session.interpreter.get_block_height(), initial_block_height);

        session.handle_command("::set_epoch 3.0");
        let current_epoch = session.handle_command("::get_epoch");
        assert_eq!(current_epoch, "Current epoch: 3.0");

        // changing epoch in 3.x increments the block height
        assert_eq!(
            session.interpreter.get_block_height(),
            initial_block_height + 1
        );

        // The deterministic default need not be the newest supported epoch.
        let supported_latest = DEFAULT_EPOCH.to_string();
        session.handle_command(&format!("::set_epoch {supported_latest}"));
        let current_epoch = session.handle_command("::get_epoch");
        assert_eq!(current_epoch, format!("Current epoch: {supported_latest}"));

        assert_eq!(StacksEpochId::ALL.last(), Some(&StacksEpochId::Epoch41));
        session.handle_command("::set_epoch 4.1");
        assert_eq!(session.handle_command("::get_epoch"), "Current epoch: 4.1");
        let result = session.handle_command("::set_epoch 4.2");
        assert!(
            result.contains("Usage:"),
            "expected usage error, got: {result}"
        );
        assert_eq!(session.handle_command("::get_epoch"), "Current epoch: 4.1");
    }

    #[test]
    fn encode_error() {
        let mut session = Session::new(SessionSettings::default());
        let result = session.encode("::encode { foo false }");
        assert_eq!(
            result,
            format!(
                "{} expected ':' after key in tuple\n{} encode:1:7\n{{ foo false }}\n      ^~~~~\nencoding failed",
                "error:".red().bold(),
                "-->".blue().bold()
            )
        );

        let result = session.encode("::encode (foo 1)");
        assert_eq!(
            result.split('\n').next().unwrap(),
            format!("{} use of unresolved function 'foo'", "error:".red().bold())
        );
    }

    #[test]
    fn decode_simple() {
        let mut session = Session::new(SessionSettings::default());

        let result = session.decode("::decode 0000000000000000 0000000000000000 2a");
        assert_eq!(result, "42".green().to_string());
    }

    #[test]
    fn decode_map() {
        let mut session = Session::new(SessionSettings::default());
        let result = session.decode("::decode 0x0c00000002036261720403666f6f0d0000000568656c6c6f");
        assert_eq!(result, "{ bar: false, foo: \"hello\" }".green().to_string());
    }

    #[test]
    fn decode_error() {
        let mut session = Session::new(SessionSettings::default());
        let result = session.decode("::decode 42");
        assert_eq!(
            result,
            "Failed to decode clarity value: DeserializationFailure(\"Bad type prefix\")"
                .red()
                .to_string()
        );

        let result = session.decode("::decode 4g");
        assert_eq!(
            result,
            "Parsing error: invalid digit found in string"
                .red()
                .to_string()
        );
    }

    #[test]
    fn clarity_epoch_mismatch() {
        let settings = SessionSettings::default();
        let mut session = Session::new(settings);
        let snippet = "(define-data-var x uint u0)";

        // can not use ClarityContractBuilder to build an invalid contract
        let contract = ClarityContract {
            code_source: ClarityCodeSource::ContractInMemory(snippet.to_string()),
            name: "should_error".parse().unwrap(),
            deployer: ContractDeployer::Address("ST000000000000000000002AMW42H".into()),
            clarity_version: ClarityVersion::Clarity2,
            epoch: Epoch::Specific(StacksEpochId::Epoch2_05),
            skip_analysis: false,
        };

        let result = session.deploy_contract(&contract, false, None, PostConditionCheck::Unchecked);
        assert!(result.is_err(), "Expected error for clarity mismatch");
    }

    #[test]
    fn deploy_contract_with_wrong_epoch() {
        let settings = SessionSettings::default();
        let mut session = Session::new(settings);

        session.update_epoch(StacksEpochId::Epoch24);

        let snippet = "(define-data-var x uint u0)";
        let contract = ClarityContractBuilder::new()
            .code_source(snippet.into())
            .epoch(StacksEpochId::Epoch25)
            .clarity_version(ClarityVersion::Clarity2)
            .build();

        let result = session.deploy_contract(&contract, false, None, PostConditionCheck::Unchecked);
        assert!(result.is_err());
        let err = result.unwrap_err();
        assert!(err.len() == 1);
        assert_eq!(
            err.first().unwrap().diagnostic.message,
            "contract epoch (2.5) does not match current epoch (2.4)"
        );
    }

    #[track_caller]
    fn principal(addr: &str) -> PrincipalData {
        PrincipalData::parse_standard_principal(addr)
            .expect("valid principal")
            .into()
    }

    /// Deploy `source` as a fresh contract and report the deployer's nonce
    /// before and after. Each call uses a distinct contract name so a test can
    /// deploy repeatedly without tripping the duplicate-contract rule.
    #[track_caller]
    fn deploy_and_read_nonce(
        session: &mut Session,
        deployer: &str,
        name: &str,
        source: &str,
    ) -> (
        u64,
        u64,
        Result<AnnotatedExecutionResult, Vec<LintDiagnostic>>,
    ) {
        let addr = principal(deployer);
        let before = session.get_nonce(&addr).unwrap();
        let contract = ClarityContractBuilder::new()
            .name(name)
            .deployer(deployer)
            .code_source(source.to_string())
            .build();
        let result = session.deploy_contract(&contract, false, None, PostConditionCheck::Unchecked);
        let after = session.get_nonce(&addr).unwrap();
        (before, after, result)
    }

    #[test]
    fn deploying_a_contract_bumps_the_deployer_nonce() {
        let mut session = Session::new(SessionSettings::default());
        let deployer = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let addr = principal(deployer);

        // Match the epoch `ClarityContractBuilder` defaults to.
        session.update_epoch(DEFAULT_EPOCH);

        assert_eq!(session.get_nonce(&addr).unwrap(), 0);

        for expected_nonce in 1..=2 {
            let contract = ClarityContractBuilder::new()
                .name(&format!("counter-{expected_nonce}"))
                .deployer(deployer)
                .build();
            session
                .deploy_contract(&contract, false, None, PostConditionCheck::Unchecked)
                .unwrap();

            assert_eq!(session.get_nonce(&addr).unwrap(), expected_nonce);
        }
    }

    #[test]
    fn a_rejected_deploy_does_not_bump_the_deployer_nonce() {
        let mut session = Session::new(SessionSettings::default());
        let deployer = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let addr = principal(deployer);

        session.update_epoch(StacksEpochId::Epoch24);

        // An epoch mismatch is rejected before execution, which is the simnet
        // analogue of an invalid transaction: mainnet consumes no nonce.
        let contract = ClarityContractBuilder::new()
            .deployer(deployer)
            .epoch(StacksEpochId::Epoch25)
            .clarity_version(ClarityVersion::Clarity2)
            .build();
        assert!(session
            .deploy_contract(&contract, false, None, PostConditionCheck::Unchecked)
            .is_err());

        assert_eq!(session.get_nonce(&addr).unwrap(), 0);
    }

    #[test]
    fn latest_epoch_rejects_older_clarity_versions_with_contract_name() {
        let mut session = Session::new_without_boot_contracts(SessionSettings {
            epoch_id: Some(StacksEpochId::Epoch41),
            ..SessionSettings::default()
        });
        let deployer = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let sender = session.get_tx_sender();
        let mut contract = ClarityContract {
            name: "pinned-contract".parse().unwrap(),
            code_source: ClarityCodeSource::ContractInMemory(
                "(define-public (hello) (ok true))".into(),
            ),
            deployer: ContractDeployer::Address(deployer.into()),
            clarity_version: ClarityVersion::Clarity6,
            epoch: Epoch::Latest,
            skip_analysis: false,
        };
        let contract_id = contract.expect_resolved_contract_identifier(None);

        for version in ClarityVersion::ALL
            .iter()
            .copied()
            .filter(|version| *version < ClarityVersion::Clarity7)
        {
            contract.clarity_version = version;
            for skip_analysis in [false, true] {
                contract.skip_analysis = skip_analysis;
                let error = session
                    .deploy_contract_with_inclusion(
                        &contract,
                        false,
                        None,
                        PostConditionCheck::Unchecked,
                        None,
                    )
                    .unwrap_err();
                assert_eq!(
                    error.inclusion,
                    crate::repl::interpreter::BlockInclusion::Rejected
                );
                assert_eq!(
                    error.diagnostics[0].diagnostic.message.to_string(),
                    format!("Contract `pinned-contract`: {version} can not be used with epoch 4.1")
                );
                assert_eq!(session.get_tx_sender(), sender);
                assert_eq!(session.get_nonce(&principal(deployer)).unwrap(), 0);
                assert!(!session.contracts.contains_key(&contract_id));
            }
        }

        session.update_epoch(StacksEpochId::Epoch40);
        contract.epoch = Epoch::Specific(StacksEpochId::Epoch40);
        contract.clarity_version = ClarityVersion::Clarity6;
        contract.skip_analysis = false;
        session
            .deploy_contract(&contract, false, None, PostConditionCheck::Unchecked)
            .unwrap();
        assert!(session.contracts.contains_key(&contract_id));
    }

    #[test]
    fn transient_deploy_is_rejected_before_changing_sender_nonce_or_state() {
        let mut session = Session::new_without_boot_contracts(SessionSettings {
            epoch_id: Some(StacksEpochId::Epoch41),
            ..SessionSettings::default()
        });
        let sender = session.get_tx_sender();
        let deployer = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        assert_ne!(sender, deployer);
        let mut contract = ClarityContractBuilder::new()
            .name("__transient")
            .deployer(deployer)
            .epoch(StacksEpochId::Epoch41)
            .clarity_version(ClarityVersion::Clarity7)
            .build();
        let contract_id = contract.expect_resolved_contract_identifier(None);

        for skip_analysis in [false, true] {
            contract.skip_analysis = skip_analysis;
            let error = session
                .deploy_contract_with_inclusion(
                    &contract,
                    false,
                    None,
                    PostConditionCheck::Unchecked,
                    None,
                )
                .unwrap_err();
            assert_eq!(
                error.inclusion,
                crate::repl::interpreter::BlockInclusion::Rejected
            );
            assert!(error.diagnostics[0]
                .diagnostic
                .message
                .contains("Transient contract not supported in Epoch 4.1"));
            assert_eq!(session.get_tx_sender(), sender);
            assert_eq!(session.get_nonce(&principal(deployer)).unwrap(), 0);
            assert!(!session.contracts.contains_key(&contract_id));
        }

        assert_eq!(
            run_session_snippet(&mut session, "(+ u1 u2)"),
            Value::UInt(3)
        );
        assert_eq!(session.get_tx_sender(), sender);
        assert_eq!(session.get_nonce(&principal(&sender)).unwrap(), 0);
    }

    #[test]
    fn boot_contracts_do_not_bump_a_nonce() {
        // Boot contracts are genesis state on mainnet, not transactions, and
        // they bypass `deploy_contract` entirely.
        let mut session = Session::new(SessionSettings {
            epoch_id: Some(StacksEpochId::Epoch41),
            ..SessionSettings::default()
        });

        for address in [BOOT_MAINNET_ADDRESS, BOOT_TESTNET_ADDRESS] {
            let id = QualifiedContractIdentifier::parse(&format!("{address}.pox-4")).unwrap();
            assert!(session.boot_contracts.contains_key(&id));
        }

        for addr in [BOOT_MAINNET_ADDRESS, BOOT_TESTNET_ADDRESS] {
            assert_eq!(session.get_nonce(&principal(addr)).unwrap(), 0);
        }
    }

    #[test]
    fn calling_a_contract_function_does_not_bump_a_nonce_on_its_own() {
        // A free call executes without consuming a nonce.
        let mut session = Session::new(SessionSettings::default());
        let sender = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let addr = principal(sender);

        session.update_epoch(DEFAULT_EPOCH);

        let contract = ClarityContractBuilder::new().deployer(sender).build();
        session
            .deploy_contract(&contract, false, None, PostConditionCheck::Unchecked)
            .unwrap();
        let after_deploy = session.get_nonce(&addr).unwrap();
        assert_eq!(after_deploy, 1, "the deploy itself is a transaction");

        // `get-x` is read-only and `incr` is public: neither bumps from here.
        for (method, expected) in [
            ("get-x", Value::UInt(0)),
            ("incr", Value::okay(Value::UInt(1)).unwrap()),
        ] {
            let result = session
                .call_contract_fn(
                    &format!("{sender}.contract"),
                    method,
                    vec![],
                    sender,
                    false,
                    false,
                    CallKind::NonceFree,
                    PostConditionCheck::Unchecked,
                )
                .unwrap_or_else(|e| panic!("{method} should execute: {e:?}"));

            // Assert the call really ran, so the nonce check below is not
            // vacuously true.
            match result.result {
                EvaluationResult::Snippet(res) => assert_eq!(res.result, expected),
                EvaluationResult::Contract(_) => unreachable!("not a deploy"),
            }
            assert_eq!(session.get_nonce(&addr).unwrap(), after_deploy);
        }
    }

    #[test]
    fn evaluating_a_snippet_does_not_bump_a_nonce() {
        // `eval` also backs bare REPL snippets and function-argument
        // evaluation, neither of which is a transaction.
        let mut session = Session::new(SessionSettings::default());
        let sender = principal(&session.get_tx_sender());

        let before = session.get_nonce(&sender).unwrap();
        session.eval_clarity_string("u1");
        let _ = session.eval("(+ 1 2)".to_string(), false);

        assert_eq!(session.get_nonce(&sender).unwrap(), before);
    }

    /// Constrain `address` to sending exactly `amount` uSTX, denying anything
    /// else it might move.
    fn sends_exactly(address: &str, amount: u64) -> PostConditionCheck {
        let PrincipalData::Standard(standard) = principal(address) else {
            unreachable!("BUG: not a standard principal");
        };

        PostConditionCheck::Checked {
            conditions: vec![TransactionPostCondition::STX(
                PostConditionPrincipal::Standard(standard.into()),
                FungibleConditionCode::SentEq,
                amount,
            )],
            mode: TransactionPostConditionMode::Deny,
            origin: principal(address),
        }
    }

    /// A funded session whose tx-sender is `sender`, at an epoch that supports
    /// every post-condition mode.
    fn funded_session(sender: &str) -> Session {
        let mut session = Session::new(SessionSettings::default());
        session.update_epoch(StacksEpochId::Epoch34);
        session
            .interpreter
            .mint_stx_balance(principal(sender), 1_000_000)
            .unwrap();
        session.set_tx_sender(sender);
        session
    }

    #[test]
    fn a_stx_transfer_with_post_conditions_is_rejected_before_execution() {
        let sender = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let recipient = "ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG";
        let mut session = funded_session(sender);

        let diagnostics = session
            .stx_transfer(1000, recipient, sends_exactly(sender, 1000))
            .expect_err("the transfer should be rejected");

        assert!(diagnostics.last().is_some_and(|d| d.diagnostic.message
            == "Invalid Stacks transaction: TokenTransfer transactions do not support post-conditions"));

        assert_eq!(
            session.interpreter.get_balance_for_account(sender, "STX"),
            1_000_000
        );
        assert_eq!(
            session
                .interpreter
                .get_balance_for_account(recipient, "STX"),
            0
        );
        assert_eq!(session.get_nonce(&principal(sender)).unwrap(), 0);
    }

    #[test]
    fn an_epoch_unsupported_post_condition_is_rejected_before_execution() {
        let sender = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let recipient = "ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG";
        let mut session = funded_session(sender);
        session.update_epoch(StacksEpochId::Epoch33);

        let originator_mode = PostConditionCheck::Checked {
            conditions: vec![],
            mode: TransactionPostConditionMode::Originator,
            origin: principal(sender),
        };

        let diagnostics = session
            .stx_transfer(1000, recipient, originator_mode)
            .expect_err("the transfer should be rejected");
        assert!(diagnostics
            .last()
            .is_some_and(|d| d.diagnostic.message.contains("Invalid Stacks transaction")));

        // Rejected rather than aborted: nothing ran, so no nonce was consumed.
        assert_eq!(
            session.interpreter.get_balance_for_account(sender, "STX"),
            1_000_000
        );
        assert_eq!(session.get_nonce(&principal(sender)).unwrap(), 0);
    }

    #[test]
    fn stx_transfer_bumps_the_sender_nonce() {
        let mut session = Session::new(SessionSettings::default());
        let sender = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let recipient = "ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG";
        let addr = principal(sender);

        session
            .interpreter
            .mint_stx_balance(addr.clone(), 1_000_000)
            .unwrap();
        session.set_tx_sender(sender);

        assert_eq!(session.get_nonce(&addr).unwrap(), 0);

        session
            .stx_transfer(1000, recipient, PostConditionCheck::Unchecked)
            .unwrap();

        assert_eq!(session.get_nonce(&addr).unwrap(), 1);
        // The recipient sent nothing, so it owes no nonce.
        assert_eq!(session.get_nonce(&principal(recipient)).unwrap(), 0);
    }

    #[test]
    fn native_stx_transfer_gates_recipient_name_length_at_epoch_41() {
        for epoch in [StacksEpochId::Epoch40, StacksEpochId::Epoch41] {
            for name_len in [40, 41] {
                let mut session = Session::new_without_boot_contracts(SessionSettings {
                    epoch_id: Some(epoch),
                    ..SessionSettings::default()
                });
                let sender = session.get_tx_sender();
                let addr = principal(&sender);
                let recipient = format!(
                    "ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG.{}",
                    "a".repeat(name_len)
                );
                session
                    .interpreter
                    .mint_stx_balance(addr.clone(), 1000)
                    .unwrap();
                let result = session.stx_transfer(100, &recipient, PostConditionCheck::Unchecked);
                if epoch == StacksEpochId::Epoch41 && name_len == 41 {
                    result.unwrap_err();
                    assert_eq!(session.get_nonce(&addr).unwrap(), 0);
                    assert_eq!(
                        session.interpreter.get_balance_for_account(&sender, "STX"),
                        1000
                    );
                    assert_eq!(
                        session
                            .interpreter
                            .get_balance_for_account(&recipient, "STX"),
                        0
                    );
                } else {
                    result.unwrap();
                    assert_eq!(session.get_nonce(&addr).unwrap(), 1);
                    assert_eq!(
                        session.interpreter.get_balance_for_account(&sender, "STX"),
                        900
                    );
                    assert_eq!(
                        session
                            .interpreter
                            .get_balance_for_account(&recipient, "STX"),
                        100
                    );
                }
            }
        }
    }

    #[test]
    fn contract_call_rejects_a_target_that_cannot_be_published() {
        let sender = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        // Unlike names carried in values, this limit predates epoch 4.1.
        let mut session = Session::new_without_boot_contracts(SessionSettings {
            epoch_id: Some(StacksEpochId::Epoch40),
            ..SessionSettings::default()
        });
        let mut call = |name_len: usize| {
            session
                .call_contract_fn(
                    &format!("{sender}.{}", "a".repeat(name_len)),
                    "run",
                    vec![],
                    sender,
                    false,
                    false,
                    CallKind::Transaction,
                    PostConditionCheck::Unchecked,
                )
                .unwrap_err()
        };
        // A call to a missing contract is mined and fails.
        assert!(call(40).inclusion.is_included());
        let error = call(41);
        assert!(!error.inclusion.is_included());
        let message = &error.diagnostics[0].diagnostic.message;
        assert!(
            message.contains("is 41 bytes long, the limit is 40"),
            "{message}"
        );
        assert_eq!(session.get_nonce(&principal(sender)).unwrap(), 1);
    }

    #[test]
    fn contract_call_gates_argument_name_length_at_epoch_41() {
        let sender = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let addr = principal(sender);
        for epoch in [StacksEpochId::Epoch40, StacksEpochId::Epoch41] {
            let mut session = Session::new_without_boot_contracts(SessionSettings {
                epoch_id: Some(epoch),
                ..SessionSettings::default()
            });
            let contract = ClarityContractBuilder::new()
                .name("echo")
                .deployer(sender)
                .code_source("(define-public (echo (who (optional principal))) (ok who))".into())
                .epoch(epoch)
                .clarity_version(ClarityVersion::default_for_epoch(epoch))
                .build();
            session
                .deploy_contract(&contract, false, None, PostConditionCheck::Unchecked)
                .unwrap();

            for name_len in [40, 41] {
                let nonce = session.get_nonce(&addr).unwrap();
                let who =
                    PrincipalData::parse(&format!("{sender}.{}", "a".repeat(name_len))).unwrap();
                // Nested, like the node's check.
                let arg = Value::some(Value::Principal(who)).unwrap();
                let result = session.call_contract_fn(
                    &format!("{sender}.echo"),
                    "echo",
                    vec![arg],
                    sender,
                    false,
                    false,
                    CallKind::Transaction,
                    PostConditionCheck::Unchecked,
                );
                if epoch == StacksEpochId::Epoch41 && name_len == 41 {
                    let error = result.unwrap_err();
                    assert!(!error.inclusion.is_included());
                    assert!(error.diagnostics[0].diagnostic.message.contains(
                        "Contract call argument contains a contract name longer than 40"
                    ));
                    assert_eq!(session.get_nonce(&addr).unwrap(), nonce);
                } else {
                    result.unwrap();
                    assert_eq!(session.get_nonce(&addr).unwrap(), nonce + 1);
                }
            }
        }
    }

    #[test]
    fn deploy_rejects_an_identifier_deployer_that_cannot_be_published() {
        let deployer = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        // Unlike names carried in values, this limit predates epoch 4.1.
        let epoch = StacksEpochId::Epoch40;
        let mut session = Session::new_without_boot_contracts(SessionSettings {
            epoch_id: Some(epoch),
            ..SessionSettings::default()
        });
        let mut contract = ClarityContractBuilder::new()
            .name(&"a".repeat(40))
            .deployer(deployer)
            .epoch(epoch)
            .clarity_version(ClarityVersion::default_for_epoch(epoch))
            .build();
        let mut deploy = |contract: &ClarityContract| {
            session.deploy_contract_with_inclusion(
                contract,
                false,
                None,
                PostConditionCheck::Unchecked,
                None,
            )
        };
        deploy(&contract).unwrap();

        // The identifier's name is the one published, and it is not typed.
        contract.deployer = ContractDeployer::ContractIdentifier(
            QualifiedContractIdentifier::parse(&format!("{deployer}.{}", "a".repeat(41))).unwrap(),
        );
        let error = deploy(&contract).unwrap_err();
        assert!(!error.inclusion.is_included());
        let message = &error.diagnostics[0].diagnostic.message;
        assert!(
            message.contains("is 41 bytes long, the limit is 40"),
            "{message}"
        );
        // Only the first deploy was charged.
        assert_eq!(session.get_nonce(&principal(deployer)).unwrap(), 1);
    }

    #[test]
    fn an_underfunded_native_stx_transfer_is_rejected_without_a_nonce() {
        let mut session = Session::new(SessionSettings::default());
        let sender = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let addr = principal(sender);
        session.set_tx_sender(sender);
        let error = session
            .stx_transfer(
                1000,
                "ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG",
                PostConditionCheck::Unchecked,
            )
            .expect_err("stacks-node rejects an underfunded TokenTransfer");
        assert_eq!(error[0].diagnostic.level, Level::Error);
        assert!(error[0]
            .diagnostic
            .message
            .contains("Invalid TokenTransfer"));
        assert_eq!(session.get_nonce(&addr).unwrap(), 0);
    }

    #[test]
    fn a_zero_amount_native_stx_transfer_is_rejected_without_a_nonce() {
        let mut session = Session::new(SessionSettings::default());
        let sender = session.get_tx_sender();
        let addr = principal(&sender);
        session
            .interpreter
            .mint_stx_balance(addr.clone(), 1000)
            .unwrap();
        let error = session
            .stx_transfer(
                0,
                "ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG",
                PostConditionCheck::Unchecked,
            )
            .expect_err("stacks-node rejects a zero-amount TokenTransfer");
        assert_eq!(error[0].diagnostic.level, Level::Error);
        assert!(error[0]
            .diagnostic
            .message
            .contains("Invalid TokenTransfer"));
        assert_eq!(session.get_nonce(&addr).unwrap(), 0);
    }

    #[test]
    fn a_native_stx_self_transfer_is_rejected_without_a_nonce() {
        let mut session = Session::new(SessionSettings::default());
        let sender = session.get_tx_sender();
        let addr = principal(&sender);
        session
            .interpreter
            .mint_stx_balance(addr.clone(), 1000)
            .unwrap();
        let error = session
            .stx_transfer(100, &sender, PostConditionCheck::Unchecked)
            .unwrap_err();
        assert_eq!(error[0].diagnostic.level, Level::Error);
        assert!(error[0]
            .diagnostic
            .message
            .contains("Invalid TokenTransfer"));
        assert_eq!(session.get_nonce(&addr).unwrap(), 0);
        assert_eq!(
            session.interpreter.get_balance_for_account(&sender, "STX"),
            1000
        );
        // The Clarity function in a snippet still returns its ordinary response.
        let snippet = session
            .eval("(stx-transfer? u100 tx-sender tx-sender)".into(), false)
            .unwrap();
        let EvaluationResult::Snippet(result) = snippet.execution_result.result else {
            panic!()
        };
        assert!(matches!(result.result, Value::Response(ref response) if !response.committed));
    }

    #[test]
    fn a_call_to_a_contract_that_was_never_deployed_is_still_included() {
        // Simnet reports this through an internal metadata error, but mainnet's
        // equivalent `NoSuchContract` failure is included.
        let mut session = Session::new(SessionSettings::default());
        let sender = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";

        session.update_epoch(DEFAULT_EPOCH);

        let failure = session
            .call_contract_fn(
                &format!("{sender}.never-deployed"),
                "whatever",
                vec![],
                sender,
                false,
                false,
                CallKind::NonceFree,
                PostConditionCheck::Unchecked,
            )
            .expect_err("a call to a missing contract must fail");

        assert!(
            failure.inclusion.is_included(),
            "mainnet mines a call to a missing contract and charges its nonce"
        );
    }

    #[test]
    fn a_transaction_whose_nonce_cannot_be_recorded_does_not_commit() {
        // Overflow injects a charge failure without requiring remote data. The
        // transfer and nonce must roll back together.
        let mut session = Session::new(SessionSettings::default());
        let sender = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let recipient = "ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG";
        let addr = principal(sender);

        session
            .interpreter
            .mint_stx_balance(addr.clone(), 1_000_000)
            .unwrap();
        session.set_tx_sender(sender);
        session.interpreter.force_nonce(&addr, u64::MAX);

        let sender_before = session.interpreter.get_balance_for_account(sender, "STX");

        let diagnostics = session
            .stx_transfer(1000, recipient, PostConditionCheck::Unchecked)
            .expect_err("a transfer whose nonce cannot be recorded is not a success");

        let message = &diagnostics.last().expect("a diagnostic").diagnostic.message;
        assert!(
            message.contains("nonce overflow"),
            "the failure must name its cause, got: {message}"
        );

        assert_eq!(
            session.interpreter.get_balance_for_account(sender, "STX"),
            sender_before,
            "the transfer must be rolled back with the nonce, not left committed"
        );
        assert_eq!(
            session
                .interpreter
                .get_balance_for_account(recipient, "STX"),
            0,
            "the recipient must not have been paid by a transaction that failed"
        );
        assert_eq!(
            session.get_nonce(&addr).unwrap(),
            u64::MAX,
            "and the nonce must not have moved either"
        );
    }

    #[test]
    fn a_contract_call_whose_nonce_cannot_be_recorded_does_not_commit() {
        let mut session = Session::new(SessionSettings::default());
        let sender = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let addr = principal(sender);

        session.update_epoch(DEFAULT_EPOCH);

        let contract = ClarityContractBuilder::new().deployer(sender).build();
        session
            .deploy_contract(&contract, false, None, PostConditionCheck::Unchecked)
            .unwrap();
        let contract_id = format!("{sender}.contract");

        // Only now, so the deploy above is unaffected.
        session.interpreter.force_nonce(&addr, u64::MAX);

        session
            .call_contract_fn(
                &contract_id,
                "incr",
                vec![],
                sender,
                false,
                false,
                CallKind::Transaction,
                PostConditionCheck::Unchecked,
            )
            .expect_err("a call whose nonce cannot be recorded is not a success");

        // A failed nonce charge must also roll back `incr`'s data-var update.
        let result = session
            .call_contract_fn(
                &contract_id,
                "get-x",
                vec![],
                sender,
                false,
                false,
                CallKind::NonceFree,
                PostConditionCheck::Unchecked,
            )
            .expect("a read-only call charges nothing and still works");
        match result.result {
            EvaluationResult::Snippet(res) => assert_eq!(
                res.result,
                Value::UInt(0),
                "the call must be rolled back with the nonce it could not record"
            ),
            EvaluationResult::Contract(_) => unreachable!("not a deploy"),
        }
    }

    #[test]
    fn a_deploy_that_fails_at_runtime_bumps_the_deployer_nonce() {
        let mut session = Session::new(SessionSettings::default());
        let deployer = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        session.update_epoch(DEFAULT_EPOCH);

        // Divide by zero at the top level: `Runtime` → `Acceptable` → included.
        let (before, after, result) =
            deploy_and_read_nonce(&mut session, deployer, "div-zero", "(/ u1 u0)");
        let error = result.expect_err("the deploy must still be reported failed");
        assert_eq!(error[0].diagnostic.level, Level::Error);
        assert!(error[0].diagnostic.message.contains("DivisionByZero"));
        assert!(error[0].lint_name.is_none());
        assert_eq!(after, before + 1, "divide-by-zero is included in a block");

        // `unwrap-panic` on `none`: `EarlyReturn` → `Acceptable` → included.
        let (before, after, result) =
            deploy_and_read_nonce(&mut session, deployer, "panics", "(unwrap-panic none)");
        assert!(result.is_err(), "the deploy must still be reported failed");
        assert_eq!(after, before + 1, "unwrap-panic is included in a block");
    }

    #[test]
    fn a_deploy_that_fails_analysis_bumps_the_deployer_nonce() {
        let mut session = Session::new(SessionSettings::default());
        let deployer = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        session.update_epoch(DEFAULT_EPOCH);

        // An ordinary type error is not `rejectable_in_epoch`, so mainnet mines
        // the deploy and it fails. This is the case the deploy path gets wrong
        // without `handle_clarity_analysis_error`, since it never routes through
        // the runtime classifier.
        let (before, after, result) = deploy_and_read_nonce(
            &mut session,
            deployer,
            "bad-types",
            "(define-read-only (f) (no-such-function u1))",
        );
        assert!(result.is_err(), "the deploy must still be reported failed");
        assert_eq!(after, before + 1, "an analysis failure is included");
    }

    #[test]
    fn a_deploy_that_fails_to_parse_bumps_the_deployer_nonce() {
        let mut session = Session::new(SessionSettings::default());
        let deployer = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        session.update_epoch(DEFAULT_EPOCH);

        // An ordinary syntax error is not `rejectable_in_epoch` either.
        let (before, after, result) = deploy_and_read_nonce(
            &mut session,
            deployer,
            "unbalanced",
            "(define-read-only (f)",
        );
        assert!(result.is_err(), "the deploy must still be reported failed");
        assert_eq!(after, before + 1, "an ordinary parse failure is included");
    }

    #[test]
    fn a_rejectable_parse_error_outranks_a_non_rejectable_analysis_error() {
        // Before epoch 3.4, excessive nesting is rejectable but a type error is
        // included. Parsing must therefore determine the nonce disposition.
        // Put the nesting second so the partial AST also contains the type error;
        // otherwise the test would pass even if analysis ran first.
        let deep = format!("{}u1{}", "(+ u1 ".repeat(200), ")".repeat(200));
        let bad_types = "(define-read-only (b) (no-such-function u1))";

        let deploy = |epoch: StacksEpochId, name: &str, source: &str| {
            let mut session = Session::new(SessionSettings::default());
            let deployer = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
            session.update_epoch(epoch);
            let addr = principal(deployer);
            let before = session.get_nonce(&addr).unwrap();
            let contract = ClarityContractBuilder::new()
                .name(name)
                .deployer(deployer)
                .epoch(epoch)
                .clarity_version(ClarityVersion::default_for_epoch(epoch))
                .code_source(source.to_string())
                .build();
            let result =
                session.deploy_contract(&contract, false, None, PostConditionCheck::Unchecked);
            let after = session.get_nonce(&addr).unwrap();
            assert!(
                result.is_err(),
                "{epoch} {name}: the deploy must fail, or the nonce assertion is vacuous"
            );
            after - before
        };

        for epoch in [StacksEpochId::Epoch25, StacksEpochId::Epoch30] {
            // Ensure the individual errors receive different dispositions.
            assert_eq!(
                deploy(epoch, "types-only", bad_types),
                1,
                "{epoch}: a type error alone is not rejectable, so mainnet mines it"
            );
            assert_eq!(
                deploy(
                    epoch,
                    "deep-only",
                    &format!("(define-read-only (d) {deep})")
                ),
                0,
                "{epoch}: a depth error alone is rejectable, so mainnet drops it"
            );

            // Parsing takes precedence when both errors are present.
            assert_eq!(
                deploy(
                    epoch,
                    "both",
                    &format!("{bad_types}\n(define-read-only (d) {deep})")
                ),
                0,
                "{epoch}: the rejectable parse error must outrank the analysis error"
            );
        }

        // From epoch 3.4, this depth error is included and consumes a nonce.
        let epoch = StacksEpochId::Epoch34;
        assert_eq!(
            deploy(
                epoch,
                "both-late-epoch",
                &format!("{bad_types}\n(define-read-only (d) {deep})")
            ),
            1,
            "{epoch}: depth errors are no longer rejectable, so this is mined"
        );
    }

    #[test]
    fn test_eval_clarity_string() {
        let mut session = Session::new(SessionSettings::default());
        let epoch = StacksEpochId::Epoch25;
        session.update_epoch(epoch);

        let result = session.eval_clarity_string("u1");
        assert_eq!(result, Value::UInt(1));

        let result = session.eval_clarity_string("(+ 1 2)");
        assert_eq!(result, Value::Int(3));

        let result = session.eval_clarity_string("(list u1 u2)");
        assert_eq!(
            result,
            Value::cons_list_unsanitized(vec![Value::UInt(1), Value::UInt(2)]).unwrap()
        );

        let result = session.eval_clarity_string("0x01");
        assert_eq!(result, Value::buff_from_byte(0x01));
    }

    #[test]
    fn evaluate_at_block() {
        let mut session = Session::new(SessionSettings::default());

        session.handle_command("::set_epoch 2.5");

        // setup contract state
        #[rustfmt::skip]
        let snippet = indoc!("
            (define-data-var x uint u0)
            (define-read-only (get-x)
                (var-get x))
            (define-public (incr)
                (begin
                    (var-set x (+ (var-get x) u1))
                    (ok (var-get x))))
        ");

        let contract = ClarityContract {
            code_source: ClarityCodeSource::ContractInMemory(snippet.to_string()),
            name: "contract".parse().unwrap(),
            deployer: ContractDeployer::Address("ST000000000000000000002AMW42H".into()),
            clarity_version: ClarityVersion::Clarity2,
            epoch: Epoch::Specific(StacksEpochId::Epoch25),
            skip_analysis: false,
        };

        let _ = session.deploy_contract(&contract, false, None, PostConditionCheck::Unchecked);

        // assert data-var is set to 0
        assert_eq!(
            session
                .process_console_input("(contract-call? .contract get-x)")
                .1[0],
            "u0".green().to_string()
        );

        // advance chain tip and test at-block
        let _ = session.advance_chain_tip(10000);
        assert_eq!(
            session
                .process_console_input("(contract-call? .contract get-x)")
                .1[0],
            "u0".green().to_string()
        );
        session.process_console_input("(contract-call? .contract incr)");
        assert_eq!(
            session
                .process_console_input("(contract-call? .contract get-x)")
                .1[0],
            "u1".green().to_string()
        );

        assert_eq!(session.process_console_input("(at-block (unwrap-panic (get-block-info? id-header-hash u0)) burn-block-height)").1[0], "u0".green().to_string());
        assert_eq!(session.process_console_input("(at-block (unwrap-panic (get-block-info? id-header-hash u5000)) burn-block-height)").1[0], "u4999".green().to_string());

        assert_eq!(session.process_console_input("(at-block (unwrap-panic (get-block-info? id-header-hash u0)) (contract-call? .contract get-x))").1[0], "u0".green().to_string());
        assert_eq!(session.process_console_input("(at-block (unwrap-panic (get-block-info? id-header-hash u5000)) (contract-call? .contract get-x))").1[0], "u0".green().to_string());

        // advance chain tip again and test at-block
        // do this twice to make sure that the lookup table is being updated properly
        session.advance_chain_tip(10);
        session.advance_chain_tip(10);

        assert_eq!(
            session
                .process_console_input("(contract-call? .contract get-x)")
                .1[0],
            "u1".green().to_string()
        );
        session.process_console_input("(contract-call? .contract incr)");
        assert_eq!(
            session
                .process_console_input("(contract-call? .contract get-x)")
                .1[0],
            "u2".green().to_string()
        );
        assert_eq!(session.process_console_input("(at-block (unwrap-panic (get-block-info? id-header-hash u10000)) (contract-call? .contract get-x))").1[0], "u1".green().to_string());

        session.handle_command("::set_epoch 3.1");

        let _ = session.advance_burn_chain_tip(10000);

        assert_eq!(session.process_console_input("(at-block (unwrap-panic (get-stacks-block-info? id-header-hash u19000)) burn-block-height)").1[0], "u20021".green().to_string());
    }

    #[test]
    fn can_deploy_a_contract() {
        let settings = SessionSettings::default();
        let mut session = Session::new(settings);
        session.update_epoch(DEFAULT_EPOCH);

        // deploy default contract
        let contract = ClarityContractBuilder::default().build();
        let result = session.deploy_contract(&contract, false, None, PostConditionCheck::Unchecked);
        assert!(result.is_ok());
    }

    #[test]
    fn can_call_boot_contract_fn() {
        let settings = SessionSettings::default();
        let mut session = Session::new(settings);
        session.update_epoch(StacksEpochId::Epoch25);

        // call pox4 get-info
        let result = session.call_contract_fn(
            format!("{BOOT_MAINNET_ADDRESS}.pox-4").as_str(),
            "get-pox-info",
            vec![],
            BOOT_TESTNET_ADDRESS,
            false,
            false,
            CallKind::NonceFree,
            PostConditionCheck::Unchecked,
        );
        assert_execution_result_value(
            &result,
            Value::okay(Value::Tuple(
                TupleData::from_data(vec![
                    (ClarityName::from_literal("min-amount-ustx"), Value::UInt(0)),
                    (ClarityName::from_literal("reward-cycle-id"), Value::UInt(0)),
                    (
                        ClarityName::from_literal("prepare-cycle-length"),
                        Value::UInt(50),
                    ),
                    (
                        ClarityName::from_literal("first-burnchain-block-height"),
                        Value::UInt(0),
                    ),
                    (
                        ClarityName::from_literal("reward-cycle-length"),
                        Value::UInt(1050),
                    ),
                    (
                        ClarityName::from_literal("total-liquid-supply-ustx"),
                        Value::UInt(0),
                    ),
                ])
                .unwrap(),
            ))
            .unwrap(),
        );
    }

    #[test]
    fn pox_5_deploys_and_is_callable_in_epoch_40() {
        use crate::repl::boot::BOOT_MAINNET_ADDRESS;

        // Session::new deploys sbtc-token stubs + boot contracts (including pox-5)
        let mut session = Session::new(SessionSettings::default());

        // Advance through epochs to reach Epoch 4.0
        for epoch in [
            StacksEpochId::Epoch25,
            StacksEpochId::Epoch30,
            StacksEpochId::Epoch34,
            StacksEpochId::Epoch40,
        ] {
            session.update_epoch(epoch);
            session.advance_burn_chain_tip(10);
        }

        // Initialize pox-5 burnchain parameters (mimics stacks-core's
        // initialize_epoch_4_0)
        let args = vec![
            Value::UInt(0),   // first-burn-height
            Value::UInt(10),  // prepare-cycle-length
            Value::UInt(100), // reward-cycle-length
            Value::UInt(1),   // begin-pox5-reward-cycle
        ];
        let result = session.call_contract_fn(
            &format!("{BOOT_MAINNET_ADDRESS}.pox-5"),
            "set-burnchain-parameters",
            args,
            BOOT_MAINNET_ADDRESS,
            false,
            false,
            CallKind::NonceFree,
            PostConditionCheck::Unchecked,
        );
        assert_execution_result_value(&result, Value::okay(Value::Bool(true)).unwrap());

        // Verify pox-5 is callable: read the first reward cycle
        let result = session.call_contract_fn(
            &format!("{BOOT_MAINNET_ADDRESS}.pox-5"),
            "get-first-pox-5-reward-cycle",
            vec![],
            BOOT_MAINNET_ADDRESS,
            false,
            false,
            CallKind::NonceFree,
            PostConditionCheck::Unchecked,
        );
        assert_execution_result_value(&result, Value::UInt(1));

        // Verify pox-5 is callable: read the current reward cycle
        let result = session.call_contract_fn(
            &format!("{BOOT_MAINNET_ADDRESS}.pox-5"),
            "current-pox-reward-cycle",
            vec![],
            BOOT_MAINNET_ADDRESS,
            false,
            false,
            CallKind::NonceFree,
            PostConditionCheck::Unchecked,
        );
        assert!(result.is_ok());
    }

    #[test]
    fn can_call_public_contract_fn() {
        let settings = SessionSettings::default();
        let mut session = Session::new(settings);
        session.update_epoch(DEFAULT_EPOCH);

        // deploy default contract
        let contract = ClarityContractBuilder::default().build();
        let _ = session.deploy_contract(&contract, false, None, PostConditionCheck::Unchecked);

        let result = session.call_contract_fn(
            "contract",
            "incr",
            vec![],
            &session.get_tx_sender(),
            false,
            false,
            CallKind::NonceFree,
            PostConditionCheck::Unchecked,
        );
        assert_execution_result_value(&result, Value::okay(Value::UInt(1)).unwrap());

        let result = session.call_contract_fn(
            "contract",
            "get-x",
            vec![],
            &session.get_tx_sender(),
            false,
            false,
            CallKind::NonceFree,
            PostConditionCheck::Unchecked,
        );
        assert_execution_result_value(&result, Value::UInt(1));
    }

    #[test]
    fn current_block_info_is_none() {
        let settings = SessionSettings::default();
        let mut session = Session::new(settings);
        session.update_epoch(StacksEpochId::Epoch25);
        session.advance_chain_tip(5);
        let result = run_session_snippet(&mut session, "(get-block-info? time block-height)");
        assert_eq!(result, Value::none());
    }

    #[test]
    fn block_time_is_realistic_in_epoch_2_5() {
        let settings = SessionSettings::default();
        let mut session = Session::new(settings);
        session.update_epoch(StacksEpochId::Epoch25);

        session.advance_chain_tip(4);

        let result = run_session_snippet(&mut session, "(get-block-info? time u2)");
        let Ok(Some(Value::UInt(time_block_1))) = result.expect_optional() else {
            panic!("Unexpected result");
        };

        let result = run_session_snippet(&mut session, "(get-block-info? time u3)");
        let Ok(Some(Value::UInt(time_block_2))) = result.expect_optional() else {
            panic!("Unexpected result");
        };

        assert!(time_block_2 - time_block_1 == 600);
    }

    #[test]
    fn burn_block_height_behavior_epoch2_5() {
        let mut session = Session::new(SessionSettings::default());
        session.update_epoch(StacksEpochId::Epoch25);

        let snippet = [
            "(define-read-only (get-burn (height uint))",
            "  (let ((id (unwrap-panic (get-block-info? id-header-hash height))))",
            "    (at-block id burn-block-height)))",
        ]
        .join("\n");

        let contract = ClarityContractBuilder::new()
            .code_source(snippet)
            .clarity_version(ClarityVersion::Clarity2)
            .epoch(StacksEpochId::Epoch25)
            .build();

        session
            .deploy_contract(&contract, false, None, PostConditionCheck::Unchecked)
            .unwrap();
        session.advance_burn_chain_tip(10);

        let result = run_session_snippet(&mut session, "block-height");
        assert_eq!(result, Value::UInt(10));
        let result = run_session_snippet(&mut session, "burn-block-height");
        assert_eq!(result, Value::UInt(9));
        let result = run_session_snippet(
            &mut session,
            format!("(contract-call? .{} get-burn u6)", contract.name).as_str(),
        );
        assert_eq!(result, Value::UInt(5));
    }

    #[test]
    fn get_burn_block_info_past() {
        let settings = SessionSettings::default();
        let mut session = Session::new(settings);
        session.update_epoch(StacksEpochId::Epoch30);

        session.advance_burn_chain_tip(10);

        let result = run_session_snippet(&mut session, "(get-burn-block-info? header-hash u10)");
        let expected_header_hash =
            hex_bytes("02e51c71171ecd6467c472e11374c5a5ae882f8591c8d2b8ba24d916680f3e8a").unwrap();
        assert_eq!(
            result,
            Value::some(Value::buff_from(expected_header_hash).unwrap()).unwrap()
        );
        let result = run_session_snippet(&mut session, "(get-burn-block-info? header-hash u9)");
        let expected_header_hash =
            hex_bytes("02128940fbe65bd02156e79e09b8f84cf889c7353c9cd16e7f43a3f60902ca90").unwrap();
        assert_eq!(
            result,
            Value::some(Value::buff_from(expected_header_hash).unwrap()).unwrap()
        );
    }

    #[test]
    fn burn_block_height_behavior_epoch3_0() {
        // test that clarinet preserves the 3.0 and 3.1 special behavior of burn-block-height
        // https://github.com/stacks-network/stacks-core/pull/5524
        let mut session = Session::new(SessionSettings::default());
        session.update_epoch(StacksEpochId::Epoch30);

        let snippet = [
            "(define-read-only (get-burn (height uint))",
            "  (let ((id (unwrap-panic (get-stacks-block-info? id-header-hash height))))",
            "    (at-block id burn-block-height)))",
        ]
        .join("\n");

        let contract = ClarityContractBuilder::new()
            .code_source(snippet)
            .clarity_version(ClarityVersion::Clarity3)
            .epoch(StacksEpochId::Epoch30)
            .build();

        session
            .deploy_contract(&contract, false, None, PostConditionCheck::Unchecked)
            .unwrap();
        session.advance_burn_chain_tip(10);

        let result = run_session_snippet(&mut session, "stacks-block-height");
        assert_eq!(result, Value::UInt(11));
        let result = run_session_snippet(&mut session, "burn-block-height");
        assert_eq!(result, Value::UInt(11));
        let result = run_session_snippet(
            &mut session,
            format!("(contract-call? .{} get-burn u8)", contract.name).as_str(),
        );
        assert_eq!(result, Value::UInt(11));
    }

    #[test]
    fn burn_block_height_behavior_epoch3_0_contract_in_2_5() {
        let mut session = Session::new(SessionSettings::default());
        session.update_epoch(StacksEpochId::Epoch25);

        let snippet = [
            "(define-read-only (get-burn (height uint))",
            "  (let ((id (unwrap-panic (get-block-info? id-header-hash height))))",
            "    (at-block id burn-block-height)))",
        ]
        .join("\n");

        let contract = ClarityContractBuilder::new()
            .name("contract-2-5")
            .code_source(snippet)
            .clarity_version(ClarityVersion::Clarity2)
            .epoch(StacksEpochId::Epoch25)
            .build();

        session
            .deploy_contract(&contract, false, None, PostConditionCheck::Unchecked)
            .unwrap();
        session.advance_burn_chain_tip(10);

        session.update_epoch(StacksEpochId::Epoch30);

        session.advance_burn_chain_tip(10);

        let result = run_session_snippet(&mut session, "stacks-block-height");
        assert_eq!(result, Value::UInt(21));

        // calling a 2.5 contract in epoch 3.0 has the same behavior as epoch 2.5

        let result = run_session_snippet(
            &mut session,
            format!("(contract-call? .{} get-burn u8)", contract.name).as_str(),
        );
        assert_eq!(result, Value::UInt(7));

        let result = run_session_snippet(
            &mut session,
            format!("(contract-call? .{} get-burn u18)", contract.name).as_str(),
        );
        assert_eq!(result, Value::UInt(21));
    }

    #[test]
    fn test_parse_and_set_tx_sender() {
        let settings = SessionSettings::default();
        let mut session = Session::new(settings);
        let sender = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let result = session.process_console_input(&format!("::set_tx_sender    {sender}"));
        assert!(result.1[0].contains(sender));

        let result = session.process_console_input(&format!("::set_tx_sender {sender}     "));
        assert!(result.1[0].contains(sender));
    }

    #[test]
    fn test_call_contract_fn_undefined_function() {
        let settings = SessionSettings::default();
        let mut session = Session::new(settings);
        session.update_epoch(DEFAULT_EPOCH);

        // deploy a simple contract
        let contract = ClarityContractBuilder::default().build();
        let _ = session.deploy_contract(&contract, false, None, PostConditionCheck::Unchecked);

        // try to call a non-existent function
        let result = session.call_contract_fn(
            "contract",
            "doesnt-exist",
            vec![],
            &session.get_tx_sender(),
            false,
            false,
            CallKind::NonceFree,
            PostConditionCheck::Unchecked,
        );

        assert!(result.is_err());
        let diagnostics = result.unwrap_err().diagnostics;
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(
            diagnostics[0].diagnostic.message,
            format!(
                "Function 'doesnt-exist' does not exist on contract '{}.contract'",
                session.get_tx_sender()
            )
        );
    }

    #[test]
    fn contract_call_errors_name_the_contract_and_function() {
        let mut session = Session::new(SessionSettings::default());
        session.update_epoch(DEFAULT_EPOCH);
        let sender = session.get_tx_sender();
        let contract = ClarityContractBuilder::default()
            .code_source("(define-private (hidden) (ok true))".into())
            .build();
        session
            .deploy_contract(&contract, false, None, PostConditionCheck::Unchecked)
            .unwrap();

        let call = |session: &mut Session, contract: &str, function: &str| {
            let diagnostics = session
                .call_contract_fn(
                    contract,
                    function,
                    vec![],
                    &sender,
                    false,
                    false,
                    CallKind::Transaction,
                    PostConditionCheck::Unchecked,
                )
                .unwrap_err()
                .diagnostics;
            diagnostics[0].diagnostic.message.to_string()
        };

        assert_eq!(
            call(&mut session, "contract", "hidden"),
            format!("Function 'hidden' on contract '{sender}.contract' is not public")
        );
        assert_eq!(
            call(&mut session, "missing", "hidden"),
            format!("Contract '{sender}.missing' does not exist")
        );
    }

    #[test]
    fn test_parse_asset_identifier() {
        // S1G2081040G2081040G2081040G208105NK8PE5.contract.ctb
        assert_eq!(
            Err(AssetIdentifierParseError::NoPeriod),
            Session::parse_asset_identifier("", "S1G2081040G2081040G2081040G208105NK8PE5")
        );

        assert_eq!(
            Err(AssetIdentifierParseError::ContractIdentifierParseError),
            Session::parse_asset_identifier("", "S1G2081040G2081040G2081040G208105NK8PE5.contract")
        );

        assert_eq!(
            Err(AssetIdentifierParseError::ContractIdentifierParseError),
            Session::parse_asset_identifier("", ".contract.ctb")
        );
        assert!(Session::parse_asset_identifier(
            "S1G2081040G2081040G2081040G208105NK8PE5",
            ".contract.ctb",
        )
        .is_ok());

        assert_eq!(
            Err(AssetIdentifierParseError::EndsWithPeriod),
            Session::parse_asset_identifier(
                "",
                "S1G2081040G2081040G2081040G208105NK8PE5.contract.ctb.",
            )
        );

        assert!(Session::parse_asset_identifier(
            "",
            "S1G2081040G2081040G2081040G208105NK8PE5.contract.ctb",
        )
        .is_ok());

        // Invalid asset names: ClarityName must start with a letter and only
        // contain `[a-zA-Z0-9-_!?+<>=/*]`
        assert_eq!(
            Err(AssetIdentifierParseError::InvalidAssetName),
            Session::parse_asset_identifier(
                "",
                "S1G2081040G2081040G2081040G208105NK8PE5.contract.1starts-with-digit",
            )
        );
        assert_eq!(
            Err(AssetIdentifierParseError::InvalidAssetName),
            Session::parse_asset_identifier(
                "",
                "S1G2081040G2081040G2081040G208105NK8PE5.contract.bad@char",
            )
        );
    }

    #[test]
    fn test_mint_ft() {
        let settings = SessionSettings::default();
        let mut session = Session::new(settings);
        session.update_epoch(DEFAULT_EPOCH);

        let token_name = "ctb";
        let src = formatdoc!(
            r#"
            (define-fungible-token {token_name})
            (define-private (test-mint)
                (ft-mint? ctb u100 tx-sender)
            )
            (test-mint)"#
        );
        let contract = ClarityContractBuilder::default().code_source(src).build();
        let deploy_result =
            session.deploy_contract(&contract, false, None, PostConditionCheck::Unchecked);
        assert!(deploy_result.is_ok());
        let ExecutionResult { result, .. } = deploy_result.unwrap().into_inner();

        let contract_identifier_str =
            if let EvaluationResult::Contract(contract_evaluation_result) = result {
                contract_evaluation_result.contract.contract_identifier
            } else {
                panic!("didn't get EvaluationResult::Contract");
            };

        let contract_identifier = QualifiedContractIdentifier::parse(&contract_identifier_str)
            .expect("failed to parse QualifiedContractIdentifier from {contract_identifier_str}");

        let asset_identifier = format!("{contract_identifier_str}.{token_name}");

        let recipient = contract_identifier.issuer.to_string();

        // more than 4 tokens
        let cmd = format!("::mint_ft {asset_identifier} {recipient} 1000 foo");
        let result = session.handle_command(&cmd);
        println!("{result}");

        // unable to parse asset identifier
        let cmd = format!("::mint_ft ._-{asset_identifier} {recipient} 1000");
        let result = session.handle_command(&cmd);
        println!("{result}");

        // unable to parse recipient address
        let cmd = format!("::mint_ft {asset_identifier} {recipient}. 1000");
        let result = session.handle_command(&cmd);
        println!("{result}");

        // unable to parse recipient address
        let cmd = format!("::mint_ft {asset_identifier} {recipient}XXX 1000");
        let result = session.handle_command(&cmd);
        println!("{result}");

        // unable to parse amount
        let cmd = format!("::mint_ft {asset_identifier} {recipient} -1");
        let result = session.handle_command(&cmd);
        println!("{result}");

        let cmd = format!("::mint_ft {asset_identifier} {recipient} 1000");
        let result = session.handle_command(&cmd);
        println!("{result}");

        // we should be able to skip the deployer part of the contract identifier
        let index = asset_identifier.find('.').unwrap();
        let (_, short_asset_identifier) = asset_identifier.split_at(index);
        let cmd = format!("::mint_ft {short_asset_identifier} {recipient} 10000");
        let result = session.handle_command(&cmd);
        println!("{result}");

        let asset_identifier = Session::parse_asset_identifier("", &asset_identifier).unwrap();

        // we minted 100 when we deployed the contract then 1000 + 10000 in the session cmd
        // if any of the expected failures succeeded, this will fail
        let balance = session
            .interpreter
            .get_balance_for_account(&recipient, &asset_identifier.sugared());
        assert_eq!(balance, 11100);
    }

    fn count_boot_contracts_with_interface(
        boot_contracts: &ExecutionResultMap,
    ) -> (usize, Vec<String>) {
        let mut count = 0;
        let mut missing = Vec::new();
        for (id, result) in boot_contracts {
            match result {
                Ok(exec_result) => match &exec_result.result {
                    EvaluationResult::Contract(ref c) => {
                        if c.contract.analysis.contract_interface.is_some() {
                            count += 1;
                        } else {
                            missing.push(format!("{id} (Contract but no interface)"));
                        }
                    }
                    EvaluationResult::Snippet(_) => {
                        missing.push(format!("{id} (Snippet)"));
                    }
                },
                Err(e) => {
                    missing.push(format!(
                        "{id} (Err: {})",
                        e.iter()
                            .map(|d| d.diagnostic.message.to_string())
                            .collect::<Vec<_>>()
                            .join(", ")
                    ));
                }
            }
        }
        (count, missing)
    }

    #[test]
    fn test_boot_contract_interface_count_at_epoch24() {
        let mut session = Session::new(SessionSettings::default());

        session.advance_chain_tip(1);
        session.update_epoch(StacksEpochId::Epoch24);

        let (count, missing) = count_boot_contracts_with_interface(&session.boot_contracts);
        if !missing.is_empty() {
            println!("Missing from interface at Epoch24:");
            for m in &missing {
                println!("  {m}");
            }
        }
        // 9 names × 2 addresses = 18 (genesis has no functions; no sbtc at Epoch24)
        assert_eq!(
            count, 18,
            "Expected 18 boot contracts with interface at Epoch24, missing: {missing:?}"
        );
    }

    #[test]
    fn test_boot_contract_interface_count_at_epoch31() {
        let mut session = Session::new(SessionSettings::default());

        session.advance_chain_tip(1);
        session.update_epoch(StacksEpochId::Epoch24);
        session.advance_chain_tip(1);
        session.update_epoch(StacksEpochId::Epoch31);

        let (count, missing) = count_boot_contracts_with_interface(&session.boot_contracts);
        if !missing.is_empty() {
            println!("Missing from interface at Epoch31:");
            for m in &missing {
                println!("  {m}");
            }
        }
        // 12 names × 2 addresses + 3 sbtc = 27 (genesis has no functions)
        assert_eq!(
            count, 27,
            "Expected 27 boot contracts with interface at Epoch31, missing: {missing:?}"
        );
    }

    /// An unguarded fork would leak boot contracts between clones; an
    /// unconditional one would lose the sharing that makes `clone` cheap.
    #[test]
    fn update_epoch_forks_the_boot_set_it_shares_with_a_clone() {
        let mut base = Session::new(SessionSettings::default());
        base.advance_chain_tip(1);
        base.update_epoch(StacksEpochId::Epoch24);
        let at_epoch24 = base.boot_contracts.len();

        let mut clone = base.clone();
        clone.advance_chain_tip(1);
        clone.update_epoch(StacksEpochId::Epoch31);

        assert!(
            clone.boot_contracts.len() > at_epoch24,
            "Epoch31 installs boot contracts Epoch24 does not"
        );
        assert_eq!(
            base.boot_contracts.len(),
            at_epoch24,
            "a clone advancing its epoch must not add boot contracts to the session it came from"
        );

        // A transition that installs nothing must leave the two sharing.
        let mut idle = base.clone();
        idle.update_epoch(StacksEpochId::Epoch24);
        assert!(
            Rc::ptr_eq(&idle.boot_contracts, &base.boot_contracts),
            "a no-op epoch transition must not fork the shared boot set"
        );
    }

    #[test]
    fn enable_logger_hook_all_sets_hook() {
        let mut settings = SessionSettings::default();
        settings.repl_settings.log_print_events = LogPrintEvents::All;
        let mut session = Session::new_without_boot_contracts(settings);

        session.enable_logger_hook();
        if let Some(hook) = &session.hooks.logger {
            assert_eq!(hook.mode, LogPrintEvents::All);
        } else {
            panic!("logger_hook is None");
        }
    }
}
