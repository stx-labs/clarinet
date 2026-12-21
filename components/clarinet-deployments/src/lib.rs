use std::collections::{BTreeMap, BTreeSet, HashMap, VecDeque};

pub mod contract_remaps;
pub mod diagnostic_digest;
#[cfg(not(target_arch = "wasm32"))]
pub mod onchain;
pub mod project_contracts;
mod requirement_fetch;
pub mod requirements;
pub mod source_remap;
pub mod types;
pub mod yaml;

use std::fmt;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use clarinet_defaults::DEFAULT_EPOCH;
use clarinet_files::{paths, FileAccessor, NetworkManifest, ProjectManifest, StacksNetwork};
use clarity::types::StacksEpochId;
use clarity::util::hash::Sha256Sum;
use clarity::vm::analysis::contract_interface_builder::ContractInterface;
use clarity::vm::ast::ContractAST;
use clarity::vm::diagnostic::Diagnostic;
use clarity::vm::types::{PrincipalData, QualifiedContractIdentifier};
use clarity::vm::{ClarityVersion, EvaluationResult, ExecutionResult, Value};
use clarity_repl::analysis::ast_dependency_detector::{ASTDependencyDetector, DependencySet};
use clarity_repl::analysis::LintDiagnostic;
use clarity_repl::repl::boot::{
    get_boot_contract_epoch_and_clarity_version, get_boot_contracts_data_with_overrides,
    remap_mainnet_boot_principals, BOOT_MAINNET_PRINCIPAL, BOOT_TESTNET_PRINCIPAL,
    SBTC_BOOT_CONTRACTS, SBTC_MAINNET_ADDRESS, SBTC_TOKEN_ASSET_IDENTIFIER,
    SBTC_TOKEN_MAINNET_ADDRESS,
};
use clarity_repl::repl::contract_name::DeployableContractName;
use clarity_repl::repl::post_conditions::PostConditionCheck;
use clarity_repl::repl::session::{AnnotatedExecutionResult, CallKind, ExecutionResultMap};
use clarity_repl::repl::{
    ClarityCodeSource, ClarityContract, ClarityInterpreter, ContractDeployer, Session,
    SessionSettings,
};
use clarity_repl::ueprint;
use clarity_repl::utils::{remove_env_simnet, Environment};
pub use requirement_fetch::FetchRetries;
pub use types::CachedContractAST;
use types::{
    ContractPublishSpecification, DeploymentGenerationArtifacts, EmulatedContractCallSpecification,
    EpochSpec, RemapPrincipals, RequirementPublishSpecification, StxTransferSpecification,
    TransactionSpecification,
};

use self::types::{
    DeploymentSpecification, EmulatedContractPublishSpecification, GenesisSpecification,
    TransactionPlanSpecification, TransactionsBatchSpecification, WalletSpecification,
};

/// The `remap-principals` a simnet plan records for a rewritten contract.
///
/// Simnet deploys the boot contracts under both addresses, but its chain state
/// is testnet-flavored: stacks-core's PoX handler keys off
/// `GlobalContext::mainnet`, so `stack-stx` through `SP000....pox-N` never
/// locked any STX. Rewriting the principal at deployment time means the
/// deployed code calls the `ST000...` contract directly, and recording it in
/// the plan keeps the rewrite inspectable instead of hidden in the interpreter.
fn boot_remap_principals() -> RemapPrincipals {
    BTreeMap::from([(
        BOOT_MAINNET_PRINCIPAL.clone(),
        BOOT_TESTNET_PRINCIPAL.clone(),
    )])
}

/// Applies the boot rewrite to `source` in place and returns the marker to
/// record, empty when the source references no mainnet boot contract.
fn remap_source_boot_principals(source: &mut String) -> RemapPrincipals {
    remap_mainnet_boot_principals(source)
        .map(|remapped| {
            *source = remapped;
            boot_remap_principals()
        })
        .unwrap_or_default()
}

/// The source to deploy for `tx`.
///
/// A non-empty `remap_principals` means this contract is due the boot rewrite.
/// It is set by the plan generator, and by
/// [`setup_session_with_deployment`] for contracts and requirements whose plan
/// predates the field. Both setters gate on simnet execution, so an on-chain
/// `clarinet check` pass reaches this function with an empty marker and
/// deploys its source verbatim.
///
/// The rewrite is re-derived from the source rather than replayed from the
/// recorded pairs, which is what makes a plan re-read from disk (where
/// `source` comes straight off the `.clar` file and no pre-built AST is passed
/// along) deploy the same code the generator produced. It is idempotent, so
/// the in-memory path, already rewritten before its AST was built, is
/// unaffected. Since the pairs are not replayed, a plan recording anything
/// other than the boot pair is reported rather than silently reinterpreted.
///
/// `mxs` breaks the tie when the two disagree: a plan can be generated without
/// mainnet execution simulation and then deployed with it switched on (the CLI
/// can be told to use the on-disk plan verbatim). Mainnet addresses are the
/// correct ones to keep in that case, so the recorded remap is skipped.
fn source_for_emulated_publish(tx: &EmulatedContractPublishSpecification, mxs: bool) -> String {
    if tx.remap_principals.is_empty() {
        return tx.source.clone();
    }

    if mxs {
        ueprint!(
            "Warning: {} records a boot-contract remap but mainnet execution simulation is \
             enabled; keeping the mainnet principals. Regenerate the deployment plan to silence \
             this.",
            tx.location.display()
        );
        return tx.source.clone();
    }

    if tx.remap_principals != boot_remap_principals() {
        ueprint!(
            "Warning: {} records a principal remap that is not the mainnet-to-testnet boot \
             mapping. Only the boot mapping is applied; the recorded entries are ignored.",
            tx.location.display()
        );
    }

    remap_mainnet_boot_principals(&tx.source).unwrap_or_else(|| tx.source.clone())
}

/// Prepare a session from an already-built deployment plan.
///
/// `environment` selects which code the plan describes, and must match the one
/// the plan was generated for. `clarinet check` runs both: the simnet pass
/// analyses what simnet will execute, the on-chain pass what will really be
/// published. Only the former is due the boot rewrite — see
/// the `backfill_legacy_boot_remap` gate below.
pub fn setup_session_with_deployment(
    manifest: &ProjectManifest,
    deployment: &mut DeploymentSpecification,
    contracts_asts: Option<&BTreeMap<QualifiedContractIdentifier, ContractAST>>,
    enable_analysis: bool,
    environment: Environment,
) -> DeploymentGenerationArtifacts {
    let mut session = initiate_session_from_manifest(manifest);
    if !enable_analysis {
        session
            .interpreter
            .repl_settings
            .analysis
            .disable_all_lints();
    }

    // Older plans carry no marker, and requirements lacked one until they were
    // remapped too, so it is re-derived here: a plan loaded from disk then
    // describes the same code a freshly generated one would.
    //
    // The gate is deliberately narrower than the generator's, which skips the
    // rewrite for any remote-data session. The session is built first because
    // only it knows which chain a remote session follows: `remote_data.enabled`
    // says the session is remote, not that it is mainnet, and a testnet-backed
    // one is testnet-flavored exactly like simnet.
    //
    // Restricted to plans with no pre-built AST, which is exactly the
    // load-from-disk case this exists for. A caller that passes `contracts_asts`
    // just generated the plan, so the generator has already decided — and
    // marking a contract here would make publish time rewrite a source whose
    // AST was built before the rewrite. `run_with_terms` executes the AST, so
    // that would leave the two disagreeing.
    let backfill_legacy_boot_remap = environment == Environment::Simnet
        && contracts_asts.is_none()
        && !session.interpreter.is_mainnet();

    // Mark contracts that should skip analysis:
    // - All contracts when analysis is globally disabled
    // - Contracts not in the project manifest (requirements)
    // - Contracts excluded by include/exclude filters in analysis settings
    for batch in deployment.plan.batches.iter_mut() {
        for tx in batch.transactions.iter_mut() {
            if let TransactionSpecification::EmulatedContractPublish(ref mut spec) = tx {
                // Without this, a plan loaded from disk silently deploys
                // mainnet boot principals and the PoX lock goes missing again.
                // A source that references no mainnet boot contract is
                // skipped — marking it would claim a rewrite that
                // `source_for_emulated_publish` would not perform.
                if backfill_legacy_boot_remap
                    && spec.remap_principals.is_empty()
                    && remap_mainnet_boot_principals(&spec.source).is_some()
                {
                    spec.remap_principals = boot_remap_principals();
                }

                // The marker means "simnet executes this", so the on-chain
                // pass has to drop it: a saved `default.simnet-plan.yaml`
                // already carries it, and `clarinet check` loads that same
                // file for both environments. Leaving it would rewrite
                // `SP000...` to `ST000...` at publish time and analyse simnet
                // code in the pass that exists to analyse what really ships.
                if environment == Environment::OnChain {
                    spec.remap_principals.clear();
                }

                let is_project_contract = manifest.contracts_settings.contains_key(&spec.location);
                if !enable_analysis || !is_project_contract {
                    spec.skip_analysis = true;
                } else if let Ok(relative) = spec.location.strip_prefix(&manifest.root_dir) {
                    if !manifest
                        .repl_settings
                        .analysis
                        .should_analyze(&relative.to_string_lossy())
                    {
                        spec.skip_analysis = true;
                    }
                }
            }
        }
    }

    let contracts = update_session_with_deployment_plan(&mut session, deployment, contracts_asts);

    let deps = BTreeMap::new();
    let mut diags = HashMap::new();
    let mut lint_diags = HashMap::new();
    let mut results_values = HashMap::new();
    let mut asts = BTreeMap::new();
    let mut contracts_analysis = HashMap::new();
    let mut success = true;
    for (contract_id, res) in contracts.into_iter() {
        match res {
            Ok(annotated) => {
                let AnnotatedExecutionResult {
                    execution_result,
                    lint_diagnostics,
                } = annotated;
                lint_diags.insert(contract_id.clone(), lint_diagnostics);
                diags.insert(contract_id.clone(), execution_result.diagnostics);
                if let EvaluationResult::Contract(contract_result) = execution_result.result {
                    results_values.insert(contract_id.clone(), contract_result.result);
                    asts.insert(contract_id.clone(), contract_result.contract.ast);
                    contracts_analysis.insert(contract_id, contract_result.contract.analysis);
                }
            }
            Err(errors) => {
                success = false;
                // Keep lint identities in the lint channel.
                let (lint_diagnostics, diagnostics): (Vec<_>, Vec<_>) =
                    errors.into_iter().partition(|d| d.lint_name.is_some());
                lint_diags.insert(contract_id.clone(), lint_diagnostics);
                diags.insert(
                    contract_id,
                    diagnostics.into_iter().map(Diagnostic::from).collect(),
                );
            }
        }
    }

    DeploymentGenerationArtifacts {
        asts,
        deps,
        diags,
        lint_diags,
        results_values,
        success,
        session,
        analysis: contracts_analysis,
        ast_cache_entries: None,
    }
}

/// The account that publishes the contracts with no deployer of their own.
pub(crate) const DEFAULT_DEPLOYER: &str = "deployer";

/// The interface of the contract that `result` published, if it published one.
pub fn contract_interface_from_result(
    result: &ExecutionResult,
) -> Option<(QualifiedContractIdentifier, ContractInterface)> {
    let EvaluationResult::Contract(contract) = &result.result else {
        return None;
    };
    let analysis = &contract.contract.analysis;
    let interface = analysis.contract_interface.clone()?;
    Some((analysis.contract_identifier.clone(), interface))
}

pub fn session_settings_from_manifest(manifest: &ProjectManifest) -> SessionSettings {
    SessionSettings {
        repl_settings: manifest.repl_settings.clone(),
        disk_cache_enabled: true,
        cache_location: Some(manifest.project.cache_location.clone()),
        override_boot_contracts_source: manifest
            .project
            .override_boot_contracts_source
            .iter()
            .map(|(name, entry)| (name.clone(), entry.source.clone()))
            .collect(),
        ..Default::default()
    }
}

pub fn initiate_session_from_manifest(manifest: &ProjectManifest) -> Session {
    Session::new(session_settings_from_manifest(manifest))
}

fn update_session_with_genesis_accounts(
    session: &mut Session,
    deployment: &DeploymentSpecification,
) {
    if let Some(ref spec) = deployment.genesis {
        let addresses: Vec<_> = spec.wallets.iter().map(|w| w.address.clone()).collect();
        session.interpreter.save_genesis_accounts(addresses);

        for wallet in spec.wallets.iter() {
            let _ = session.interpreter.mint_stx_balance(
                wallet.address.clone().into(),
                wallet.balance.try_into().unwrap(),
            );
            if wallet.name == DEFAULT_DEPLOYER {
                session.set_tx_sender(&wallet.address.to_string());
            }
        }
    }
}

/// `sbtc-token` is a boot contract from the sBTC activation epoch onward, so it
/// is absent below that epoch and in remote-data sessions. The second lookup
/// covers a plan that publishes it at the sBTC address itself.
fn is_sbtc_token_deployed(session: &Session) -> bool {
    session
        .boot_contracts
        .contains_key(&SBTC_TOKEN_MAINNET_ADDRESS)
        || session.contracts.contains_key(&SBTC_TOKEN_MAINNET_ADDRESS)
}

/// Credit the `sbtc_balance` configured for each genesis wallet, writing the
/// balance and total supply straight into the datastore like genesis STX.
fn fund_genesis_accounts_with_sbtc(session: &mut Session, deployment: &DeploymentSpecification) {
    let Some(spec) = deployment.genesis.as_ref() else {
        return;
    };

    let mut funded_wallets = spec
        .wallets
        .iter()
        .filter(|wallet| wallet.sbtc_balance > 0)
        .peekable();
    if funded_wallets.peek().is_none() {
        return;
    }

    if !is_sbtc_token_deployed(session) {
        let (sbtc_epoch, _) = get_boot_contract_epoch_and_clarity_version("sbtc-token");
        ueprint!(
            "Warning: unable to mint the configured sbtc_balance: {} is not deployed in this \
             session. The sBTC contracts require epoch {sbtc_epoch} or later.",
            *SBTC_TOKEN_MAINNET_ADDRESS
        );
        return;
    }

    for wallet in funded_wallets {
        if let Err(reason) = session.interpreter.mint_ft_balance(
            &SBTC_TOKEN_ASSET_IDENTIFIER,
            &wallet.address.clone().into(),
            wallet.sbtc_balance,
        ) {
            ueprint!(
                "Warning: unable to mint {} sBTC to {}: {reason}",
                wallet.sbtc_balance,
                wallet.address
            );
        }
    }
}

static IMPLICIT_BATCH: TransactionsBatchSpecification = TransactionsBatchSpecification {
    id: 0,
    transactions: Vec::new(),
    epoch: None,
};

/// An empty plan pins no epoch, leaving the session on the datastore default
/// (2.05) — before every boot contract that matters; [`IMPLICIT_BATCH`] routes
/// it through the same epoch fallback. Excluded for remote-data sessions: their
/// state comes from the network, and `update_epoch` would install the boot
/// contracts `Session::new` deliberately skipped.
fn plan_batches(
    remote_data_enabled: bool,
    deployment: &DeploymentSpecification,
) -> &[TransactionsBatchSpecification] {
    if deployment.plan.batches.is_empty() && !remote_data_enabled {
        std::slice::from_ref(&IMPLICIT_BATCH)
    } else {
        &deployment.plan.batches
    }
}

fn batch_epoch(batch: &TransactionsBatchSpecification) -> StacksEpochId {
    batch.epoch.map(Into::into).unwrap_or(DEFAULT_EPOCH)
}

/// Reads no contract source, which is what [`BaseSessionCache`] exploits.
fn prepare_session_for_deployment_plan(
    session: &mut Session,
    deployment: &DeploymentSpecification,
) {
    update_session_with_genesis_accounts(session, deployment);

    let remote_data_enabled = session.settings.repl_settings.remote_data.enabled;
    if let Some(batch) = plan_batches(remote_data_enabled, deployment).first() {
        session.advance_chain_tip(1);
        session.update_epoch(batch_epoch(batch));
    }
}

/// A session advanced by [`prepare_session_for_deployment_plan`] *for a specific
/// deployment*. Both halves matter: [`resume_session_with_deployment_plan`] skips
/// the first batch's tip and epoch advance on the grounds that `prepare` already
/// performed it, so a session that skipped `prepare` leaves the plan with no boot
/// contracts, and a session prepared for a *different* plan silently runs this one
/// at the other's epoch and genesis state.
///
/// Neither is reachable from outside this module: the type is private, and
/// [`BaseSessionCache::run_deployment_plan`] is the only way in — it names the
/// deployment once and hands it to both halves itself.
struct PreparedSession(Session);

/// Everything `prepare_session_for_deployment_plan` reads: equal keys mean equal
/// base sessions.
///
/// One input is deliberately left out: the datastore seeds its genesis block
/// time from `Utc::now()`, so a reused base replays the plan at the simulated
/// time of the save that built it rather than the current one. Keying on it
/// would defeat the cache — every key would differ — and the only observable
/// difference is a contract reading block time during its own deployment, where
/// a frozen clock is the more reproducible of the two. Callers that need a live
/// clock per run must build their own session rather than take one from here.
#[derive(Clone, PartialEq)]
struct BaseSessionKey {
    settings: SessionSettings,
    genesis: Option<GenesisSpecification>,
    first_batch_epoch: Option<StacksEpochId>,
}

impl BaseSessionKey {
    fn new(settings: SessionSettings, deployment: &DeploymentSpecification) -> Self {
        let first_batch_epoch =
            plan_batches(settings.repl_settings.remote_data.enabled, deployment)
                .first()
                .map(batch_epoch);
        Self {
            settings,
            genesis: deployment.genesis.clone(),
            first_batch_epoch,
        }
    }
}

/// Caches the session `prepare_session_for_deployment_plan` produces: cloning it
/// costs ~6 ms against ~50 ms to re-interpret the boot contract set on a
/// 50-contract project. No contract source feeds into it, so an edit never
/// invalidates it.
#[derive(Clone, Default)]
pub struct BaseSessionCache {
    entry: Option<(BaseSessionKey, Session)>,
    hits: u32,
}

impl fmt::Debug for BaseSessionCache {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("BaseSessionCache")
            .field("cached", &self.entry.is_some())
            .field("hits", &self.hits)
            .finish()
    }
}

impl BaseSessionCache {
    /// Run `deployment` from a cached base, building one if nothing matches.
    ///
    /// The single entry point on purpose: naming the deployment once is what
    /// makes it impossible to prepare against one plan and run another. See
    /// [`PreparedSession`] for what that would otherwise cost.
    pub fn run_deployment_plan(
        &mut self,
        settings: SessionSettings,
        deployment: &DeploymentSpecification,
        contracts_asts: Option<&BTreeMap<QualifiedContractIdentifier, ContractAST>>,
    ) -> (Session, ExecutionResultMap) {
        let prepared = self.prepared_session(settings, deployment);
        resume_session_with_deployment_plan(prepared, deployment, contracts_asts)
    }

    fn prepared_session(
        &mut self,
        settings: SessionSettings,
        deployment: &DeploymentSpecification,
    ) -> PreparedSession {
        // Remote-data sessions are never cached. `Session::new` resolves
        // `initial_height: None` against the live tip and seeds the datastore
        // from the network, and neither input is visible to the key — the
        // setting stays `None` whatever the tip was. Reusing one would pin the
        // first save's chain tip for the rest of the editor session. Dropping
        // the entry also releases the boot set a pre-remote build left behind.
        if settings.repl_settings.remote_data.enabled {
            self.entry = None;
            return PreparedSession(Self::prepare(settings, deployment));
        }

        let key = BaseSessionKey::new(settings, deployment);

        if let Some((_, session)) = self.entry.as_ref().filter(|(cached, _)| *cached == key) {
            self.hits += 1;
            return PreparedSession(session.clone());
        }

        let session = Self::prepare(key.settings.clone(), deployment);
        self.entry = Some((key, session.clone()));
        PreparedSession(session)
    }

    fn prepare(settings: SessionSettings, deployment: &DeploymentSpecification) -> Session {
        let mut session = Session::new(settings);
        prepare_session_for_deployment_plan(&mut session, deployment);
        session
    }

    /// Holds nothing worth keeping. True for a remote-data manifest, which never
    /// caches a base session, so callers that ration slots can skip storing it.
    pub fn is_empty(&self) -> bool {
        self.entry.is_none()
    }

    /// The only signal distinguishing a reuse from a silent ~50 ms rebuild.
    pub fn hits(&self) -> u32 {
        self.hits
    }
}

fn resume_session_with_deployment_plan(
    prepared: PreparedSession,
    deployment: &DeploymentSpecification,
    contracts_asts: Option<&BTreeMap<QualifiedContractIdentifier, ContractAST>>,
) -> (Session, ExecutionResultMap) {
    let mut session = prepared.0;
    let contracts = run_deployment_plan(&mut session, deployment, contracts_asts);
    (session, contracts)
}

/// Execute every batch of `deployment`, skipping the first batch's tip and
/// epoch advance because `prepare_session_for_deployment_plan` performed it.
fn run_deployment_plan(
    session: &mut Session,
    deployment: &DeploymentSpecification,
    contracts_asts: Option<&BTreeMap<QualifiedContractIdentifier, ContractAST>>,
) -> ExecutionResultMap {
    let batches = plan_batches(
        session.settings.repl_settings.remote_data.enabled,
        deployment,
    );

    let mut contracts = BTreeMap::new();
    for (index, batch) in batches.iter().enumerate() {
        let epoch = batch_epoch(batch);
        if index > 0 {
            session.advance_chain_tip(1);
            session.update_epoch(epoch);
        }

        for transaction in batch.transactions.iter() {
            match transaction {
                TransactionSpecification::RequirementPublish(_)
                | TransactionSpecification::BtcTransfer(_)
                | TransactionSpecification::ContractCall(_)
                | TransactionSpecification::ContractPublish(_) => {
                    panic!("emulated-contract-call and emulated-contract-publish are the only operations admitted in simnet deployments")
                }
                TransactionSpecification::EmulatedContractPublish(tx) => {
                    let contract_id = QualifiedContractIdentifier::new(
                        tx.emulated_sender.clone(),
                        tx.contract_name.clone().into(),
                    );

                    // Skip deploying contracts that were already deployed as boot
                    // contracts (e.g. sbtc-token is deployed during boot so pox-5
                    // can resolve its references).
                    if session.boot_contracts.contains_key(&contract_id) {
                        continue;
                    }

                    let contract_ast = contracts_asts.as_ref().and_then(|m| m.get(&contract_id));
                    let result = handle_emulated_contract_publish(session, tx, contract_ast, epoch);
                    contracts.insert(contract_id, result);
                }
                TransactionSpecification::EmulatedContractCall(tx) => {
                    let _ = handle_emulated_contract_call(session, tx);
                }
                TransactionSpecification::StxTransfer(tx) => {
                    handle_stx_transfer(session, tx);
                }
            }
        }
    }

    fund_genesis_accounts_with_sbtc(session, deployment);

    contracts
}

pub fn update_session_with_deployment_plan(
    session: &mut Session,
    deployment: &DeploymentSpecification,
    contracts_asts: Option<&BTreeMap<QualifiedContractIdentifier, ContractAST>>,
) -> ExecutionResultMap {
    prepare_session_for_deployment_plan(session, deployment);
    run_deployment_plan(session, deployment, contracts_asts)
}

fn handle_stx_transfer(session: &mut Session, tx: &StxTransferSpecification) {
    let default_tx_sender = session.get_tx_sender();
    session.set_tx_sender(&tx.expected_sender.to_string());

    let _ = session.stx_transfer(
        tx.mstx_amount,
        &tx.recipient.to_string(),
        PostConditionCheck::Unchecked,
    );

    session.set_tx_sender(&default_tx_sender);
}

fn handle_emulated_contract_publish(
    session: &mut Session,
    tx: &EmulatedContractPublishSpecification,
    contract_ast: Option<&ContractAST>,
    epoch: StacksEpochId,
) -> Result<AnnotatedExecutionResult, Vec<LintDiagnostic>> {
    let default_tx_sender = session.get_tx_sender();
    session.set_tx_sender(&tx.emulated_sender.to_string());

    let source = source_for_emulated_publish(tx, session.interpreter.is_mainnet());

    let contract = ClarityContract {
        code_source: ClarityCodeSource::ContractInMemory(source),
        deployer: ContractDeployer::Address(tx.emulated_sender.to_string()),
        name: tx.contract_name.clone(),
        clarity_version: tx.clarity_version,
        epoch: clarity_repl::repl::Epoch::Specific(epoch),
        skip_analysis: tx.skip_analysis,
    };

    let result = session.deploy_contract(
        &contract,
        false,
        contract_ast,
        PostConditionCheck::Unchecked,
    );

    session.set_tx_sender(&default_tx_sender);
    result
}

fn handle_emulated_contract_call(
    session: &mut Session,
    tx: &EmulatedContractCallSpecification,
) -> Result<ExecutionResult, Vec<LintDiagnostic>> {
    let default_tx_sender = session.get_tx_sender();
    session.set_tx_sender(&tx.emulated_sender.to_string());

    let params: Vec<Value> = tx
        .parameters
        .iter()
        .map(|p| session.eval_clarity_string(p))
        .collect();
    // Deployment-plan calls are transactions from the emulated sender.
    let result = session.call_contract_fn(
        &tx.contract_id.to_string(),
        &tx.method.to_string(),
        params,
        &tx.emulated_sender.to_string(),
        true,
        false,
        CallKind::Transaction,
        PostConditionCheck::Unchecked,
    );
    if let Err(errors) = &result {
        clarity_repl::ueprint!(
            "error: {:?}",
            errors.diagnostics.first().unwrap().diagnostic.message
        );
    }

    session.set_tx_sender(&default_tx_sender);
    result.map_err(Vec::from)
}

/// Hash contract source for cache validation. SHA-256 is hardware-accelerated
/// on modern x86 (SHA-NI) and ARMv8 via the `sha2` crate's runtime dispatch.
pub(crate) fn compute_content_hash(source: &str) -> Sha256Sum {
    Sha256Sum::from_data(source.as_bytes())
}

/// RAII guard that keeps AST cache state atomic with respect to function
/// success: on the happy path, call [`commit`](Self::commit) to hand the
/// accumulated entries to the caller's artifacts; on any error (including
/// panic), `Drop` pushes them back into the input cache so a transient
/// failure doesn't cost the caller a cold rebuild.
///
/// Only constructed when the caller actually opted into caching
/// (wrapped in `Option<Self>` at the call site) — "no cache" and
/// "no guard" are the same state, and this struct doesn't need to
/// model the cache-free path.
struct AstCacheRestoreGuard<'a> {
    input_cache: &'a mut HashMap<(PathBuf, Environment), CachedContractAST>,
    pending: HashMap<(PathBuf, Environment), CachedContractAST>,
    committed: bool,
}

impl<'a> AstCacheRestoreGuard<'a> {
    fn new(input_cache: &'a mut HashMap<(PathBuf, Environment), CachedContractAST>) -> Self {
        Self {
            input_cache,
            pending: HashMap::new(),
            committed: false,
        }
    }

    /// Remove a matching cache entry from the input cache, or return
    /// `None` if missing or mismatched.
    fn try_reuse(
        &mut self,
        key: &(PathBuf, Environment),
        content_hash: &Sha256Sum,
        clarity_version: ClarityVersion,
        epoch: StacksEpochId,
    ) -> Option<CachedContractAST> {
        self.input_cache
            .remove(key)
            .filter(|entry| entry.matches(content_hash, clarity_version, epoch))
    }

    /// Accumulate a freshly-built (or verbatim-reused) cache entry.
    fn insert(&mut self, key: (PathBuf, Environment), entry: CachedContractAST) {
        self.pending.insert(key, entry);
    }

    /// Happy path: disarm the guard and take ownership of the entries so
    /// they can flow into `DeploymentGenerationArtifacts`.
    fn commit(mut self) -> HashMap<(PathBuf, Environment), CachedContractAST> {
        self.committed = true;
        std::mem::take(&mut self.pending)
    }
}

impl Drop for AstCacheRestoreGuard<'_> {
    fn drop(&mut self) {
        if !self.committed {
            self.input_cache.extend(std::mem::take(&mut self.pending));
        }
    }
}

pub async fn generate_default_deployment(
    manifest: &ProjectManifest,
    network: &StacksNetwork,
    no_batch: bool,
    file_accessor: Option<&dyn FileAccessor>,
    api_base_url: Option<&str>,
    environment: Environment,
) -> Result<(DeploymentSpecification, DeploymentGenerationArtifacts, bool), String> {
    generate_default_deployment_with_cache(
        manifest,
        network,
        no_batch,
        file_accessor,
        api_base_url,
        environment,
        FetchRetries::Wait,
        None,
    )
    .await
}

pub async fn generate_default_deployment_with_cache(
    manifest: &ProjectManifest,
    network: &StacksNetwork,
    no_batch: bool,
    file_accessor: Option<&dyn FileAccessor>,
    api_base_url: Option<&str>,
    environment: Environment,
    retries: FetchRetries,
    // Taken by `&mut` so hit entries can be *removed* and reused directly in
    // the returned `ast_cache_entries`, avoiding a per-hit `ContractAST.clone()`.
    // Leftover entries (misses, hash mismatches, stale contracts) are dropped
    // by the caller when the HashMap goes out of scope.
    cached_asts: Option<&mut HashMap<(PathBuf, Environment), CachedContractAST>>,
) -> Result<(DeploymentSpecification, DeploymentGenerationArtifacts, bool), String> {
    let mut found_env_simnet = false;
    let network_manifest = match file_accessor {
        None => NetworkManifest::from_project_root(
            &manifest.root_dir,
            &network.get_networks(),
            manifest.use_mainnet_wallets(),
            Some(&manifest.project.cache_location),
        )?,
        Some(file_accessor) => {
            NetworkManifest::from_project_root_using_file_accessor(
                &manifest.root_dir,
                &network.get_networks(),
                manifest.use_mainnet_wallets(),
                file_accessor,
            )
            .await?
        }
    };

    let (stacks_node, bitcoin_node) = match network {
        StacksNetwork::Simnet => (None, None),
        StacksNetwork::Devnet => {
            let (stacks_node, bitcoin_node) = match network_manifest.devnet {
                Some(ref devnet) => {
                    let stacks_node = format!("http://localhost:{}", devnet.stacks_node_rpc_port);
                    let bitcoin_node = format!(
                        "http://{}:{}@localhost:{}",
                        devnet.bitcoin_node_username,
                        devnet.bitcoin_node_password,
                        devnet.bitcoin_node_rpc_port
                    );
                    (stacks_node, bitcoin_node)
                }
                None => {
                    let stacks_node = "http://localhost:20443".to_string();
                    let bitcoin_node = "http://devnet:devnet@localhost:18443".to_string();
                    (stacks_node, bitcoin_node)
                }
            };
            (Some(stacks_node), Some(bitcoin_node))
        }
        StacksNetwork::Testnet => {
            let stacks_node = network_manifest
                .network
                .stacks_node_rpc_address
                .unwrap_or_else(|| "https://api.testnet.hiro.so".to_string());
            let bitcoin_node = network_manifest
                .network
                .bitcoin_node_rpc_address
                .unwrap_or_else(|| {
                    "http://blockstack:blockstacksystem@bitcoind.testnet.stacks.co:18332"
                        .to_string()
                });
            (Some(stacks_node), Some(bitcoin_node))
        }
        StacksNetwork::Mainnet => {
            let stacks_node = network_manifest
                .network
                .stacks_node_rpc_address
                .unwrap_or_else(|| "https://api.hiro.so".to_string());
            let bitcoin_node = network_manifest
                .network
                .bitcoin_node_rpc_address
                .unwrap_or_else(|| {
                    "http://blockstack:blockstacksystem@bitcoin.blockstack.com:8332".to_string()
                });
            (Some(stacks_node), Some(bitcoin_node))
        }
    };

    let deployment_fee_rate = network_manifest.network.deployment_fee_rate;

    let Some(default_deployer) = network_manifest.accounts.get(DEFAULT_DEPLOYER) else {
        return Err("unable to retrieve default deployer account".to_string());
    };
    let Ok(default_deployer_address) =
        PrincipalData::parse_standard_principal(&default_deployer.stx_address)
    else {
        return Err(format!(
            "unable to turn address {} as a valid Stacks address",
            default_deployer.stx_address
        ));
    };

    let mut transactions = BTreeMap::new();
    let mut contracts_map = BTreeMap::new();
    let mut requirements_data = BTreeMap::new();
    let mut requirements_deps = BTreeMap::new();

    let mut repl_settings = manifest.repl_settings.clone();
    repl_settings.remote_data.enabled = false;

    let override_boot_contracts_source = if matches!(network, StacksNetwork::Simnet) {
        manifest
            .project
            .override_boot_contracts_source
            .iter()
            .map(|(name, entry)| (name.clone(), entry.source.clone()))
            .collect()
    } else {
        if !manifest.project.override_boot_contracts_source.is_empty() {
            clarity_repl::ueprint!("Warning: Custom boot contracts are only supported on simnet. Ignoring override_boot_contracts_source configuration for {network:?} network.");
        }
        BTreeMap::new()
    };

    let settings = SessionSettings {
        repl_settings,
        override_boot_contracts_source,
        ..Default::default()
    };

    let simnet_remote_data =
        matches!(network, StacksNetwork::Simnet) && manifest.repl_settings.remote_data.enabled;

    let mut boot_contracts_ids = BTreeSet::new();
    let mut sbtc_sources: HashMap<String, String> = HashMap::new();

    if !simnet_remote_data {
        let boot_contracts_data =
            get_boot_contracts_data_with_overrides(&settings.override_boot_contracts_source);
        for (id, (contract, ast)) in boot_contracts_data.iter() {
            boot_contracts_ids.insert(id.clone());
            requirements_data.insert(id.clone(), (contract.clarity_version, Arc::clone(ast)));
        }

        // sbtc-registry and sbtc-token live at a non-boot address (SM3VDX...)
        // but pox-5 depends on sbtc-token, so they must be available in the
        // interpreter for AST resolution. On simnet they're emulated as boot
        // contracts; on devnet they need real RequirementPublish transactions.
        for (id, (contract, ast)) in SBTC_BOOT_CONTRACTS.iter() {
            let mut contract = contract.clone();

            // Patch sbtc-registry current-aggregate-pubkey for devnet.
            // The contract defaults to 0x00 (1 byte), but stacks-node expects
            // a 33-byte compressed secp256k1 pubkey during pox-5 prepare phase.
            if id.name.as_str() == "sbtc-registry" && matches!(network, StacksNetwork::Devnet) {
                if let Some(ref devnet) = network_manifest.devnet {
                    if let Some(first_signer_key) = devnet.stacks_signers_keys.first() {
                        use stacks_common::types::chainstate::StacksPublicKey;
                        let pub_key = StacksPublicKey::from_private(first_signer_key);
                        let pub_key_hex = pub_key.to_hex();
                        if let ClarityCodeSource::ContractInMemory(ref mut source) =
                            contract.code_source
                        {
                            *source = source.replace(
                                "(define-data-var current-aggregate-pubkey (buff 33) 0x00)",
                                &format!(
                                    "(define-data-var current-aggregate-pubkey (buff 33) 0x{pub_key_hex})"
                                ),
                            );
                        }
                    }
                }
            }

            if let ClarityCodeSource::ContractInMemory(ref source) = contract.code_source {
                sbtc_sources.insert(id.name.to_string(), source.clone());
            }

            // On devnet, sbtc contracts must be deployed as real transactions
            // (RequirementPublish) so the stacks-node can find them during the
            // epoch 4.0 transition. Only treat them as boot contracts on simnet.
            if matches!(network, StacksNetwork::Simnet) {
                boot_contracts_ids.insert(id.clone());
            }
            requirements_data.insert(id.clone(), (contract.clarity_version, Arc::clone(ast)));
        }
    }

    // this ephemeral interpreter is used to parse code and build ASTs
    let interpreter = ClarityInterpreter::new(
        settings.get_default_sender(),
        settings.repl_settings.clone(),
        settings.cache_location.clone(),
    );

    // Initialize diagnostics collection and success tracking early
    let mut contract_diags: HashMap<QualifiedContractIdentifier, Vec<Diagnostic>> = HashMap::new();
    let mut asts_success = true;

    // AST-check overrides for diagnostic reporting; sources are pre-loaded
    // upstream by the manifest layer.
    if !settings.override_boot_contracts_source.is_empty() && !simnet_remote_data {
        for (contract_name, custom_source) in &settings.override_boot_contracts_source {
            if !clarity_repl::repl::boot::BOOT_CONTRACTS_NAMES.contains(&contract_name.as_str()) {
                continue;
            }

            let (epoch, clarity_version) =
                get_boot_contract_epoch_and_clarity_version(contract_name.as_str());

            let name: DeployableContractName = contract_name.parse()?;
            let temp_contract = ClarityContract {
                code_source: ClarityCodeSource::ContractInMemory(custom_source.clone()),
                deployer: ContractDeployer::Address(default_deployer_address.to_address()),
                name: name.clone(),
                clarity_version,
                epoch: clarity_repl::repl::Epoch::Specific(epoch),
                skip_analysis: false,
            };

            let (_, diagnostics, ast_success) = interpreter.build_ast(&temp_contract);

            if !ast_success {
                contract_diags.insert(
                    QualifiedContractIdentifier::new(default_deployer_address.clone(), name.into()),
                    diagnostics,
                );
                asts_success = false;
            }
        }
    }

    let mut queue = VecDeque::new();

    let mut contract_epochs = HashMap::new();
    let mut epoch_schedules = requirements::EpochSchedules::default();

    let mut remaps = contract_remaps::resolve_contract_remaps(manifest, network)?;
    // Sources of remapped requirements, to compare against their destination.
    let mut remapped_sources = HashMap::new();

    // Build the ASTs / DependencySet for requirements - step required for Simnet/Devnet/Testnet/Mainnet
    if let Some(ref requirements) = manifest.project.requirements {
        let mut emulated_contracts_publish = HashMap::new();
        let mut requirements_publish = HashMap::new();
        let mut fetcher = requirement_fetch::RequirementFetcher::from_env(retries)?;
        let mut required_by: HashMap<QualifiedContractIdentifier, QualifiedContractIdentifier> =
            HashMap::new();

        // Load all the requirements
        // Some requirements are explicitly listed, some are discovered as we compute the ASTs.
        for requirement in requirements.iter() {
            let contract_id = QualifiedContractIdentifier::parse(&requirement.contract_id)
                .map_err(|_e| format!("malformatted contract_id: {}", requirement.contract_id))?;
            queue.push_front(contract_id);
        }

        while let Some(contract_id) = queue.pop_front() {
            if requirements_deps.contains_key(&contract_id) {
                continue;
            }

            contract_remaps::use_testnet_requirement_in_place(&mut remaps, &contract_id, network);
            let is_sbtc = contract_id.issuer.to_string() == SBTC_MAINNET_ADDRESS;
            let is_remapped = remaps.contains(&contract_id);

            // On testnet, an sBTC requirement that is not remapped is published
            // as a real transaction, so it has to be retrieved like any other
            // requirement: the boot entries seeded into `requirements_data`
            // above carry no publish specification. Remove the seeded entry
            // anyway, because dependency detection finds no dependencies for a
            // contract that is also preloaded.
            let cached_requirement = requirements_data.remove(&contract_id).filter(|_| {
                !(matches!(network, StacksNetwork::Testnet) && is_sbtc && !is_remapped)
            });

            // A remapped sBTC requirement resolves from its seeded AST; keep
            // the seeded source too, to compare against the destination.
            // Record its epoch, because an sBTC contract that is not remapped
            // is fetched with its real epoch and can depend on this one.
            if cached_requirement.is_some() && is_sbtc && is_remapped {
                if let Some(source) = sbtc_sources.get(contract_id.name.as_str()) {
                    remapped_sources.insert(contract_id.clone(), source.clone());
                }
                let (epoch, _) =
                    get_boot_contract_epoch_and_clarity_version(contract_id.name.as_str());
                contract_epochs.insert(contract_id.clone(), epoch);
            }

            // Did we already get the source in a prior cycle?
            let (clarity_version, ast) = match cached_requirement {
                // Moves the AST, except a boot contract's, which is shared
                // and so gets copied.
                Some((clarity_version, ast)) => (clarity_version, Arc::unwrap_or_clone(ast)),
                None => {
                    // Download the code
                    let (mut source, epoch, clarity_version, contract_location) =
                        requirements::retrieve_contract(
                            &contract_id,
                            &manifest.project.cache_location,
                            &file_accessor,
                            api_base_url,
                            &mut epoch_schedules,
                            &mut fetcher,
                        )
                        .await
                        .map_err(|e| match required_by.get(&contract_id) {
                            Some(parent) => format!("{e}\nnote: {contract_id} is required by {parent}"),
                            None => format!("{e}\nnote: {contract_id} is listed in the project requirements"),
                        })?;

                    contract_epochs.insert(contract_id.clone(), epoch);

                    let name = DeployableContractName::try_from(&contract_id.name)?;

                    // Build the struct representing the requirement in the deployment
                    if matches!(network, StacksNetwork::Simnet) {
                        if !simnet_remote_data {
                            // Same rewrite and gate as project contracts
                            // below, applied before the AST is built.
                            let remap_principals = if environment == Environment::Simnet {
                                remap_source_boot_principals(&mut source)
                            } else {
                                BTreeMap::new()
                            };
                            let data = EmulatedContractPublishSpecification {
                                contract_name: name.clone(),
                                emulated_sender: contract_id.issuer.clone(),
                                source: source.clone(),
                                location: contract_location,
                                clarity_version,
                                skip_analysis: true,
                                remap_principals,
                            };

                            emulated_contracts_publish.insert(contract_id.clone(), data);
                        }
                    } else if is_remapped {
                        // Already on this network: published sources are
                        // rewritten to reference it instead.
                        remapped_sources.insert(contract_id.clone(), source.clone());
                    } else if matches!(network, StacksNetwork::Devnet | StacksNetwork::Testnet) {
                        let mut remap_principals = BTreeMap::new();
                        remap_principals
                            .insert(contract_id.issuer.clone(), default_deployer_address.clone());

                        let data = RequirementPublishSpecification {
                            contract_id: contract_id.clone(),
                            remap_sender: default_deployer_address.clone(),
                            source: source.clone(),
                            location: contract_location,
                            cost: deployment_fee_rate * source.len() as u64,
                            remap_principals,
                            clarity_version,
                        };
                        requirements_publish.insert(contract_id.clone(), data);
                    }

                    // Compute the AST
                    let contract = ClarityContract {
                        code_source: ClarityCodeSource::ContractInMemory(source),
                        name,
                        deployer: ContractDeployer::ContractIdentifier(contract_id.clone()),
                        clarity_version,
                        epoch: clarity_repl::repl::Epoch::Specific(epoch),
                        skip_analysis: true,
                    };
                    let (ast, _, _) = interpreter.build_ast(&contract);
                    (clarity_version, ast)
                }
            };

            // Detect the eventual dependencies for this AST
            let mut contract_data = BTreeMap::new();

            contract_data.insert(contract_id.clone(), (clarity_version, ast));
            let dependencies =
                ASTDependencyDetector::detect_dependencies(&contract_data, &requirements_data);
            let (_, ast) = contract_data
                .remove(&contract_id)
                .expect("unable to retrieve ast");

            // Extract the known / unknown dependencies
            match dependencies {
                Ok(inferable_dependencies) => {
                    if inferable_dependencies.len() > 1 {
                        clarity_repl::ueprint!(
                            "warning: inferable_dependencies contains more than one entry"
                        );
                    }
                    // We submitted a HashMap with one contract, so we have at most one result in the `inferable_dependencies` map.
                    // We will extract and keep the associated data (source, ast, deps).
                    if let Some((contract_id, dependencies)) =
                        inferable_dependencies.into_iter().next()
                    {
                        for dependency in dependencies.iter() {
                            required_by
                                .entry(dependency.contract_id.clone())
                                .or_insert_with(|| contract_id.clone());
                            queue.push_back(dependency.contract_id.clone());
                        }
                        requirements_deps.insert(contract_id.clone(), dependencies);
                        requirements_data.insert(contract_id, (clarity_version, Arc::new(ast)));
                    }
                }
                Err((inferable_dependencies, non_inferable_dependencies)) => {
                    // In the case of unknown dependencies, we were unable to construct an exhaustive list of dependencies.
                    // As such, we will re-enqueue the present (front) and push all the unknown contract_ids in front of it,
                    // and we will keep the source in memory to avoid useless disk access.
                    for dependencies in inferable_dependencies.values() {
                        for dependency in dependencies.iter() {
                            required_by
                                .entry(dependency.contract_id.clone())
                                .or_insert_with(|| contract_id.clone());
                            queue.push_back(dependency.contract_id.clone());
                        }
                    }
                    for non_inferable_contract_id in non_inferable_dependencies.iter() {
                        required_by
                            .entry(non_inferable_contract_id.clone())
                            .or_insert_with(|| contract_id.clone());
                    }
                    requirements_data.insert(contract_id.clone(), (clarity_version, Arc::new(ast)));
                    queue.push_front(contract_id);

                    for non_inferable_contract_id in non_inferable_dependencies.into_iter() {
                        queue.push_front(non_inferable_contract_id);
                    }
                }
            };
        }

        // Avoid listing requirements as deployment transactions to the deployment specification on Mainnet
        if !matches!(network, StacksNetwork::Mainnet) && !simnet_remote_data {
            let mut ordered_contracts_ids =
                ASTDependencyDetector::order_contracts(&requirements_deps, &contract_epochs)
                    .map_err(|e| format!("unable to order requirements: {e}"))?;

            // Filter out boot contracts and remapped requirements, which are
            // already on chain. On devnet, also filter sbtc boot contracts —
            // they are deployed separately as RequirementPublish below
            ordered_contracts_ids.retain(|contract_id| {
                if boot_contracts_ids.contains(contract_id) || remaps.contains(contract_id) {
                    return false;
                }
                if matches!(network, StacksNetwork::Devnet)
                    && SBTC_BOOT_CONTRACTS
                        .iter()
                        .any(|(sbtc_id, _)| sbtc_id == *contract_id)
                {
                    return false;
                }
                true
            });

            if matches!(network, StacksNetwork::Simnet) {
                for contract_id in ordered_contracts_ids.iter() {
                    let data = emulated_contracts_publish
                        .remove(contract_id)
                        .unwrap_or_else(|| panic!("unable to retrieve contract: {contract_id}"));
                    let tx = TransactionSpecification::EmulatedContractPublish(data);
                    add_transaction_to_epoch(
                        &mut transactions,
                        tx,
                        &contract_epochs[contract_id].into(),
                    );
                }
            } else if matches!(network, StacksNetwork::Devnet | StacksNetwork::Testnet) {
                for contract_id in ordered_contracts_ids.iter() {
                    let data = requirements_publish
                        .remove(contract_id)
                        .unwrap_or_else(|| panic!("unable to retrieve contract: {contract_id}"));
                    let tx = TransactionSpecification::RequirementPublish(data);
                    add_transaction_to_epoch(
                        &mut transactions,
                        tx,
                        &contract_epochs[contract_id].into(),
                    );
                }
            }
        }
    }

    // Deploy the sBTC contracts as RequirementPublish on devnet so the
    // stacks-node has them on-chain before the epoch 4.0 transition, and so the
    // chains coordinator can mint the configured `sbtc_balance` through
    // sbtc-deposit.
    if matches!(network, StacksNetwork::Devnet) {
        let sbtc_mainnet_principal =
            PrincipalData::parse_standard_principal(SBTC_MAINNET_ADDRESS).unwrap();
        let mut remap_principals = BTreeMap::new();
        remap_principals.insert(sbtc_mainnet_principal, default_deployer_address.clone());

        // The sources are written to the requirements cache so the deployment
        // plan can reload them from disk after a serialization round-trip.
        let requirements_dir = manifest.project.cache_location.join("requirements");
        std::fs::create_dir_all(&requirements_dir)
            .map_err(|e| format!("unable to create requirements cache directory: {e}"))?;

        // `SBTC_BOOT_CONTRACTS` is ordered by dependency, and so is the batch.
        // No de-duplication needed: an explicit sBTC requirement resolves from
        // the seeded boot ASTs and is dropped from `ordered_contracts_ids` above
        // on devnet, so none of these can already be scheduled here.
        for (contract_id, _) in SBTC_BOOT_CONTRACTS.iter() {
            let name = contract_id.name.as_str();
            let source = sbtc_sources
                .remove(name)
                .unwrap_or_else(|| panic!("sbtc boot contract {name} not found"));

            let location = requirements_dir.join(format!("{SBTC_MAINNET_ADDRESS}.{name}.clar"));
            std::fs::write(&location, &source)
                .map_err(|e| format!("unable to write {name} to requirements cache: {e}"))?;

            let tx =
                TransactionSpecification::RequirementPublish(RequirementPublishSpecification {
                    contract_id: contract_id.clone(),
                    remap_sender: default_deployer_address.clone(),
                    remap_principals: remap_principals.clone(),
                    source: source.clone(),
                    clarity_version: ClarityVersion::Clarity3,
                    cost: deployment_fee_rate * source.len() as u64,
                    location,
                });
            add_transaction_to_epoch(&mut transactions, tx, &EpochSpec::Epoch3_0);
        }
    }

    let mut contracts = HashMap::new();
    let mut contracts_sources = HashMap::new();

    let project_root = &manifest.root_dir;
    let sources: HashMap<String, String> = match file_accessor {
        None => {
            let mut sources = HashMap::new();
            for contract_config in manifest.contracts.values() {
                let contract_location =
                    project_root.join(contract_config.expect_contract_path_as_str());
                let source = paths::read_content_as_utf8(&contract_location).map_err(|_| {
                    format!("unable to find contract at {}", contract_location.display())
                })?;
                sources.insert(contract_location.to_string_lossy().into_owned(), source);
            }
            sources
        }
        Some(file_accessor) => {
            let contracts_location = manifest
                .contracts
                .values()
                .map(|contract_config| {
                    let contract_location =
                        project_root.join(contract_config.expect_contract_path_as_str());
                    contract_location.to_string_lossy().into_owned()
                })
                .collect();
            file_accessor.read_files(contracts_location).await?
        }
    };

    for (name, contract_config) in manifest.contracts.iter() {
        let contract_name = contract_config.name.clone();

        let deployer = match &contract_config.deployer {
            ContractDeployer::DefaultDeployer => default_deployer,
            ContractDeployer::LabeledDeployer(deployer) => {
                let Some(deployer) = network_manifest.accounts.get(deployer) else {
                    return Err(format!("unable to retrieve account '{deployer}'"));
                };
                deployer
            }
            _ => unreachable!(),
        };

        let Ok(sender) = PrincipalData::parse_standard_principal(&deployer.stx_address) else {
            return Err(format!(
                "unable to turn emulated_sender {} as a valid Stacks address",
                deployer.stx_address
            ));
        };

        let contract_location = project_root.join(contract_config.expect_contract_path_as_str());
        let mut source = sources
            .get(contract_location.to_string_lossy().as_ref())
            .ok_or_else(|| format!("Invalid Clarinet.toml, source file not found for: {name}"))?
            .clone();

        if environment == Environment::OnChain {
            // Best effort: if the source can't be parsed, fall through to the
            // analysis pass below which will surface the parse error.
            if let Ok(Some(clean)) = remove_env_simnet(&source) {
                source = clean;
                found_env_simnet = true;
            }
        }

        // Rewrite mainnet boot-contract principals before the AST is built
        // below, so the plan's source, the AST handed to the deployer and the
        // recorded remap all describe the same code. Simnet only, and never
        // under MXS, where the remote node holds the real mainnet contracts.
        // `clarinet check` generates a simnet plan for both environments; the
        // on-chain pass must analyse what will actually be published on chain,
        // where the mainnet boot addresses are the correct ones.
        let remap_principals = if matches!(network, StacksNetwork::Simnet)
            && environment == Environment::Simnet
            && !simnet_remote_data
        {
            remap_source_boot_principals(&mut source)
        } else {
            BTreeMap::new()
        };

        let contract_id =
            QualifiedContractIdentifier::new(sender.clone(), contract_name.clone().into());

        let epoch = contract_config.epoch.resolve();

        contracts_sources.insert(
            contract_id.clone(),
            (
                ClarityContract {
                    code_source: ClarityCodeSource::ContractInMemory(source.clone()),
                    deployer: ContractDeployer::Address(sender.to_address()),
                    name: contract_name.clone(),
                    clarity_version: contract_config.clarity_version,
                    epoch: clarity_repl::repl::Epoch::Specific(epoch),
                    skip_analysis: false,
                },
                contract_location.clone(),
            ),
        );

        let contract_spec = if matches!(network, StacksNetwork::Simnet) {
            TransactionSpecification::EmulatedContractPublish(
                EmulatedContractPublishSpecification {
                    contract_name,
                    emulated_sender: sender,
                    source,
                    location: contract_location,
                    clarity_version: contract_config.clarity_version,
                    skip_analysis: false,
                    remap_principals,
                },
            )
        } else {
            TransactionSpecification::ContractPublish(ContractPublishSpecification {
                contract_name,
                expected_sender: sender,
                location: contract_location,
                cost: deployment_fee_rate.saturating_mul(source.len().try_into().unwrap()),
                source,
                anchor_block_only: true,
                clarity_version: contract_config.clarity_version,
            })
        };

        contracts.insert(contract_id, contract_spec);
    }

    // Only ever used for `interpreter.build_ast`, which parses against `&mut ()`
    // and reads no datastore state, so the boot contract set would be dead weight.
    let session = Session::new_without_boot_contracts(settings);

    let mut contract_data = BTreeMap::new();
    // `Some` iff the caller opted into caching. On any early return /
    // `?` / panic below, dropping the `Some(guard)` pushes the entries
    // we've built back into the caller's input cache — so a cycle error
    // in `order_contracts` or a malformed wallet address can't cost us
    // a cold rebuild. We call `.commit()` on the happy path.
    let mut cache_guard = cached_asts.map(AstCacheRestoreGuard::new);

    for (contract_id, (contract, contract_location)) in contracts_sources {
        let resolved_epoch = contract.epoch.resolve();
        let clarity_version = contract.clarity_version;

        // Two paths: callers that opted into caching (LSP) vs callers
        // that didn't (CLI, SDK). The cache-free path skips hashing,
        // `CachedContractAST` construction, cache accumulation, and —
        // not least — the `ContractAST.clone()` into `contract_data`,
        // since nothing else needs to own a copy.
        let ast_for_data = if let Some(guard) = cache_guard.as_mut() {
            let source = contract.expect_in_memory_code_source();
            let content_hash = compute_content_hash(source);
            let cache_key = (contract_location, environment);

            // `try_reuse` removes + validates in one step; a hit transfers
            // entry ownership straight into the guard (no clone). Anything
            // left in the caller's input cache after the loop is either a
            // removed-from-manifest contract or a `(path, env)` key no
            // longer in use; those drop when the caller releases the map.
            let cache_entry =
                match guard.try_reuse(&cache_key, &content_hash, clarity_version, resolved_epoch) {
                    Some(entry) => {
                        // Re-emit the cached parser diagnostics + success
                        // flag so downstream diagnostics and the overall
                        // `asts_success` match what the first parse produced.
                        contract_diags.insert(contract_id.clone(), entry.diags.clone());
                        asts_success = asts_success && entry.ast_success;
                        entry
                    }
                    None => {
                        let (ast, diags, ast_success_for_contract) =
                            session.interpreter.build_ast(&contract);
                        contract_diags.insert(contract_id.clone(), diags.clone());
                        asts_success = asts_success && ast_success_for_contract;
                        CachedContractAST::new(
                            source,
                            ast,
                            diags,
                            ast_success_for_contract,
                            clarity_version,
                            resolved_epoch,
                        )
                    }
                };

            // TODO: eliminate this `ContractAST.clone()`. The same AST
            // ends up owned in both `contract_data` (→ `artifacts.asts`)
            // and the guard's pending entries, because both are returned
            // as owned data in `DeploymentGenerationArtifacts`. ~20ms/build
            // on a 20-contract project. Requires either wrapping the AST
            // in `Arc`, changing `detect_dependencies` in `clarity-repl`
            // to accept `&ContractAST`, or collapsing the two output
            // maps into one — each is its own refactor across crates,
            // so left for a follow-up PR.
            let ast_for_data = cache_entry.ast.clone();
            guard.insert(cache_key, cache_entry);
            ast_for_data
        } else {
            // Cache-free path: move the AST straight into contract_data.
            let (ast, diags, ast_success_for_contract) = session.interpreter.build_ast(&contract);
            contract_diags.insert(contract_id.clone(), diags);
            asts_success = asts_success && ast_success_for_contract;
            ast
        };

        contract_data.insert(contract_id.clone(), (clarity_version, ast_for_data));
        contract_epochs.insert(contract_id, resolved_epoch);
    }

    let dependencies =
        ASTDependencyDetector::detect_dependencies(&contract_data, &requirements_data);
    let project_dependencies_complete = dependencies.is_ok();

    let mut dependencies = match dependencies {
        Ok(dependencies) => dependencies,
        Err((dependencies, _)) => {
            // No need to report an error here, it will be caught and reported
            // with proper location information by the later analyses.
            dependencies
        }
    };

    // `contract_data` is no longer borrowed; consume it for the final
    // `asts` output so we don't clone each AST a second time.
    let contract_asts: BTreeMap<_, _> = contract_data
        .into_iter()
        .map(|(id, (_version, ast))| (id, ast))
        .collect();

    for contract_id in &boot_contracts_ids {
        dependencies.insert(contract_id.clone(), DependencySet::new());
    }

    dependencies.extend(requirements_deps);

    // Publish only the requirements that a project contract or a listed
    // requirement needs. Do not follow a remapped contract, because its
    // destination uses its own dependencies. If the project dependencies are
    // incomplete, keep all publishes.
    //
    // If a project contract also calls a mainnet dependency of a remapped
    // contract, the plan publishes that dependency, but the destination does
    // not use it. To share one contract, remap the dependency too. A testnet
    // dependency is always used in place, so it is shared.
    //
    // Warn about a needed contract that the plan does not publish, because it
    // does not exist on testnet.
    if matches!(network, StacksNetwork::Testnet) && project_dependencies_complete {
        let needed = needed_on_testnet(
            manifest,
            contract_asts.keys().cloned(),
            &dependencies,
            &remaps,
        );
        for epoch_transactions in transactions.values_mut() {
            epoch_transactions.retain(|tx| match tx {
                TransactionSpecification::RequirementPublish(spec) => {
                    needed.contains(&spec.contract_id)
                }
                _ => true,
            });
        }
        let published: BTreeSet<_> = transactions
            .values()
            .flatten()
            .filter_map(|tx| match tx {
                TransactionSpecification::RequirementPublish(spec) => Some(&spec.contract_id),
                _ => None,
            })
            .chain(contract_asts.keys())
            .chain(&boot_contracts_ids)
            .collect();
        for contract_id in needed.iter().filter(|id| !published.contains(id)) {
            ueprint!(
                "Warning: this plan uses {contract_id} on testnet, but does not publish or remap it. Add it as a requirement, or remap it."
            );
        }
    }

    // Only record the remaps whose source ID appears in a source the plan
    // publishes: rewriting is textual, so a reference used as data counts as
    // much as a dependency, and projects that never mention a default-remapped
    // contract keep an unchanged plan. A requirement's relative references
    // are qualified first, as the encoder does before rewriting.
    let published_sources: Vec<String> = transactions
        .values()
        .flatten()
        .chain(contracts.values())
        .filter_map(|tx| match tx {
            TransactionSpecification::ContractPublish(spec) => Some(spec.source.clone()),
            TransactionSpecification::RequirementPublish(spec) => Some(
                source_remap::qualify_remapped_relative_references(
                    &spec.source,
                    &spec.contract_id,
                    &remaps,
                )
                .unwrap_or_else(|| spec.source.clone()),
            ),
            _ => None,
        })
        .collect();
    let contract_remaps = remaps.filter(|source_id| {
        published_sources
            .iter()
            .any(|source| source_remap::contains_identifier(source, source_id))
    });

    if matches!(network, StacksNetwork::Testnet | StacksNetwork::Mainnet) {
        // Check the project's remaps as this plan applies them: per contract
        // it records, and per contract fetched under a remapped address.
        let project_remaps = contract_remaps::project_remaps(manifest, network)?;
        let checked: BTreeMap<_, _> = contract_remaps
            .contract_ids()
            .chain(remapped_sources.keys())
            .filter(|contract_id| project_remaps.contains(contract_id))
            .filter_map(|contract_id| {
                Some((contract_id.clone(), contract_remaps.get(contract_id)?))
            })
            .collect();
        for warning in contract_remaps::check_requirement_remaps(
            &checked,
            &remapped_sources,
            &remaps,
            api_base_url,
        )
        .await
        {
            ueprint!("Warning: {warning}");
        }
    }

    // Post-loop errors are safe to `?` through: `cache_guard` is still
    // live and its `Drop` will restore `pending` into `cached_asts`.
    let ordered_contracts_ids =
        ASTDependencyDetector::order_contracts(&dependencies, &contract_epochs)
            .map_err(|e| e.to_string())?;

    // Track the latest epoch that a contract is deployed in, so that we can
    // ensure that all contracts are deployed after their dependencies.
    for contract_id in ordered_contracts_ids.into_iter() {
        if requirements_data.contains_key(contract_id) {
            continue;
        }
        let tx = contracts
            .remove(contract_id)
            .expect("unable to retrieve contract");

        match tx {
            TransactionSpecification::EmulatedContractPublish(ref data) => {
                contracts_map.insert(
                    contract_id.clone(),
                    (data.source.clone(), data.location.clone()),
                );
            }
            TransactionSpecification::ContractPublish(ref data) => {
                contracts_map.insert(
                    contract_id.clone(),
                    (data.source.clone(), data.location.clone()),
                );
            }
            _ => unreachable!(),
        }
        add_transaction_to_epoch(&mut transactions, tx, &contract_epochs[contract_id].into());
    }

    let tx_chain_limit = match no_batch {
        true => 100_000,
        false => 25,
    };

    let mut batches = vec![];
    let mut batch_count = 0;
    for (epoch, epoch_transactions) in transactions {
        for txs in epoch_transactions.chunks(tx_chain_limit) {
            if !txs.is_empty() {
                batches.push(TransactionsBatchSpecification {
                    id: batch_count,
                    transactions: txs.to_vec(),
                    epoch: Some(epoch),
                });
                batch_count += 1;
            }
        }
    }

    let mut wallets = vec![];
    if matches!(network, StacksNetwork::Simnet) {
        for (name, account) in network_manifest.accounts {
            let address = PrincipalData::parse_standard_principal(&account.stx_address)
                .map_err(|_| format!("unable to parse address {}", account.stx_address))?;
            wallets.push(WalletSpecification {
                name,
                address,
                balance: account.balance.into(),
                sbtc_balance: account.sbtc_balance.into(),
            });
        }
    }

    let name = match network {
        StacksNetwork::Simnet => "Simulated deployment, used as a default for `clarinet console`, `clarinet test` and `clarinet check`".to_string(),
        _ => format!("{network:?} deployment")
    };

    let deployment = DeploymentSpecification {
        id: 0,
        name,
        stacks_node,
        bitcoin_node,
        network: network.clone(),
        genesis: if matches!(network, StacksNetwork::Simnet) {
            let genesis_contracts = manifest.project.boot_contracts.clone();

            Some(GenesisSpecification {
                wallets,
                contracts: genesis_contracts,
            })
        } else {
            None
        },
        plan: TransactionPlanSpecification { batches },
        contracts: contracts_map,
        // `None` keeps a testnet plan's legacy sBTC seed; an empty section
        // turns it off for a project that opted out of the defaults.
        contract_remaps: (!contract_remaps.is_empty()
            || (matches!(network, StacksNetwork::Testnet) && !manifest.project.builtin_remaps))
            .then_some(contract_remaps),
    };

    // Check for custom boot contract validation errors and return error if any
    if !asts_success && matches!(network, StacksNetwork::Simnet) {
        let mut error_messages = Vec::new();
        for (contract_id, diagnostics) in &contract_diags {
            if !diagnostics.is_empty() {
                let contract_name = contract_id.name.to_string();
                let error_details: Vec<String> = diagnostics
                    .iter()
                    .map(|d| format!("  - {}", d.message))
                    .collect();
                if manifest
                    .project
                    .override_boot_contracts_source
                    .contains_key(&contract_name)
                {
                    error_messages.push(format!(
                        "Custom boot contract validation failed:\n{}",
                        error_messages.join("\n\n")
                    ));
                } else {
                    error_messages.push(format!(
                        "'{}' has validation errors:\n{}",
                        contract_name,
                        error_details.join("\n")
                    ));
                }
            }
        }
    }

    // Disarm the guard (if any) — we're committed to returning Ok, so
    // the accumulated entries belong in the artifacts, not back in the
    // caller's input cache. `None` carries through for cache-free callers
    // so they're structurally distinguishable from "opted in, zero hits".
    let ast_cache_entries = cache_guard.map(AstCacheRestoreGuard::commit);

    let artifacts = DeploymentGenerationArtifacts {
        asts: contract_asts,
        deps: dependencies,
        diags: contract_diags,
        lint_diags: HashMap::new(),
        success: asts_success,
        results_values: HashMap::new(),
        analysis: HashMap::new(),
        session,
        ast_cache_entries,
    };

    Ok((deployment, artifacts, found_env_simnet))
}

fn listed_requirements(
    manifest: &ProjectManifest,
) -> impl Iterator<Item = QualifiedContractIdentifier> + '_ {
    manifest
        .project
        .requirements
        .iter()
        .flatten()
        .filter_map(|requirement| QualifiedContractIdentifier::parse(&requirement.contract_id).ok())
}

/// What a testnet plan needs: the listed requirements, the project contracts
/// and their dependencies, without following a remapped contract.
fn needed_on_testnet(
    manifest: &ProjectManifest,
    project_contracts: impl Iterator<Item = QualifiedContractIdentifier>,
    dependencies: &BTreeMap<QualifiedContractIdentifier, DependencySet>,
    remaps: &types::ContractRemaps,
) -> BTreeSet<QualifiedContractIdentifier> {
    dependency_closure(
        listed_requirements(manifest).chain(project_contracts),
        dependencies,
        |contract_id| remaps.contains(contract_id),
    )
}

/// `roots` and all that they depend on. A contract that `skip` matches is left
/// out, and so are the dependencies only it has.
fn dependency_closure(
    roots: impl IntoIterator<Item = QualifiedContractIdentifier>,
    dependencies: &BTreeMap<QualifiedContractIdentifier, DependencySet>,
    skip: impl Fn(&QualifiedContractIdentifier) -> bool,
) -> BTreeSet<QualifiedContractIdentifier> {
    let mut pending: Vec<_> = roots.into_iter().collect();
    let mut closure = BTreeSet::new();
    while let Some(contract_id) = pending.pop() {
        if skip(&contract_id) || !closure.insert(contract_id.clone()) {
            continue;
        }
        if let Some(contract_dependencies) = dependencies.get(&contract_id) {
            pending.extend(
                contract_dependencies
                    .iter()
                    .map(|dependency| dependency.contract_id.clone()),
            );
        }
    }
    closure
}

fn add_transaction_to_epoch(
    transactions: &mut BTreeMap<EpochSpec, Vec<TransactionSpecification>>,
    transaction: TransactionSpecification,
    epoch: &EpochSpec,
) {
    let epoch_transactions = match transactions.get_mut(epoch) {
        Some(v) => v,
        None => {
            transactions.insert(*epoch, vec![]);
            transactions.get_mut(epoch).unwrap()
        }
    };
    epoch_transactions.push(transaction);
}

pub fn get_default_deployment_path(network: &StacksNetwork) -> &'static str {
    match network {
        StacksNetwork::Simnet => "deployments/default.simnet-plan.yaml",
        StacksNetwork::Devnet => "deployments/default.devnet-plan.yaml",
        StacksNetwork::Testnet => "deployments/default.testnet-plan.yaml",
        StacksNetwork::Mainnet => "deployments/default.mainnet-plan.yaml",
    }
}

pub fn load_deployment(
    project_root: &Path,
    deployment_plan_path: &Path,
) -> Result<DeploymentSpecification, String> {
    DeploymentSpecification::from_config_file(deployment_plan_path, project_root).map_err(|err| {
        format!(
            "error: {} syntax incorrect\n{err}",
            deployment_plan_path.display()
        )
    })
}

#[cfg(test)]
mod tests {
    use std::path::PathBuf;

    use clarity::vm::types::TupleData;
    use clarity::vm::{ClarityName, ClarityVersion, ContractName, Value};
    use clarity_repl::repl::clarity_values::to_raw_value;
    use clarity_repl::repl::settings::{ApiUrl, RemoteDataSettings};
    use clarity_repl::repl::SessionSettings;
    use indoc::indoc;

    use super::*;

    static DEPLOYER: &str = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM";

    #[test]
    fn historical_contract_survives_epoch_41_without_allowing_old_new_deploys() {
        let mut session = Session::new(SessionSettings::default());
        session.update_epoch(StacksEpochId::Epoch40);
        let mut spec = EmulatedContractPublishSpecification {
            contract_name: "historical".parse().unwrap(),
            emulated_sender: PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
            source: "(define-read-only (get-value) u1)".into(),
            clarity_version: ClarityVersion::Clarity2,
            location: "historical.clar".into(),
            skip_analysis: false,
            remap_principals: BTreeMap::new(),
        };
        handle_emulated_contract_publish(&mut session, &spec, None, StacksEpochId::Epoch40)
            .unwrap();
        session.advance_chain_tip(1);
        session.update_epoch(StacksEpochId::Epoch41);
        let result = session
            .eval(
                format!("(contract-call? '{DEPLOYER}.historical get-value)"),
                false,
            )
            .unwrap();
        let EvaluationResult::Snippet(value) = result.into_inner().result else {
            panic!("expected a call result");
        };
        assert_eq!(value.result, Value::UInt(1));

        spec.contract_name = "new-old-version".parse().unwrap();
        spec.skip_analysis = true;
        let errors =
            handle_emulated_contract_publish(&mut session, &spec, None, StacksEpochId::Epoch41)
                .unwrap_err();
        assert!(errors[0].diagnostic.message.contains("Clarity 2"));
        assert!(errors[0].diagnostic.message.contains("4.1"));
        spec.contract_name = "new-latest-version".parse().unwrap();
        spec.clarity_version = ClarityVersion::Clarity7;
        handle_emulated_contract_publish(&mut session, &spec, None, StacksEpochId::Epoch41)
            .unwrap();
        let result = session
            .eval(
                format!("(contract-call? '{DEPLOYER}.new-latest-version get-value)"),
                false,
            )
            .unwrap();
        let EvaluationResult::Snippet(value) = result.into_inner().result else {
            panic!("expected a call result");
        };
        assert_eq!(value.result, Value::UInt(1));
    }

    #[test]
    fn emulated_publish_gates_transient_contracts_at_epoch_41() {
        for (epoch, clarity_version) in [
            (StacksEpochId::Epoch40, ClarityVersion::Clarity6),
            (StacksEpochId::Epoch41, ClarityVersion::Clarity7),
        ] {
            let mut session = Session::new_without_boot_contracts(SessionSettings {
                epoch_id: Some(epoch),
                ..SessionSettings::default()
            });
            let sender = session.get_tx_sender();
            let deployer = PrincipalData::parse_standard_principal(DEPLOYER).unwrap();
            let principal: PrincipalData = deployer.clone().into();
            let mut spec = EmulatedContractPublishSpecification {
                contract_name: "__transient".parse().unwrap(),
                emulated_sender: deployer.clone(),
                source: "(define-read-only (get-value) u1)".into(),
                clarity_version,
                location: "transient.clar".into(),
                skip_analysis: false,
                remap_principals: BTreeMap::new(),
            };

            let result = handle_emulated_contract_publish(&mut session, &spec, None, epoch);
            if epoch == StacksEpochId::Epoch41 {
                let errors = result.unwrap_err();
                assert!(errors[0]
                    .diagnostic
                    .message
                    .contains("Transient contract not supported in Epoch 4.1"));
                assert_eq!(session.get_nonce(&principal).unwrap(), 0);
                let id =
                    QualifiedContractIdentifier::new(deployer, spec.contract_name.clone().into());
                assert!(!session.contracts.contains_key(&id));
            } else {
                result.unwrap();
                assert_eq!(session.get_nonce(&principal).unwrap(), 1);
            }
            assert_eq!(session.get_tx_sender(), sender);

            let before = session.get_nonce(&principal).unwrap();
            spec.contract_name = "ordinary".parse().unwrap();
            handle_emulated_contract_publish(&mut session, &spec, None, epoch).unwrap();
            assert_eq!(session.get_nonce(&principal).unwrap(), before + 1);
            assert_eq!(session.get_tx_sender(), sender);
        }
    }

    fn deploy_contract(
        session: &mut Session,
        name: &str,
        source: &str,
        epoch: StacksEpochId,
    ) -> Result<AnnotatedExecutionResult, Vec<LintDiagnostic>> {
        let emulated_publish_spec = EmulatedContractPublishSpecification {
            contract_name: name.parse().unwrap(),
            emulated_sender: PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
            source: source.to_string(),
            clarity_version: ClarityVersion::Clarity2,
            location: PathBuf::from("/contracts/contract_1.clar"),
            skip_analysis: false,
            remap_principals: BTreeMap::new(),
        };

        handle_emulated_contract_publish(session, &emulated_publish_spec, None, epoch)
    }

    mod boot_remap {
        use clarity_repl::repl::boot::{BOOT_MAINNET_ADDRESS, BOOT_TESTNET_ADDRESS};

        use super::*;

        const CALLS_MAINNET_POX: &str =
            "(define-public (go) (contract-call? 'SP000000000000000000002Q6VF78.pox-4 go))";
        const CALLS_TESTNET_POX: &str =
            "(define-public (go) (contract-call? 'ST000000000000000000002AMW42H.pox-4 go))";

        fn spec(source: &str, remapped: bool) -> EmulatedContractPublishSpecification {
            EmulatedContractPublishSpecification {
                contract_name: "staker".parse().unwrap(),
                emulated_sender: PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
                source: source.to_string(),
                clarity_version: ClarityVersion::Clarity2,
                location: PathBuf::from("/contracts/staker.clar"),
                skip_analysis: false,
                remap_principals: if remapped {
                    BTreeMap::from([(
                        PrincipalData::parse_standard_principal(BOOT_MAINNET_ADDRESS).unwrap(),
                        PrincipalData::parse_standard_principal(BOOT_TESTNET_ADDRESS).unwrap(),
                    )])
                } else {
                    BTreeMap::new()
                },
            }
        }

        /// The load-from-disk path: raw source off the `.clar` file plus the
        /// remap the plan recorded.
        #[test]
        fn a_recorded_remap_rewrites_raw_source() {
            assert_eq!(
                source_for_emulated_publish(&spec(CALLS_MAINNET_POX, true), false),
                CALLS_TESTNET_POX
            );
        }

        /// The in-memory path: the generator already rewrote the source, so
        /// re-applying the recorded remap must be a no-op.
        #[test]
        fn re_applying_a_recorded_remap_is_a_no_op() {
            assert_eq!(
                source_for_emulated_publish(&spec(CALLS_TESTNET_POX, true), false),
                CALLS_TESTNET_POX
            );
        }

        /// A plan generated without MXS, then deployed with MXS switched on:
        /// the remote node holds the real mainnet contracts, so the recorded
        /// remap must be ignored rather than trusted.
        #[test]
        fn mxs_overrides_a_recorded_remap() {
            assert_eq!(
                source_for_emulated_publish(&spec(CALLS_MAINNET_POX, true), true),
                CALLS_MAINNET_POX
            );
        }

        #[test]
        fn nothing_happens_without_a_recorded_remap() {
            for mxs in [false, true] {
                assert_eq!(
                    source_for_emulated_publish(&spec(CALLS_MAINNET_POX, false), mxs),
                    CALLS_MAINNET_POX,
                    "a plan with no recorded remap must deploy its source verbatim (mxs={mxs})"
                );
            }
        }
    }

    #[test]
    fn test_handle_emulated_publish() {
        let mut session = Session::new(SessionSettings::default());
        let epoch = StacksEpochId::Epoch25;
        session.update_epoch(epoch);

        let snippet = "(define-public (plus-2 (n int)) (ok (+ n 2)))";
        let result = deploy_contract(&mut session, "contract_1", snippet, epoch);
        assert!(result.is_ok());
    }

    #[test]
    fn test_handle_emulated_contract_call_with_simple_params() {
        let mut session = Session::new(SessionSettings::default());
        let epoch = StacksEpochId::Epoch25;
        session.update_epoch(epoch);

        let snippet = [
            "(define-data-var x int 0)",
            "(define-public (add (n int)) (ok (var-set x (+ (var-get x) n))))",
        ]
        .join("\n");
        let result = deploy_contract(&mut session, "contract_1", &snippet, epoch);
        assert!(result.is_ok());

        let contract_id = QualifiedContractIdentifier::new(
            PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
            ContractName::from_literal("contract_1"),
        );

        let contract_call_spec = EmulatedContractCallSpecification {
            contract_id: contract_id.clone(),
            emulated_sender: PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
            method: ClarityName::from_literal("add"),
            parameters: vec!["1".to_string()],
        };
        let result = handle_emulated_contract_call(&mut session, &contract_call_spec);
        assert!(result.is_ok());

        let var_x = session.interpreter.get_data_var(&contract_id, "x");
        assert_eq!(var_x, Some(to_raw_value(&Value::Int(1))));
    }

    #[test]
    fn test_handle_emulated_contract_call_with_list() {
        let mut session = Session::new(SessionSettings::default());
        let epoch = StacksEpochId::Epoch25;
        session.update_epoch(epoch);

        let snippet = [
            "(define-data-var sum int 0)",
            "(define-public (set-sum (i int) (ns (list 10 int)))",
            "  (ok (var-set sum (fold + ns i)))",
            ")",
        ]
        .join("\n");
        let result = deploy_contract(&mut session, "contract_1", &snippet, epoch);
        assert!(result.is_ok());

        let contract_id = QualifiedContractIdentifier::new(
            PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
            ContractName::from_literal("contract_1"),
        );

        let contract_call_spec = EmulatedContractCallSpecification {
            contract_id: contract_id.clone(),
            emulated_sender: PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
            method: ClarityName::from_literal("set-sum"),
            parameters: vec!["2".to_string(), "(list 20 20)".to_string()],
        };
        let result = handle_emulated_contract_call(&mut session, &contract_call_spec);
        assert!(result.is_ok());

        let var_x = session.interpreter.get_data_var(&contract_id, "sum");
        assert_eq!(var_x, Some(to_raw_value(&Value::Int(42))));
    }

    #[test]
    fn test_emulated_plan_transactions_consume_the_senders_nonce() {
        // Publishes and emulated calls are transactions from the plan's sender.
        let mut session = Session::new(SessionSettings::default());
        let epoch = StacksEpochId::Epoch25;
        session.update_epoch(epoch);

        let deployer: PrincipalData = PrincipalData::parse_standard_principal(DEPLOYER)
            .unwrap()
            .into();
        assert_eq!(session.get_nonce(&deployer).unwrap(), 0);

        let snippet = [
            "(define-data-var x int 0)",
            "(define-public (add (n int)) (ok (var-set x (+ (var-get x) n))))",
            "(define-public (boom) (ok (/ (var-get x) 0)))",
        ]
        .join("\n");
        deploy_contract(&mut session, "contract_1", &snippet, epoch).unwrap();
        assert_eq!(
            session.get_nonce(&deployer).unwrap(),
            1,
            "an emulated publish is a transaction"
        );

        let contract_id = QualifiedContractIdentifier::new(
            PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
            ContractName::from_literal("contract_1"),
        );
        let call = |method: &'static str| EmulatedContractCallSpecification {
            contract_id: contract_id.clone(),
            emulated_sender: PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
            method: ClarityName::from_literal(method),
            parameters: vec![],
        };

        // Assert the state change so the successful call cannot pass as a no-op.
        let mut spec = call("add");
        spec.parameters = vec!["1".to_string()];
        handle_emulated_contract_call(&mut session, &spec).unwrap();
        assert_eq!(
            session.interpreter.get_data_var(&contract_id, "x"),
            Some(to_raw_value(&Value::Int(1)))
        );
        assert_eq!(session.get_nonce(&deployer).unwrap(), 2);

        assert!(
            handle_emulated_contract_call(&mut session, &call("boom")).is_err(),
            "dividing by zero must surface as an error"
        );
        assert_eq!(
            session.get_nonce(&deployer).unwrap(),
            3,
            "a failed-but-included plan call still consumes a nonce"
        );

        // `UndefinedFunction` is an included failure from epoch 2.1 onward.
        assert!(handle_emulated_contract_call(&mut session, &call("nope")).is_err());
        assert_eq!(
            session.get_nonce(&deployer).unwrap(),
            4,
            "an undefined function is an included runtime failure from epoch 2.1"
        );
    }

    #[test]
    fn test_handle_emulated_contract_call_with_tuple() {
        let mut session = Session::new(SessionSettings::default());
        let epoch = StacksEpochId::Epoch25;
        session.update_epoch(epoch);

        let snippet = [
            "(define-data-var data { a: int, b: uint } { a: 0, b: u0} )",
            "(define-public (set-data (l { a: int }) (r { b: uint }))",
            "  (ok (var-set data (merge l r)))",
            ")",
        ]
        .join("\n");
        let result = deploy_contract(&mut session, "contract_1", &snippet, epoch);
        assert!(result.is_ok());

        let contract_id = QualifiedContractIdentifier::new(
            PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
            ContractName::from_literal("contract_1"),
        );

        let contract_call_spec = EmulatedContractCallSpecification {
            contract_id: contract_id.clone(),
            emulated_sender: PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
            method: ClarityName::from_literal("set-data"),
            parameters: vec!["{ a: 2 }".to_string(), "{ b: u3 }".to_string()],
        };
        let result = handle_emulated_contract_call(&mut session, &contract_call_spec);
        assert!(result.is_ok());

        let data = session.interpreter.get_data_var(&contract_id, "data");
        assert_eq!(
            data,
            Some(to_raw_value(&Value::Tuple(
                TupleData::from_data(vec![
                    (
                        ClarityName::try_from("a".to_owned()).unwrap(),
                        Value::Int(2),
                    ),
                    (
                        ClarityName::try_from("b".to_owned()).unwrap(),
                        Value::UInt(3),
                    )
                ])
                .unwrap()
            )))
        );
    }

    /// Contract source that triggers a lint warning (unused constant)
    /// when analysis is enabled with default lints.
    const LINT_TRIGGERING_SOURCE: &str = "(define-constant UNUSED_CONST u42)";

    /// Deploying a contract with `skip_analysis: false` and default lints enabled
    /// should produce lint diagnostics (e.g., "never used").
    #[test]
    fn deploy_with_analysis_produces_lint_diagnostics() {
        let settings = SessionSettings::default();
        let mut session = Session::new(settings);
        let epoch = StacksEpochId::Epoch25;
        session.update_epoch(epoch);

        // Enable default lints on the session so analysis actually runs
        session.interpreter.repl_settings.analysis = clarity_repl::analysis::Settings::try_from(
            clarity_repl::analysis::SettingsFile::default(),
        )
        .unwrap();

        let spec = EmulatedContractPublishSpecification {
            contract_name: "lint-test".parse().unwrap(),
            emulated_sender: PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
            source: LINT_TRIGGERING_SOURCE.to_string(),
            clarity_version: ClarityVersion::Clarity2,
            location: PathBuf::from("/contracts/lint-test.clar"),
            skip_analysis: false,
            remap_principals: BTreeMap::new(),
        };

        let result = handle_emulated_contract_publish(&mut session, &spec, None, epoch);
        let annotated = result.expect("contract should deploy successfully");
        assert!(
            annotated
                .lint_diagnostics
                .iter()
                .any(|ld| ld.diagnostic.message.contains("never used")),
            "expected 'never used' lint warning, got: {:?}",
            annotated.lint_diagnostics
        );
    }

    /// Deploying a contract with `skip_analysis: true` should produce NO lint
    /// diagnostics even when the session has lints enabled.
    #[test]
    fn deploy_with_skip_analysis_produces_no_lint_diagnostics() {
        let settings = SessionSettings::default();
        let mut session = Session::new(settings);
        let epoch = StacksEpochId::Epoch25;
        session.update_epoch(epoch);

        // Enable default lints — but skip_analysis on the contract overrides
        session.interpreter.repl_settings.analysis = clarity_repl::analysis::Settings::try_from(
            clarity_repl::analysis::SettingsFile::default(),
        )
        .unwrap();

        let spec = EmulatedContractPublishSpecification {
            contract_name: "lint-test".parse().unwrap(),
            emulated_sender: PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
            source: LINT_TRIGGERING_SOURCE.to_string(),
            clarity_version: ClarityVersion::Clarity2,
            location: PathBuf::from("/contracts/lint-test.clar"),
            skip_analysis: true,
            remap_principals: BTreeMap::new(),
        };

        let result = handle_emulated_contract_publish(&mut session, &spec, None, epoch);
        let execution_result = result.expect("contract should deploy successfully");
        let lint_diags: Vec<_> = execution_result
            .diagnostics
            .iter()
            .filter(|d| d.message.contains("never used"))
            .collect();
        assert!(
            lint_diags.is_empty(),
            "expected no lint diagnostics with skip_analysis=true, got: {lint_diags:?}"
        );
    }

    /// When analysis is globally disabled via `disable_all_lints()` (as done by
    /// `setup_session_with_deployment` when `enable_analysis=false`),
    /// deploying a contract should produce NO lint diagnostics even when
    /// `skip_analysis` is false on the contract itself — because the session
    /// has no lints configured.
    #[test]
    fn deploy_with_analysis_globally_disabled_produces_no_diagnostics() {
        let settings = SessionSettings::default();
        let mut session = Session::new(settings);
        let epoch = StacksEpochId::Epoch25;
        session.update_epoch(epoch);

        // Enable default lints, then disable them globally
        // (this is what setup_session_with_deployment does when enable_analysis=false)
        session.interpreter.repl_settings.analysis = clarity_repl::analysis::Settings::try_from(
            clarity_repl::analysis::SettingsFile::default(),
        )
        .unwrap();
        session
            .interpreter
            .repl_settings
            .analysis
            .disable_all_lints();

        let spec = EmulatedContractPublishSpecification {
            contract_name: "lint-test".parse().unwrap(),
            emulated_sender: PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
            source: LINT_TRIGGERING_SOURCE.to_string(),
            clarity_version: ClarityVersion::Clarity2,
            location: PathBuf::from("/contracts/lint-test.clar"),
            skip_analysis: false, // Even with skip_analysis=false, disable_all_lints() prevents lints
            remap_principals: BTreeMap::new(),
        };

        let result = handle_emulated_contract_publish(&mut session, &spec, None, epoch);
        let execution_result = result.expect("contract should deploy successfully");
        let lint_diags: Vec<_> = execution_result
            .diagnostics
            .iter()
            .filter(|d| d.message.contains("never used"))
            .collect();
        assert!(
            lint_diags.is_empty(),
            "expected no lint diagnostics after disable_all_lints(), got: {lint_diags:?}"
        );
    }

    /// Create a session with default lints enabled and a deployment containing
    /// a lint-triggering contract, then run `update_session_with_deployment_plan`.
    fn deploy_lint_triggering_contract_via_deployment_plan(
        disable_analysis: bool,
    ) -> ExecutionResultMap {
        let mut session = Session::new(SessionSettings::default());
        let epoch = StacksEpochId::Epoch25;
        session.update_epoch(epoch);

        session.interpreter.repl_settings.analysis = clarity_repl::analysis::Settings::try_from(
            clarity_repl::analysis::SettingsFile::default(),
        )
        .unwrap();
        if disable_analysis {
            session
                .interpreter
                .repl_settings
                .analysis
                .disable_all_lints();
        }

        let deployment = DeploymentSpecification {
            id: 0,
            name: "test".to_string(),
            network: StacksNetwork::Simnet,
            stacks_node: None,
            bitcoin_node: None,
            genesis: None,
            contracts: BTreeMap::new(),
            contract_remaps: None,
            plan: TransactionPlanSpecification {
                batches: vec![TransactionsBatchSpecification {
                    id: 0,
                    transactions: vec![TransactionSpecification::EmulatedContractPublish(
                        EmulatedContractPublishSpecification {
                            contract_name: "lint-test".parse().unwrap(),
                            emulated_sender: PrincipalData::parse_standard_principal(DEPLOYER)
                                .unwrap(),
                            source: LINT_TRIGGERING_SOURCE.to_string(),
                            clarity_version: ClarityVersion::Clarity2,
                            location: PathBuf::from("/contracts/lint-test.clar"),
                            skip_analysis: false,
                            remap_principals: BTreeMap::new(),
                        },
                    )],
                    epoch: Some(EpochSpec::Epoch2_4),
                }],
            },
        };

        update_session_with_deployment_plan(&mut session, &deployment, None)
    }

    /// End-to-end test: `update_session_with_deployment_plan` with analysis
    /// disabled should produce no lint diagnostics in execution results.
    /// This simulates the `clarinet console` and `npm test` codepaths.
    #[test]
    fn update_session_no_lint_diagnostics_when_analysis_disabled() {
        let results = deploy_lint_triggering_contract_via_deployment_plan(true);

        for (contract_id, result) in results {
            match result {
                Ok(execution_result) => {
                    let lint_diags: Vec<_> = execution_result
                        .diagnostics
                        .iter()
                        .filter(|d| d.message.contains("never used"))
                        .collect();
                    assert!(
                        lint_diags.is_empty(),
                        "contract {contract_id} should have no lint diagnostics, got: {lint_diags:?}"
                    );
                }
                Err(diags) => panic!("contract {contract_id} deployment failed: {diags:?}"),
            }
        }
    }

    /// Counterpart: with default lints enabled and skip_analysis=false,
    /// `update_session_with_deployment_plan` DOES produce lint diagnostics.
    #[test]
    fn update_session_produces_lint_diagnostics_when_analysis_enabled() {
        let results = deploy_lint_triggering_contract_via_deployment_plan(false);

        let has_lint_warning = results.into_iter().any(|(_, result)| {
            result
                .map(|r| {
                    r.lint_diagnostics
                        .iter()
                        .any(|ld| ld.diagnostic.message.contains("never used"))
                })
                .unwrap_or(false)
        });
        assert!(
            has_lint_warning,
            "expected lint diagnostics when analysis is enabled"
        );
    }

    #[test]
    fn test_stx_transfer() {
        let mut session = Session::new(SessionSettings::default());
        let epoch = StacksEpochId::Epoch25;
        session.update_epoch(epoch);

        let sender = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
        let receiver = "ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG";
        let sender_principal = PrincipalData::parse_standard_principal(sender).unwrap();
        let receiver_principal = PrincipalData::parse_standard_principal(receiver).unwrap();

        let _ = session
            .interpreter
            .mint_stx_balance(PrincipalData::Standard(sender_principal.clone()), 1000000);

        let stx_transfer_spec = StxTransferSpecification {
            expected_sender: sender_principal,
            recipient: PrincipalData::Standard(receiver_principal),
            mstx_amount: 1000,
            cost: 0,
            anchor_block_only: true,
            memo: [0u8; 34],
        };

        handle_stx_transfer(&mut session, &stx_transfer_spec);

        let assets_maps = session.interpreter.get_assets_maps();
        let stx_maps = assets_maps.get("STX").unwrap();
        assert_eq!(*stx_maps.get(sender).unwrap(), 999000);
        assert_eq!(*stx_maps.get(receiver).unwrap(), 1000);
    }

    // -------- AstCacheRestoreGuard unit tests --------
    //
    // Cover the two branches directly: an uncommitted `Drop` must push
    // `pending` back into the input cache, and `commit()` must hand the
    // entries to the caller while leaving the input cache empty.

    fn fake_cached_ast() -> CachedContractAST {
        let session = Session::new(SessionSettings::default());
        let source = "(define-data-var x uint u0)";
        let contract = ClarityContract {
            code_source: ClarityCodeSource::ContractInMemory(source.to_string()),
            deployer: ContractDeployer::Address(DEPLOYER.to_string()),
            name: "dummy".parse().unwrap(),
            clarity_version: ClarityVersion::Clarity3,
            epoch: clarity_repl::repl::Epoch::Specific(StacksEpochId::Epoch31),
            skip_analysis: false,
        };
        let (ast, diags, ast_success) = session.interpreter.build_ast(&contract);
        CachedContractAST::new(
            source,
            ast,
            diags,
            ast_success,
            ClarityVersion::Clarity3,
            StacksEpochId::Epoch31,
        )
    }

    #[test]
    fn ast_cache_restore_guard_drops_pending_into_input_on_uncommitted_drop() {
        let mut input = HashMap::new();
        let key = (PathBuf::from("/contracts/test.clar"), Environment::OnChain);

        {
            let mut guard = AstCacheRestoreGuard::new(&mut input);
            guard.insert(key.clone(), fake_cached_ast());
            // Intentionally drop without `.commit()`.
        }

        assert_eq!(
            input.len(),
            1,
            "Drop without commit should push pending entries back into input"
        );
        assert!(input.contains_key(&key));
    }

    #[test]
    fn ast_cache_restore_guard_commit_yields_pending_and_leaves_input_empty() {
        let mut input = HashMap::new();
        let key = (PathBuf::from("/contracts/test.clar"), Environment::OnChain);

        let committed = {
            let mut guard = AstCacheRestoreGuard::new(&mut input);
            guard.insert(key.clone(), fake_cached_ast());
            guard.commit()
        };

        assert_eq!(
            committed.len(),
            1,
            "commit() should hand the caller the accumulated entries"
        );
        assert!(committed.contains_key(&key));
        assert!(
            input.is_empty(),
            "committed entries must not leak back into the input cache"
        );
    }

    fn genesis_with_balance(balance: u128) -> GenesisSpecification {
        GenesisSpecification {
            wallets: vec![WalletSpecification {
                name: "deployer".to_string(),
                address: PrincipalData::parse_standard_principal(DEPLOYER).unwrap(),
                balance,
                sbtc_balance: 0,
            }],
            contracts: vec![],
        }
    }

    fn contractless_deployment(
        genesis: GenesisSpecification,
        epoch: EpochSpec,
    ) -> DeploymentSpecification {
        DeploymentSpecification {
            id: 0,
            name: "test".to_string(),
            network: StacksNetwork::Simnet,
            stacks_node: None,
            bitcoin_node: None,
            genesis: Some(genesis),
            plan: TransactionPlanSpecification {
                batches: vec![TransactionsBatchSpecification {
                    id: 0,
                    transactions: vec![],
                    epoch: Some(epoch),
                }],
            },
            contracts: BTreeMap::new(),
            contract_remaps: None,
        }
    }

    /// `contractless_deployment` chunked into `batches` batches at one epoch, as
    /// a project past `tx_chain_limit` is.
    fn multi_batch_deployment(
        genesis: GenesisSpecification,
        epoch: EpochSpec,
        batches: usize,
    ) -> DeploymentSpecification {
        let mut deployment = contractless_deployment(genesis, epoch);
        deployment
            .plan
            .batches
            .extend((1..batches).map(|id| TransactionsBatchSpecification {
                id,
                transactions: vec![],
                epoch: Some(epoch),
            }));
        deployment
    }

    fn deployer_balance(session: &Session) -> u128 {
        session.interpreter.get_balance_for_account(DEPLOYER, "STX")
    }

    fn stacks_height(session: &Session) -> u32 {
        session
            .interpreter
            .datastore
            .get_current_stacks_block_height()
    }

    #[test]
    fn base_session_cache_hit_matches_a_fresh_build() {
        let deployment = contractless_deployment(genesis_with_balance(4_200), EpochSpec::Epoch3_1);
        let mut cache = BaseSessionCache::default();

        let miss = cache.prepared_session(SessionSettings::default(), &deployment);
        let hit = cache.prepared_session(SessionSettings::default(), &deployment);

        assert_eq!(deployer_balance(&hit.0), deployer_balance(&miss.0));
        assert_eq!(
            hit.0.boot_contracts.keys().collect::<Vec<_>>(),
            miss.0.boot_contracts.keys().collect::<Vec<_>>(),
            "a cached base must carry the same boot set as a fresh one"
        );
    }

    /// Running a plan consumes the session it was handed, so the cache must hold
    /// a copy rather than the one it gave out.
    #[test]
    fn base_session_cache_is_not_consumed_by_its_clones() {
        let deployment = contractless_deployment(genesis_with_balance(4_200), EpochSpec::Epoch3_1);
        let mut cache = BaseSessionCache::default();

        let first = cache.prepared_session(SessionSettings::default(), &deployment);
        resume_session_with_deployment_plan(first, &deployment, None);

        let second = cache.prepared_session(SessionSettings::default(), &deployment);
        assert_eq!(deployer_balance(&second.0), 4_200);
        assert_eq!(
            second.0.interpreter.datastore.get_current_epoch(),
            StacksEpochId::Epoch31
        );
    }

    /// `prepare` performs the first batch's tip advance and `run_deployment_plan`
    /// skips it for batch 0 only, so an N-batch plan must advance the tip exactly
    /// N-1 further times. One batch cannot tell a correct skip from a missing
    /// advance; three can. Spending the base first also pins that a reused one
    /// restarts where it was cached rather than where the last run ended.
    #[test]
    fn cached_multi_batch_plan_advances_the_tip_once_per_batch() {
        const BATCHES: usize = 3;
        let deployment =
            multi_batch_deployment(genesis_with_balance(4_200), EpochSpec::Epoch3_1, BATCHES);
        let mut cache = BaseSessionCache::default();

        let first = cache.prepared_session(SessionSettings::default(), &deployment);
        let base_height = stacks_height(&first.0);
        let (spent, _) = resume_session_with_deployment_plan(first, &deployment, None);
        assert_eq!(
            stacks_height(&spent),
            base_height + BATCHES as u32 - 1,
            "every batch past the first advances the tip exactly once"
        );

        let second = cache.prepared_session(SessionSettings::default(), &deployment);
        assert_eq!(
            stacks_height(&second.0),
            base_height,
            "a reused base must restart where it was cached"
        );

        let (cached, _) = resume_session_with_deployment_plan(second, &deployment, None);
        assert_eq!(stacks_height(&cached), stacks_height(&spent));
        assert_eq!(deployer_balance(&cached), 4_200);
    }

    #[test]
    fn base_session_cache_rebuilds_when_genesis_changes() {
        let mut cache = BaseSessionCache::default();

        let first = contractless_deployment(genesis_with_balance(4_200), EpochSpec::Epoch3_1);
        let stale = cache.prepared_session(SessionSettings::default(), &first);
        assert_eq!(deployer_balance(&stale.0), 4_200);

        let second = contractless_deployment(genesis_with_balance(9_900), EpochSpec::Epoch3_1);
        let fresh = cache.prepared_session(SessionSettings::default(), &second);
        assert_eq!(
            deployer_balance(&fresh.0),
            9_900,
            "a changed genesis balance must invalidate the cached base"
        );
    }

    #[test]
    fn base_session_cache_rebuilds_when_the_first_batch_epoch_changes() {
        let mut cache = BaseSessionCache::default();

        let early = contractless_deployment(genesis_with_balance(4_200), EpochSpec::Epoch2_1);
        let early_session = cache.prepared_session(SessionSettings::default(), &early);

        let late = contractless_deployment(genesis_with_balance(4_200), EpochSpec::Epoch3_1);
        let late_session = cache.prepared_session(SessionSettings::default(), &late);

        assert_eq!(
            late_session.0.interpreter.datastore.get_current_epoch(),
            StacksEpochId::Epoch31
        );
        assert!(
            late_session.0.boot_contracts.len() > early_session.0.boot_contracts.len(),
            "a later epoch installs more boot contracts, so the base cannot be reused"
        );
    }

    /// The mismatch `PreparedSession` exists to prevent, run through the public
    /// entry point: two plans pinning different epochs share one cache, and each
    /// must execute at its own. Inheriting the other's base would leave the second
    /// plan running at the first's epoch with the first's boot set — silently,
    /// since nothing about a session says which plan prepared it.
    #[test]
    fn a_second_plan_does_not_inherit_the_first_plans_epoch() {
        let mut cache = BaseSessionCache::default();

        let early = contractless_deployment(genesis_with_balance(4_200), EpochSpec::Epoch2_1);
        let (early_session, _) =
            cache.run_deployment_plan(SessionSettings::default(), &early, None);

        let late = contractless_deployment(genesis_with_balance(4_200), EpochSpec::Epoch3_1);
        let (late_session, _) = cache.run_deployment_plan(SessionSettings::default(), &late, None);

        assert_eq!(
            early_session.interpreter.datastore.get_current_epoch(),
            StacksEpochId::Epoch21
        );
        assert_eq!(
            late_session.interpreter.datastore.get_current_epoch(),
            StacksEpochId::Epoch31
        );
        assert!(
            late_session.boot_contracts.len() > early_session.boot_contracts.len(),
            "each plan carries the boot set of its own epoch"
        );
    }

    /// The three responses `Session::new` needs to stand up a remote datastore.
    /// Copied from clarity-repl's `HttpClient` tests; only `stacks_tip_height`
    /// and the heights derived from it matter here.
    const REMOTE_INFO: &str = indoc! {r#"
        {
            "peer_version": 402653196,
            "pox_consensus": "0ce291b675bb0148b435a884e250aafc3fd6bc86",
            "burn_block_height": 882262,
            "stable_pox_consensus": "f517f5aced5be836f9fe10980ff06108a6a2acec",
            "stable_burn_block_height": 882255,
            "network_id": 1,
            "parent_network_id": 3652501241,
            "stacks_tip_height": 556946,
            "stacks_tip": "70526983b920b31d5e0d65750033a4dc2f328f31a3ffeb1f8780bfb164d50502",
            "stacks_tip_consensus_hash": "0ce291b675bb0148b435a884e250aafc3fd6bc86",
            "genesis_chainstate_hash": "74237aa39aa50a83de11a4f53e9d3bb7d43461d1de9873f402e5453ae60bc59b",
            "unanchored_tip": null,
            "unanchored_seq": null,
            "tenure_height": 184037,
            "is_fully_synced": true,
            "node_public_key": "02e0ce39375d699d164f90cc815427943c5acccca02069e394f9ed28d2c2bca317",
            "node_public_key_hash": "d5b1f3c7f9b2ffa8ac610170d1352550d240197c",
            "stackerdbs": []
        }
    "#};

    const REMOTE_BLOCK: &str = indoc! {r#"
        {
            "height": 556946,
            "hash": "0x70526983b920b31d5e0d65750033a4dc2f328f31a3ffeb1f8780bfb164d50502",
            "index_hash": "0xa246be7256de49aa6923074a53507a839b2ba356f8809f8e7448c87b5c1891e9",
            "time": 1738667305,
            "time_iso": "2025-02-04T11:08:25.000Z",
            "tenure_height": 184037,
            "tx_count": 1,
            "bitcoin_block": {
                "height": 882262,
                "hash": "0x000000000000000000012f34a6727bf7dc9ceae203022cb14a3b37fe8de0e6ad",
                "time": 1738666756,
                "time_iso": "2025-02-04T10:59:16.000Z"
            },
            "parent_block": {
                "hash": "0x06dd38d5315c133b08cefdedb5c51f2e91fd8a0474e07b3d1a740c19bc21842e",
                "index_hash": "0x1d39f5eb45aa0e78cc256ea6ed180dcb9e8c87bea11ecf8102ef9bced5f3f73b"
            },
            "size": 233,
            "execution_cost": {
                "read_count": 0,
                "read_length": 0,
                "runtime": 0,
                "write_count": 0,
                "write_length": 0
            }
        }
    "#};

    const REMOTE_SORTITION: &str = indoc! {r#"
        [{
            "burn_block_hash": "0x000000000000000000012f34a6727bf7dc9ceae203022cb14a3b37fe8de0e6ad",
            "burn_block_height": 882262,
            "burn_header_timestamp": 1738666756,
            "sortition_id": "0x6e79b604db6d97b9289f04f446e78ec871a6b16972b02674bc3ea2bdec200fb9",
            "parent_sortition_id": "0x8b2dedebf5b8c72c1e8ede00abd1f417d755ac7f513dbf3c3d007494404115d3",
            "consensus_hash": "0x0ce291b675bb0148b435a884e250aafc3fd6bc86",
            "was_sortition": true,
            "miner_pk_hash160": "0x37e79a837b4071a1fc6c1b49208e7d2141a25905",
            "stacks_parent_ch": "0xcd18600459e4da24ede6662cc4df6bcece61b5f9",
            "last_sortition_ch": "0xcd18600459e4da24ede6662cc4df6bcece61b5f9",
            "committed_block_hash": "0xbf7e26ee22b18461dfed70cc114372a0f8a61249de2f20b120e6fe63da5a45e4"
        }]
    "#};

    fn remote_settings(api_url: &str) -> SessionSettings {
        let mut settings = SessionSettings::default();
        settings.repl_settings.remote_data = RemoteDataSettings {
            enabled: true,
            api_url: ApiUrl(api_url.to_string()),
            // The case that matters: an unpinned height is whatever the API
            // reports *now*, and `BaseSessionKey` only ever sees this `None`.
            initial_height: None,
            use_mainnet_wallets: false,
        };
        settings
    }

    /// No genesis and no batches, so `prepare_session_for_deployment_plan` is
    /// inert and the only network traffic is `Session::new`'s own.
    fn remote_deployment() -> DeploymentSpecification {
        let mut deployment = contractless_deployment(genesis_with_balance(0), EpochSpec::Epoch3_1);
        deployment.genesis = None;
        deployment.plan.batches.clear();
        deployment
    }

    /// A remote-data session resolves its chain tip and datastore contents from
    /// the network inside `Session::new`, and neither reaches `BaseSessionKey` —
    /// the `initial_height` setting reads `None` however the tip resolved. Serving
    /// one from the cache would pin whichever tip the first save saw, so these
    /// must rebuild every time and leave no entry behind.
    #[test]
    fn remote_data_sessions_are_never_cached() {
        let mut server = mockito::Server::new();
        let info = server
            .mock("GET", "/v2/info")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(REMOTE_INFO)
            .expect(2)
            .create();
        let _block = server
            .mock("GET", "/extended/v3/blocks/556946")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(REMOTE_BLOCK)
            .create();
        let _epochs = server
            .mock("GET", "/v2/pox")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(r#"{"epochs": [{"epoch_id": "Epoch31", "start_height": 875000}]}"#)
            .create();
        let _sortition = server
            .mock("GET", "/v3/sortitions/burn_height/882262")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(REMOTE_SORTITION)
            .create();

        let mut cache = BaseSessionCache::default();

        // Prime it locally first, so the remote calls have an entry to drop
        // rather than an already-empty cache to leave alone.
        let local = contractless_deployment(genesis_with_balance(4_200), EpochSpec::Epoch3_1);
        cache.prepared_session(SessionSettings::default(), &local);
        assert!(cache.entry.is_some(), "a local session is cached");

        let remote = remote_deployment();
        let settings = remote_settings(&server.url());
        cache.prepared_session(settings.clone(), &remote);
        cache.prepared_session(settings, &remote);

        // Both calls re-resolved the tip against the API instead of inheriting
        // the first one's — exactly what skipping the cache buys.
        info.assert();
        assert_eq!(
            cache.hits(),
            0,
            "a remote session is never served from the cache"
        );
        assert!(
            cache.entry.is_none(),
            "and evicts the local entry rather than pinning its boot set"
        );
    }
}
