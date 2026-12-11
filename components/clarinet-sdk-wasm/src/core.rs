use std::collections::{BTreeMap, HashMap};
use std::panic;
use std::path::{Path, PathBuf};

use clarinet_defaults::DEFAULT_EPOCH;
use clarinet_deployments::diagnostic_digest::DiagnosticsDigest;
use clarinet_deployments::project_contracts::list_project_contracts;
use clarinet_deployments::types::{
    DeploymentGenerationArtifacts, DeploymentSpecification, DeploymentSpecificationFile,
    TransactionSpecificationFile,
};
use clarinet_deployments::{
    backfill_boot_remap, contract_interface_from_result, generate_default_deployment,
    get_default_deployment_path, initiate_session_from_manifest,
    update_session_with_deployment_plan,
};
use clarinet_files::{paths, FileAccessor, ProjectManifest, StacksNetwork, WASMFileSystemAccessor};
use clarity::types::chainstate::{StacksAddress, Txid};
use clarity::types::Address;
use clarity::vm::analysis::contract_interface_builder::{
    ContractInterface, ContractInterfaceFunction, ContractInterfaceFunctionAccess,
};
use clarity::vm::types::{PrincipalData, QualifiedContractIdentifier, StandardPrincipalData};
use clarity::vm::{ClarityVersion, EvaluationResult, ExecutionResult, Value};
use clarity_repl::repl::boot::{
    remap_mainnet_boot_principals, BOOT_MAINNET_ADDRESS, BOOT_TESTNET_ADDRESS,
};
use clarity_repl::repl::clarity_values::{uint8_to_string, uint8_to_value, value_from_bytes_exact};
use clarity_repl::repl::contract_name::DeployableContractName;
use clarity_repl::repl::hooks::perf::CostField;
use clarity_repl::repl::interpreter::{
    validate_call_args_for_epoch, BlockInclusion, FailureKind, FailureReceipt,
};
use clarity_repl::repl::post_conditions::{
    parse_post_condition_mode, PostConditionCheck, DEFAULT_POST_CONDITION_MODE,
};
use clarity_repl::repl::raw_transaction::RawTransactionMetadata;
use clarity_repl::repl::session::{CallKind, CostsReport};
use clarity_repl::repl::settings::RemoteDataSettings;
use clarity_repl::repl::{
    clarity_values, epoch_from_str, ClarityCodeSource, ClarityContract, ContractDeployer, Epoch,
    Session, SessionSettings,
};
use clarity_repl::utils::sdk_events::serialize_events;
use clarity_repl::utils::{serialize_display, Environment};
use gloo_utils::format::JsValueSerdeExt;
use js_sys::Function as JsFunction;
use serde::{Deserialize, Serialize};
use serde_json::json;
use serde_wasm_bindgen::to_value as encode_to_js;
use wasm_bindgen::prelude::*;
use wasm_bindgen::JsValue;

#[wasm_bindgen]
extern "C" {
    #[wasm_bindgen(typescript_type = "Map<string, Map<string, bigint>>")]
    pub type AssetsMap;
    #[wasm_bindgen(typescript_type = "Map<string, string>")]
    pub type Accounts;
    #[wasm_bindgen(typescript_type = "EpochString")]
    pub type EpochString;
    #[wasm_bindgen(typescript_type = "ClarityVersionString")]
    pub type ClarityVersionString;
    #[wasm_bindgen(typescript_type = "IContractAST")]
    pub type IContractAST;
    #[wasm_bindgen(typescript_type = "Map<string, IContractInterface>")]
    pub type IContractInterfaces;
    #[wasm_bindgen(typescript_type = "ProjectContract[]")]
    pub type ProjectContracts;
}

impl EpochString {
    pub fn new(obj: &str) -> Self {
        Self {
            obj: JsValue::from_str(obj),
        }
    }
}

macro_rules! log {
    ( $( $t:tt )* ) => {
        web_sys::console::log_1(&format!( $( $t )* ).into());
    }
}

struct DeploymentArtifacts {
    artifacts: DeploymentGenerationArtifacts,
    deployment: DeploymentSpecification,
    manifest: ProjectManifest,
}

#[derive(Debug, Deserialize)]
struct CallContractArgsJSON {
    contract: String,
    method: String,
    args_maps: Vec<HashMap<usize, u8>>,
    sender: String,
    #[serde(rename = "postConditions", default)]
    post_conditions: Option<Vec<String>>,
    #[serde(rename = "postConditionMode", default)]
    post_condition_mode: Option<String>,
}

#[derive(Debug, Deserialize)]
#[wasm_bindgen]
pub struct CallFnArgs {
    contract: String,
    method: String,
    args: Vec<Vec<u8>>,
    sender: String,
    /// Consensus-serialized post-conditions, hex-encoded.
    post_conditions: Option<Vec<String>>,
    post_condition_mode: Option<String>,
}

#[wasm_bindgen]
impl CallFnArgs {
    #[wasm_bindgen(constructor)]
    pub fn new(
        contract: String,
        method: String,
        args: Vec<js_sys::Uint8Array>,
        sender: String,
        post_conditions: Option<Vec<String>>,
        post_condition_mode: Option<String>,
    ) -> Self {
        Self {
            contract,
            method,
            args: args.into_iter().map(|a| a.to_vec()).collect(),
            sender,
            post_conditions,
            post_condition_mode,
        }
    }

    /*
      The mineBlock method receives an JSON Array of Txs, including ContractCalls.
      Because it's JSON, the Uint8Array arguments are passed as Map<index, value> instead of Vec<u8>.
      This method transform the Map back into a Vec.
    */
    fn from_json_args(json_args: CallContractArgsJSON) -> Result<Self, String> {
        let args = json_args
            .args_maps
            .into_iter()
            .map(|arg| {
                let mut parsed_arg = vec![0; arg.len()];
                for (i, v) in arg {
                    *parsed_arg.get_mut(i).ok_or("Invalid argument byte index")? = v;
                }
                Ok(parsed_arg)
            })
            .collect::<Result<Vec<_>, String>>()?;

        Ok(Self {
            contract: json_args.contract,
            method: json_args.method,
            args,
            sender: json_args.sender,
            post_conditions: json_args.post_conditions,
            post_condition_mode: json_args.post_condition_mode,
        })
    }
}

/// Decode contract-call arguments as a node decodes a transaction's.
fn decode_call_args(args: &[Vec<u8>]) -> Result<Vec<Value>, String> {
    args.iter()
        .map(|arg| {
            value_from_bytes_exact(arg)
                .map_err(|error| format!("Invalid Clarity argument: {error}"))
        })
        .collect()
}

fn clarity_version_from_u32(
    v: Option<u32>,
    current_epoch: clarity::types::StacksEpochId,
) -> Result<ClarityVersion, String> {
    match v {
        Some(v) => clarity_repl::repl::clarity_version_from_u32(v)
            .ok_or_else(|| format!("Invalid Clarity version: {v}")),
        None => Ok(ClarityVersion::default_for_epoch(current_epoch)),
    }
}

#[derive(Debug, Deserialize)]
#[wasm_bindgen]
pub struct ContractOptions {
    #[serde(rename = "clarityVersion")]
    clarity_version: Option<u32>,
}

#[wasm_bindgen]
impl ContractOptions {
    #[wasm_bindgen(constructor)]
    pub fn new(clarity_version: Option<u32>) -> Self {
        Self { clarity_version }
    }
}

#[derive(Debug, Deserialize)]
#[wasm_bindgen]
pub struct DeployContractArgs {
    name: String,
    content: String,
    options: Option<ContractOptions>,
    sender: String,
    #[serde(rename = "postConditions", default)]
    post_conditions: Option<Vec<String>>,
    #[serde(rename = "postConditionMode", default)]
    post_condition_mode: Option<String>,
}
#[wasm_bindgen]
impl DeployContractArgs {
    #[wasm_bindgen(constructor)]
    pub fn new(
        name: String,
        content: String,
        options: ContractOptions,
        sender: String,
        post_conditions: Option<Vec<String>>,
        post_condition_mode: Option<String>,
    ) -> Self {
        Self {
            name,
            content,
            options: Some(options),
            sender,
            post_conditions,
            post_condition_mode,
        }
    }
}

#[derive(Debug, Serialize, Deserialize)]
#[wasm_bindgen]
pub struct TransferSTXArgs {
    amount: u64,
    recipient: String,
    sender: String,
    #[serde(rename = "postConditions", default)]
    post_conditions: Option<Vec<String>>,
    #[serde(rename = "postConditionMode", default)]
    post_condition_mode: Option<String>,
}

#[wasm_bindgen]
impl TransferSTXArgs {
    #[wasm_bindgen(constructor)]
    pub fn new(
        amount: u64,
        recipient: String,
        sender: String,
        post_conditions: Option<Vec<String>>,
        post_condition_mode: Option<String>,
    ) -> Self {
        Self {
            amount,
            recipient,
            sender,
            post_conditions,
            post_condition_mode,
        }
    }
}

/// Build the post-condition check for a transaction sent by `sender`.
///
/// An omitted list and mode preserve the SDK's historical unchecked behavior.
/// An explicit empty list remains meaningful: in `deny` mode it rejects any
/// asset movement by the originator.
fn post_condition_check(
    post_conditions: Option<&[String]>,
    post_condition_mode: Option<&str>,
    sender: &str,
) -> Result<PostConditionCheck, String> {
    if post_conditions.is_none() && post_condition_mode.is_none() {
        return Ok(PostConditionCheck::Unchecked);
    }

    let mode = post_condition_mode
        .map(parse_post_condition_mode)
        .transpose()?
        .unwrap_or(DEFAULT_POST_CONDITION_MODE);
    let origin = PrincipalData::parse_standard_principal(sender)
        .map_err(|e| format!("Invalid sender address '{sender}': {e:?}"))?;

    PostConditionCheck::from_hex(post_conditions.unwrap_or_default(), mode, origin.into())
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
enum TxArgs {
    BroadcastTx(String),
    CallPrivateFn(CallContractArgsJSON),
    CallPublicFn(CallContractArgsJSON),
    DeployContract(DeployContractArgs),
    #[serde(rename = "transferSTX")]
    TransferStx(TransferSTXArgs),
}

#[wasm_bindgen(getter_with_clone)]
#[derive(Debug, Serialize, Deserialize)]
pub struct TransactionRes {
    pub result: String,
    pub events: String,
    pub costs: String,
    pub performance: Option<String>,
}

#[derive(Debug)]
struct TransactionError {
    message: String,
    inclusion: BlockInclusion,
    receipt: Option<Box<FailureReceipt>>,
}

impl From<String> for TransactionError {
    fn from(message: String) -> Self {
        Self {
            message,
            inclusion: BlockInclusion::Rejected,
            receipt: None,
        }
    }
}

#[derive(Serialize)]
#[serde(tag = "status", rename_all = "snake_case")]
enum BlockTransactionResult {
    Success {
        execution: TransactionRes,
    },
    IncludedFailure {
        kind: FailureKind,
        error: String,
        execution: TransactionRes,
    },
    Rejected {
        error: String,
    },
}

#[derive(Serialize)]
#[serde(untagged)]
enum MinedTransactionResult {
    Unsigned(BlockTransactionResult),
    Signed(SignedTransactionResult),
}

#[derive(Serialize)]
#[serde(tag = "status", rename_all = "snake_case")]
enum SignedTransactionResult {
    Rejected {
        transaction: Option<SignedTransactionMetadata>,
        error: String,
    },
    Success {
        transaction: SignedTransactionMetadata,
        execution: TransactionRes,
    },
    IncludedFailure {
        transaction: SignedTransactionMetadata,
        kind: FailureKind,
        error: String,
        execution: TransactionRes,
    },
}

#[derive(Serialize)]
struct SignedTransactionMetadata {
    txid: Txid,
    #[serde(serialize_with = "serialize_display")]
    fee: u64,
    #[serde(serialize_with = "serialize_display")]
    nonce: u64,
}

impl From<RawTransactionMetadata> for SignedTransactionMetadata {
    fn from(
        RawTransactionMetadata {
            txid, fee, nonce, ..
        }: RawTransactionMetadata,
    ) -> Self {
        Self { txid, fee, nonce }
    }
}

impl From<Result<TransactionRes, TransactionError>> for BlockTransactionResult {
    fn from(result: Result<TransactionRes, TransactionError>) -> Self {
        match result {
            Ok(execution) => {
                let value =
                    clarity::vm::types::Value::try_deserialize_hex_untyped(&execution.result)
                        .expect("transaction results contain serialized Clarity values");
                if matches!(value, clarity::vm::types::Value::Response(ref response) if !response.committed)
                {
                    Self::IncludedFailure {
                        kind: FailureKind::Response,
                        error: clarity_values::value_to_string(&value),
                        execution,
                    }
                } else {
                    Self::Success { execution }
                }
            }
            Err(TransactionError {
                message,
                inclusion: BlockInclusion::Included,
                receipt,
            }) => {
                // Failures rejected before execution, such as a call to a missing
                // function, produced no value or events.
                let receipt = receipt.unwrap_or_else(|| Box::new(FailureReceipt::runtime(None)));
                Self::IncludedFailure {
                    kind: receipt.kind,
                    error: message,
                    execution: failure_receipt_to_transaction_res(&receipt),
                }
            }
            Err(TransactionError { message, .. }) => Self::Rejected { error: message },
        }
    }
}

#[derive(Serialize, Deserialize)]
pub struct TransactionResRaw {
    pub result: String,
    pub events: Vec<String>,
}

#[wasm_bindgen(getter_with_clone)]
pub struct SessionReport {
    pub coverage: String,
    pub costs: String,
}

pub fn execution_result_to_transaction_res(execution: &ExecutionResult) -> TransactionRes {
    let result = match &execution.result {
        EvaluationResult::Snippet(result) => clarity_values::to_raw_value(&result.result),
        EvaluationResult::Contract(ref contract) => match contract.result {
            Some(ref result) => clarity_values::to_raw_value(result),
            _ => "0x03".into(),
        },
    };
    TransactionRes {
        result,
        events: serialize_events(&execution.events),
        costs: json!(execution.cost).to_string(),
        performance: None,
    }
}

fn failure_receipt_to_transaction_res(receipt: &FailureReceipt) -> TransactionRes {
    TransactionRes {
        result: clarity_values::to_raw_value(&receipt.result),
        events: serialize_events(&receipt.events),
        costs: json!(receipt.cost).to_string(),
        performance: None,
    }
}

#[derive(Clone)]
struct ProjectCache {
    accounts: HashMap<String, String>,
    contracts_locations: HashMap<QualifiedContractIdentifier, PathBuf>,
    contracts_interfaces: HashMap<QualifiedContractIdentifier, ContractInterface>,
    session: Session,
}

#[wasm_bindgen]
pub struct SDKOptions {
    #[wasm_bindgen(js_name = trackCosts)]
    pub track_costs: bool,
    #[wasm_bindgen(js_name = trackCoverage)]
    pub track_coverage: bool,
    #[wasm_bindgen(js_name = trackPerformance)]
    pub track_performance: bool,
    /// Run `deployments/default.simnet-plan.yaml` as it is, like
    /// `clarinet console --use-on-disk-deployment-plan`, instead of computing
    /// the plan and rewriting the file.
    #[wasm_bindgen(js_name = useOnDiskDeploymentPlan)]
    pub use_on_disk_deployment_plan: bool,
}

#[wasm_bindgen]
impl SDKOptions {
    #[wasm_bindgen(constructor)]
    pub fn new(
        track_costs: bool,
        track_coverage: bool,
        track_performance: Option<bool>,
        use_on_disk_deployment_plan: Option<bool>,
    ) -> Self {
        Self {
            track_costs,
            track_coverage,
            track_performance: track_performance.unwrap_or(false),
            use_on_disk_deployment_plan: use_on_disk_deployment_plan.unwrap_or(false),
        }
    }
}

#[wasm_bindgen]
pub struct SDK {
    #[wasm_bindgen(getter_with_clone)]
    pub deployer: String,
    cache: HashMap<PathBuf, ProjectCache>,
    accounts: HashMap<String, String>,
    contracts_locations: HashMap<QualifiedContractIdentifier, PathBuf>,
    contracts_interfaces: HashMap<QualifiedContractIdentifier, ContractInterface>,
    session: Option<Session>,
    file_accessor: Box<dyn FileAccessor>,
    options: SDKOptions,
    current_test_name: String,
    costs_reports: Vec<CostsReport>,
    api_base_url: Option<String>,
}

#[wasm_bindgen]
impl SDK {
    #[wasm_bindgen(constructor)]
    pub fn new(fs_request: JsFunction, options: Option<SDKOptions>) -> Self {
        panic::set_hook(Box::new(console_error_panic_hook::hook));

        let file_accessor = Box::new(WASMFileSystemAccessor::new(fs_request));

        let track_coverage = options.as_ref().is_some_and(|o| o.track_coverage);
        let track_costs = options.as_ref().is_some_and(|o| o.track_costs);
        let track_performance = options.as_ref().is_some_and(|o| o.track_performance);
        let use_on_disk_deployment_plan = options
            .as_ref()
            .is_some_and(|o| o.use_on_disk_deployment_plan);

        Self {
            deployer: String::new(),
            cache: HashMap::new(),
            accounts: HashMap::new(),
            contracts_interfaces: HashMap::new(),
            contracts_locations: HashMap::new(),
            session: None,
            file_accessor,
            options: SDKOptions {
                track_coverage,
                track_costs,
                track_performance,
                use_on_disk_deployment_plan,
            },
            current_test_name: String::new(),
            costs_reports: vec![],
            api_base_url: None,
        }
    }

    #[wasm_bindgen(js_name=getDefaultEpoch)]
    pub fn get_default_epoch() -> EpochString {
        EpochString {
            obj: DEFAULT_EPOCH.to_string().into(),
        }
    }

    #[wasm_bindgen(js_name=getDefaultClarityVersionForCurrentEpoch)]
    pub fn default_clarity_version_for_current_epoch(&self) -> ClarityVersionString {
        let session = self.get_session();
        let current_epoch = session.interpreter.datastore.get_current_epoch();
        ClarityVersionString {
            obj: ClarityVersion::default_for_epoch(current_epoch)
                .to_string()
                .into(),
        }
    }

    #[wasm_bindgen(js_name=initEmptySession)]
    pub async fn init_empty_session(
        &mut self,
        remote_data_settings: JsValue,
    ) -> Result<(), String> {
        let config: Option<RemoteDataSettings> =
            serde_wasm_bindgen::from_value(remote_data_settings)
                .map_err(|e| format!("Failed to parse remote data settings: {e}"))?;

        let mut settings = SessionSettings::default();
        settings.repl_settings.remote_data = config.unwrap_or_default();
        let mut session = Session::new(settings);
        if self.options.track_coverage {
            session.enable_coverage_hook();
        }

        self.session = Some(session);
        Ok(())
    }

    #[wasm_bindgen(js_name=initSession)]
    pub async fn init_session(
        &mut self,
        cwd: &str,
        manifest_path: &str,
        api_base_url: JsValue,
    ) -> Result<(), String> {
        self.api_base_url = api_base_url.as_string();
        let cwd_path = PathBuf::from(cwd);
        let manifest_location = paths::try_parse_path(manifest_path, Some(&cwd_path))
            .ok_or("Failed to parse manifest location")?;

        let ProjectCache {
            session,
            contracts_interfaces,
            contracts_locations,
            accounts,
        } = match self.cache.get(&manifest_location) {
            Some(cache) => cache.clone(),
            None => self.setup_session(cwd, manifest_path).await?,
        };

        self.deployer = session.interpreter.get_tx_sender().to_string();

        self.contracts_interfaces = contracts_interfaces;
        self.contracts_locations = contracts_locations;
        self.accounts = accounts;
        self.session = Some(session);

        Ok(())
    }

    #[wasm_bindgen(js_name=clearCache)]
    pub fn clear_cach(&mut self) {
        self.cache.clear();
    }

    async fn setup_session(
        &mut self,
        cwd: &str,
        manifest_path: &str,
    ) -> Result<ProjectCache, String> {
        let (manifest, mut deployment, asts) = if self.options.use_on_disk_deployment_plan {
            let (manifest, deployment) = self.load_deployment_plan(cwd, manifest_path).await?;
            (manifest, deployment, None)
        } else {
            let DeploymentArtifacts {
                deployment,
                manifest,
                artifacts,
            } = self
                .generate_deployment_plan_internal(cwd, manifest_path)
                .await?;
            (manifest, deployment, Some(artifacts.asts))
        };

        let mut session = initiate_session_from_manifest(&manifest);
        session
            .interpreter
            .repl_settings
            .analysis
            .disable_all_lints();
        if self.options.track_coverage {
            session.enable_coverage_hook();
        }
        session.enable_logger_hook();
        // As `setup_session_with_deployment` does for a plan read from disk.
        if asts.is_none() && !session.interpreter.is_mainnet() {
            backfill_boot_remap(&mut deployment);
        }
        let executed_contracts =
            update_session_with_deployment_plan(&mut session, &deployment, asts.as_ref());

        let mut accounts = HashMap::new();
        if let Some(ref spec) = deployment.genesis {
            for wallet in spec.wallets.iter() {
                if wallet.name == "deployer" {
                    self.deployer = wallet.address.to_string();
                }
                accounts.insert(wallet.name.clone(), wallet.address.to_string());
            }
        }

        let mut contracts_interfaces = HashMap::new();

        for (contract_id, result) in session
            .boot_contracts
            .iter()
            .chain(executed_contracts.iter())
        {
            match result {
                Ok(execution_result) => {
                    if let Some((id, iface)) = contract_interface_from_result(execution_result) {
                        contracts_interfaces.insert(id, iface);
                    }
                }
                Err(diagnostics) => {
                    // Linting is disabled for this session; report the remaining diagnostics directly.
                    let contract_diagnostics = HashMap::from([(
                        contract_id.clone(),
                        diagnostics.iter().map(|d| d.diagnostic.clone()).collect(),
                    )]);
                    let diags_digest =
                        DiagnosticsDigest::new(&contract_diagnostics, &HashMap::new(), &deployment);
                    if diags_digest.errors > 0 {
                        return Err(diags_digest.message);
                    }
                }
            }
        }

        let mut contracts_locations = HashMap::new();
        for (contract_id, (_, location)) in &deployment.contracts {
            contracts_locations.insert(contract_id.clone(), location.clone());
        }

        // Register override boot contract file paths so LCOV coverage
        // reports the correct source file for overridden contracts.
        let project_root = manifest
            .location
            .parent()
            .map(|p| p.to_path_buf())
            .unwrap_or_default();
        for (name, entry) in &manifest.project.override_boot_contracts_source {
            let Ok(contract_name) = clarity::vm::ContractName::try_from(name.as_str()) else {
                log!("Warning: Skipping override boot contract '{name}' - invalid contract name");
                continue;
            };
            let contract_id = QualifiedContractIdentifier::new(
                clarity_repl::repl::boot::BOOT_TESTNET_PRINCIPAL.clone(),
                contract_name,
            );
            contracts_locations.insert(contract_id, project_root.join(&entry.path));
        }

        let cache = ProjectCache {
            accounts,
            contracts_interfaces,
            contracts_locations,
            session,
        };
        self.cache.insert(manifest.location, cache.clone());
        Ok(cache)
    }

    async fn load_manifest(
        &self,
        cwd: &str,
        manifest_path: &str,
    ) -> Result<ProjectManifest, String> {
        let manifest_location = paths::try_parse_path(manifest_path, Some(&PathBuf::from(cwd)))
            .ok_or("Failed to parse manifest location")?;
        ProjectManifest::from_file_accessor(&manifest_location, true, &*self.file_accessor).await
    }

    async fn generate_deployment_plan_internal(
        &self,
        cwd: &str,
        manifest_path: &str,
    ) -> Result<DeploymentArtifacts, String> {
        let manifest = self.load_manifest(cwd, manifest_path).await?;
        let project_root = manifest
            .location
            .parent()
            .ok_or("Failed to get parent of manifest location")?
            .to_path_buf();
        let deployment_plan_location =
            project_root.join(get_default_deployment_path(&StacksNetwork::Simnet));

        let (mut deployment, artifacts, _) = generate_default_deployment(
            &manifest,
            &StacksNetwork::Simnet,
            false,
            Some(&*self.file_accessor),
            self.api_base_url.as_deref(),
            Environment::Simnet,
        )
        .await?;

        DiagnosticsDigest::check(&artifacts, &deployment)?;

        if self
            .file_accessor
            .file_exists(deployment_plan_location.to_string_lossy().into_owned())
            .await?
        {
            let spec_file_content = self
                .file_accessor
                .read_file(deployment_plan_location.to_string_lossy().into_owned())
                .await?;

            let mut spec_file = DeploymentSpecificationFile::from_file_content(&spec_file_content)?;

            // the contract publish txs are managed by the manifest
            // keep the user added txs and merge them with the default deployment plan
            if let Some(ref mut plan) = spec_file.plan {
                for batch in plan.batches.iter_mut() {
                    batch.remove_publish_transactions()
                }
            }

            let existing_deployment = DeploymentSpecification::from_specifications(
                &spec_file,
                &StacksNetwork::Simnet,
                &project_root,
                None,
            )?;

            deployment.merge_batches(existing_deployment.plan.batches);

            self.write_deployment_plan(
                &deployment,
                &project_root,
                &deployment_plan_location,
                Some(&spec_file_content),
            )
            .await?;
        } else {
            self.write_deployment_plan(&deployment, &project_root, &deployment_plan_location, None)
                .await?;
        }

        Ok(DeploymentArtifacts {
            artifacts,
            deployment,
            manifest,
        })
    }

    /// Reads the simnet plan on disk without computing or writing anything,
    /// like the CLI's `--use-on-disk-deployment-plan`.
    async fn load_deployment_plan(
        &self,
        cwd: &str,
        manifest_path: &str,
    ) -> Result<(ProjectManifest, DeploymentSpecification), String> {
        let manifest = self.load_manifest(cwd, manifest_path).await?;
        let project_root: &Path = &manifest.root_dir;
        let plan_path = get_default_deployment_path(&StacksNetwork::Simnet);
        let plan_location = project_root.join(plan_path).to_string_lossy().into_owned();
        if !self
            .file_accessor
            .file_exists(plan_location.clone())
            .await?
        {
            return Err(format!(
                "{plan_path} not found: generate it with `clarinet deployments generate --simnet`"
            ));
        }
        let spec_file = DeploymentSpecificationFile::from_file_content(
            self.file_accessor.read_file(plan_location).await?,
        )
        .map_err(|e| format!("{plan_path}: {e}"))?;

        // The plan parser would read the sources with `std::fs`, which Wasm lacks.
        let mut sources = HashMap::new();
        for tx in spec_file
            .plan
            .iter()
            .flat_map(|plan| plan.batches.iter())
            .flat_map(|batch| batch.transactions.iter())
        {
            if let TransactionSpecificationFile::EmulatedContractPublish(spec) = tx {
                let location = paths::try_parse_path(&spec.path, Some(project_root))
                    .ok_or_else(|| format!("{plan_path}: unable to parse path '{}'", spec.path))?
                    .to_string_lossy()
                    .into_owned();
                let source = self
                    .file_accessor
                    .read_file(location.clone())
                    .await
                    .map_err(|e| format!("{plan_path}: unable to read {location}\n{e}"))?;
                sources.insert(location, source);
            }
        }
        let deployment = DeploymentSpecification::from_specifications(
            &spec_file,
            &StacksNetwork::Simnet,
            project_root,
            Some(&sources),
        )
        .map_err(|e| format!("{plan_path}: {e}"))?;

        // Stale plan: a contract of the manifest that the plan does not publish.
        let published: Vec<_> = deployment
            .contracts
            .values()
            .map(|(_, location)| location)
            .collect();
        if let Some(contract) = manifest
            .contracts_settings
            .iter()
            .filter(|(location, _)| !published.contains(location))
            .map(|(_, contract)| &contract.name)
            .min()
        {
            return Err(format!(
                "{plan_path} does not publish the contract `{contract}` of the manifest: update the plan, for example with `clarinet deployments generate --simnet`"
            ));
        }

        Ok((manifest, deployment))
    }

    #[wasm_bindgen(js_name=generateDeploymentPlan)]
    pub async fn generate_deployment_plan(
        &self,
        cwd: &str,
        manifest_path: &str,
    ) -> Result<(), String> {
        self.generate_deployment_plan_internal(cwd, manifest_path)
            .await?;
        Ok(())
    }

    /// Lists the contracts of a project with their kind, their interface and
    /// their id on each network. Needs no session and leaves the current one
    /// untouched. Requirements missing from the cache are fetched from
    /// `api_base_url`, which defaults to the one of the current session, and
    /// cached. Calling another method of this SDK before the listing resolves
    /// throws.
    #[wasm_bindgen(js_name=getProjectContracts)]
    pub async fn get_project_contracts(
        &self,
        cwd: &str,
        manifest_path: &str,
        api_base_url: Option<String>,
    ) -> Result<ProjectContracts, String> {
        let manifest = self.load_manifest(cwd, manifest_path).await?;
        let api_base_url = api_base_url.as_deref().or(self.api_base_url.as_deref());
        let contracts =
            list_project_contracts(&manifest, Some(&*self.file_accessor), api_base_url).await?;
        encode_to_js(&contracts)
            .map(JsCast::unchecked_into)
            .map_err(|e| e.to_string())
    }

    async fn write_deployment_plan(
        &self,
        deployment_plan: &DeploymentSpecification,
        project_root: &Path,
        deployment_plan_location: &Path,
        existing_file: Option<&str>,
    ) -> Result<(), String> {
        let deployment_file = deployment_plan.to_file_content(project_root)?;

        if let Some(existing_file) = existing_file {
            if existing_file.as_bytes() == deployment_file
                || deployment_plan.matches_file_content(existing_file, project_root)
            {
                return Ok(());
            }
        }

        log!("Updated deployment plan file");

        self.file_accessor
            .write_file(
                deployment_plan_location.to_string_lossy().into_owned(),
                &deployment_file,
            )
            .await?;
        Ok(())
    }

    fn get_session(&self) -> &Session {
        self.session
            .as_ref()
            .expect("Session not initialised. Call initSession() first")
    }

    fn get_session_mut(&mut self) -> &mut Session {
        self.session
            .as_mut()
            .expect("Session not initialised. Call initSession() first")
    }

    #[wasm_bindgen(getter, js_name=blockHeight)]
    pub fn block_height(&mut self) -> u32 {
        let session = self.get_session_mut();
        session.interpreter.get_block_height()
    }

    #[wasm_bindgen(getter, js_name=stacksBlockHeight)]
    pub fn stacks_block_height(&mut self) -> u32 {
        let session = self.get_session_mut();
        session.interpreter.get_block_height()
    }

    #[wasm_bindgen(getter, js_name=burnBlockHeight)]
    pub fn burn_block_height(&mut self) -> u32 {
        let session = self.get_session_mut();
        session.interpreter.get_burn_block_height()
    }

    #[wasm_bindgen(getter, js_name=currentEpoch)]
    pub fn current_epoch(&mut self) -> String {
        let session = self.get_session_mut();
        session
            .interpreter
            .datastore
            .get_current_epoch()
            .to_string()
    }

    #[wasm_bindgen(js_name=setEpoch)]
    pub fn set_epoch(&mut self, epoch: EpochString) {
        let epoch_str = epoch
            .as_string()
            .unwrap_or_else(|| DEFAULT_EPOCH.to_string());
        let epoch = epoch_from_str(&epoch_str).unwrap_or_else(|| {
            log!("Invalid epoch {epoch_str}. Using default epoch");
            DEFAULT_EPOCH
        });

        self.get_session_mut().update_epoch(epoch);

        // Propagate any newly deployed boot contracts into contracts_interfaces.
        let new_entries: Vec<_> = self
            .get_session()
            .boot_contracts
            .values()
            .filter_map(|result| {
                result
                    .as_ref()
                    .ok()
                    .and_then(|exec| contract_interface_from_result(exec))
            })
            .collect();
        for (contract_id, interface) in new_entries {
            self.contracts_interfaces.insert(contract_id, interface);
        }
    }

    #[wasm_bindgen(js_name=getContractsInterfaces)]
    pub fn get_contracts_interfaces(&self) -> Result<IContractInterfaces, JsError> {
        let contracts_interfaces: HashMap<String, ContractInterface> = self
            .contracts_interfaces
            .iter()
            .map(|(k, v)| (k.to_string(), v.clone()))
            .collect();
        Ok(encode_to_js(&contracts_interfaces)?.unchecked_into::<IContractInterfaces>())
    }

    #[wasm_bindgen(js_name=getContractSource)]
    pub fn get_contract_source(&mut self, contract: &str) -> Result<Option<String>, JsError> {
        let contract_id = self
            .get_session()
            .resolve_contract_id(&self.deployer, contract)
            .map_err(|e| JsError::new(&e))?;
        self.get_session_mut()
            .interpreter
            .get_contract_source(&contract_id)
            .map_err(|e| JsError::new(&e))
    }

    #[wasm_bindgen(js_name=getContractAST)]
    pub fn get_contract_ast(&mut self, contract: &str) -> Result<IContractAST, JsError> {
        let contract_id = self
            .get_session()
            .resolve_contract_id(&self.deployer, contract)
            .map_err(|e| JsError::new(&e))?;
        let ast = self
            .get_session_mut()
            .get_contract_ast(&contract_id)
            .map_err(|e| JsError::new(&e))?;
        Ok(encode_to_js(&ast)?.unchecked_into::<IContractAST>())
    }

    #[wasm_bindgen(js_name=getAssetsMap)]
    pub fn get_assets_maps(&self) -> Result<AssetsMap, JsError> {
        let session = &self.get_session();
        let assets_maps = session.get_assets_maps();
        Ok(encode_to_js(&assets_maps)?.unchecked_into::<AssetsMap>())
    }

    #[wasm_bindgen(js_name=getAccounts)]
    pub fn get_accounts(&mut self) -> Result<Accounts, JsError> {
        Ok(encode_to_js(&self.accounts)?.unchecked_into::<Accounts>())
    }

    /// The number of transactions `address` has sent, as mainnet counts them.
    /// The deployer starts above zero because the deployment plan's contract
    /// publishes are themselves transactions.
    #[wasm_bindgen(js_name=getAccountNonce)]
    pub fn get_account_nonce(&mut self, address: &str) -> Result<u64, String> {
        let principal = PrincipalData::parse_standard_principal(address)
            .map_err(|e| format!("Invalid address '{address}': {e}"))?;
        self.get_session_mut().get_nonce(&principal.into())
    }

    #[wasm_bindgen(js_name=getDataVar)]
    pub fn get_data_var(&mut self, contract: &str, var_name: &str) -> Result<String, String> {
        let contract_id = self
            .get_session()
            .resolve_contract_id(&self.deployer, contract)?;
        let session = self.get_session_mut();
        session
            .interpreter
            .get_data_var(&contract_id, var_name)
            .ok_or_else(|| "value not found".into())
    }

    #[wasm_bindgen(js_name=getBlockTime)]
    pub fn get_block_time(&mut self) -> u64 {
        self.get_session_mut().interpreter.get_block_time()
    }

    #[wasm_bindgen(js_name=getMapEntry)]
    pub fn get_map_entry(
        &mut self,
        contract: &str,
        map_name: &str,
        map_key: Vec<u8>,
    ) -> Result<String, String> {
        let contract_id = self
            .get_session()
            .resolve_contract_id(&self.deployer, contract)?;
        let session = self.get_session_mut();
        // Like the node's map-entry endpoint, a missing entry, map, or contract
        // reads as `none` rather than an error.
        Ok(session
            .interpreter
            .get_map_entry(&contract_id, map_name, &uint8_to_value(&map_key))
            .unwrap_or_else(|| clarity_values::to_raw_value(&clarity::vm::types::Value::none())))
    }

    fn get_function_interface(
        &self,
        contract: &str,
        method: &str,
    ) -> Result<&ContractInterfaceFunction, String> {
        let contract_id = self
            .get_session()
            .resolve_contract_id(&self.deployer, contract)?;
        let contract_interface = self
            .contracts_interfaces
            .get(&contract_id)
            .ok_or_else(|| format!("unable to get contract interface for {contract}"))?;
        contract_interface
            .functions
            .iter()
            .find(|func| func.name == method)
            .ok_or_else(|| format!("contract {contract} has no function {method}"))
    }

    fn call_contract_fn(
        &mut self,
        CallFnArgs {
            contract,
            method,
            args,
            sender,
            post_conditions,
            post_condition_mode,
        }: &CallFnArgs,
        allow_private: bool,
        kind: CallKind,
    ) -> Result<TransactionRes, TransactionError> {
        let test_name = self.current_test_name.clone();
        let track_costs = self.options.track_costs;
        let track_performance = self.options.track_performance;

        if PrincipalData::parse_standard_principal(sender).is_err() {
            return Err(format!("Invalid sender address '{sender}'.").into());
        }

        let parsed_args = decode_call_args(args)?;

        let post_conditions = post_condition_check(
            post_conditions.as_deref(),
            post_condition_mode.as_deref(),
            sender,
        )?;
        let cost_args: Vec<String> = if track_costs {
            parsed_args.iter().map(ToString::to_string).collect()
        } else {
            vec![]
        };

        let session = self.get_session_mut();
        let execution = session
            .call_contract_fn(
                contract,
                method,
                parsed_args,
                sender,
                allow_private,
                track_costs,
                kind,
                post_conditions,
            )
            .map_err(|failure| {
                let mut message = format!(
                    "Call contract function error: {contract}::{method}({})",
                    args.iter()
                        .map(|a| uint8_to_string(a))
                        .collect::<Vec<String>>()
                        .join(", ")
                );
                if let Some(diag) = failure.diagnostics.last() {
                    message = format!("{message} -> {}", diag.diagnostic.message);
                }
                TransactionError {
                    message,
                    inclusion: failure.inclusion,
                    receipt: failure.receipt,
                }
            })?;

        // Collect performance data before accessing self.costs_reports
        let performance_data = if track_performance {
            session.get_performance_data()
        } else {
            None
        };

        // Release the session borrow before accessing self.costs_reports
        let _ = session;

        if track_costs {
            if let Some(ref cost) = execution.cost {
                // Unreachable in practice: the same id was desugared to run
                // the call above. Classify conservatively rather than claim a
                // transaction happened on a path that cannot be reached.
                let contract_id = self
                    .get_session()
                    .resolve_contract_id(&self.deployer, contract)?
                    .to_string();
                self.costs_reports.push(CostsReport {
                    test_name,
                    contract_id,
                    method: method.to_string(),
                    args: cost_args,
                    cost_result: cost.clone(),
                });
            }
        }

        let mut response = execution_result_to_transaction_res(&execution);

        if let Some(perf_data) = performance_data {
            response.performance = Some(perf_data);
        }

        Ok(response)
    }

    #[wasm_bindgen(js_name=callReadOnlyFn)]
    pub fn call_read_only_fn(&mut self, args: &CallFnArgs) -> Result<TransactionRes, String> {
        if let Ok(interface) = self.get_function_interface(&args.contract, &args.method) {
            if interface.access != ContractInterfaceFunctionAccess::read_only {
                return Err(format!("{} is not a read-only function", args.method));
            }
        }
        // A read-only call sends nothing, so it is never a transaction.
        self.call_contract_fn(args, false, CallKind::NonceFree)
            .map_err(|error| error.message)
    }

    /// Charge the nonce for a preflight failure if the equivalent VM error
    /// would be included in this epoch.
    fn charge_preflight_rejection(&mut self, args: &CallFnArgs) -> Result<(), String> {
        let epoch = self.get_session().interpreter.datastore.get_current_epoch();
        if !BlockInclusion::from_uncallable_function(&args.contract, &args.method, epoch)
            .is_included()
        {
            return Ok(());
        }

        let sender = &args.sender;
        let principal = PrincipalData::parse_standard_principal(sender)
            .map_err(|e| format!("Failed to charge a nonce for '{sender}': {e:?}"))?;
        self.get_session_mut()
            .charge_nonce_without_execution(principal.into())?;
        Ok(())
    }

    /// Run a contract-call transaction. The cached-interface preflight must
    /// preserve the VM path's nonce and block-advance behavior.
    fn call_fn_as_transaction(
        &mut self,
        args: &CallFnArgs,
        advance_chain_tip: bool,
        required_access: ContractInterfaceFunctionAccess,
    ) -> Result<TransactionRes, TransactionError> {
        let wrong_access = match self.get_function_interface(&args.contract, &args.method) {
            Ok(interface)
                if interface.access != required_access
                    && !(required_access == ContractInterfaceFunctionAccess::public
                        && interface.access == ContractInterfaceFunctionAccess::read_only) =>
            {
                Some(format!(
                    "{} is not a {required_access:?} function",
                    args.method
                ))
            }
            _ => None,
        };

        if advance_chain_tip {
            self.get_session_mut().advance_chain_tip(1);
        }

        if let Some(message) = wrong_access {
            let epoch = self.get_session().interpreter.datastore.get_current_epoch();
            post_condition_check(
                args.post_conditions.as_deref(),
                args.post_condition_mode.as_deref(),
                &args.sender,
            )?
            .validate_for_epoch(epoch)?;
            validate_call_args_for_epoch(&decode_call_args(&args.args)?, epoch)?;
            self.charge_preflight_rejection(args)?;
            return Err(TransactionError {
                message,
                inclusion: BlockInclusion::from_uncallable_function(
                    &args.contract,
                    &args.method,
                    epoch,
                ),
                receipt: None,
            });
        }

        let allow_private = required_access == ContractInterfaceFunctionAccess::private;
        self.call_contract_fn(args, allow_private, CallKind::Transaction)
    }

    fn inner_call_public_fn(
        &mut self,
        args: &CallFnArgs,
        advance_chain_tip: bool,
    ) -> Result<TransactionRes, TransactionError> {
        self.call_fn_as_transaction(
            args,
            advance_chain_tip,
            ContractInterfaceFunctionAccess::public,
        )
    }

    fn inner_call_private_fn(
        &mut self,
        args: &CallFnArgs,
        advance_chain_tip: bool,
    ) -> Result<TransactionRes, TransactionError> {
        self.call_fn_as_transaction(
            args,
            advance_chain_tip,
            ContractInterfaceFunctionAccess::private,
        )
    }

    fn inner_transfer_stx(
        &mut self,
        args: &TransferSTXArgs,
        advance_chain_tip: bool,
    ) -> Result<TransactionRes, TransactionError> {
        if PrincipalData::parse_standard_principal(&args.sender).is_err() {
            return Err(format!("Invalid sender address '{}'.", args.sender).into());
        }

        if PrincipalData::parse(&args.recipient).is_err() {
            return Err(format!("Invalid recipient address '{}'.", args.recipient).into());
        }

        let post_conditions = post_condition_check(
            args.post_conditions.as_deref(),
            args.post_condition_mode.as_deref(),
            &args.sender,
        )?;

        let session = self.get_session_mut();
        // Like other transactions, a transfer executes in the new block, even
        // when it is rejected.
        if advance_chain_tip {
            session.advance_chain_tip(1);
        }
        let initial_tx_sender = session.get_tx_sender();
        session.set_tx_sender(&args.sender);

        let result = session.stx_transfer(args.amount, &args.recipient, post_conditions);
        session.set_tx_sender(&initial_tx_sender);

        let execution = match result {
            Ok(res) => res,
            Err(diagnostics) => {
                let mut message = format!("{}: {}", "STX transfer error", args.sender);
                if let Some(diag) = diagnostics.last() {
                    message = format!("{message} -> {}", diag.diagnostic.message);
                }
                return Err(message.into());
            }
        };

        Ok(execution_result_to_transaction_res(&execution))
    }

    fn inner_deploy_contract(
        &mut self,
        args: &DeployContractArgs,
        advance_chain_tip: bool,
    ) -> Result<TransactionRes, TransactionError> {
        if PrincipalData::parse_standard_principal(&args.sender).is_err() {
            return Err(format!("Invalid sender address '{}'.", args.sender).into());
        }

        let name: DeployableContractName = args.name.parse().map_err(String::from)?;

        let track_costs = self.options.track_costs;
        let post_conditions = post_condition_check(
            args.post_conditions.as_deref(),
            args.post_condition_mode.as_deref(),
            &args.sender,
        )?;
        let current_epoch = self.get_session().interpreter.datastore.get_current_epoch();
        let clarity_version = clarity_version_from_u32(
            args.options.as_ref().and_then(|opts| opts.clarity_version),
            current_epoch,
        )?;
        let execution = {
            let session = self.get_session_mut();
            if advance_chain_tip {
                session.advance_chain_tip(1);
            }

            // `deployContract` bypasses the deployment plan, so the remap that
            // `clarinet-deployments` records for manifest contracts has to be
            // applied here too — otherwise the same source would behave
            // differently depending on how it was deployed. There is no plan
            // entry to record it in, so it is logged instead. Skipped only
            // against a mainnet remote node, which holds the real mainnet boot
            // contracts; a testnet-backed remote session is testnet-flavored
            // and needs the rewrite like simnet does.
            let remapped = (!session.interpreter.is_mainnet())
                .then(|| remap_mainnet_boot_principals(&args.content))
                .flatten();
            if remapped.is_some() {
                log!(
                    "note: this session is testnet-flavored: {} boot principals in {} were \
                     deployed as {}",
                    BOOT_MAINNET_ADDRESS,
                    args.name,
                    BOOT_TESTNET_ADDRESS
                );
            }
            let source = remapped.unwrap_or_else(|| args.content.clone());

            let contract = ClarityContract {
                code_source: ClarityCodeSource::ContractInMemory(source),
                name,
                deployer: ContractDeployer::Address(args.sender.to_string()),
                clarity_version,
                epoch: Epoch::Specific(current_epoch),
                skip_analysis: false,
            };

            // Top-level `contract-call?`s run at deploy time and can move boot
            // assets, so conditions follow the source rewrite above — same gate
            // as `Session::call_contract_fn`.
            let post_conditions = if session.interpreter.is_mainnet() {
                post_conditions
            } else {
                post_conditions.remap_mainnet_boot_principals()
            };

            match session.deploy_contract_with_inclusion(
                &contract,
                track_costs,
                None,
                post_conditions,
                None,
            ) {
                Ok(res) => res,
                Err(failure) => {
                    let mut message = format!(
                        "Contract deployment runtime error: {}.{}",
                        args.sender, args.name
                    );
                    if let Some(diag) = failure.diagnostics.last() {
                        message = format!("{} -> {}", message, diag.diagnostic.message);
                    }
                    return Err(TransactionError {
                        message,
                        inclusion: failure.inclusion,
                        receipt: failure.receipt,
                    });
                }
            }
        };

        if let EvaluationResult::Contract(ref result) = &execution.result {
            let contract_id = result.contract.analysis.contract_identifier.clone();
            if let Some(contract_interface) = &result.contract.analysis.contract_interface {
                self.contracts_interfaces
                    .insert(contract_id, contract_interface.clone());
            }
        };

        Ok(execution_result_to_transaction_res(&execution))
    }

    /// Submit signed bytes to the session's mempool without mining.
    #[wasm_bindgen(js_name=broadcastTransaction)]
    pub fn broadcast_transaction(&mut self, raw_hex: &str) -> String {
        serde_json::to_string(&self.get_session_mut().submit_transaction(raw_hex))
            .expect("admission response is serializable")
    }

    fn raw_transaction_response(
        &mut self,
        outcome: clarity_repl::repl::raw_transaction::RawTransactionOutcome,
    ) -> SignedTransactionResult {
        use clarity_repl::repl::raw_transaction::{RawTransactionOutcome, RawTransactionResult};
        match outcome {
            RawTransactionOutcome::Rejected { metadata, error } => {
                SignedTransactionResult::Rejected {
                    transaction: metadata.map(Into::into),
                    error,
                }
            }
            RawTransactionOutcome::Included { metadata, result } => {
                // Like convenience calls, report returned responses (including err),
                // but not VM errors or post-condition aborts.
                let cost = match &result {
                    RawTransactionResult::Success(execution) => execution.cost.as_ref(),
                    RawTransactionResult::Failure { receipt, .. }
                        if receipt.kind == FailureKind::Response =>
                    {
                        receipt.cost.as_ref()
                    }
                    _ => None,
                };
                if self.options.track_costs {
                    if let (Some(call), Some(cost)) = (&metadata.contract_call, cost) {
                        self.costs_reports.push(CostsReport {
                            test_name: self.current_test_name.clone(),
                            contract_id: call.to_clarity_contract_id().to_string(),
                            method: call.function_name.to_string(),
                            // Preserve the Display format used by convenience-call reports.
                            args: call.function_args.iter().map(ToString::to_string).collect(),
                            cost_result: cost.clone(),
                        });
                    }
                }

                match result {
                    RawTransactionResult::Success(execution) => {
                        if let Some((id, interface)) = contract_interface_from_result(&execution) {
                            self.contracts_interfaces.insert(id, interface);
                        }
                        let mut response = execution_result_to_transaction_res(&execution);
                        if self.options.track_performance {
                            response.performance = self.get_session().get_performance_data();
                        }
                        SignedTransactionResult::Success {
                            transaction: metadata.into(),
                            execution: response,
                        }
                    }
                    RawTransactionResult::Failure { error, receipt } => {
                        let mut execution = failure_receipt_to_transaction_res(&receipt);
                        if self.options.track_performance && receipt.kind == FailureKind::Response {
                            execution.performance = self.get_session().get_performance_data();
                        }
                        SignedTransactionResult::IncludedFailure {
                            transaction: metadata.into(),
                            kind: receipt.kind,
                            error,
                            execution,
                        }
                    }
                }
            }
        }
    }

    #[wasm_bindgen(js_name=deployContract)]
    pub fn deploy_contract(&mut self, args: &DeployContractArgs) -> Result<TransactionRes, String> {
        self.inner_deploy_contract(args, true)
            .map_err(|error| error.message)
    }

    #[wasm_bindgen(js_name = "transferSTX")]
    pub fn transfer_stx(&mut self, args: &TransferSTXArgs) -> Result<TransactionRes, String> {
        self.inner_transfer_stx(args, true)
            .map_err(|error| error.message)
    }

    #[wasm_bindgen(js_name = "callPublicFn")]
    pub fn call_public_fn(&mut self, args: &CallFnArgs) -> Result<TransactionRes, String> {
        self.inner_call_public_fn(args, true)
            .map_err(|error| error.message)
    }

    #[wasm_bindgen(js_name = "callPrivateFn")]
    pub fn call_private_fn(&mut self, args: &CallFnArgs) -> Result<TransactionRes, String> {
        self.inner_call_private_fn(args, true)
            .map_err(|error| error.message)
    }

    #[wasm_bindgen(js_name=mineBlock)]
    pub fn mine_block_js(&mut self, js_txs: js_sys::Array) -> Result<JsValue, String> {
        let tx_len = usize::try_from(js_txs.length()).unwrap();
        let mut results: Vec<MinedTransactionResult> = Vec::with_capacity(tx_len);

        {
            let session = self.get_session_mut();
            session.advance_chain_tip(1);
        }

        while let Some(tx) = self.get_session_mut().next_mempool_transaction() {
            let outcome = self.get_session_mut().execute_transaction(&tx);
            results.push(MinedTransactionResult::Signed(
                self.raw_transaction_response(outcome),
            ));
        }

        for tx in js_txs.iter() {
            let tx: TxArgs = match tx.into_serde() {
                Ok(tx) => tx,
                Err(error) => {
                    results.push(MinedTransactionResult::Unsigned(
                        BlockTransactionResult::Rejected {
                            error: format!("Invalid tx arguments: {error}"),
                        },
                    ));
                    continue;
                }
            };
            let result = match tx {
                TxArgs::BroadcastTx(raw_hex) => {
                    let outcome = self.get_session_mut().execute_raw_transaction(&raw_hex);
                    results.push(MinedTransactionResult::Signed(
                        self.raw_transaction_response(outcome),
                    ));
                    continue;
                }
                TxArgs::CallPublicFn(call_public) => CallFnArgs::from_json_args(call_public)
                    .map_err(TransactionError::from)
                    .and_then(|args| self.inner_call_public_fn(&args, false)),
                TxArgs::CallPrivateFn(call_private) => CallFnArgs::from_json_args(call_private)
                    .map_err(TransactionError::from)
                    .and_then(|args| self.inner_call_private_fn(&args, false)),
                TxArgs::TransferStx(transfer_stx) => self.inner_transfer_stx(&transfer_stx, false),
                TxArgs::DeployContract(deploy_contract) => {
                    self.inner_deploy_contract(&deploy_contract, false)
                }
            };
            results.push(MinedTransactionResult::Unsigned(result.into()));
        }

        results
            .serialize(
                &serde_wasm_bindgen::Serializer::new()
                    .serialize_missing_as_null(true)
                    .serialize_maps_as_objects(true),
            )
            .map_err(|e| format!("error: {e}"))
    }

    #[wasm_bindgen(js_name=mineEmptyBlock)]
    pub fn mine_empty_block(&mut self) -> u32 {
        self.mine_empty_burn_block()
    }
    #[wasm_bindgen(js_name=mineEmptyBlocks)]
    pub fn mine_empty_blocks(&mut self, count: Option<u32>) -> u32 {
        self.mine_empty_burn_blocks(count)
    }
    #[wasm_bindgen(js_name=mineEmptyStacksBlock)]
    pub fn mine_empty_stacks_block(&mut self) -> Result<u32, String> {
        let session = self.get_session_mut();
        match session.advance_stacks_chain_tip(1) {
            Ok(new_height) => Ok(new_height),
            Err(_) => Err("use mineEmptyBurnBlock in epoch lower than 3.0".to_string()),
        }
    }

    #[wasm_bindgen(js_name=mineEmptyStacksBlocks)]
    pub fn mine_empty_stacks_blocks(&mut self, count: Option<u32>) -> Result<u32, String> {
        let session = self.get_session_mut();
        match session.advance_stacks_chain_tip(count.unwrap_or(1)) {
            Ok(new_height) => Ok(new_height),
            Err(_) => Err("use mineEmptyBurnBlocks in epoch lower than 3.0".to_string()),
        }
    }

    #[wasm_bindgen(js_name=mineEmptyBurnBlock)]
    pub fn mine_empty_burn_block(&mut self) -> u32 {
        let session = self.get_session_mut();
        session.advance_burn_chain_tip(1)
    }
    #[wasm_bindgen(js_name=mineEmptyBurnBlocks)]
    pub fn mine_empty_burn_blocks(&mut self, count: Option<u32>) -> u32 {
        let session = self.get_session_mut();
        session.advance_burn_chain_tip(count.unwrap_or(1))
    }

    #[wasm_bindgen(js_name=execute)]
    pub fn execute(&mut self, snippet: String) -> Result<TransactionRes, String> {
        let session = self.get_session_mut();
        let snippet = session.remap_user_snippet(snippet);
        match session.eval(snippet, false) {
            Ok(res) => Ok(execution_result_to_transaction_res(&res)),
            Err(diagnostics) => {
                let message = diagnostics
                    .iter()
                    .map(|d| d.diagnostic.message.to_string())
                    .collect::<Vec<String>>()
                    .join("\n");
                Err(format!("error: {message}"))
            }
        }
    }

    #[wasm_bindgen(js_name=executeCommand)]
    pub fn execute_command(&mut self, snippet: String) -> String {
        let session = self.get_session_mut();
        if !snippet.starts_with("::") {
            return "error: command must start with ::".to_string();
        }
        session.handle_command(&snippet)
    }

    #[wasm_bindgen(js_name=getLastContractCallTrace)]
    /// Returns the last contract call trace as a string, if available.
    pub fn get_last_contract_call_trace(&self) -> Option<String> {
        let session = self.get_session();
        session.last_contract_call_trace.clone()
    }

    #[wasm_bindgen(js_name=setLocalAccounts)]
    pub fn set_local_accounts(&mut self, addresses: Vec<String>) {
        let principals = addresses
            .into_iter()
            .filter_map(|a| {
                // Validate each address before converting
                if PrincipalData::parse_standard_principal(&a).is_err() {
                    log!(
                        "Warning: Invalid address '{}' in setLocalAccounts, skipping",
                        a
                    );
                    return None;
                }
                Some(StandardPrincipalData::from(
                    StacksAddress::from_string(&a).unwrap(),
                ))
            })
            .collect();
        let session = self.get_session_mut();
        session
            .interpreter
            .clarity_datastore
            .save_local_account(principals);
    }

    #[wasm_bindgen(js_name=mintSTX)]
    pub fn mint_stx(&mut self, recipient: String, amount: u64) -> Result<String, String> {
        if PrincipalData::parse(&recipient).is_err() {
            return Err(format!("Invalid recipient address '{recipient}'."));
        }

        let session = self.get_session_mut();

        session.interpreter.mint_stx_balance(
            PrincipalData::Standard(StandardPrincipalData::from(
                StacksAddress::from_string(&recipient).unwrap(),
            )),
            amount,
        )
    }

    #[wasm_bindgen(js_name=mintFT)]
    pub fn mint_ft(
        &mut self,
        token: String,
        recipient: String,
        amount: u64,
    ) -> Result<String, String> {
        if PrincipalData::parse(&recipient).is_err() {
            return Err(format!("Invalid recipient address '{recipient}'."));
        }

        let session = self.get_session_mut();

        let default_deployer = session.get_tx_sender();
        let asset_identifier = session
            .resolve_asset_identifier(&default_deployer, &token)
            .map_err(|e| format!("Expected 'contract_id.asset_name', got '{token}': {e}"))?;

        session.interpreter.mint_ft_balance(
            &asset_identifier,
            &PrincipalData::Standard(StandardPrincipalData::from(
                StacksAddress::from_string(&recipient).unwrap(),
            )),
            amount.into(),
        )
    }

    #[wasm_bindgen(js_name=setCurrentTestName)]
    pub fn set_current_test_name(&mut self, test_name: String) {
        let session = self.get_session_mut();
        session.set_test_name(test_name.clone());
        self.current_test_name = test_name;
    }

    // Return the session costs and coverage reports and clear the collected data
    #[wasm_bindgen(js_name=collectReport)]
    pub fn collect_report(
        &mut self,
        include_boot_contracts: bool,
        boot_contracts_path: String,
    ) -> Result<SessionReport, String> {
        let contracts_locations = self.contracts_locations.clone();
        let session = self.get_session_mut();

        let mut asts = BTreeMap::new();
        let mut contract_paths = BTreeMap::new();

        for (contract_id, contract) in session.contracts.iter() {
            asts.insert(contract_id.clone(), contract.ast.clone());
        }
        for (contract_id, contract_location) in contracts_locations.iter() {
            contract_paths.insert(
                contract_id.name.to_string(),
                contract_location.to_string_lossy().into_owned(),
            );
        }

        let overrides = &session.settings.override_boot_contracts_source;
        for (contract_id, result) in session.boot_contracts.iter() {
            let name = contract_id.name.to_string();
            let is_override = overrides.contains_key(&name);

            // Always include overridden boot contracts.
            // Only include default boot contracts when explicitly requested.
            if !include_boot_contracts && !is_override {
                continue;
            }

            // Use the session's actual deployed ASTs rather than rebuilding
            // from source (which would assign new expression IDs).
            if let Ok(execution_result) = result {
                if let EvaluationResult::Contract(ref contract_result) = execution_result.result {
                    asts.insert(contract_id.clone(), contract_result.contract.ast.clone());
                }
            }
            // For overridden boot contracts, the override file path is already
            // in contract_paths from contracts_locations. For standard boot
            // contracts, use the default boot contracts path.
            if !is_override || !contract_paths.contains_key(&name) {
                contract_paths.insert(
                    name,
                    format!("{boot_contracts_path}/{}.clar", contract_id.name),
                );
            }
        }

        let coverage = session.collect_lcov_content(&asts, &contract_paths);

        let costs = serde_json::to_string(&self.costs_reports).map_err(|e| e.to_string())?;
        self.costs_reports.clear();

        Ok(SessionReport { coverage, costs })
    }

    #[wasm_bindgen(js_name=enablePerformance)]
    pub fn enable_performance(&mut self, cost_field: String) -> Result<(), String> {
        let session = self.get_session_mut();
        let cost_field = CostField::from(cost_field.as_str());
        session.enable_performance(cost_field);
        Ok(())
    }
}
