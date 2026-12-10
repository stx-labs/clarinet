use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};

use clarinet_files::{paths, DevnetConfig, FileAccessor, StacksNetwork};
use clarity::types::StacksEpochId;
use clarity::util::hash::{hex_bytes, to_hex, Sha256Sum};
use clarity::vm::analysis::ContractAnalysis;
use clarity::vm::ast::ContractAST;
use clarity::vm::diagnostic::Diagnostic;
use clarity::vm::types::{PrincipalData, QualifiedContractIdentifier, StandardPrincipalData};
use clarity::vm::{ClarityName, ClarityVersion, Value};
use clarity_repl::analysis::ast_dependency_detector::DependencySet;
use clarity_repl::analysis::LintDiagnostic;
use clarity_repl::repl::contract_name::DeployableContractName;
use clarity_repl::repl::{clarity_version_from_u8, clarity_version_to_u8, Session};
use clarity_repl::utils::{remove_env_simnet, Environment};
use serde::{Deserialize, Serialize};
use strum::{EnumIter, IntoEnumIterator};

use crate::yaml::{from_yaml, to_yaml};

#[derive(Serialize, Deserialize, PartialEq, Debug, Clone, Copy, Eq, PartialOrd, Ord, EnumIter)]
pub enum EpochSpec {
    #[serde(rename = "2.0")]
    Epoch2_0,
    #[serde(rename = "2.05")]
    Epoch2_05,
    #[serde(rename = "2.1")]
    Epoch2_1,
    #[serde(rename = "2.2")]
    Epoch2_2,
    #[serde(rename = "2.3")]
    Epoch2_3,
    #[serde(rename = "2.4")]
    Epoch2_4,
    #[serde(rename = "2.5")]
    Epoch2_5,
    #[serde(rename = "3.0")]
    Epoch3_0,
    #[serde(rename = "3.1")]
    Epoch3_1,
    #[serde(rename = "3.2")]
    Epoch3_2,
    #[serde(rename = "3.3")]
    Epoch3_3,
    #[serde(rename = "3.4")]
    Epoch3_4,
    #[serde(rename = "4.0")]
    Epoch4_0,
    #[serde(rename = "4.1")]
    Epoch4_1,
}

impl EpochSpec {
    pub fn start_height(self, config: &DevnetConfig) -> Option<u64> {
        match self {
            Self::Epoch2_0 => Some(config.epoch_2_0),
            Self::Epoch2_05 => Some(config.epoch_2_05),
            Self::Epoch2_1 => Some(config.epoch_2_1),
            Self::Epoch2_2 => Some(config.epoch_2_2),
            Self::Epoch2_3 => Some(config.epoch_2_3),
            Self::Epoch2_4 => Some(config.epoch_2_4),
            Self::Epoch2_5 => Some(config.epoch_2_5),
            Self::Epoch3_0 => Some(config.epoch_3_0),
            Self::Epoch3_1 => Some(config.epoch_3_1),
            Self::Epoch3_2 => Some(config.epoch_3_2),
            Self::Epoch3_3 => Some(config.epoch_3_3),
            Self::Epoch3_4 => Some(config.epoch_3_4),
            Self::Epoch4_0 => config.epoch_4_0,
            Self::Epoch4_1 => config.epoch_4_1,
        }
    }
}

impl From<StacksEpochId> for EpochSpec {
    fn from(epoch: StacksEpochId) -> Self {
        match epoch {
            StacksEpochId::Epoch10 => unreachable!("epoch 1.0 is not supported"),
            StacksEpochId::Epoch20 => EpochSpec::Epoch2_0,
            StacksEpochId::Epoch2_05 => EpochSpec::Epoch2_05,
            StacksEpochId::Epoch21 => EpochSpec::Epoch2_1,
            StacksEpochId::Epoch22 => EpochSpec::Epoch2_2,
            StacksEpochId::Epoch23 => EpochSpec::Epoch2_3,
            StacksEpochId::Epoch24 => EpochSpec::Epoch2_4,
            StacksEpochId::Epoch25 => EpochSpec::Epoch2_5,
            StacksEpochId::Epoch30 => EpochSpec::Epoch3_0,
            StacksEpochId::Epoch31 => EpochSpec::Epoch3_1,
            StacksEpochId::Epoch32 => EpochSpec::Epoch3_2,
            StacksEpochId::Epoch33 => EpochSpec::Epoch3_3,
            StacksEpochId::Epoch34 => EpochSpec::Epoch3_4,
            StacksEpochId::Epoch40 => EpochSpec::Epoch4_0,
            StacksEpochId::Epoch41 => EpochSpec::Epoch4_1,
        }
    }
}

impl From<EpochSpec> for StacksEpochId {
    fn from(val: EpochSpec) -> Self {
        match val {
            EpochSpec::Epoch2_0 => StacksEpochId::Epoch20,
            EpochSpec::Epoch2_05 => StacksEpochId::Epoch2_05,
            EpochSpec::Epoch2_1 => StacksEpochId::Epoch21,
            EpochSpec::Epoch2_2 => StacksEpochId::Epoch22,
            EpochSpec::Epoch2_3 => StacksEpochId::Epoch23,
            EpochSpec::Epoch2_4 => StacksEpochId::Epoch24,
            EpochSpec::Epoch2_5 => StacksEpochId::Epoch25,
            EpochSpec::Epoch3_0 => StacksEpochId::Epoch30,
            EpochSpec::Epoch3_1 => StacksEpochId::Epoch31,
            EpochSpec::Epoch3_2 => StacksEpochId::Epoch32,
            EpochSpec::Epoch3_3 => StacksEpochId::Epoch33,
            EpochSpec::Epoch3_4 => StacksEpochId::Epoch34,
            EpochSpec::Epoch4_0 => StacksEpochId::Epoch40,
            EpochSpec::Epoch4_1 => StacksEpochId::Epoch41,
        }
    }
}

/// The epoch a plan batch targets: its own, or the network default when omitted.
pub(crate) fn planned_batch_epoch(
    epoch: Option<EpochSpec>,
    network: &StacksNetwork,
) -> StacksEpochId {
    epoch
        .map(StacksEpochId::from)
        .unwrap_or_else(|| network.default_epoch())
}

#[derive(Serialize, Deserialize, Debug)]
struct EpochConfig {
    epoch_name: EpochSpec,
    start_height: u64,
}

#[derive(Serialize, Deserialize, Debug)]
struct EpochsConfig {
    epochs: Vec<EpochConfig>,
}

#[derive(Serialize, Deserialize, Debug)]
pub struct BurnchainEpochConfig {
    burnchain: EpochsConfig,
}

impl From<&DevnetConfig> for BurnchainEpochConfig {
    fn from(config: &DevnetConfig) -> Self {
        let epochs: Vec<EpochConfig> = EpochSpec::iter()
            .filter_map(|epoch| {
                epoch.start_height(config).map(|start_height| EpochConfig {
                    epoch_name: epoch,
                    start_height,
                })
            })
            .collect();

        Self {
            burnchain: EpochsConfig { epochs },
        }
    }
}

fn try_clarity_version_from_option(
    value: Option<u8>,
    epoch: StacksEpochId,
) -> Result<ClarityVersion, String> {
    match value {
        Some(v) => clarity_version_from_u8(v).ok_or_else(|| {
            "unable to parse clarity_version (can either be '1', '2', '3', '4', '5', '6', or '7')".to_string()
        }),
        None => Ok(ClarityVersion::default_for_epoch(epoch)),
    }
}

/// A parsed AST plus the inputs that validate it — used by the LSP as a
/// re-usable cache of parsed contracts. The hash + version + epoch triple is
/// what gates a cache hit; `ast` is the payload we'd otherwise recompute.
///
/// `diags` and `ast_success` are also cached so that a subsequent save
/// reproduces the same parser diagnostics the user saw on the first save —
/// otherwise a contract with a syntax error would appear clean on every
/// rebuild after the first.
#[derive(Clone, Debug)]
pub struct CachedContractAST {
    /// Private: the only writer is `new()`, which derives this from
    /// `source`. Keeping the field unnameable outside this module makes
    /// it structurally impossible to pair an AST with a hash of
    /// different bytes.
    content_hash: Sha256Sum,
    pub ast: ContractAST,
    pub diags: Vec<Diagnostic>,
    pub ast_success: bool,
    pub clarity_version: ClarityVersion,
    pub epoch: StacksEpochId,
}

impl CachedContractAST {
    /// Construct an entry from `source` and the parse outputs. The
    /// `content_hash` is computed from `source` here, so callers can't
    /// pair a hash with an AST built from different bytes.
    pub fn new(
        source: &str,
        ast: ContractAST,
        diags: Vec<Diagnostic>,
        ast_success: bool,
        clarity_version: ClarityVersion,
        epoch: StacksEpochId,
    ) -> Self {
        Self {
            content_hash: Sha256Sum::from_data(source.as_bytes()),
            ast,
            diags,
            ast_success,
            clarity_version,
            epoch,
        }
    }

    pub fn content_hash(&self) -> &Sha256Sum {
        &self.content_hash
    }

    /// Returns `true` if this cached entry is still valid for a contract
    /// whose source hashes to `content_hash` and that would be parsed at
    /// `clarity_version` / `epoch`. (We deliberately don't derive
    /// `PartialEq` because it would include the `ast` field — expensive to
    /// compare and not what cache validation is asking.)
    pub fn matches(
        &self,
        content_hash: &Sha256Sum,
        clarity_version: ClarityVersion,
        epoch: StacksEpochId,
    ) -> bool {
        &self.content_hash == content_hash
            && self.clarity_version == clarity_version
            && self.epoch == epoch
    }
}

#[derive(Clone)]
pub struct DeploymentGenerationArtifacts {
    pub asts: BTreeMap<QualifiedContractIdentifier, ContractAST>,
    pub deps: BTreeMap<QualifiedContractIdentifier, DependencySet>,
    pub diags: HashMap<QualifiedContractIdentifier, Vec<Diagnostic>>,
    pub lint_diags: HashMap<QualifiedContractIdentifier, Vec<LintDiagnostic>>,
    pub analysis: HashMap<QualifiedContractIdentifier, ContractAnalysis>,
    pub results_values: HashMap<QualifiedContractIdentifier, Option<Value>>,
    /// Which session this is depends on who built the artifacts, so nothing
    /// should evaluate against it without checking. `setup_session_with_deployment`
    /// returns the fully deployed session — that is the one the console and the
    /// DAP load. `generate_default_deployment` returns a parse-only session with
    /// no boot contracts and no plan applied: it exists solely to own the
    /// `build_ast` calls that produced `asts`, and every caller today reads
    /// `asts`/`diags`/`success` from those artifacts and discards this field.
    pub session: Session,
    pub success: bool,
    /// Cache entries shaped for direct reuse by the LSP. `Some(...)` only
    /// when the caller passes `Some(...)` for `cached_asts`; `None`
    /// otherwise (which is the case for `generate_default_deployment` and
    /// `setup_session_with_deployment`). The `Option` makes "didn't opt
    /// in" structurally distinct from "opted in but had zero hits".
    pub ast_cache_entries: Option<HashMap<(PathBuf, Environment), CachedContractAST>>,
}

#[derive(Debug, PartialEq, Clone)]
pub struct TransactionPlanSpecification {
    pub batches: Vec<TransactionsBatchSpecification>,
}

#[derive(Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct TransactionPlanSpecificationFile {
    pub batches: Vec<TransactionsBatchSpecificationFile>,
}

#[derive(Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct TransactionsBatchSpecificationFile {
    pub id: usize,
    pub transactions: Vec<TransactionSpecificationFile>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub epoch: Option<EpochSpec>,
}

impl TransactionsBatchSpecificationFile {
    pub fn remove_publish_transactions(&mut self) {
        self.transactions.retain(|transaction| {
            !matches!(
                transaction,
                TransactionSpecificationFile::RequirementPublish(_)
                    | TransactionSpecificationFile::ContractPublish(_)
                    | TransactionSpecificationFile::EmulatedContractPublish(_)
            )
        });
    }
}

#[derive(Debug, PartialEq, Serialize)]
#[serde(tag = "transaction-type", rename_all = "kebab-case")]
pub enum TransactionSpecificationFile {
    ContractCall(ContractCallSpecificationFile),
    ContractPublish(ContractPublishSpecificationFile),
    EmulatedContractCall(EmulatedContractCallSpecificationFile),
    EmulatedContractPublish(EmulatedContractPublishSpecificationFile),
    RequirementPublish(RequirementPublishSpecificationFile),
    BtcTransfer(BtcTransferSpecificationFile),
    StxTransfer(StxTransferSpecificationFile),
}

fn deserialize_variant<E: serde::de::Error>(
    variant: &str,
    value: serde_json::Value,
) -> Result<TransactionSpecificationFile, E> {
    use TransactionSpecificationFile as Tx;

    match variant {
        "contract-call" => serde_json::from_value(value).map(Tx::ContractCall),
        "contract-publish" => serde_json::from_value(value).map(Tx::ContractPublish),
        "emulated-contract-call" => serde_json::from_value(value).map(Tx::EmulatedContractCall),
        "emulated-contract-publish" => {
            serde_json::from_value(value).map(Tx::EmulatedContractPublish)
        }
        "requirement-publish" => serde_json::from_value(value).map(Tx::RequirementPublish),
        "btc-transfer" => serde_json::from_value(value).map(Tx::BtcTransfer),
        "stx-transfer" => serde_json::from_value(value).map(Tx::StxTransfer),
        other => return Err(E::custom(format!("unknown transaction type: {other}"))),
    }
    .map_err(E::custom)
}

/// A hand-written `parameters:` key with no value is an empty list.
fn null_as_empty<'de, D>(deserializer: D) -> Result<Vec<String>, D::Error>
where
    D: serde::Deserializer<'de>,
{
    Option::deserialize(deserializer).map(Option::unwrap_or_default)
}

// Accept current transaction-type mappings, legacy single-key mappings, and YAML !tags.
impl<'de> Deserialize<'de> for TransactionSpecificationFile {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        // Transaction fields use JSON-compatible values; capture YAML tags separately.
        let serde_saphyr::Tagged(value, tag) =
            serde_saphyr::Tagged::<serde_json::Value>::deserialize(deserializer)?;

        if let Some(tag) = tag.filter(|tag| tag != "tag:yaml.org,2002:map" && tag != "!") {
            return deserialize_variant(tag.trim_prefix('!'), value);
        }

        let serde_json::Value::Object(mut map) = value else {
            return Err(serde::de::Error::custom(
                "expected mapping or tagged value for transaction specification",
            ));
        };

        if let Some(serde_json::Value::String(variant)) = map.get("transaction-type") {
            let variant = variant.clone();
            map.remove("transaction-type");
            deserialize_variant(&variant, serde_json::Value::Object(map))
        } else if map.len() == 1 {
            let (variant, fields) = map.into_iter().next().unwrap();
            deserialize_variant(&variant, fields)
        } else {
            Err(serde::de::Error::custom(
                "expected mapping with 'transaction-type' key or single-key variant map",
            ))
        }
    }
}

#[derive(Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct StxTransferSpecificationFile {
    pub expected_sender: String,
    pub recipient: String,
    pub mstx_amount: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub memo: Option<String>,
    pub cost: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub anchor_block_only: Option<bool>,
}

#[derive(Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct BtcTransferSpecificationFile {
    pub expected_sender: String,
    pub recipient: String,
    pub sats_amount: u64,
    pub sats_per_byte: u64,
}

#[derive(Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct ContractCallSpecificationFile {
    pub contract_id: String,
    pub expected_sender: String,
    pub method: String,
    #[serde(deserialize_with = "null_as_empty")]
    pub parameters: Vec<String>,
    pub cost: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub anchor_block_only: Option<bool>,
}

#[derive(Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct RequirementPublishSpecificationFile {
    pub contract_id: String,
    pub remap_sender: String,
    pub remap_principals: Option<BTreeMap<String, String>>,
    pub cost: u64,
    pub path: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub clarity_version: Option<u8>,
}

#[derive(Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct ContractPublishSpecificationFile {
    pub contract_name: String,
    pub expected_sender: String,
    pub cost: u64,
    pub path: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub anchor_block_only: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub clarity_version: Option<u8>,
}

#[derive(Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct EmulatedContractCallSpecificationFile {
    pub contract_id: String,
    pub emulated_sender: String,
    pub method: String,
    #[serde(deserialize_with = "null_as_empty")]
    pub parameters: Vec<String>,
}

#[derive(Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct EmulatedContractPublishSpecificationFile {
    pub contract_name: String,
    pub emulated_sender: String,
    pub path: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub clarity_version: Option<u8>,
    /// Principals rewritten in the source before it is deployed. Populated on
    /// simnet for mainnet boot-contract addresses, so the rewrite is visible
    /// in the plan file rather than hidden inside the interpreter.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub remap_principals: Option<BTreeMap<String, String>>,
}

#[derive(Debug, PartialEq, Clone)]
pub struct TransactionsBatchSpecification {
    pub id: usize,
    pub transactions: Vec<TransactionSpecification>,
    pub epoch: Option<EpochSpec>,
}

#[derive(Debug, PartialEq, Clone)]
pub enum TransactionSpecification {
    ContractCall(ContractCallSpecification),
    ContractPublish(ContractPublishSpecification),
    RequirementPublish(RequirementPublishSpecification),
    EmulatedContractCall(EmulatedContractCallSpecification),
    EmulatedContractPublish(EmulatedContractPublishSpecification),
    BtcTransfer(BtcTransferSpecification),
    StxTransfer(StxTransferSpecification),
}

type Memo = [u8; 34];

#[derive(Debug, PartialEq, Clone)]
pub struct StxTransferSpecification {
    pub expected_sender: StandardPrincipalData,
    pub recipient: PrincipalData,
    pub mstx_amount: u64,
    pub memo: Memo,
    pub cost: u64,
    pub anchor_block_only: bool,
}

impl StxTransferSpecification {
    pub fn from_specifications(
        specs: &StxTransferSpecificationFile,
    ) -> Result<StxTransferSpecification, String> {
        let Ok(expected_sender) = PrincipalData::parse_standard_principal(&specs.expected_sender)
        else {
            return Err(format!(
                "unable to parse expected sender '{}' as a valid Stacks address",
                specs.expected_sender
            ));
        };

        let Ok(recipient) = PrincipalData::parse(&specs.recipient) else {
            return Err(format!(
                "unable to parse recipient '{}' as a valid Stacks address",
                specs.expected_sender
            ));
        };

        let mut memo = [0u8; 34];
        if let Some(ref hex_memo) = specs.memo {
            if !hex_memo.is_empty() && !hex_memo.starts_with("0x") {
                return Err("unable to parse memo (up to 34 bytes, starting with '0x')".to_string());
            }
            match hex_bytes(&hex_memo[2..]) {
                Ok(ref mut bytes) => {
                    bytes.resize(34, 0);
                    memo.copy_from_slice(bytes);
                }
                Err(_) => return Err("unable to parse memo (up to 34 bytes)".to_string()),
            }
        }

        Ok(StxTransferSpecification {
            expected_sender,
            recipient,
            memo,
            mstx_amount: specs.mstx_amount,
            cost: specs.cost,
            anchor_block_only: specs.anchor_block_only.unwrap_or(true),
        })
    }
}

#[derive(Debug, PartialEq, Clone)]
pub struct BtcTransferSpecification {
    pub expected_sender: String,
    pub recipient: String,
    pub sats_amount: u64,
    pub sats_per_byte: u64,
}

impl BtcTransferSpecification {
    pub fn from_specifications(
        specs: &BtcTransferSpecificationFile,
    ) -> Result<BtcTransferSpecification, String> {
        // TODO(lgalabru): Data validation
        Ok(BtcTransferSpecification {
            expected_sender: specs.expected_sender.clone(),
            recipient: specs.recipient.clone(),
            sats_amount: specs.sats_amount,
            sats_per_byte: specs.sats_per_byte,
        })
    }
}

#[derive(Debug, PartialEq, Clone)]
pub struct ContractCallSpecification {
    pub contract_id: QualifiedContractIdentifier,
    pub expected_sender: StandardPrincipalData,
    pub method: ClarityName,
    pub parameters: Vec<String>,
    pub cost: u64,
    pub anchor_block_only: bool,
}

impl ContractCallSpecification {
    pub fn from_specifications(
        specs: &ContractCallSpecificationFile,
    ) -> Result<ContractCallSpecification, String> {
        let Ok(contract_id) = QualifiedContractIdentifier::parse(&specs.contract_id) else {
            return Err(format!(
                "unable to parse '{}' as a valid contract identifier",
                specs.contract_id
            ));
        };
        // A call to any other name can't be serialized.
        DeployableContractName::try_from(&contract_id.name)?;

        let Ok(expected_sender) = PrincipalData::parse_standard_principal(&specs.expected_sender)
        else {
            return Err(format!(
                "unable to parse emulated sender '{}' as a valid Stacks address",
                specs.expected_sender
            ));
        };

        let Ok(method) = ClarityName::try_from(specs.method.to_string()) else {
            return Err(format!(
                "unable to parse '{}' as a valid contract name",
                specs.method
            ));
        };

        Ok(ContractCallSpecification {
            contract_id,
            expected_sender,
            method,
            parameters: specs.parameters.clone(),
            cost: specs.cost,
            anchor_block_only: specs.anchor_block_only.unwrap_or(true),
        })
    }
}

#[derive(Debug, PartialEq, Clone)]
pub struct ContractPublishSpecification {
    pub contract_name: DeployableContractName,
    pub expected_sender: StandardPrincipalData,
    pub location: PathBuf,
    pub source: String,
    pub clarity_version: ClarityVersion,
    pub cost: u64,
    pub anchor_block_only: bool,
}

impl ContractPublishSpecification {
    pub fn from_specifications(
        specs: &ContractPublishSpecificationFile,
        project_root_location: &Path,
        epoch: StacksEpochId,
    ) -> Result<ContractPublishSpecification, String> {
        let contract_name: DeployableContractName = specs.contract_name.parse()?;

        let Ok(expected_sender) = PrincipalData::parse_standard_principal(&specs.expected_sender)
        else {
            return Err(format!(
                "unable to parse expected sender '{}' as a valid Stacks address",
                specs.expected_sender
            ));
        };

        let location = paths::try_parse_path(&specs.path, Some(project_root_location))
            .ok_or_else(|| format!("unable to parse path '{}'", specs.path))?;

        let source = paths::read_content_as_utf8(&location)?;
        let clarity_version = try_clarity_version_from_option(specs.clarity_version, epoch)?;

        Ok(ContractPublishSpecification {
            contract_name,
            expected_sender,
            source,
            location,
            cost: specs.cost,
            anchor_block_only: specs.anchor_block_only.unwrap_or(true),
            clarity_version,
        })
    }
}

#[derive(Debug, PartialEq, Clone)]
pub struct RequirementPublishSpecification {
    pub contract_id: QualifiedContractIdentifier,
    pub remap_sender: StandardPrincipalData,
    pub remap_principals: RemapPrincipals,
    pub source: String,
    pub clarity_version: ClarityVersion,
    pub cost: u64,
    pub location: PathBuf,
}

/// A principal remap, as it appears in a plan file.
///
/// Public because it is the type of the `remap_principals` field on both
/// publish specifications; `pub(crate)` left downstream crates reading the
/// underlying `BTreeMap` with no name for it.
pub type RemapPrincipals = BTreeMap<StandardPrincipalData, StandardPrincipalData>;

/// Parse the `remap-principals` entry of a `*-publish` transaction.
fn parse_remap_principals(
    specs: Option<&BTreeMap<String, String>>,
) -> Result<RemapPrincipals, String> {
    let parse = |role, address: &str| {
        PrincipalData::parse_standard_principal(address).map_err(|_| {
            format!("unable to parse remap {role} '{address}' as a valid Stacks address")
        })
    };

    specs
        .into_iter()
        .flatten()
        .map(|(src, dst)| Ok((parse("source", src)?, parse("destination", dst)?)))
        .collect()
}

/// A principal remap as `(from, to)` address pairs.
pub(crate) fn remap_principal_pairs(
    remap: &RemapPrincipals,
) -> impl Iterator<Item = (String, String)> + '_ {
    remap
        .iter()
        .map(|(src, dst)| (src.to_address(), dst.to_address()))
}

/// Render a principal remap back into its plan-file form.
pub(crate) fn remap_principals_to_specifications(
    remap: &RemapPrincipals,
) -> BTreeMap<String, String> {
    remap_principal_pairs(remap).collect()
}

impl RequirementPublishSpecification {
    pub fn from_specifications(
        specs: &RequirementPublishSpecificationFile,
        project_root_location: &Path,
        epoch: StacksEpochId,
    ) -> Result<RequirementPublishSpecification, String> {
        let Ok(contract_id) = QualifiedContractIdentifier::parse(&specs.contract_id) else {
            return Err(format!(
                "unable to parse '{}' as a valid contract identifier",
                specs.contract_id
            ));
        };
        // Published on devnet under the same name.
        DeployableContractName::try_from(&contract_id.name)?;

        let Ok(remap_sender) = PrincipalData::parse_standard_principal(&specs.remap_sender) else {
            return Err(format!(
                "unable to parse remap sender '{}' as a valid Stacks address",
                specs.remap_sender
            ));
        };

        let remap_principals = parse_remap_principals(specs.remap_principals.as_ref())?;

        let location = paths::try_parse_path(&specs.path, Some(project_root_location))
            .ok_or_else(|| format!("unable to parse path '{}'", specs.path))?;

        let source = paths::read_content_as_utf8(&location)?;
        let clarity_version = try_clarity_version_from_option(specs.clarity_version, epoch)?;

        Ok(RequirementPublishSpecification {
            contract_id,
            remap_sender,
            remap_principals,
            source,
            clarity_version,
            location,
            cost: specs.cost,
        })
    }
}

#[derive(Debug, PartialEq, Clone)]
pub struct EmulatedContractCallSpecification {
    pub contract_id: QualifiedContractIdentifier,
    pub emulated_sender: StandardPrincipalData,
    pub method: ClarityName,
    pub parameters: Vec<String>,
}

impl EmulatedContractCallSpecification {
    pub fn from_specifications(
        specs: &EmulatedContractCallSpecificationFile,
    ) -> Result<EmulatedContractCallSpecification, String> {
        let Ok(contract_id) = QualifiedContractIdentifier::parse(&specs.contract_id) else {
            return Err(format!(
                "unable to parse '{}' as a valid contract_id",
                specs.contract_id
            ));
        };
        DeployableContractName::try_from(&contract_id.name)?;

        let Ok(emulated_sender) = PrincipalData::parse_standard_principal(&specs.emulated_sender)
        else {
            return Err(format!(
                "unable to parse emulated sender '{}' as a valid Stacks address",
                specs.emulated_sender
            ));
        };

        let Ok(method) = ClarityName::try_from(specs.method.to_string()) else {
            return Err(format!(
                "unable to parse '{}' as a valid contract name",
                specs.method
            ));
        };

        Ok(EmulatedContractCallSpecification {
            contract_id,
            emulated_sender,
            method,
            parameters: specs.parameters.clone(),
        })
    }
}

#[derive(Debug, PartialEq, Clone)]
pub struct EmulatedContractPublishSpecification {
    pub contract_name: DeployableContractName,
    pub emulated_sender: StandardPrincipalData,
    pub source: String,
    pub clarity_version: ClarityVersion,
    pub location: PathBuf,
    pub skip_analysis: bool,
    /// Principals rewritten in `source` before deployment. Empty unless the
    /// contract references a mainnet boot contract on simnet.
    pub remap_principals: RemapPrincipals,
}

impl EmulatedContractPublishSpecification {
    pub fn from_specifications(
        specs: &EmulatedContractPublishSpecificationFile,
        project_root: &Path,
        source: Option<String>,
        epoch: StacksEpochId,
    ) -> Result<EmulatedContractPublishSpecification, String> {
        let contract_name: DeployableContractName = specs.contract_name.parse()?;

        let Ok(emulated_sender) = PrincipalData::parse_standard_principal(&specs.emulated_sender)
        else {
            return Err(format!(
                "unable to parse emulated sender '{}' as a valid Stacks address",
                specs.emulated_sender
            ));
        };

        let location = paths::try_parse_path(&specs.path, Some(project_root))
            .ok_or_else(|| format!("unable to parse path '{}'", specs.path))?;

        let source = match source {
            Some(source) => source,
            None => paths::read_content_as_utf8(&location)?,
        };
        let clarity_version = try_clarity_version_from_option(specs.clarity_version, epoch)?;
        let remap_principals = parse_remap_principals(specs.remap_principals.as_ref())?;

        Ok(EmulatedContractPublishSpecification {
            contract_name,
            emulated_sender,
            source,
            location,
            clarity_version,
            skip_analysis: false,
            remap_principals,
        })
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct DeploymentSpecification {
    pub id: u32,
    pub name: String,
    pub network: StacksNetwork,
    pub stacks_node: Option<String>,
    pub bitcoin_node: Option<String>,
    pub genesis: Option<GenesisSpecification>,
    pub plan: TransactionPlanSpecification,
    // Keep a cache of contract's (source, relative_path)
    pub contracts: BTreeMap<QualifiedContractIdentifier, (String, PathBuf)>,
    /// References rewritten before broadcast, pointing requirements at
    /// contracts already deployed on the target network. `None` identifies
    /// legacy plans; an explicit empty map disables legacy defaults.
    pub contract_remaps: Option<ContractRemaps>,
}

/// Principals rewritten in published sources, from the one used in Clarity
/// source code to the one deployed on the network. An address entry covers
/// every contract of that address; a contract entry takes precedence.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ContractRemaps {
    addresses: BTreeMap<StandardPrincipalData, StandardPrincipalData>,
    contracts: BTreeMap<QualifiedContractIdentifier, QualifiedContractIdentifier>,
}

impl ContractRemaps {
    /// Remap `source` to `destination`: two addresses, or two contracts.
    pub fn insert(
        &mut self,
        source: PrincipalData,
        destination: PrincipalData,
    ) -> Result<(), String> {
        match (source, destination) {
            (PrincipalData::Standard(source), PrincipalData::Standard(destination)) => {
                self.addresses.insert(source, destination);
            }
            (PrincipalData::Contract(source), PrincipalData::Contract(destination)) => {
                self.contracts.insert(source, destination);
            }
            (source, destination) => {
                return Err(format!(
                    "unable to remap {source} to {destination}: an address remaps to an address, and a contract to a contract"
                ))
            }
        }
        Ok(())
    }

    /// Parse `source` and `destination`, then [`Self::insert`] them.
    pub fn insert_str(&mut self, source: &str, destination: &str) -> Result<(), String> {
        let parse = |principal: &str| {
            PrincipalData::parse(principal).map_err(|_| {
                format!("unable to parse remap '{principal}' as a contract identifier or address")
            })
        };
        self.insert(parse(source)?, parse(destination)?)
    }

    /// Layer `other` on top. Its entries take precedence, and each of its
    /// address entries replaces the contract entries of that address here.
    pub fn extend(&mut self, other: ContractRemaps) {
        self.contracts
            .retain(|contract_id, _| !other.addresses.contains_key(&contract_id.issuer));
        self.addresses.extend(other.addresses);
        self.contracts.extend(other.contracts);
    }

    /// Where `contract_id` is deployed instead, if it is remapped.
    pub fn get(
        &self,
        contract_id: &QualifiedContractIdentifier,
    ) -> Option<QualifiedContractIdentifier> {
        self.contracts.get(contract_id).cloned().or_else(|| {
            self.addresses.get(&contract_id.issuer).map(|issuer| {
                QualifiedContractIdentifier::new(issuer.clone(), contract_id.name.clone())
            })
        })
    }

    pub fn contains(&self, contract_id: &QualifiedContractIdentifier) -> bool {
        self.contracts.contains_key(contract_id) || self.addresses.contains_key(&contract_id.issuer)
    }

    /// Whether any contract of `issuer` is remapped.
    pub fn covers_issuer(&self, issuer: &StandardPrincipalData) -> bool {
        self.addresses.contains_key(issuer)
            || self
                .contracts
                .keys()
                .any(|contract_id| &contract_id.issuer == issuer)
    }

    /// The contracts remapped individually.
    pub fn contract_ids(&self) -> impl Iterator<Item = &QualifiedContractIdentifier> {
        self.contracts.keys()
    }

    pub fn is_empty(&self) -> bool {
        self.addresses.is_empty() && self.contracts.is_empty()
    }

    /// Every entry as a `(source, destination)` string pair.
    pub fn pairs(&self) -> impl Iterator<Item = (String, String)> + '_ {
        let addresses = self
            .addresses
            .iter()
            .map(|(source, destination)| (source.to_string(), destination.to_string()));
        let contracts = self
            .contracts
            .iter()
            .map(|(source, destination)| (source.to_string(), destination.to_string()));
        addresses.chain(contracts)
    }

    /// The entries whose source, as a string, satisfies `keep`.
    pub fn filter(&self, mut keep: impl FnMut(&str) -> bool) -> Self {
        let addresses = self
            .addresses
            .iter()
            .filter(|(source, _)| keep(&source.to_string()))
            .map(|(source, destination)| (source.clone(), destination.clone()))
            .collect();
        let contracts = self
            .contracts
            .iter()
            .filter(|(source, _)| keep(&source.to_string()))
            .map(|(source, destination)| (source.clone(), destination.clone()))
            .collect();
        Self {
            addresses,
            contracts,
        }
    }
}

impl FromIterator<(QualifiedContractIdentifier, QualifiedContractIdentifier)> for ContractRemaps {
    fn from_iter<I>(contracts: I) -> Self
    where
        I: IntoIterator<Item = (QualifiedContractIdentifier, QualifiedContractIdentifier)>,
    {
        Self {
            addresses: BTreeMap::new(),
            contracts: contracts.into_iter().collect(),
        }
    }
}

/// The `contract-remaps` section of a plan file.
impl TryFrom<&BTreeMap<String, String>> for ContractRemaps {
    type Error = String;

    fn try_from(specs: &BTreeMap<String, String>) -> Result<Self, String> {
        let mut remaps = Self::default();
        for (source, destination) in specs {
            remaps.insert_str(source, destination)?;
        }
        Ok(remaps)
    }
}

impl DeploymentSpecification {
    pub fn from_config_file(
        deployment_path: &Path,
        project_root: &Path,
    ) -> Result<DeploymentSpecification, String> {
        let spec_file_content = paths::read_content(deployment_path)?;

        let specification_file =
            DeploymentSpecificationFile::from_file_content(&spec_file_content)?;

        let network = match specification_file.network.to_lowercase().as_str() {
            "simnet" => StacksNetwork::Simnet,
            "devnet" => StacksNetwork::Devnet,
            "testnet" => StacksNetwork::Testnet,
            "mainnet" => StacksNetwork::Mainnet,
            _ => {
                return Err(format!(
                    "network '{}' not supported (simnet, devnet, testnet, mainnet)",
                    specification_file.network
                ));
            }
        };

        DeploymentSpecification::from_specifications(
            &specification_file,
            &network,
            project_root,
            None,
        )
    }

    pub fn from_specifications(
        specs: &DeploymentSpecificationFile,
        network: &StacksNetwork,
        project_root: &Path,
        contracts_sources: Option<&HashMap<String, String>>,
    ) -> Result<DeploymentSpecification, String> {
        let mut contracts = BTreeMap::new();
        let (plan, genesis) = match network {
            StacksNetwork::Simnet => {
                let mut batches = vec![];
                let mut genesis = None;
                if let Some(ref plan) = specs.plan {
                    for batch in plan.batches.iter() {
                        let epoch = planned_batch_epoch(batch.epoch, network);
                        let mut transactions = vec![];
                        for tx in batch.transactions.iter() {
                            let transaction = match tx {
                                TransactionSpecificationFile::EmulatedContractCall(spec) => {
                                    TransactionSpecification::EmulatedContractCall(EmulatedContractCallSpecification::from_specifications(spec)?)
                                }
                                TransactionSpecificationFile::EmulatedContractPublish(spec) => {
                                    let source = contracts_sources.as_ref().map(|contracts_sources| {
                                        let contract_path = paths::try_parse_path(&spec.path, Some(project_root))
                                            .expect("failed to get contract path");
                                        let contract_path_str = contract_path.to_string_lossy().into_owned();
                                        contracts_sources
                                            .get(&contract_path_str)
                                            .cloned()
                                            .unwrap_or_else(|| panic!("missing contract source for {}", spec.path))
                                    });

                                    let spec = EmulatedContractPublishSpecification::from_specifications(spec, project_root, source, epoch)?;
                                    let contract_id = QualifiedContractIdentifier::new(spec.emulated_sender.clone(), spec.contract_name.clone().into());
                                    contracts.insert(contract_id, (spec.source.clone(), spec.location.clone()));
                                    TransactionSpecification::EmulatedContractPublish(spec)
                                }
                                TransactionSpecificationFile::StxTransfer(spec) => {
                                    let spec = StxTransferSpecification::from_specifications(spec)?;
                                    TransactionSpecification::StxTransfer(spec)
                                }
                                TransactionSpecificationFile::BtcTransfer(_) | TransactionSpecificationFile::ContractCall(_) | TransactionSpecificationFile::ContractPublish(_) | TransactionSpecificationFile::RequirementPublish(_) => {
                                    return Err(format!("{} only supports transactions of type 'emulated-contract-call' and 'emulated-contract-publish", specs.network.to_lowercase()))
                                }
                            };
                            transactions.push(transaction);
                        }
                        if !transactions.is_empty() {
                            batches.push(TransactionsBatchSpecification {
                                id: batch.id,
                                transactions,
                                epoch: batch.epoch,
                            });
                        }
                    }
                }
                if let Some(ref genesis_specs) = specs.genesis {
                    let genesis_specs = GenesisSpecification::from_specifications(genesis_specs)?;
                    genesis = Some(genesis_specs);
                }
                (TransactionPlanSpecification { batches }, genesis)
            }
            StacksNetwork::Devnet | StacksNetwork::Testnet | StacksNetwork::Mainnet => {
                let mut batches = vec![];
                if let Some(ref plan) = specs.plan {
                    for batch in plan.batches.iter() {
                        let epoch = planned_batch_epoch(batch.epoch, network);
                        let mut transactions = vec![];
                        for tx in batch.transactions.iter() {
                            let transaction = match tx {
                                TransactionSpecificationFile::ContractCall(spec) => {
                                    TransactionSpecification::ContractCall(ContractCallSpecification::from_specifications(spec)?)
                                }
                                TransactionSpecificationFile::RequirementPublish(spec) => {
                                    if matches!(network, StacksNetwork::Mainnet) {
                                        return Err(format!("{} only supports transactions of type 'contract-call' and 'contract-publish", specs.network.to_lowercase()))
                                    }
                                    let mut spec = RequirementPublishSpecification::from_specifications(spec, project_root, epoch)?;

                                    // Devnet/Testnet broadcast RequirementPublish on-chain;
                                    // strip `#[env(simnet)]` from those sources too.
                                    if let Some(stripped) = remove_env_simnet(&spec.source).map_err(|e|
                                        format!("failed to strip #[env(simnet)] code from requirement publish source at {:?}: {e}", spec.location)
                                    )? {
                                        spec.source = stripped;
                                    }

                                    TransactionSpecification::RequirementPublish(spec)
                                }
                                TransactionSpecificationFile::ContractPublish(spec) => {
                                    let mut spec = ContractPublishSpecification::from_specifications(spec, project_root, epoch)?;

                                    // Devnet/Testnet/Mainnet are all on-chain; strip
                                    // `#[env(simnet)]` code from the source that gets broadcast.
                                    // The YAML never persists `source` for ContractPublish (it
                                    // only stores `path`), so this fires on every load.
                                    if let Some(stripped) = remove_env_simnet(&spec.source).map_err(|e|
                                        format!("failed to strip #[env(simnet)] code from contract publish source at {:?}: {e}", spec.location)
                                    )? {
                                        spec.source = stripped;
                                    }

                                    let contract_id = QualifiedContractIdentifier::new(spec.expected_sender.clone(), spec.contract_name.clone().into());
                                    contracts.insert(contract_id, (spec.source.clone(), spec.location.clone()));
                                    TransactionSpecification::ContractPublish(spec)
                                }
                                TransactionSpecificationFile::BtcTransfer(spec) => {
                                    let spec = BtcTransferSpecification::from_specifications(spec)?;
                                    TransactionSpecification::BtcTransfer(spec)
                                }
                                TransactionSpecificationFile::StxTransfer(spec) => {
                                    let spec = StxTransferSpecification::from_specifications(spec)?;
                                    TransactionSpecification::StxTransfer(spec)
                                }
                                TransactionSpecificationFile::EmulatedContractCall(_) | TransactionSpecificationFile::EmulatedContractPublish(_) => {
                                    return Err(format!("{} only supports transactions of type 'contract-call' and 'contract-publish'", specs.network.to_lowercase()))
                                }
                            };
                            transactions.push(transaction);
                        }
                        if !transactions.is_empty() {
                            batches.push(TransactionsBatchSpecification {
                                id: batch.id,
                                transactions,
                                epoch: batch.epoch,
                            });
                        }
                    }
                }
                (TransactionPlanSpecification { batches }, None)
            }
        };
        let stacks_node = match (&specs.stacks_node, &specs.node) {
            (Some(node), _) | (None, Some(node)) => Some(node.clone()),
            _ => None,
        };
        let bitcoin_node = match (&specs.bitcoin_node, &specs.node) {
            (Some(node), _) | (None, Some(node)) => Some(node.clone()),
            _ => None,
        };

        Ok(DeploymentSpecification {
            id: specs.id.unwrap_or(0),
            stacks_node,
            bitcoin_node,
            name: specs.name.to_string(),
            network: network.clone(),
            genesis,
            plan,
            contracts,
            contract_remaps: specs
                .contract_remaps
                .as_ref()
                .map(ContractRemaps::try_from)
                .transpose()?,
        })
    }

    pub fn to_specification_file(&self, project_root: &Path) -> DeploymentSpecificationFile {
        DeploymentSpecificationFile {
            id: Some(self.id),
            name: self.name.clone(),
            network: match self.network {
                StacksNetwork::Simnet => "simnet".to_string(),
                StacksNetwork::Devnet => "devnet".to_string(),
                StacksNetwork::Testnet => "testnet".to_string(),
                StacksNetwork::Mainnet => "mainnet".to_string(),
            },
            stacks_node: self.stacks_node.clone(),
            bitcoin_node: self.bitcoin_node.clone(),
            node: None,
            genesis: self.genesis.as_ref().map(|g| g.to_specification_file()),
            contract_remaps: self
                .contract_remaps
                .as_ref()
                .map(|remaps| remaps.pairs().collect()),
            plan: Some(self.plan.to_specification_file(project_root)),
        }
    }

    pub fn to_file_content(&self, project_root: &Path) -> Result<Vec<u8>, String> {
        to_yaml(&self.to_specification_file(project_root))
            .map(|s| s.into_bytes())
            .map_err(|err| format!("failed to serialize deployment\n{err}"))
    }

    /// Whether `file_content` already describes this deployment. Only the content
    /// counts, so a plan written with another YAML style is not reported as changed.
    pub fn matches_file_content(
        &self,
        file_content: impl AsRef<[u8]>,
        project_root: &Path,
    ) -> bool {
        DeploymentSpecificationFile::from_file_content(file_content)
            .is_ok_and(|on_disk| on_disk == self.to_specification_file(project_root))
    }

    pub fn sort_batches_by_epoch(&mut self) {
        self.plan.batches.sort_by_key(|a| a.epoch);
        for (i, batch) in self.plan.batches.iter_mut().enumerate() {
            batch.id = i;
        }
    }

    pub fn extract_no_contract_publish_txs(&self) -> (Self, Vec<TransactionsBatchSpecification>) {
        let mut deployment_only_contract_publish_txs = self.clone();
        let mut custom_txs_batches = vec![];

        for batch in deployment_only_contract_publish_txs.plan.batches.iter_mut() {
            let (contract_publish_txs, custom_txs): (
                Vec<TransactionSpecification>,
                Vec<TransactionSpecification>,
            ) = std::mem::take(&mut batch.transactions)
                .into_iter()
                .partition(|tx| {
                    matches!(tx, TransactionSpecification::ContractPublish(_))
                        || matches!(tx, TransactionSpecification::EmulatedContractPublish(_))
                });

            batch.transactions = contract_publish_txs;
            if !custom_txs.is_empty() {
                custom_txs_batches.push(TransactionsBatchSpecification {
                    id: batch.id,
                    transactions: custom_txs,
                    epoch: batch.epoch,
                });
            }
        }

        deployment_only_contract_publish_txs
            .plan
            .batches
            .retain(|b| !b.transactions.is_empty());

        (deployment_only_contract_publish_txs, custom_txs_batches)
    }

    pub fn merge_batches(&mut self, custom_batches: Vec<TransactionsBatchSpecification>) {
        for custom_batch in custom_batches {
            if let Some(batch) = self
                .plan
                .batches
                .iter_mut()
                .find(|b| b.id == custom_batch.id && b.epoch == custom_batch.epoch)
            {
                batch.transactions.extend(custom_batch.transactions);
            } else if !custom_batch.transactions.is_empty() {
                self.plan.batches.push(custom_batch);
            }
        }
        self.sort_batches_by_epoch();
    }

    pub fn remove_env_simnet(&mut self) -> Result<bool, String> {
        let mut global_found_env_simnet = false;
        for batch in self.plan.batches.iter_mut() {
            for transaction in batch.transactions.iter_mut() {
                let source = match transaction {
                    TransactionSpecification::EmulatedContractPublish(spec) => &mut spec.source,
                    TransactionSpecification::ContractPublish(spec) => &mut spec.source,
                    TransactionSpecification::RequirementPublish(spec) => &mut spec.source,
                    _ => continue,
                };
                if let Some(clean) = remove_env_simnet(source)? {
                    *source = clean;
                    global_found_env_simnet = true;
                }
            }
        }

        for (source, _) in self.contracts.values_mut() {
            if let Some(clean) = remove_env_simnet(source)? {
                *source = clean;
                global_found_env_simnet = true;
            }
        }

        Ok(global_found_env_simnet)
    }
}

#[derive(Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct DeploymentSpecificationFile {
    pub id: Option<u32>,
    pub name: String,
    pub network: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub stacks_node: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub bitcoin_node: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub node: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub genesis: Option<GenesisSpecificationFile>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub contract_remaps: Option<BTreeMap<String, String>>,
    pub plan: Option<TransactionPlanSpecificationFile>,
}

impl DeploymentSpecificationFile {
    pub async fn from_file_accessor(
        path: &Path,
        file_accesor: &dyn FileAccessor,
    ) -> Result<DeploymentSpecificationFile, String> {
        let spec_file_content = file_accesor
            .read_file(path.to_string_lossy().into_owned())
            .await?;

        Self::from_file_content(&spec_file_content)
    }
    pub fn from_file_content(
        spec_file_content: impl AsRef<[u8]>,
    ) -> Result<DeploymentSpecificationFile, String> {
        from_yaml(spec_file_content).map_err(|msg| format!("unable to read file {msg}"))
    }
}

#[derive(Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct GenesisSpecificationFile {
    pub wallets: Vec<WalletSpecificationFile>,
    pub contracts: Vec<String>,
}

#[derive(Debug, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "kebab-case")]
pub struct WalletSpecificationFile {
    pub name: String,
    pub address: String,
    pub balance: String,
    pub sbtc_balance: Option<String>,
}

#[derive(Debug, PartialEq, Clone)]
pub struct GenesisSpecification {
    pub wallets: Vec<WalletSpecification>,
    pub contracts: Vec<String>,
}

impl GenesisSpecification {
    pub fn from_specifications(
        specs: &GenesisSpecificationFile,
    ) -> Result<GenesisSpecification, String> {
        let mut wallets = vec![];
        for wallet in specs.wallets.iter() {
            wallets.push(WalletSpecification::from_specifications(wallet)?);
        }

        Ok(GenesisSpecification {
            wallets,
            contracts: specs.contracts.clone(),
        })
    }

    pub fn to_specification_file(&self) -> GenesisSpecificationFile {
        let mut wallets = vec![];
        for wallet in self.wallets.iter() {
            wallets.push(WalletSpecificationFile {
                name: wallet.name.to_string(),
                address: wallet.address.to_string(),
                balance: format!("{}", wallet.balance),
                sbtc_balance: Some(format!("{}", wallet.sbtc_balance)),
            })
        }

        GenesisSpecificationFile {
            wallets,
            contracts: self.contracts.clone(),
        }
    }
}

#[derive(Debug, PartialEq, Clone)]
pub struct WalletSpecification {
    pub name: String,
    pub address: StandardPrincipalData,
    pub balance: u128,
    pub sbtc_balance: u128,
}

impl WalletSpecification {
    pub fn from_specifications(
        specs: &WalletSpecificationFile,
    ) -> Result<WalletSpecification, String> {
        let address = PrincipalData::parse_standard_principal(&specs.address).map_err(|_| {
            format!(
                "unable to parse {}'s principal as a valid Stacks address",
                specs.name
            )
        })?;

        let balance = specs
            .balance
            .parse::<u128>()
            .map_err(|_| format!("unable to parse {}'s balance as a u128", specs.name))?;

        let sbtc_balance = specs
            .sbtc_balance
            .clone()
            .unwrap_or_else(|| "1000000000".to_string())
            .parse::<u128>()
            .map_err(|_| format!("unable to parse {}'s sbtc_balance as a u128", specs.name))?;

        Ok(WalletSpecification {
            name: specs.name.to_string(),
            address,
            balance,
            sbtc_balance,
        })
    }
}

impl TransactionPlanSpecification {
    pub fn to_specification_file(&self, project_root: &Path) -> TransactionPlanSpecificationFile {
        let mut batches = vec![];
        for batch in self.batches.iter() {
            let mut transactions = vec![];
            for tx in batch.transactions.iter() {
                let tx = match tx {
                    TransactionSpecification::ContractCall(tx) => {
                        TransactionSpecificationFile::ContractCall(ContractCallSpecificationFile {
                            contract_id: tx.contract_id.to_string(),
                            expected_sender: tx.expected_sender.to_address(),
                            method: tx.method.to_string(),
                            parameters: tx.parameters.clone(),
                            cost: tx.cost,
                            anchor_block_only: Some(tx.anchor_block_only),
                        })
                    }
                    TransactionSpecification::ContractPublish(tx) => {
                        let rel_path = paths::get_relative_path(&tx.location, project_root)
                            .unwrap_or_else(|_| tx.location.to_string_lossy().into_owned());
                        TransactionSpecificationFile::ContractPublish(
                            ContractPublishSpecificationFile {
                                contract_name: tx.contract_name.to_string(),
                                expected_sender: tx.expected_sender.to_address(),
                                path: rel_path,
                                cost: tx.cost,
                                anchor_block_only: Some(tx.anchor_block_only),
                                clarity_version: Some(clarity_version_to_u8(tx.clarity_version)),
                            },
                        )
                    }
                    TransactionSpecification::EmulatedContractCall(tx) => {
                        TransactionSpecificationFile::EmulatedContractCall(
                            EmulatedContractCallSpecificationFile {
                                contract_id: tx.contract_id.to_string(),
                                emulated_sender: tx.emulated_sender.to_address(),
                                method: tx.method.to_string(),
                                parameters: tx.parameters.clone(),
                            },
                        )
                    }
                    TransactionSpecification::EmulatedContractPublish(tx) => {
                        let rel_path = paths::get_relative_path(&tx.location, project_root)
                            .unwrap_or_else(|_| tx.location.to_string_lossy().into_owned());
                        TransactionSpecificationFile::EmulatedContractPublish(
                            EmulatedContractPublishSpecificationFile {
                                contract_name: tx.contract_name.to_string(),
                                emulated_sender: tx.emulated_sender.to_address(),
                                path: rel_path,
                                clarity_version: Some(clarity_version_to_u8(tx.clarity_version)),
                                // Omitted when empty, so only contracts that
                                // were actually rewritten grow the field.
                                remap_principals: (!tx.remap_principals.is_empty()).then(|| {
                                    remap_principals_to_specifications(&tx.remap_principals)
                                }),
                            },
                        )
                    }
                    TransactionSpecification::RequirementPublish(tx) => {
                        let rel_path = paths::get_relative_path(&tx.location, project_root)
                            .unwrap_or_else(|_| tx.location.to_string_lossy().into_owned());
                        TransactionSpecificationFile::RequirementPublish(
                            RequirementPublishSpecificationFile {
                                contract_id: tx.contract_id.to_string(),
                                remap_sender: tx.remap_sender.to_address(),
                                // Always emitted, even when empty, to keep
                                // existing devnet/testnet plans byte-stable.
                                remap_principals: Some(remap_principals_to_specifications(
                                    &tx.remap_principals,
                                )),
                                path: rel_path,
                                cost: tx.cost,
                                clarity_version: Some(clarity_version_to_u8(tx.clarity_version)),
                            },
                        )
                    }
                    TransactionSpecification::BtcTransfer(tx) => {
                        TransactionSpecificationFile::BtcTransfer(BtcTransferSpecificationFile {
                            expected_sender: tx.expected_sender.to_string(),
                            recipient: tx.recipient.clone(),
                            sats_amount: tx.sats_amount,
                            sats_per_byte: tx.sats_per_byte,
                        })
                    }
                    TransactionSpecification::StxTransfer(tx) => {
                        TransactionSpecificationFile::StxTransfer(StxTransferSpecificationFile {
                            expected_sender: tx.expected_sender.to_address(),
                            recipient: tx.recipient.to_string(),
                            mstx_amount: tx.mstx_amount,
                            memo: if tx.memo == [0; 34] {
                                None
                            } else {
                                Some(format!("0x{}", to_hex(&tx.memo)))
                            },
                            cost: tx.cost,
                            anchor_block_only: Some(tx.anchor_block_only),
                        })
                    }
                };
                transactions.push(tx);
            }

            batches.push(TransactionsBatchSpecificationFile {
                id: batch.id,
                transactions,
                epoch: batch.epoch,
            });
        }

        TransactionPlanSpecificationFile { batches }
    }
}

#[cfg(test)]
mod tests {
    use clarinet_files::DEFAULT_EPOCH_4_1;
    use indoc::{formatdoc, indoc};
    use pretty_assertions::assert_eq;

    use super::*;

    #[test]
    fn omitted_publish_version_follows_epoch_but_explicit_pin_is_preserved() {
        for (epoch, expected) in [
            (StacksEpochId::Epoch20, ClarityVersion::Clarity1),
            (StacksEpochId::Epoch40, ClarityVersion::Clarity6),
            (StacksEpochId::Epoch41, ClarityVersion::Clarity7),
        ] {
            assert_eq!(
                try_clarity_version_from_option(None, epoch).unwrap(),
                expected
            );
            assert_eq!(
                try_clarity_version_from_option(Some(1), epoch).unwrap(),
                ClarityVersion::Clarity1
            );
        }
    }

    #[test]
    fn plan_publish_defaults_use_batch_epoch_or_network() {
        let directory = tempfile::tempdir().unwrap();
        std::fs::write(
            directory.path().join("contract.clar"),
            "(define-public (run) (ok true))",
        )
        .unwrap();
        let sender = "ST000000000000000000002AMW42H";

        for network in [
            StacksNetwork::Simnet,
            StacksNetwork::Devnet,
            StacksNetwork::Testnet,
            StacksNetwork::Mainnet,
        ] {
            for epoch in [
                None,
                Some(EpochSpec::Epoch2_0),
                Some(EpochSpec::Epoch2_1),
                Some(EpochSpec::Epoch3_0),
                Some(EpochSpec::Epoch4_0),
                Some(EpochSpec::Epoch4_1),
            ] {
                let transactions = [None, Some(1)]
                    .into_iter()
                    .map(|clarity_version| {
                        if network == StacksNetwork::Simnet {
                            TransactionSpecificationFile::EmulatedContractPublish(
                                EmulatedContractPublishSpecificationFile {
                                    contract_name: "contract".into(),
                                    emulated_sender: sender.into(),
                                    path: "contract.clar".into(),
                                    clarity_version,
                                    remap_principals: None,
                                },
                            )
                        } else {
                            TransactionSpecificationFile::ContractPublish(
                                ContractPublishSpecificationFile {
                                    contract_name: "contract".into(),
                                    expected_sender: sender.into(),
                                    path: "contract.clar".into(),
                                    clarity_version,
                                    cost: 0,
                                    anchor_block_only: None,
                                },
                            )
                        }
                    })
                    .collect();
                let file = DeploymentSpecificationFile {
                    id: None,
                    name: "test".into(),
                    network: "test".into(),
                    stacks_node: None,
                    bitcoin_node: None,
                    node: None,
                    genesis: None,
                    contract_remaps: None,
                    plan: Some(TransactionPlanSpecificationFile {
                        batches: vec![TransactionsBatchSpecificationFile {
                            id: 0,
                            epoch,
                            transactions,
                        }],
                    }),
                };
                let deployment = DeploymentSpecification::from_specifications(
                    &file,
                    &network,
                    directory.path(),
                    None,
                )
                .unwrap();
                let expected = match epoch {
                    Some(EpochSpec::Epoch2_0) => ClarityVersion::Clarity1,
                    Some(EpochSpec::Epoch2_1) => ClarityVersion::Clarity2,
                    Some(EpochSpec::Epoch3_0) => ClarityVersion::Clarity3,
                    Some(EpochSpec::Epoch4_0) => ClarityVersion::Clarity6,
                    _ => ClarityVersion::Clarity7,
                };
                for (transaction, expected) in deployment.plan.batches[0]
                    .transactions
                    .iter()
                    .zip([expected, ClarityVersion::Clarity1])
                {
                    let version = match transaction {
                        TransactionSpecification::ContractPublish(spec) => spec.clarity_version,
                        TransactionSpecification::EmulatedContractPublish(spec) => {
                            spec.clarity_version
                        }
                        _ => unreachable!(),
                    };
                    assert_eq!(version, expected, "{network:?} {epoch:?}");
                }
            }
        }
    }

    #[test]
    fn plan_contract_names_must_be_deployable() {
        let root = Path::new("/tmp");
        let sender = "ST000000000000000000002AMW42H";
        // Still a valid `ContractName`, so only the stricter type refuses it.
        let name = "a".repeat(41);
        let publish = ContractPublishSpecification::from_specifications(
            &ContractPublishSpecificationFile {
                contract_name: name.clone(),
                expected_sender: sender.into(),
                path: "contract.clar".into(),
                clarity_version: None,
                cost: 0,
                anchor_block_only: None,
            },
            root,
            StacksEpochId::Epoch40,
        );
        let emulated = EmulatedContractPublishSpecification::from_specifications(
            &EmulatedContractPublishSpecificationFile {
                contract_name: name.clone(),
                emulated_sender: sender.into(),
                path: "contract.clar".into(),
                clarity_version: None,
                remap_principals: None,
            },
            root,
            Some("(define-public (run) (ok true))".into()),
            StacksEpochId::Epoch40,
        );
        let requirement = RequirementPublishSpecification::from_specifications(
            &RequirementPublishSpecificationFile {
                contract_id: format!("{sender}.{name}"),
                remap_sender: sender.into(),
                remap_principals: None,
                cost: 0,
                path: "contract.clar".into(),
                clarity_version: None,
            },
            root,
            StacksEpochId::Epoch40,
        );
        let call = ContractCallSpecification::from_specifications(&ContractCallSpecificationFile {
            contract_id: format!("{sender}.{name}"),
            expected_sender: sender.into(),
            method: "run".into(),
            parameters: vec![],
            cost: 0,
            anchor_block_only: None,
        });
        let emulated_call = EmulatedContractCallSpecification::from_specifications(
            &EmulatedContractCallSpecificationFile {
                contract_id: format!("{sender}.{name}"),
                emulated_sender: sender.into(),
                method: "run".into(),
                parameters: vec![],
            },
        );
        for error in [
            publish.unwrap_err(),
            emulated.unwrap_err(),
            requirement.unwrap_err(),
            call.unwrap_err(),
            emulated_call.unwrap_err(),
        ] {
            assert!(
                error.contains("is 41 bytes long, the limit is 40"),
                "{error}"
            );
        }
    }

    #[test]
    fn epoch_4_1_converts_and_round_trips() {
        let epoch = EpochSpec::from(StacksEpochId::Epoch41);
        assert_eq!(epoch, EpochSpec::Epoch4_1);
        assert_eq!(StacksEpochId::from(epoch), StacksEpochId::Epoch41);
        let encoded = to_yaml(&epoch).unwrap();
        assert_eq!(from_yaml::<EpochSpec>(&encoded).unwrap(), epoch);
    }

    #[test]
    fn epoch_4_1_schedule_defaults_and_preserves_history() {
        let mut config = DevnetConfig::default();
        assert_eq!(
            EpochSpec::Epoch4_1.start_height(&config),
            Some(DEFAULT_EPOCH_4_1)
        );
        let default = BurnchainEpochConfig::from(&config);
        let epoch = default.burnchain.epochs.last().unwrap();
        assert_eq!(epoch.epoch_name, EpochSpec::Epoch4_1);
        assert_eq!(epoch.start_height, DEFAULT_EPOCH_4_1);
        config.epoch_4_1 = None;
        let historical = BurnchainEpochConfig::from(&config);
        assert!(!historical
            .burnchain
            .epochs
            .iter()
            .any(|epoch| { epoch.epoch_name == EpochSpec::Epoch4_1 }));

        config.epoch_4_1 = Some(200);
        let schedule = BurnchainEpochConfig::from(&config);
        assert_eq!(
            schedule.burnchain.epochs.len(),
            historical.burnchain.epochs.len() + 1
        );
        for (old, new) in historical
            .burnchain
            .epochs
            .iter()
            .zip(&schedule.burnchain.epochs)
        {
            assert_eq!(old.epoch_name, new.epoch_name);
            assert_eq!(old.start_height, new.start_height);
        }
        let epoch = schedule.burnchain.epochs.last().unwrap();
        assert_eq!(epoch.epoch_name, EpochSpec::Epoch4_1);
        assert_eq!(epoch.start_height, 200);
        let encoded = toml::to_string(&schedule).unwrap();
        let decoded: BurnchainEpochConfig = toml::from_str(&encoded).unwrap();
        assert_eq!(decoded.burnchain.epochs.last().unwrap().start_height, 200);
    }

    #[test]
    fn test_epoch_config() {
        let devnet_config = DevnetConfig {
            epoch_2_0: 1,
            epoch_2_05: 2,
            epoch_2_1: 3,
            epoch_2_2: 4,
            epoch_2_3: 5,
            epoch_2_4: 6,
            epoch_2_5: 7,
            epoch_3_0: 8,
            epoch_3_1: 9,
            epoch_3_2: 10,
            epoch_3_3: 11,
            epoch_3_4: 12,
            ..Default::default()
        };

        let epoch_config = BurnchainEpochConfig::from(&devnet_config);
        let epoch_config_toml = toml::to_string(&epoch_config).unwrap();

        assert_eq!(
            epoch_config_toml,
            formatdoc! { r#"
                [[burnchain.epochs]]
                epoch_name = "2.0"
                start_height = 1

                [[burnchain.epochs]]
                epoch_name = "2.05"
                start_height = 2

                [[burnchain.epochs]]
                epoch_name = "2.1"
                start_height = 3

                [[burnchain.epochs]]
                epoch_name = "2.2"
                start_height = 4

                [[burnchain.epochs]]
                epoch_name = "2.3"
                start_height = 5

                [[burnchain.epochs]]
                epoch_name = "2.4"
                start_height = 6

                [[burnchain.epochs]]
                epoch_name = "2.5"
                start_height = 7

                [[burnchain.epochs]]
                epoch_name = "3.0"
                start_height = 8

                [[burnchain.epochs]]
                epoch_name = "3.1"
                start_height = 9

                [[burnchain.epochs]]
                epoch_name = "3.2"
                start_height = 10

                [[burnchain.epochs]]
                epoch_name = "3.3"
                start_height = 11

                [[burnchain.epochs]]
                epoch_name = "3.4"
                start_height = 12

                [[burnchain.epochs]]
                epoch_name = "4.0"
                start_height = 162

                [[burnchain.epochs]]
                epoch_name = "4.1"
                start_height = {DEFAULT_EPOCH_4_1}
                "#
            }
        );
    }

    #[test]
    fn test_epoch_config_with_explicit_epochs() {
        let devnet_config = DevnetConfig {
            epoch_2_0: 1,
            epoch_2_05: 2,
            epoch_2_1: 3,
            epoch_2_2: 4,
            epoch_2_3: 5,
            epoch_2_4: 6,
            epoch_2_5: 7,
            epoch_3_0: 8,
            epoch_3_1: 9,
            epoch_3_2: 10,
            epoch_3_3: 11,
            epoch_3_4: 12,
            epoch_4_0: Some(13),
            epoch_4_1: Some(14),
            ..Default::default()
        };

        let epoch_config = BurnchainEpochConfig::from(&devnet_config);
        let epoch_config_toml = toml::to_string(&epoch_config).unwrap();

        assert_eq!(
            epoch_config_toml,
            indoc! { r#"
                [[burnchain.epochs]]
                epoch_name = "2.0"
                start_height = 1

                [[burnchain.epochs]]
                epoch_name = "2.05"
                start_height = 2

                [[burnchain.epochs]]
                epoch_name = "2.1"
                start_height = 3

                [[burnchain.epochs]]
                epoch_name = "2.2"
                start_height = 4

                [[burnchain.epochs]]
                epoch_name = "2.3"
                start_height = 5

                [[burnchain.epochs]]
                epoch_name = "2.4"
                start_height = 6

                [[burnchain.epochs]]
                epoch_name = "2.5"
                start_height = 7

                [[burnchain.epochs]]
                epoch_name = "3.0"
                start_height = 8

                [[burnchain.epochs]]
                epoch_name = "3.1"
                start_height = 9

                [[burnchain.epochs]]
                epoch_name = "3.2"
                start_height = 10

                [[burnchain.epochs]]
                epoch_name = "3.3"
                start_height = 11

                [[burnchain.epochs]]
                epoch_name = "3.4"
                start_height = 12

                [[burnchain.epochs]]
                epoch_name = "4.0"
                start_height = 13

                [[burnchain.epochs]]
                epoch_name = "4.1"
                start_height = 14
                "#
            }
        );
    }
}
