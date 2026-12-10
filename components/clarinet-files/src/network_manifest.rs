use std::collections::BTreeMap;
use std::path::Path;
use std::sync::LazyLock;

use clarinet_defaults::{DEFAULT_EPOCH, MAINNET_DEFAULT_EPOCH, TESTNET_DEFAULT_EPOCH};
use clarinet_utils::{
    decrypt_mnemonic_phrase, get_bip32_keys_from_mnemonic, mnemonic_from_phrase, random_mnemonic,
    DerivedKeys, MnemonicEncryptionStrength,
};
pub use clarinet_utils::{
    DEFAULT_DERIVATION_PATH, DEFAULT_FAUCET_MNEMONIC, DEFAULT_STACKER_MNEMONIC,
    DEFAULT_STACKS_MINER_MNEMONIC,
};
use clarity::types::chainstate::{StacksAddress, StacksPrivateKey};
use clarity::types::StacksEpochId;
use clarity::util::hash::bytes_to_hex;
use clarity::util::secp256k1::Secp256k1PublicKey;
use clarity::vm::representations::CONTRACT_MAX_NAME_LENGTH;
use clarity::vm::types::{PrincipalData, StandardPrincipalData};
use clarity_repl::utils::Environment;
use serde::{Deserialize, Serialize};
use toml::value::Value;

use super::FileAccessor;
use crate::paths;

// This published release includes the configurable 4.1 schedule and Clarity 7.
pub const DEFAULT_STACKS_NODE_IMAGE: &str = "ghcr.io/stacks-network/stacks-core:4.1.0-alpine";
pub const DEFAULT_STACKS_SIGNER_IMAGE: &str = "ghcr.io/stacks-network/stacks-signer:4.1.0-alpine";
pub const DEFAULT_STACKS_API_IMAGE: &str = "hirosystems/stacks-blockchain-api:latest";

pub const DEFAULT_POSTGRES_IMAGE: &str = "postgres:alpine";

pub const DEFAULT_BITCOIN_NODE_IMAGE: &str =
    "bitcoin/bitcoin:31.1@sha256:da25cedc66b1daefff9f412ee196c901a899c3fa68a33b20849c3e08b5c40d63";
pub const DEFAULT_MINER_WALLET_NAME: &str = "miner";
pub const DEFAULT_BITCOIN_EXPLORER_IMAGE: &str = "quay.io/hirosystems/bitcoin-explorer:devnet";

pub const DEFAULT_STACKS_EXPLORER_IMAGE: &str = "ghcr.io/stx-labs/explorer:latest";

pub const DEFAULT_DOCKER_PLATFORM: &str = "linux/amd64";

/// Normalize a user-provided docker_host value to include a scheme prefix.
/// Bare paths like "/var/run/docker.sock" or "//./pipe/docker_engine" are
/// converted to their schemed equivalents so both the bollard API client and
/// the `docker` CLI (via DOCKER_HOST env var) handle them correctly.
fn normalize_docker_host(host: String) -> String {
    if host.contains("://") {
        host
    } else if host.starts_with("//./pipe/") || host.starts_with(r"\\.\pipe\") {
        format!("npipe://{host}")
    } else if host.starts_with('/') {
        format!("unix://{host}")
    } else {
        host
    }
}

pub const DEFAULT_EPOCH_2_0: u64 = 100;
pub const DEFAULT_EPOCH_2_05: u64 = 100;
pub const DEFAULT_EPOCH_2_1: u64 = 101;
pub const DEFAULT_EPOCH_2_2: u64 = 102;
pub const DEFAULT_EPOCH_2_3: u64 = 103;
pub const DEFAULT_EPOCH_2_4: u64 = 104;
pub const DEFAULT_EPOCH_2_5: u64 = 108;
pub const DEFAULT_EPOCH_3_0: u64 = 142;
pub const DEFAULT_EPOCH_3_1: u64 = 144;
pub const DEFAULT_EPOCH_3_2: u64 = 146;
pub const DEFAULT_EPOCH_3_3: u64 = 148;
pub const DEFAULT_EPOCH_3_4: u64 = 150;
pub const DEFAULT_EPOCH_4_0: u64 = 162;
pub const DEFAULT_EPOCH_4_1: u64 = 170;

// Currently, the pox-4 contract has these values hardcoded:
// https://github.com/stacks-network/stacks-core/blob/e09ab931e2f15ff70f3bb5c2f4d7afb[…]42bd7bec6/stackslib/src/chainstate/stacks/boot/pox-testnet.clar
// but they may be configurable in the future.
pub const DEFAULT_POX_PREPARE_LENGTH: u64 = 5;
pub const DEFAULT_POX_REWARD_LENGTH: u64 = 20;
pub const DEFAULT_FIRST_BURN_HEADER_HEIGHT: u64 = 100;

pub static DEFAULT_PRIVATE_KEYS: LazyLock<[StacksPrivateKey; 1]> = LazyLock::new(|| {
    [StacksPrivateKey::from_hex(
        "7287ba251d44a4d3fd9276c88ce34c5c52a038955511cccaf77e61068649c17801",
    )
    .unwrap()]
});

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum StacksNetwork {
    Simnet,
    Devnet,
    Testnet,
    Mainnet,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum BitcoinNetwork {
    Regtest,
    Testnet,
    Signet,
    Mainnet,
}

impl StacksNetwork {
    /// The deterministic offline epoch for this network.
    pub fn default_epoch(&self) -> StacksEpochId {
        match self {
            Self::Mainnet => MAINNET_DEFAULT_EPOCH,
            Self::Testnet => TESTNET_DEFAULT_EPOCH,
            Self::Simnet | Self::Devnet => DEFAULT_EPOCH,
        }
    }

    pub fn get_networks(&self) -> (BitcoinNetwork, StacksNetwork) {
        use StacksNetwork::*;

        match self {
            Simnet => (BitcoinNetwork::Regtest, self.clone()),
            Devnet => (BitcoinNetwork::Testnet, self.clone()),
            Testnet => (BitcoinNetwork::Testnet, self.clone()),
            Mainnet => (BitcoinNetwork::Mainnet, self.clone()),
        }
    }

    /// Returns the deployment environment for this network.
    /// Simnet is emulated in-memory; all other networks deploy on-chain
    /// and should have `#[env(simnet)]` code stripped.
    pub fn deployment_environment(&self) -> Environment {
        use StacksNetwork::*;

        match self {
            Simnet => Environment::Simnet,
            Devnet | Testnet | Mainnet => Environment::OnChain,
        }
    }
}

#[derive(Serialize, Deserialize, Debug)]
pub struct NetworkManifestFile {
    network: NetworkConfigFile,
    accounts: Option<Value>,
    devnet: Option<DevnetConfigFile>,
}

#[derive(Serialize, Deserialize, Debug)]
pub struct NetworkConfigFile {
    name: String,
    node_rpc_address: Option<String>,
    stacks_node_rpc_address: Option<String>,
    bitcoin_node_rpc_address: Option<String>,
    deployment_fee_rate: Option<u64>,
    sats_per_bytes: Option<u64>,
}

#[derive(Serialize, Deserialize, Debug, Default)]
pub struct DevnetConfigFile {
    pub name: Option<String>,
    pub network_id: Option<u16>,
    pub orchestrator_port: Option<u16>,
    pub orchestrator_control_port: Option<u16>,
    pub bitcoin_node_p2p_port: Option<u16>,
    pub bitcoin_node_rpc_port: Option<u16>,
    pub stacks_node_p2p_port: Option<u16>,
    pub stacks_node_rpc_port: Option<u16>,
    pub stacks_node_events_observers: Option<Vec<StacksNodeEventObserver>>,
    pub stacks_node_wait_time_for_microblocks: Option<u32>,
    pub stacks_node_first_attempt_time_ms: Option<u32>,
    pub stacks_node_env_vars: Option<Vec<String>>,
    pub stacks_node_next_initiative_delay: Option<u16>,
    pub stacks_signers_keys: Option<Vec<String>>,
    pub stacks_signers_env_vars: Option<Vec<String>>,
    pub stacks_api_env_vars: Option<Vec<String>>,
    pub stacks_explorer_env_vars: Option<Vec<String>>,
    pub stacks_api_port: Option<u16>,
    pub stacks_api_events_port: Option<u16>,
    pub bitcoin_explorer_port: Option<u16>,
    pub stacks_explorer_port: Option<u16>,
    pub bitcoin_node_username: Option<String>,
    pub bitcoin_node_password: Option<String>,
    pub miner_mnemonic: Option<String>,
    pub miner_derivation_path: Option<String>,
    pub miner_coinbase_recipient: Option<String>,
    pub miner_wallet_name: Option<String>,
    pub faucet_mnemonic: Option<String>,
    pub faucet_derivation_path: Option<String>,
    pub stacker_mnemonic: Option<String>,
    pub stacker_derivation_path: Option<String>,
    pub bitcoin_controller_block_time: Option<u32>,
    pub bitcoin_controller_automining_disabled: Option<bool>,
    pub pre_nakamoto_mock_signing: Option<bool>,
    pub working_dir: Option<String>,
    pub postgres_port: Option<u16>,
    pub postgres_username: Option<String>,
    pub postgres_password: Option<String>,
    pub stacks_api_postgres_database: Option<String>,
    pub pox_stacking_orders: Option<Vec<PoxStackingOrder>>,
    pub execute_script: Option<Vec<ExecuteScript>>,
    pub bitcoin_node_image_url: Option<String>,
    pub bitcoin_explorer_image_url: Option<String>,
    pub stacks_node_image_url: Option<String>,
    pub stacks_signer_image_url: Option<String>,
    pub stacks_api_image_url: Option<String>,
    pub stacks_explorer_image_url: Option<String>,
    pub postgres_image_url: Option<String>,
    pub disable_bitcoin_explorer: Option<bool>,
    pub disable_stacks_explorer: Option<bool>,
    pub disable_stacks_api: Option<bool>,
    pub disable_postgres: Option<bool>,
    pub bind_containers_volumes: Option<bool>,
    pub docker_host: Option<String>,
    pub components_host: Option<String>,
    pub epoch_2_0: Option<u64>,
    pub epoch_2_05: Option<u64>,
    pub epoch_2_1: Option<u64>,
    pub epoch_2_2: Option<u64>,
    pub epoch_2_3: Option<u64>,
    pub epoch_2_4: Option<u64>,
    pub epoch_2_5: Option<u64>,
    pub epoch_3_0: Option<u64>,
    pub epoch_3_1: Option<u64>,
    pub epoch_3_2: Option<u64>,
    pub epoch_3_3: Option<u64>,
    pub epoch_3_4: Option<u64>,
    pub epoch_4_0: Option<u64>,
    pub epoch_4_1: Option<u64>,
    pub use_docker_gateway_routing: Option<bool>,
    pub docker_platform: Option<String>,
}

#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq)]
#[serde(from = "StacksNodeEventObserverFile")]
pub struct StacksNodeEventObserver {
    pub endpoint: String,
    pub events_keys: Vec<String>,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum StacksNodeEventObserverFile {
    Endpoint(String),
    Config {
        endpoint: String,
        // same default as the bare-endpoint form, so `{ endpoint = "…" }` means the same thing
        #[serde(default = "all_events_keys")]
        events_keys: Vec<String>,
    },
}

fn all_events_keys() -> Vec<String> {
    vec!["*".into()]
}

impl From<StacksNodeEventObserverFile> for StacksNodeEventObserver {
    fn from(observer: StacksNodeEventObserverFile) -> Self {
        match observer {
            StacksNodeEventObserverFile::Endpoint(endpoint) => Self {
                endpoint,
                events_keys: all_events_keys(),
            },
            StacksNodeEventObserverFile::Config {
                endpoint,
                events_keys,
            } => Self {
                endpoint,
                events_keys,
            },
        }
    }
}

#[derive(Serialize, Deserialize, Debug, Clone)]
pub struct ExecuteScript {
    pub script: String,
    pub allow_wallets: bool,
    pub allow_write: bool,
}

#[derive(Debug, Clone)]
pub struct NetworkManifest {
    pub network: NetworkConfig,
    pub accounts: BTreeMap<String, AccountConfig>,
    pub devnet: Option<DevnetConfig>,
}

#[derive(Debug, Clone)]
pub struct NetworkConfig {
    pub stacks_node_rpc_address: Option<String>,
    pub bitcoin_node_rpc_address: Option<String>,
    pub deployment_fee_rate: u64,
    pub sats_per_bytes: u64,
}

#[derive(Debug, Clone)]
pub struct DevnetConfig {
    pub name: String,
    pub network_id: Option<u16>,
    pub orchestrator_ingestion_port: u16,
    pub orchestrator_control_port: u16,
    pub bitcoin_node_p2p_port: u16,
    pub bitcoin_node_rpc_port: u16,
    pub bitcoin_node_username: String,
    pub bitcoin_node_password: String,
    pub stacks_node_p2p_port: u16,
    pub stacks_node_rpc_port: u16,
    pub stacks_node_wait_time_for_microblocks: u32,
    pub stacks_node_first_attempt_time_ms: u32,
    pub stacks_node_events_observers: Vec<StacksNodeEventObserver>,
    pub stacks_node_env_vars: Vec<String>,
    pub stacks_node_next_initiative_delay: u16,
    pub stacks_api_port: u16,
    pub stacks_api_events_port: u16,
    pub stacks_api_env_vars: Vec<String>,
    pub stacks_signers_keys: Vec<StacksPrivateKey>,
    pub stacks_signers_env_vars: Vec<String>,
    pub stacks_explorer_port: u16,
    pub stacks_explorer_env_vars: Vec<String>,
    pub bitcoin_explorer_port: u16,
    pub bitcoin_controller_block_time: u32,
    pub bitcoin_controller_automining_disabled: bool,
    pub miner_stx_address: String,
    pub miner_secret_key_hex: String,
    pub miner_btc_address: String,
    pub miner_mnemonic: String,
    pub miner_derivation_path: String,
    pub miner_coinbase_recipient: String,
    pub miner_wallet_name: String,
    pub faucet_stx_address: String,
    pub faucet_secret_key_hex: String,
    pub faucet_btc_address: String,
    pub faucet_mnemonic: String,
    pub faucet_derivation_path: String,
    pub stacker_mnemonic: String,
    pub stacker_derivation_path: String,
    pub pre_nakamoto_mock_signing: bool,
    pub working_dir: String,
    pub postgres_port: u16,
    pub postgres_username: String,
    pub postgres_password: String,
    pub stacks_api_postgres_database: String,
    pub pox_stacking_orders: Vec<PoxStackingOrder>,
    pub execute_script: Vec<ExecuteScript>,
    pub bitcoin_node_image_url: String,
    pub stacks_node_image_url: String,
    pub stacks_signer_image_url: String,
    pub stacks_api_image_url: String,
    pub stacks_explorer_image_url: String,
    pub postgres_image_url: String,
    pub bitcoin_explorer_image_url: String,
    pub disable_bitcoin_explorer: bool,
    pub disable_stacks_explorer: bool,
    pub disable_stacks_api: bool,
    pub disable_postgres: bool,
    pub bind_containers_volumes: bool,
    pub docker_host: Option<String>,
    pub components_host: String,
    pub epoch_2_0: u64,
    pub epoch_2_05: u64,
    pub epoch_2_1: u64,
    pub epoch_2_2: u64,
    pub epoch_2_3: u64,
    pub epoch_2_4: u64,
    pub epoch_2_5: u64,
    pub epoch_3_0: u64,
    pub epoch_3_1: u64,
    pub epoch_3_2: u64,
    pub epoch_3_3: u64,
    pub epoch_3_4: u64,
    pub epoch_4_0: Option<u64>,
    pub epoch_4_1: Option<u64>,
    pub use_docker_gateway_routing: bool,
    pub docker_platform: Option<String>,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
pub struct PoxStackingOrder {
    pub start_at_cycle: u32,
    pub duration: u32,
    pub wallet: String,
    pub slots: u64,
    pub btc_address: String,
    pub auto_extend: Option<bool>,
}

#[derive(Debug, Clone)]
pub struct AccountConfig {
    pub label: String,
    pub mnemonic: String,
    pub derivation: String,
    pub balance: u64,
    pub sbtc_balance: u64,
    pub stx_address: String,
    pub btc_address: String,
    pub is_mainnet: bool,
}

/// Reports where a settings file failed to parse without quoting it: toml's
/// own rendering prints the offending line, which can hold a mnemonic.
fn parse_error_without_source(error: &toml::de::Error, content: &[u8], location: &Path) -> String {
    let position = error
        .span()
        .map(|span| {
            let before = &content[..span.start.min(content.len())];
            let line = before.iter().filter(|byte| **byte == b'\n').count() + 1;
            let line_start = before
                .iter()
                .rposition(|byte| *byte == b'\n')
                .map_or(0, |newline| newline + 1);
            let column = String::from_utf8_lossy(&before[line_start..])
                .chars()
                .count()
                + 1;
            format!(" at line {line} column {column}")
        })
        .unwrap_or_default();
    format!(
        "unable to parse {}: {}{position}",
        location.display(),
        error.message()
    )
}

/// The encrypted mnemonic of an account, if it has one. The strongest key
/// present wins.
fn encrypted_mnemonic(
    account_settings: &toml::value::Table,
) -> Option<(&str, MnemonicEncryptionStrength)> {
    MnemonicEncryptionStrength::strongest_first()
        .find_map(|strength| {
            let cipher = account_settings.get(strength.manifest_key())?.as_str()?;
            Some((cipher, strength))
        })
        .filter(|(cipher, _)| !cipher.is_empty())
}

/// The accounts of a settings file, whatever else the file holds.
#[derive(Deserialize)]
struct AccountsFile {
    #[serde(default)]
    accounts: toml::value::Table,
}

impl AccountsFile {
    fn addresses(&self, network: &StacksNetwork) -> BTreeMap<String, StandardPrincipalData> {
        let networks = network.get_networks();
        self.accounts
            .iter()
            .filter_map(|(name, account_settings)| {
                let account_settings = account_settings.as_table()?;
                if encrypted_mnemonic(account_settings).is_some() {
                    return None;
                }
                let mnemonic =
                    mnemonic_from_phrase(account_settings.get("mnemonic")?.as_str()?).ok()?;
                let derivation = account_settings
                    .get("derivation")
                    .and_then(Value::as_str)
                    .unwrap_or(DEFAULT_DERIVATION_PATH);
                // `compute_addresses` panics on a path it cannot derive.
                get_bip32_keys_from_mnemonic(&mnemonic, derivation).ok()?;
                let (stx_address, _, _) = compute_addresses(&mnemonic, derivation, &networks);
                let address = PrincipalData::parse_standard_principal(&stx_address).ok()?;
                Some((name.clone(), address))
            })
            .collect()
    }
}

impl NetworkManifest {
    /// The address of each account in the settings file of `network`.
    ///
    /// Unlike [`Self::from_project_root`], this never prompts for a password:
    /// an account whose mnemonic is encrypted, missing or invalid is left out,
    /// and a missing file has no accounts.
    pub async fn account_addresses(
        project_root: &Path,
        network: &StacksNetwork,
        file_accessor: Option<&dyn FileAccessor>,
    ) -> Result<BTreeMap<String, StandardPrincipalData>, String> {
        let location = paths::get_network_manifest_path(project_root, network);
        let content = match file_accessor {
            None => {
                if !location.exists() {
                    return Ok(BTreeMap::new());
                }
                paths::read_content(&location)?
            }
            Some(file_accessor) => {
                let path = location.to_string_lossy().into_owned();
                if !file_accessor.file_exists(path.clone()).await? {
                    return Ok(BTreeMap::new());
                }
                file_accessor.read_file(path).await?.into_bytes()
            }
        };
        let file: AccountsFile = toml::from_slice(&content)
            .map_err(|e| parse_error_without_source(&e, &content, &location))?;
        Ok(file.addresses(network))
    }

    pub fn from_project_root(
        project_root: &Path,
        networks: &(BitcoinNetwork, StacksNetwork),
        use_mainnet_wallets: bool,
        cache_location: Option<&Path>,
    ) -> Result<NetworkManifest, String> {
        let location = paths::get_network_manifest_path(project_root, &networks.1);
        let network_manifest_file_content = paths::read_content(&location)?;
        let mut network_manifest_file: NetworkManifestFile =
            toml::from_slice(&network_manifest_file_content).map_err(|e| {
                parse_error_without_source(&e, &network_manifest_file_content, &location)
            })?;
        NetworkManifest::from_network_manifest_file(
            &mut network_manifest_file,
            networks,
            use_mainnet_wallets,
            cache_location,
        )
    }

    pub async fn from_project_root_using_file_accessor(
        project_root: &Path,
        networks: &(BitcoinNetwork, StacksNetwork),
        use_mainnet_wallets: bool,
        file_accessor: &dyn FileAccessor,
    ) -> Result<NetworkManifest, String> {
        let location = project_root.join("settings/Devnet.toml");
        let content = file_accessor
            .read_file(location.to_string_lossy().into_owned())
            .await?;

        let mut network_manifest_file: NetworkManifestFile =
            toml::from_slice(content.as_bytes())
                .map_err(|e| parse_error_without_source(&e, content.as_bytes(), &location))?;
        NetworkManifest::from_network_manifest_file(
            &mut network_manifest_file,
            networks,
            use_mainnet_wallets,
            None,
        )
    }

    pub fn from_network_manifest_file(
        network_manifest_file: &mut NetworkManifestFile,
        networks: &(BitcoinNetwork, StacksNetwork),
        use_mainnet_wallets: bool,
        cache_location: Option<&Path>,
    ) -> Result<NetworkManifest, String> {
        let stacks_node_rpc_address = match (
            &network_manifest_file.network.node_rpc_address,
            &network_manifest_file.network.stacks_node_rpc_address,
        ) {
            (Some(_), Some(url)) | (None, Some(url)) | (Some(url), None) => Some(url.clone()),
            _ => None,
        };
        let network = NetworkConfig {
            stacks_node_rpc_address,
            bitcoin_node_rpc_address: network_manifest_file
                .network
                .bitcoin_node_rpc_address
                .clone(),
            deployment_fee_rate: network_manifest_file
                .network
                .deployment_fee_rate
                .unwrap_or(10),
            sats_per_bytes: network_manifest_file.network.sats_per_bytes.unwrap_or(10),
        };

        let mut accounts = BTreeMap::new();
        let is_mainnet = matches!(networks.1, StacksNetwork::Mainnet);

        if let Some(Value::Table(entries)) = &network_manifest_file.accounts {
            for (account_name, account_settings) in entries.iter() {
                if let Value::Table(account_settings) = account_settings {
                    let balance = match account_settings.get("balance") {
                        Some(Value::Integer(balance)) => *balance as u64,
                        _ => 0,
                    };
                    let sbtc_balance = match account_settings.get("sbtc_balance") {
                        Some(Value::Integer(balance)) => *balance as u64,
                        _ => 1_000_000_000, // mint 10 sBTC by default
                    };

                    let mut mnemonic = match account_settings.get("mnemonic") {
                        Some(Value::String(phrase)) => match mnemonic_from_phrase(phrase) {
                            Ok(result) => result,
                            Err(e) => {
                                return Err(format!(
                                        "mnemonic (located in ./settings/{:?}.toml) for deploying address is invalid: {}",
                                        networks.1 , e
                                    ));
                            }
                        },
                        _ => random_mnemonic()?,
                    };

                    if let Some((cipher, strength)) = encrypted_mnemonic(account_settings) {
                        let password = prompt_password(format!(
                            "Enter password to decrypt mnemonic for account {account_name}: "
                        ))
                        .unwrap();
                        mnemonic = decrypt_mnemonic_phrase(cipher, &password, strength).unwrap();
                    }

                    let derivation = match account_settings.get("derivation") {
                        Some(Value::String(derivation)) => derivation.to_string(),
                        _ => DEFAULT_DERIVATION_PATH.to_string(),
                    };

                    let addresses_network = if use_mainnet_wallets {
                        (networks.0.clone(), StacksNetwork::Mainnet)
                    } else {
                        networks.clone()
                    };
                    let (stx_address, btc_address, _) =
                        compute_addresses(&mnemonic, &derivation, &addresses_network);

                    accounts.insert(
                        account_name.to_string(),
                        AccountConfig {
                            label: account_name.to_string(),
                            mnemonic,
                            derivation,
                            balance,
                            sbtc_balance,
                            stx_address,
                            btc_address,
                            is_mainnet,
                        },
                    );
                }
            }
        };

        let devnet = if matches!(networks.1, StacksNetwork::Devnet) {
            let mut devnet_config = network_manifest_file.devnet.take().unwrap_or_default();

            let now = clarity::util::get_epoch_time_secs();
            let devnet_dir = if let Some(network_id) = devnet_config.network_id {
                format!("stacks-devnet-{now}-{network_id}/")
            } else {
                format!("stacks-devnet-{now}/")
            };
            let default_working_dir = match cache_location {
                Some(cache_location) => cache_location
                    .join(&devnet_dir)
                    .to_string_lossy()
                    .to_string(),
                None => {
                    let mut dir = std::env::temp_dir();
                    dir.push(devnet_dir);
                    dir.display().to_string()
                }
            };

            let miner_mnemonic = devnet_config
                .miner_mnemonic
                .take()
                .unwrap_or_else(|| DEFAULT_STACKS_MINER_MNEMONIC.to_string());
            let miner_derivation_path = devnet_config
                .miner_derivation_path
                .take()
                .unwrap_or_else(|| DEFAULT_DERIVATION_PATH.to_string());
            let (miner_stx_address, miner_btc_address, miner_secret_key_hex) =
                compute_addresses(&miner_mnemonic, &miner_derivation_path, networks);

            let faucet_mnemonic = devnet_config
                .faucet_mnemonic
                .take()
                .unwrap_or_else(|| DEFAULT_FAUCET_MNEMONIC.to_string());
            let faucet_derivation_path = devnet_config
                .faucet_derivation_path
                .take()
                .unwrap_or_else(|| DEFAULT_DERIVATION_PATH.to_string());
            let (faucet_stx_address, faucet_btc_address, faucet_secret_key_hex) =
                compute_addresses(&faucet_mnemonic, &faucet_derivation_path, networks);

            let stacks_node_events_observers = devnet_config
                .stacks_node_events_observers
                .take()
                .unwrap_or_default();

            // validate that epoch 3.0 is started in a reward phase
            let epoch_3_0 = devnet_config.epoch_3_0.unwrap_or(DEFAULT_EPOCH_3_0);
            if !is_in_reward_phase(
                DEFAULT_FIRST_BURN_HEADER_HEIGHT,
                DEFAULT_POX_REWARD_LENGTH,
                DEFAULT_POX_PREPARE_LENGTH,
                epoch_3_0,
            ) {
                return Err(format!(
                    "Epoch 3.0 must start *during* a reward phase, not a prepare phase. Epoch 3.0 start set to: {epoch_3_0}. Reward Cycle Length: {DEFAULT_POX_REWARD_LENGTH}. Prepare Phase Length: {DEFAULT_POX_PREPARE_LENGTH}"
                ));
            }

            let miner_wallet_name = devnet_config
                .miner_wallet_name
                .take()
                .filter(|name| !name.trim().is_empty())
                .unwrap_or_else(|| DEFAULT_MINER_WALLET_NAME.to_string());
            // The name goes unescaped into the stacks-node config and wallet RPC URLs.
            if !miner_wallet_name
                .chars()
                .all(|c| c.is_ascii_alphanumeric() || matches!(c, '_' | '-'))
            {
                return Err(format!(
                    "Invalid miner_wallet_name \"{miner_wallet_name}\": use only letters, digits, '_' and '-'"
                ));
            }

            let miner_coinbase_recipient = devnet_config
                .miner_coinbase_recipient
                .take()
                .unwrap_or_else(|| miner_stx_address.clone());
            // stacks-node refuses to start with a recipient it can't pay.
            let unpayable = match PrincipalData::parse(&miner_coinbase_recipient) {
                Ok(principal) if principal.has_overlong_contract_name() => Some(format!(
                    "the contract name is longer than {CONTRACT_MAX_NAME_LENGTH} bytes"
                )),
                Ok(_) => None,
                Err(_) => Some("not a valid address or contract identifier".into()),
            };
            if let Some(reason) = unpayable {
                return Err(format!(
                    "Invalid miner_coinbase_recipient \"{miner_coinbase_recipient}\": {reason}"
                ));
            }

            let stacker_mnemonic = devnet_config
                .stacker_mnemonic
                .take()
                .unwrap_or_else(|| DEFAULT_STACKER_MNEMONIC.to_string());
            let stacker_derivation_path = devnet_config
                .stacker_derivation_path
                .take()
                .unwrap_or_else(|| DEFAULT_DERIVATION_PATH.to_string());
            let (stx_address, btc_address, _) =
                compute_addresses(&stacker_mnemonic, &stacker_derivation_path, networks);

            accounts.insert(
                "stacker".to_string(),
                AccountConfig {
                    label: "stacker".to_string(),
                    mnemonic: stacker_mnemonic.clone(),
                    derivation: stacker_derivation_path.clone(),
                    balance: 100_000_000_000_000,
                    sbtc_balance: 1_000_000_000,
                    stx_address,
                    btc_address,
                    is_mainnet: false,
                },
            );

            let mut stacking_orders = vec![];
            let mut add_default_stacking_order = true;
            // for stacking orders, we validate that wallet names match one of the provided accounts
            if let Some(mut val) = devnet_config.pox_stacking_orders {
                for (i, stacking_order) in val.iter().enumerate() {
                    let wallet_name = &stacking_order.wallet;

                    // if the project already set a stacking order for the stacker, do not override it
                    if wallet_name == "stacker" {
                        add_default_stacking_order = false;
                    }

                    let wallet_is_in_accounts = accounts
                        .iter()
                        .any(|(account_name, _)| wallet_name == account_name);
                    if !wallet_is_in_accounts {
                        return Err(format!("Account data was not provided for the wallet ({}) listed in stacking order {}.", wallet_name, i + 1));
                    };
                }

                stacking_orders.append(&mut val);
            }

            // to ensure that the network stacks enough STXs to reach epoch 3.0
            // add a default stacking order for deployer wallet in cycle 1
            if add_default_stacking_order {
                if let Some((_, account_config)) = accounts
                    .iter()
                    .find(|(account_name, _)| *account_name == "stacker")
                {
                    stacking_orders.push(PoxStackingOrder {
                        auto_extend: Some(true),
                        duration: 10,
                        start_at_cycle: 1,
                        wallet: "stacker".into(),
                        slots: 10,
                        btc_address: account_config.btc_address.clone(),
                    })
                }
            }

            let config = DevnetConfig {
                name: devnet_config.name.take().unwrap_or_else(|| "devnet".into()),
                network_id: devnet_config.network_id,
                orchestrator_ingestion_port: devnet_config.orchestrator_port.unwrap_or(20445),
                orchestrator_control_port: devnet_config.orchestrator_control_port.unwrap_or(20446),
                bitcoin_node_p2p_port: devnet_config.bitcoin_node_p2p_port.unwrap_or(18444),
                bitcoin_node_rpc_port: devnet_config.bitcoin_node_rpc_port.unwrap_or(18443),
                bitcoin_node_username: devnet_config
                    .bitcoin_node_username
                    .take()
                    .unwrap_or_else(|| "devnet".to_string()),
                bitcoin_node_password: devnet_config
                    .bitcoin_node_password
                    .take()
                    .unwrap_or_else(|| "devnet".to_string()),
                bitcoin_controller_block_time: devnet_config
                    .bitcoin_controller_block_time
                    .unwrap_or(60_000),
                bitcoin_controller_automining_disabled: devnet_config
                    .bitcoin_controller_automining_disabled
                    .unwrap_or(false),
                stacks_node_p2p_port: devnet_config.stacks_node_p2p_port.unwrap_or(20444),
                stacks_node_rpc_port: devnet_config.stacks_node_rpc_port.unwrap_or(20443),
                stacks_node_events_observers,
                stacks_node_wait_time_for_microblocks: devnet_config
                    .stacks_node_wait_time_for_microblocks
                    .unwrap_or(50),
                stacks_node_first_attempt_time_ms: devnet_config
                    .stacks_node_first_attempt_time_ms
                    .unwrap_or(500),
                stacks_node_next_initiative_delay: devnet_config
                    .stacks_node_next_initiative_delay
                    .unwrap_or(3000),
                stacks_api_port: devnet_config.stacks_api_port.unwrap_or(3999),
                stacks_api_events_port: devnet_config.stacks_api_events_port.unwrap_or(3700),
                stacks_explorer_port: devnet_config.stacks_explorer_port.unwrap_or(8000),
                bitcoin_explorer_port: devnet_config.bitcoin_explorer_port.unwrap_or(8001),
                miner_btc_address,
                miner_stx_address,
                miner_mnemonic,
                miner_secret_key_hex,
                miner_derivation_path,
                miner_coinbase_recipient,
                miner_wallet_name,
                pre_nakamoto_mock_signing: devnet_config
                    .pre_nakamoto_mock_signing
                    .unwrap_or_default(),
                faucet_btc_address,
                faucet_stx_address,
                faucet_mnemonic,
                faucet_secret_key_hex,
                faucet_derivation_path,
                stacker_mnemonic,
                stacker_derivation_path,
                working_dir: devnet_config
                    .working_dir
                    .take()
                    .unwrap_or(default_working_dir),
                postgres_port: devnet_config.postgres_port.unwrap_or(5432),
                postgres_username: devnet_config
                    .postgres_username
                    .take()
                    .unwrap_or_else(|| "postgres".to_string()),
                postgres_password: devnet_config
                    .postgres_password
                    .take()
                    .unwrap_or_else(|| "postgres".to_string()),
                stacks_api_postgres_database: devnet_config
                    .stacks_api_postgres_database
                    .take()
                    .unwrap_or_else(|| "stacks_api".to_string()),
                execute_script: devnet_config.execute_script.take().unwrap_or_default(),
                bitcoin_node_image_url: devnet_config
                    .bitcoin_node_image_url
                    .take()
                    .unwrap_or_else(|| DEFAULT_BITCOIN_NODE_IMAGE.to_string()),
                stacks_node_image_url: devnet_config
                    .stacks_node_image_url
                    .take()
                    .unwrap_or_else(|| DEFAULT_STACKS_NODE_IMAGE.to_string()),
                stacks_signer_image_url: devnet_config
                    .stacks_signer_image_url
                    .take()
                    .unwrap_or_else(|| DEFAULT_STACKS_SIGNER_IMAGE.to_string()),
                stacks_api_image_url: devnet_config
                    .stacks_api_image_url
                    .take()
                    .unwrap_or_else(|| DEFAULT_STACKS_API_IMAGE.to_string()),
                postgres_image_url: devnet_config
                    .postgres_image_url
                    .take()
                    .unwrap_or_else(|| DEFAULT_POSTGRES_IMAGE.to_string()),
                stacks_explorer_image_url: devnet_config
                    .stacks_explorer_image_url
                    .take()
                    .unwrap_or_else(|| DEFAULT_STACKS_EXPLORER_IMAGE.to_string()),
                bitcoin_explorer_image_url: devnet_config
                    .bitcoin_explorer_image_url
                    .take()
                    .unwrap_or_else(|| DEFAULT_BITCOIN_EXPLORER_IMAGE.to_string()),
                pox_stacking_orders: stacking_orders,
                disable_bitcoin_explorer: devnet_config.disable_bitcoin_explorer.unwrap_or(false),
                disable_stacks_api: devnet_config.disable_stacks_api.unwrap_or(false),
                disable_postgres: devnet_config.disable_postgres.unwrap_or(false),
                disable_stacks_explorer: devnet_config.disable_stacks_explorer.unwrap_or(false),
                bind_containers_volumes: devnet_config.bind_containers_volumes.unwrap_or(true),
                docker_host: devnet_config.docker_host.map(normalize_docker_host),
                components_host: devnet_config
                    .components_host
                    .unwrap_or_else(|| "127.0.0.1".into()),
                epoch_2_0: devnet_config.epoch_2_0.unwrap_or(DEFAULT_EPOCH_2_0),
                epoch_2_05: devnet_config.epoch_2_05.unwrap_or(DEFAULT_EPOCH_2_05),
                epoch_2_1: devnet_config.epoch_2_1.unwrap_or(DEFAULT_EPOCH_2_1),
                epoch_2_2: devnet_config.epoch_2_2.unwrap_or(DEFAULT_EPOCH_2_2),
                epoch_2_3: devnet_config.epoch_2_3.unwrap_or(DEFAULT_EPOCH_2_3),
                epoch_2_4: devnet_config.epoch_2_4.unwrap_or(DEFAULT_EPOCH_2_4),
                epoch_2_5: devnet_config.epoch_2_5.unwrap_or(DEFAULT_EPOCH_2_5),
                epoch_3_0: devnet_config.epoch_3_0.unwrap_or(DEFAULT_EPOCH_3_0),
                epoch_3_1: devnet_config.epoch_3_1.unwrap_or(DEFAULT_EPOCH_3_1),
                epoch_3_2: devnet_config.epoch_3_2.unwrap_or(DEFAULT_EPOCH_3_2),
                epoch_3_3: devnet_config.epoch_3_3.unwrap_or(DEFAULT_EPOCH_3_3),
                epoch_3_4: devnet_config.epoch_3_4.unwrap_or(DEFAULT_EPOCH_3_4),
                epoch_4_0: Some(devnet_config.epoch_4_0.unwrap_or(DEFAULT_EPOCH_4_0)),
                epoch_4_1: Some(devnet_config.epoch_4_1.unwrap_or(DEFAULT_EPOCH_4_1)),
                stacks_node_env_vars: devnet_config
                    .stacks_node_env_vars
                    .take()
                    .unwrap_or_default(),
                stacks_signers_keys: devnet_config
                    .stacks_signers_keys
                    .take()
                    .map(|keys| {
                        keys.into_iter()
                            .map(|key| StacksPrivateKey::from_hex(&key).unwrap())
                            .collect::<Vec<clarity::util::secp256k1::Secp256k1PrivateKey>>()
                    })
                    .unwrap_or_else(|| DEFAULT_PRIVATE_KEYS.to_vec()),
                stacks_signers_env_vars: devnet_config
                    .stacks_signers_env_vars
                    .take()
                    .unwrap_or_default(),
                stacks_api_env_vars: devnet_config.stacks_api_env_vars.take().unwrap_or_default(),
                stacks_explorer_env_vars: devnet_config
                    .stacks_explorer_env_vars
                    .take()
                    .unwrap_or_default(),
                use_docker_gateway_routing: devnet_config
                    .use_docker_gateway_routing
                    .unwrap_or(false),
                docker_platform: devnet_config.docker_platform,
            };
            Some(config)
        } else {
            None
        };
        let config = NetworkManifest {
            network,
            accounts,
            devnet,
        };

        Ok(config)
    }
}

impl Default for DevnetConfig {
    fn default() -> Self {
        // Compute default addresses using the default mnemonics
        let networks = (BitcoinNetwork::Regtest, StacksNetwork::Devnet);

        let (miner_stx_address, miner_btc_address, miner_secret_key_hex) = compute_addresses(
            DEFAULT_STACKS_MINER_MNEMONIC,
            DEFAULT_DERIVATION_PATH,
            &networks,
        );

        let (faucet_stx_address, faucet_btc_address, faucet_secret_key_hex) =
            compute_addresses(DEFAULT_FAUCET_MNEMONIC, DEFAULT_DERIVATION_PATH, &networks);

        Self {
            name: "devnet".to_string(),
            network_id: None,
            orchestrator_ingestion_port: 20445,
            orchestrator_control_port: 20446,
            bitcoin_node_p2p_port: 18444,
            bitcoin_node_rpc_port: 18443,
            bitcoin_node_username: "devnet".to_string(),
            bitcoin_node_password: "devnet".to_string(),
            stacks_node_p2p_port: 20444,
            stacks_node_rpc_port: 20443,
            stacks_node_wait_time_for_microblocks: 50,
            stacks_node_first_attempt_time_ms: 500,
            stacks_node_events_observers: vec![],
            stacks_node_env_vars: vec![],
            stacks_node_next_initiative_delay: 3000,
            stacks_api_port: 3999,
            stacks_api_events_port: 3700,
            stacks_api_env_vars: vec![],
            stacks_signers_keys: DEFAULT_PRIVATE_KEYS.to_vec(),
            stacks_signers_env_vars: vec![],
            stacks_explorer_port: 8000,
            stacks_explorer_env_vars: vec![],
            bitcoin_explorer_port: 8001,
            bitcoin_controller_block_time: 60_000,
            bitcoin_controller_automining_disabled: false,
            miner_stx_address: miner_stx_address.clone(),
            miner_secret_key_hex,
            miner_btc_address,
            miner_mnemonic: DEFAULT_STACKS_MINER_MNEMONIC.to_string(),
            miner_derivation_path: DEFAULT_DERIVATION_PATH.to_string(),
            miner_coinbase_recipient: miner_stx_address,
            miner_wallet_name: DEFAULT_MINER_WALLET_NAME.to_string(),
            faucet_stx_address,
            faucet_secret_key_hex,
            faucet_btc_address,
            faucet_mnemonic: DEFAULT_FAUCET_MNEMONIC.to_string(),
            faucet_derivation_path: DEFAULT_DERIVATION_PATH.to_string(),
            stacker_mnemonic: DEFAULT_STACKER_MNEMONIC.to_string(),
            stacker_derivation_path: DEFAULT_DERIVATION_PATH.to_string(),
            pre_nakamoto_mock_signing: false,
            working_dir: "/tmp".to_string(),
            postgres_port: 5432,
            postgres_username: "postgres".to_string(),
            postgres_password: "postgres".to_string(),
            stacks_api_postgres_database: "stacks_api".to_string(),
            pox_stacking_orders: get_default_stacking_orders(),
            execute_script: vec![],
            bitcoin_node_image_url: DEFAULT_BITCOIN_NODE_IMAGE.to_string(),
            stacks_node_image_url: DEFAULT_STACKS_NODE_IMAGE.to_string(),
            stacks_signer_image_url: DEFAULT_STACKS_SIGNER_IMAGE.to_string(),
            stacks_api_image_url: DEFAULT_STACKS_API_IMAGE.to_string(),
            stacks_explorer_image_url: DEFAULT_STACKS_EXPLORER_IMAGE.to_string(),
            postgres_image_url: DEFAULT_POSTGRES_IMAGE.to_string(),
            bitcoin_explorer_image_url: DEFAULT_BITCOIN_EXPLORER_IMAGE.to_string(),
            disable_bitcoin_explorer: false,
            disable_stacks_explorer: false,
            disable_stacks_api: false,
            disable_postgres: false,
            bind_containers_volumes: true,
            docker_host: None,
            components_host: "127.0.0.1".to_string(),
            epoch_2_0: DEFAULT_EPOCH_2_0,
            epoch_2_05: DEFAULT_EPOCH_2_05,
            epoch_2_1: DEFAULT_EPOCH_2_1,
            epoch_2_2: DEFAULT_EPOCH_2_2,
            epoch_2_3: DEFAULT_EPOCH_2_3,
            epoch_2_4: DEFAULT_EPOCH_2_4,
            epoch_2_5: DEFAULT_EPOCH_2_5,
            epoch_3_0: DEFAULT_EPOCH_3_0,
            epoch_3_1: DEFAULT_EPOCH_3_1,
            epoch_3_2: DEFAULT_EPOCH_3_2,
            epoch_3_3: DEFAULT_EPOCH_3_3,
            epoch_3_4: DEFAULT_EPOCH_3_4,
            epoch_4_0: Some(DEFAULT_EPOCH_4_0),
            epoch_4_1: Some(DEFAULT_EPOCH_4_1),
            use_docker_gateway_routing: false,
            docker_platform: None,
        }
    }
}

pub fn get_default_stacking_orders() -> Vec<PoxStackingOrder> {
    let accounts = [
        ("stacker", "n3r661yy817HN3BZvec67XM1smryNTaizX", 10),
        ("wallet_1", "mr1iPkD9N3RJZZxXRk7xF9d36gffa6exNC", 2),
        ("wallet_2", "muYdXKmX9bByAueDe6KFfHd5Ff1gdN9ErG", 2),
        ("wallet_3", "mvZtbibDAAA3WLpY7zXXFqRa3T4XSknBX7", 2),
    ];
    let mut stacking_orders = vec![];
    for (name, btc_address, slots) in accounts {
        stacking_orders.push(PoxStackingOrder {
            auto_extend: Some(true),
            duration: 10,
            start_at_cycle: 1,
            wallet: name.into(),
            slots,
            btc_address: btc_address.to_owned(),
        })
    }
    stacking_orders
}

pub fn compute_addresses(
    mnemonic: &str,
    derivation_path: &str,
    networks: &(BitcoinNetwork, StacksNetwork),
) -> (String, String, String) {
    let DerivedKeys {
        secret_key,
        public_key,
    } = get_bip32_keys_from_mnemonic(mnemonic, derivation_path).unwrap();

    // Stacks expects a 33-byte secret key: the 32 bytes and a compression flag
    let miner_secret_key_hex = format!("{}01", bytes_to_hex(&secret_key));

    let pub_key = Secp256k1PublicKey::from_slice(&public_key).unwrap();
    let version = if matches!(networks.1, StacksNetwork::Mainnet) {
        stacks_common::address::C32_ADDRESS_VERSION_MAINNET_SINGLESIG
    } else {
        stacks_common::address::C32_ADDRESS_VERSION_TESTNET_SINGLESIG
    };

    let stx_address = StacksAddress::from_public_keys(
        version,
        &stacks_common::address::AddressHashMode::SerializeP2PKH,
        1,
        &vec![pub_key],
    )
    .unwrap();

    let btc_address = compute_btc_address(&public_key, &networks.0);

    (stx_address.to_string(), btc_address, miner_secret_key_hex)
}

#[cfg(not(target_arch = "wasm32"))]
fn compute_btc_address(public_key: &[u8], network: &BitcoinNetwork) -> String {
    let public_key =
        bitcoin::PublicKey::from_slice(public_key).expect("Unable to recreate public key");
    let btc_address = bitcoin::Address::p2pkh(
        public_key,
        match network {
            BitcoinNetwork::Signet => bitcoin::Network::Signet,
            BitcoinNetwork::Regtest => bitcoin::Network::Regtest,
            BitcoinNetwork::Testnet => bitcoin::Network::Testnet,
            BitcoinNetwork::Mainnet => bitcoin::Network::Bitcoin,
        },
    );
    btc_address.to_string()
}

// This logic was taken from stacks-core:
// https://github.com/stacks-network/stacks-core/blob/524b0e1ae9ad3c8d2d2ac37e72be4aee2c045ef8/src/burnchains/mod.rs#L513C30-L530
pub fn is_in_reward_phase(
    first_block_height: u64,
    reward_cycle_length: u64,
    prepare_length: u64,
    block_height: u64,
) -> bool {
    if block_height <= first_block_height {
        // not a reward cycle start if we're the first block after genesis.
        false
    } else {
        let effective_height = block_height - first_block_height;
        let reward_index = effective_height % reward_cycle_length;

        // NOTE: first block in reward cycle is mod 1, so mod 0 is the last block in the
        // prepare phase.
        !(reward_index == 0 || reward_index > (reward_cycle_length - prepare_length))
    }
}

#[cfg(target_arch = "wasm32")]
fn compute_btc_address(_public_key: &[u8], _network: &BitcoinNetwork) -> String {
    "__not_implemented__".to_string()
}

#[cfg(not(target_arch = "wasm32"))]
use rpassword::prompt_password;

/// There is no terminal to prompt on
#[cfg(target_arch = "wasm32")]
fn prompt_password(_prompt: String) -> std::io::Result<String> {
    Err(std::io::ErrorKind::Unsupported.into())
}

#[cfg(test)]
mod tests {
    use clarinet_defaults::DEFAULT_EPOCH;
    use indoc::formatdoc;

    use super::{DevnetConfigFile, DEFAULT_EPOCH_4_1, DEFAULT_MINER_WALLET_NAME};
    use crate::{
        DevnetConfig, NetworkManifest, NetworkManifestFile, StacksNetwork, StacksNodeEventObserver,
        DEFAULT_BITCOIN_NODE_IMAGE, DEFAULT_STACKS_NODE_IMAGE, DEFAULT_STACKS_SIGNER_IMAGE,
    };

    fn try_parse_devnet_settings(settings: &str) -> Result<DevnetConfig, String> {
        let mut file: NetworkManifestFile = toml::from_str(settings).unwrap();
        let networks = StacksNetwork::Devnet.get_networks();
        NetworkManifest::from_network_manifest_file(&mut file, &networks, false, None)
            .map(|manifest| manifest.devnet.unwrap())
    }

    fn parse_devnet_settings(settings: &str) -> DevnetConfig {
        try_parse_devnet_settings(settings).unwrap()
    }

    #[test]
    fn default_epochs_are_network_specific_and_offline_is_stable() {
        use clarinet_defaults::{MAINNET_DEFAULT_EPOCH, TESTNET_DEFAULT_EPOCH};
        use clarity::types::StacksEpochId;
        use clarity::vm::ClarityVersion;

        assert_eq!(
            StacksNetwork::Mainnet.default_epoch(),
            MAINNET_DEFAULT_EPOCH
        );
        assert_eq!(
            StacksNetwork::Testnet.default_epoch(),
            TESTNET_DEFAULT_EPOCH
        );
        for network in [StacksNetwork::Simnet, StacksNetwork::Devnet] {
            assert_eq!(network.default_epoch(), DEFAULT_EPOCH);
        }
        assert_eq!(DEFAULT_EPOCH, StacksEpochId::Epoch41);
        assert_eq!(
            ClarityVersion::default_for_epoch(StacksNetwork::Mainnet.default_epoch()),
            ClarityVersion::Clarity7
        );
        assert_eq!(
            ClarityVersion::default_for_epoch(StacksNetwork::Testnet.default_epoch()),
            ClarityVersion::Clarity7
        );
    }

    #[test]
    fn epoch_4_1_schedule_defaults_and_overrides_round_trip() {
        let settings = "[network]\nname = \"devnet\"\n";
        let default = parse_devnet_settings(settings);
        assert_eq!(default.epoch_4_1, Some(DEFAULT_EPOCH_4_1));
        assert_eq!(DevnetConfig::default().epoch_4_1, Some(DEFAULT_EPOCH_4_1));
        let config = parse_devnet_settings(&format!("{settings}[devnet]\nepoch_4_1 = 200\n"));
        assert_eq!(config.epoch_4_1, Some(200));
        assert_eq!(config.epoch_4_0, default.epoch_4_0);
        let file: DevnetConfigFile = toml::from_str("epoch_4_1 = 200").unwrap();
        let encoded = toml::to_string(&file).unwrap();
        let decoded: DevnetConfigFile = toml::from_str(&encoded).unwrap();
        assert_eq!(decoded.epoch_4_1, Some(200));
    }

    #[test]
    fn account_addresses_skip_accounts_that_need_a_password() {
        const MNEMONIC: &str = clarinet_utils::DEFAULT_DEPLOYER_MNEMONIC;
        // No `[network]` table: only the accounts are needed.
        let settings = formatdoc! {r#"
            [accounts.deployer]
            mnemonic = "{MNEMONIC}"

            [accounts.derived]
            mnemonic = "{MNEMONIC}"
            derivation = "m/44'/5757'/0'/0/1"

            [accounts.encrypted]
            mnemonic = "{MNEMONIC}"
            encrypted_mnemonic = "0a1b2c"

            [accounts.underivable]
            mnemonic = "{MNEMONIC}"
            derivation = "not-a-path"

            [accounts.placeholder]
            mnemonic = "<YOUR PRIVATE TESTNET MNEMONIC HERE>"

            [accounts.empty]
            balance = 10
        "#};
        let file: super::AccountsFile = toml::from_str(&settings).unwrap();

        let testnet = file.addresses(&StacksNetwork::Testnet);
        assert_eq!(
            testnet.keys().collect::<Vec<_>>(),
            ["deployer", "derived"],
            "only accounts with a usable plain mnemonic have an address"
        );
        assert_eq!(
            testnet["deployer"].to_string(),
            "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM"
        );
        assert_ne!(testnet["derived"], testnet["deployer"]);

        let mainnet = file.addresses(&StacksNetwork::Mainnet);
        assert!(mainnet["deployer"].is_mainnet());
    }

    #[test]
    fn parse_error_does_not_quote_the_settings_file() {
        let settings = "[accounts.deployer]\nmnemonic = \"abandon ability able\n";
        let error = toml::from_str::<NetworkManifestFile>(settings).unwrap_err();
        // toml's own rendering is what leaks the line
        assert!(error.to_string().contains("abandon"));

        let message = super::parse_error_without_source(
            &error,
            settings.as_bytes(),
            std::path::Path::new("settings/Mainnet.toml"),
        );
        assert!(!message.contains("abandon"));
        assert!(message.starts_with("unable to parse settings/Mainnet.toml: "));
        assert!(message.ends_with(" at line 2 column 33"));
    }

    #[test]
    fn miner_wallet_name_is_never_empty() {
        let network = "[network]\nname = \"devnet\"\n";
        assert_eq!(
            DevnetConfig::default().miner_wallet_name,
            DEFAULT_MINER_WALLET_NAME
        );
        assert_eq!(
            parse_devnet_settings(network).miner_wallet_name,
            DEFAULT_MINER_WALLET_NAME
        );
        let blank = format!("{network}[devnet]\nminer_wallet_name = \" \"\n");
        assert_eq!(
            parse_devnet_settings(&blank).miner_wallet_name,
            DEFAULT_MINER_WALLET_NAME
        );
        let custom = format!("{network}[devnet]\nminer_wallet_name = \"stacks\"\n");
        assert_eq!(parse_devnet_settings(&custom).miner_wallet_name, "stacks");
    }

    #[test]
    fn rejects_coinbase_recipients_the_node_cannot_pay() {
        const ADDRESS: &str = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM";
        let settings_with = |recipient: &str| {
            format!("[network]\nname = \"devnet\"\n[devnet]\nminer_coinbase_recipient = \"{recipient}\"\n")
        };

        let longest = format!("{ADDRESS}.{}", "a".repeat(40));
        assert_eq!(
            parse_devnet_settings(&settings_with(&longest)).miner_coinbase_recipient,
            longest
        );
        let default = parse_devnet_settings("[network]\nname = \"devnet\"\n");
        assert_eq!(default.miner_coinbase_recipient, default.miner_stx_address);

        for (recipient, expected) in [
            (
                format!("{ADDRESS}.{}", "a".repeat(41)),
                "longer than 40 bytes",
            ),
            ("not-a-principal".to_string(), "not a valid address"),
        ] {
            let err = try_parse_devnet_settings(&settings_with(&recipient)).unwrap_err();
            assert!(
                err.contains("miner_coinbase_recipient") && err.contains(expected),
                "{err}"
            );
        }
    }

    #[test]
    fn rejects_miner_wallet_names_unsafe_in_urls() {
        let network = "[network]\nname = \"devnet\"\n";
        let valid = format!("{network}[devnet]\nminer_wallet_name = \"Miner_2-b\"\n");
        assert!(try_parse_devnet_settings(&valid).is_ok());

        for name in ["miner test", "miner%20test", "a/b", "a\\\"b", "mïner"] {
            let settings = format!("{network}[devnet]\nminer_wallet_name = \"{name}\"\n");
            let err = try_parse_devnet_settings(&settings).unwrap_err();
            assert!(err.contains("miner_wallet_name"), "{name}: {err}");
        }
    }

    #[test]
    fn parses_legacy_stacks_node_event_observer() {
        let config: DevnetConfigFile =
            toml::from_str(r#"stacks_node_events_observers = ["host.docker.internal:8002"]"#)
                .unwrap();

        assert_eq!(
            config.stacks_node_events_observers.unwrap(),
            vec![StacksNodeEventObserver {
                endpoint: "host.docker.internal:8002".into(),
                events_keys: vec!["*".into()],
            }]
        );
    }

    #[test]
    fn parses_selective_stacks_node_event_observers() {
        let config: DevnetConfigFile = toml::from_str(
            r#"
            stacks_node_events_observers = [
                { endpoint = "host.docker.internal:8787", events_keys = ["burn_blocks", "memtx"] },
                { endpoint = "host.docker.internal:8788", events_keys = [] },
            ]
            "#,
        )
        .unwrap();

        assert_eq!(
            config.stacks_node_events_observers.unwrap(),
            vec![
                StacksNodeEventObserver {
                    endpoint: "host.docker.internal:8787".into(),
                    events_keys: vec!["burn_blocks".into(), "memtx".into()],
                },
                StacksNodeEventObserver {
                    endpoint: "host.docker.internal:8788".into(),
                    events_keys: vec![],
                },
            ]
        );
    }

    #[test]
    fn defaults_events_keys_in_the_table_form() {
        let config: DevnetConfigFile = toml::from_str(
            r#"stacks_node_events_observers = [{ endpoint = "host.docker.internal:8002" }]"#,
        )
        .unwrap();

        assert_eq!(
            config.stacks_node_events_observers.unwrap(),
            vec![StacksNodeEventObserver {
                endpoint: "host.docker.internal:8002".into(),
                events_keys: vec!["*".into()],
            }]
        );
    }

    #[test]
    fn parses_both_event_observer_forms_in_one_array() {
        // the shape the generated Devnet.toml shows, uncommented
        let config: DevnetConfigFile = toml::from_str(
            r#"
            stacks_node_events_observers = [
              "host.docker.internal:8002", # events_keys defaults to ["*"]
              { endpoint = "host.docker.internal:8787", events_keys = ["burn_blocks", "memtx"] },
            ]
            "#,
        )
        .unwrap();

        assert_eq!(
            config.stacks_node_events_observers.unwrap(),
            vec![
                StacksNodeEventObserver {
                    endpoint: "host.docker.internal:8002".into(),
                    events_keys: vec!["*".into()],
                },
                StacksNodeEventObserver {
                    endpoint: "host.docker.internal:8787".into(),
                    events_keys: vec!["burn_blocks".into(), "memtx".into()],
                },
            ]
        );
    }

    #[test]
    fn test_default_stacks_docker_images_version() {
        let epoch = DEFAULT_EPOCH.to_string();

        let default_node_version = DEFAULT_STACKS_NODE_IMAGE
            .split(':')
            .nth(1)
            .expect("Default Stacks node image should contain a version tag");
        assert!(
            default_node_version.starts_with(epoch.as_str()),
            "The default Stacks node image {DEFAULT_STACKS_NODE_IMAGE} does not start with {epoch}"
        );

        let default_signer_version = DEFAULT_STACKS_SIGNER_IMAGE
            .split(':')
            .nth(1)
            .expect("Default Stacks signer image should contain a version tag");
        assert!(default_signer_version.starts_with(epoch.as_str()),
            "The default Stacks signer image {DEFAULT_STACKS_SIGNER_IMAGE} does not start with {epoch}"
        );
    }

    #[test]
    fn test_default_bitcoin_image_is_pinned() {
        let (name_and_tag, digest) = DEFAULT_BITCOIN_NODE_IMAGE
            .split_once('@')
            .expect("The default bitcoin image should be pinned by digest");
        assert!(digest
            .strip_prefix("sha256:")
            .is_some_and(|hex| hex.len() == 64));

        let (name, tag) = name_and_tag.rsplit_once(':').unwrap();
        assert_eq!(name, "bitcoin/bitcoin");
        // alpine tags are amd64-only
        assert!(
            tag.split('.').count() == 2 && tag.split('.').all(|n| n.parse::<u32>().is_ok()),
            "{tag} should be an exact major.minor Debian tag"
        );
    }
}
