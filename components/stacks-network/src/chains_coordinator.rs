use std::convert::TryFrom;
use std::path::Path;
use std::str::FromStr;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::{channel, Receiver, Sender};
use std::sync::Arc;
use std::time::Duration;
use std::{fs, str};

use bitcoincore_rpc::bitcoin::{base58, Address};
use bollard::Docker;
use clarinet_deployments::onchain::{
    apply_on_chain_deployment, is_contract_published, DeploymentCommand, DeploymentEvent,
    TransactionStatus,
};
use clarinet_deployments::types::DeploymentSpecification;
use clarinet_files::{
    self, AccountConfig, DevnetConfig, NetworkManifest, PoxStackingOrder, ProjectManifest,
    StacksNetwork, DEFAULT_FIRST_BURN_HEADER_HEIGHT,
};
use clarity::consts::CHAIN_ID_TESTNET;
use clarity::types::PublicKey;
use clarity::util::hash::{hex_bytes, Hash160, Sha256Sum};
use clarity::vm::types::{BuffData, PrincipalData, SequenceData, TupleData};
use clarity::vm::{ClarityName, Value as ClarityValue};
use hiro_system_kit::{self, slog, yellow};
use observer::event_handler::{
    start_event_observer, EventObserverConfig, ObserverCommand, ObserverEvent,
    StacksChainMempoolEvent, StacksObserverStartupContext,
};
use observer::indexer::stacks::standardize_stacks_serialized_block;
use observer::indexer::StacksChainContext;
use observer::types::{
    BitcoinChainEvent, StacksBlockData, StacksChainEvent, StacksNodeConfig, StacksTransactionKind,
};
use observer::utils::Context;
use serde::Deserialize;
use serde_json::json;
use stacks_common::address::AddressHashMode;
use stacks_common::types::chainstate::{StacksPrivateKey, StacksPublicKey};
use stacks_rpc_client::rpc_client::PoxInfo;
use stacks_rpc_client::StacksRpc;
use stackslib::chainstate::stacks::address::PoxAddress;
use stackslib::util_lib::signed_structured_data::pox4::{
    make_pox_4_signer_key_signature, Pox4SignatureTopic,
};
use stackslib::util_lib::signed_structured_data::pox5::make_pox_5_signer_grant_signature;
use tokio::sync::mpsc::UnboundedSender;

use super::ChainsCoordinatorCommand;
use crate::docker_files::{copy_file_from_container, exec_in_container};
use crate::event::{send_status_update, DevnetEvent, Status};
use crate::orchestrator::{
    copy_directory, get_global_snapshot_dir, get_project_snapshot_dir, ServicesMapHosts,
    DEVNET_SNAPSHOT_READY_MARKER, EXCLUDED_STACKS_SNAPSHOT_FILES, STACKS_API_EVENTS_FILE,
};
use crate::snapshot_extractor::SnapshotImages;

const SNAPSHOT_BURN_START_HEIGHT: u64 = 165;

/// `sbtc-deposit` rejects anything smaller, so a shortfall below this cannot be minted.
const SBTC_DUST_LIMIT: u128 = 546;

#[derive(Deserialize)]
pub struct NewTransaction {
    pub txid: String,
    pub status: String,
    pub raw_result: String,
    pub raw_tx: String,
}

#[derive(Clone, Debug)]
pub struct DevnetEventObserverConfig {
    pub devnet_config: DevnetConfig,
    pub event_observer_config: EventObserverConfig,
    pub accounts: Vec<AccountConfig>,
    pub deployment: DeploymentSpecification,
    pub manifest: ProjectManifest,
    pub deployment_fee_rate: u64,
    pub services_map_hosts: ServicesMapHosts,
    pub network_manifest: NetworkManifest,
    pub docker_client: Docker,
    pub stacks_api_container_name: String,
}

impl DevnetEventObserverConfig {
    pub fn consolidated_stacks_rpc_url(&self) -> String {
        format!("http://{}", self.services_map_hosts.stacks_node_host)
    }

    pub fn consolidated_bitcoin_rpc_url(&self) -> String {
        format!("http://{}", self.services_map_hosts.bitcoin_node_host)
    }

    pub fn get_deployer(&self) -> AccountConfig {
        self.accounts
            .iter()
            .find(|account| account.label == "deployer")
            .expect("deployer not found")
            .clone()
    }
}

#[derive(Deserialize, Debug)]
pub struct ContractReadonlyCall {
    pub okay: bool,
    pub result: String,
}

#[derive(Debug)]
pub enum BitcoinMiningCommand {
    Start,
    Pause,
    Mine,
    InvalidateChainTip,
}

impl DevnetEventObserverConfig {
    pub fn new(
        devnet_config: DevnetConfig,
        manifest: ProjectManifest,
        network_manifest: NetworkManifest,
        deployment: DeploymentSpecification,
        ctx: &Context,
        services_map_hosts: ServicesMapHosts,
        docker_client: Docker,
        stacks_api_container_name: String,
    ) -> Self {
        ctx.try_log(|logger| slog::info!(logger, "Checking contracts"));
        let event_observer_config = EventObserverConfig {
            bitcoin_rpc_proxy_enabled: true,
            bitcoind_rpc_username: devnet_config.bitcoin_node_username.clone(),
            bitcoind_rpc_password: devnet_config.bitcoin_node_password.clone(),
            bitcoind_rpc_url: format!("http://{}", services_map_hosts.bitcoin_node_host),
            stacks_node_config: StacksNodeConfig {
                rpc_url: format!("http://{}", services_map_hosts.stacks_node_host),
                ingestion_port: devnet_config.orchestrator_ingestion_port,
            },

            display_stacks_ingestion_logs: true,
            bitcoin_network: observer::types::BitcoinNetwork::Regtest,
            stacks_network: observer::types::StacksNetwork::Devnet,
            prometheus_monitoring_port: None,
        };

        DevnetEventObserverConfig {
            devnet_config,
            event_observer_config,
            accounts: network_manifest
                .accounts
                .clone()
                .into_values()
                .collect::<Vec<_>>(),
            manifest,
            deployment,
            deployment_fee_rate: network_manifest.network.deployment_fee_rate,
            services_map_hosts,
            network_manifest,
            docker_client,
            stacks_api_container_name,
        }
    }
}
pub async fn start_chains_coordinator(
    config: DevnetEventObserverConfig,
    devnet_event_tx: Sender<DevnetEvent>,
    chains_coordinator_commands_rx: crossbeam_channel::Receiver<ChainsCoordinatorCommand>,
    _chains_coordinator_commands_tx: crossbeam_channel::Sender<ChainsCoordinatorCommand>,
    orchestrator_terminator_tx: UnboundedSender<()>,
    observer_command_tx: Sender<ObserverCommand>,
    observer_command_rx: Receiver<ObserverCommand>,
    mining_command_tx: Sender<BitcoinMiningCommand>,
    mining_command_rx: Receiver<BitcoinMiningCommand>,
    using_snapshot: bool,
    create_new_snapshot: bool,
    ctx: Context,
) -> Result<(), String> {
    let boot_completed = Arc::new(AtomicBool::new(false));
    let mining_gate = Arc::new(BootMiningGate {
        epoch_4_1: config.devnet_config.epoch_4_1,
        pre_epoch41_publishes_completed: AtomicBool::new(false),
        deferred: tokio::sync::Mutex::new(false),
    });
    let mut current_burn_height = if using_snapshot {
        SNAPSHOT_BURN_START_HEIGHT
    } else {
        0
    };
    let project_snapshot_dir = get_project_snapshot_dir(&config.devnet_config);
    fs::create_dir_all(&project_snapshot_dir)
        .map_err(|e| format!("unable to create project snapshot directory: {e:?}"))?;

    let (deployment_commands_tx, deployments_command_rx) = channel();
    let (deployment_events_tx, deployment_events_rx) = channel();

    perform_protocol_deployment(
        &config.network_manifest,
        &config.deployment,
        deployment_events_tx,
        deployments_command_rx,
        Some(config.consolidated_bitcoin_rpc_url()),
        Some(config.consolidated_stacks_rpc_url()),
    );

    // Set-up the background task in charge of monitoring contracts deployments.
    // This thread will be waiting and relaying events emitted by the thread above.
    relay_devnet_protocol_deployment(
        deployment_events_rx,
        &devnet_event_tx,
        Some(mining_command_tx.clone()),
        &boot_completed,
        &mining_gate,
    );

    if !create_new_snapshot {
        fund_genesis_account(
            &devnet_event_tx,
            &config.services_map_hosts,
            &config.accounts,
            config.deployment_fee_rate,
            &boot_completed,
        );
    }

    // Spawn event observer
    let (observer_event_tx, observer_event_rx) = crossbeam_channel::unbounded();
    let event_observer_config = config.event_observer_config.clone();
    let observer_event_tx_moved = observer_event_tx.clone();
    let observer_command_tx_moved = observer_command_tx.clone();
    let ctx_moved = ctx.clone();

    let stacks_startup_context = if using_snapshot {
        // Load events from snapshot if available
        let event_pool: Vec<StacksBlockData> = {
            let mut events = vec![];
            let events_cache_path = get_global_snapshot_dir(&config.devnet_config)
                .join("events_export")
                .join("events_cache.tsv");

            let mut chain_ctx = StacksChainContext::new(&observer::types::StacksNetwork::Devnet);
            if let Ok(file_content) = fs::read_to_string(&events_cache_path) {
                for line in file_content.lines() {
                    let parts: Vec<&str> = line.split('\t').collect();
                    if parts.get(2).unwrap_or(&"") == &"/new_block" {
                        let maybe_block = standardize_stacks_serialized_block(
                            &observer::indexer::IndexerConfig {
                                bitcoin_network: observer::types::BitcoinNetwork::Regtest,
                                stacks_network: observer::types::StacksNetwork::Devnet,
                                bitcoind_rpc_url: config
                                    .devnet_config
                                    .bitcoin_node_image_url
                                    .clone(),
                                bitcoind_rpc_username: config
                                    .devnet_config
                                    .bitcoin_node_username
                                    .clone(),
                                bitcoind_rpc_password: config
                                    .devnet_config
                                    .bitcoin_node_password
                                    .clone(),
                                stacks_node_config: StacksNodeConfig {
                                    rpc_url: config.devnet_config.stacks_node_image_url.clone(),
                                    ingestion_port: 3999,
                                },
                            },
                            parts.get(3).unwrap_or(&""),
                            &mut chain_ctx,
                            &ctx,
                        );
                        match maybe_block {
                            Ok(block) => {
                                events.push(block);
                            }
                            Err(e) => {
                                let _ =
                                    devnet_event_tx.send(DevnetEvent::debug(format!("Error: {e}")));
                            }
                        }
                    }
                }
            }
            events
        };
        Some(StacksObserverStartupContext {
            block_pool_seed: event_pool,
        })
    } else {
        None
    };
    let _ = hiro_system_kit::thread_named("Event observer").spawn(move || {
        let _ = start_event_observer(
            event_observer_config,
            observer_command_tx_moved,
            observer_command_rx,
            Some(observer_event_tx_moved),
            stacks_startup_context,
            ctx_moved,
        );
    });

    // Spawn bitcoin miner controller
    let devnet_event_tx_moved = devnet_event_tx.clone();
    let devnet_config = config.clone();
    let mining_gate_moved = mining_gate.clone();
    let _ = hiro_system_kit::thread_named("Bitcoin mining").spawn(move || {
        hiro_system_kit::create_basic_runtime().block_on(handle_bitcoin_mining(
            mining_command_rx,
            &devnet_config,
            &devnet_event_tx_moved,
            &mining_gate_moved,
        ));
    });

    // Loop over events being received from Bitcoin and Stacks,
    // and orchestrate the 2 chains + protocol.
    let mut deployment_commands_tx = Some(deployment_commands_tx);

    let mut sel = crossbeam_channel::Select::new();
    let chains_coordinator_commands_oper = sel.recv(&chains_coordinator_commands_rx);
    let observer_event_oper = sel.recv(&observer_event_rx);

    let stacks_signers_keys = config.devnet_config.stacks_signers_keys.clone();
    let mut last_pox_contract = String::new();
    let mut snapshot_created = false;
    // Number of `pox-5.stake` calls expected in mined blocks before snapshotting.
    // Set when publish_stacking_orders fires on the pox-4 → pox-5 transition.
    let mut pox5_stakes_expected: usize = 0;
    // Number of successful `pox-5.stake` contract calls seen in mined Stacks blocks.
    let mut pox5_stakes_confirmed: usize = 0;

    loop {
        let oper = sel.select();
        let command = match oper.index() {
            i if i == chains_coordinator_commands_oper => {
                match oper.recv(&chains_coordinator_commands_rx) {
                    Ok(ChainsCoordinatorCommand::Terminate) => {
                        let _ = orchestrator_terminator_tx.send(());
                        let _ = observer_command_tx.send(ObserverCommand::Terminate);
                        let _ = mining_command_tx.send(BitcoinMiningCommand::Pause);
                        break;
                    }
                    Err(_e) => {
                        continue;
                    }
                }
            }
            i if i == observer_event_oper => match oper.recv(&observer_event_rx) {
                Ok(cmd) => cmd,
                Err(_e) => {
                    continue;
                }
            },
            _ => unreachable!(),
        };

        match command {
            ObserverEvent::Fatal(msg) => {
                devnet_event_tx
                    .send(DevnetEvent::error(msg))
                    .expect("Unable to terminate event observer");
                // Terminate
            }
            ObserverEvent::Error(msg) => {
                devnet_event_tx
                    .send(DevnetEvent::error(msg))
                    .expect("Unable to terminate event observer");
            }
            ObserverEvent::Info(msg) => {
                devnet_event_tx
                    .send(DevnetEvent::info(msg))
                    .expect("Unable to terminate event observer");
            }
            ObserverEvent::BitcoinChainEvent(chain_update) => {
                // Contextual shortcut: Devnet is an environment under control,
                // with 1 miner. As such we will ignore Reorgs handling.
                let (log, comment) = match &chain_update {
                    BitcoinChainEvent::ChainUpdatedWithBlocks(event) => {
                        let tip = event.new_blocks.last().unwrap();
                        let bitcoin_block_height = tip.block_identifier.index;
                        current_burn_height = bitcoin_block_height;
                        let log = format!("Bitcoin block #{bitcoin_block_height} received");
                        let comment =
                            format!("mining blocks (chain_tip = #{bitcoin_block_height})");

                        // Stacking orders can't be published until devnet is ready
                        if !stacks_signers_keys.is_empty()
                            && bitcoin_block_height >= DEFAULT_FIRST_BURN_HEADER_HEIGHT + 10
                        {
                            let res = publish_stacking_orders(
                                &config.devnet_config,
                                &devnet_event_tx,
                                &config.accounts,
                                &config.services_map_hosts,
                                config.deployment_fee_rate,
                                bitcoin_block_height as u32,
                                &mut last_pox_contract,
                            )
                            .await;
                            if let Some(tx_count) = res {
                                let _ = devnet_event_tx.send(DevnetEvent::success(format!(
                                    "Broadcasted {tx_count} stacking orders"
                                )));
                                // Record how many pox-5.stake calls to expect on-chain.
                                // This fires exactly once: on the pox-4 → pox-5 transition.
                                if create_new_snapshot
                                    && pox5_stakes_expected == 0
                                    && last_pox_contract.contains(".pox-5")
                                {
                                    pox5_stakes_expected = tx_count;
                                }
                            }
                        }

                        (log, comment)
                    }
                    BitcoinChainEvent::ChainUpdatedWithReorg(events) => {
                        let tip = events.blocks_to_apply.last().unwrap();
                        let bitcoin_block_height = tip.block_identifier.index;
                        current_burn_height = bitcoin_block_height;
                        let log = format!(
                            "Bitcoin reorg received (new height: {})",
                            tip.block_identifier.index
                        );
                        let status = format!(
                            "mining blocks (chain_tip = #{})",
                            tip.block_identifier.index
                        );
                        (log, status)
                    }
                };

                let _ = devnet_event_tx.send(DevnetEvent::debug(log));

                send_status_update(&devnet_event_tx, "bitcoin-node", Status::Green, &comment);
                let _ = devnet_event_tx.send(DevnetEvent::BitcoinChainEvent(chain_update.clone()));
            }
            ObserverEvent::StacksChainEvent(chain_event) => {
                // Blocks seeded from a snapshot never surface here, so the first block
                // event is the first block mined by this devnet: time to deploy.
                if chain_event.get_latest_block_identifier().is_some() {
                    if let Some(deployment_commands_tx) = deployment_commands_tx.take() {
                        deployment_commands_tx
                            .send(DeploymentCommand::Start)
                            .map_err(|e| format!("unable to start deployment: {e}"))
                            .unwrap();
                    }
                }

                let stacks_block_update = match &chain_event {
                    StacksChainEvent::ChainUpdatedWithBlocks(block) => {
                        match block.new_blocks.last() {
                            Some(block) => block.clone(),
                            None => unreachable!(),
                        }
                    }
                    StacksChainEvent::ChainUpdatedWithMicroblocks(_) => {
                        let _ = devnet_event_tx.send(DevnetEvent::StacksChainEvent(chain_event));
                        continue;
                        // TODO(lgalabru): good enough for now
                    }
                    StacksChainEvent::ChainUpdatedWithMicroblocksReorg(_) => {
                        unreachable!() // TODO(lgalabru): good enough for now - code path unreachable in the context of Devnet
                    }
                    StacksChainEvent::ChainUpdatedWithReorg(data) => {
                        // reorgs should not happen in devnet
                        // tests showed that it can happen in epoch 3.0 but should not
                        // this patch allows to handle it, but further investigation will be done
                        // with blockchain team in order to avoid this
                        devnet_event_tx
                            .send(DevnetEvent::warning("Stacks reorg received".to_string()))
                            .expect("Unable to send reorg event");
                        match data.blocks_to_apply.last() {
                            Some(block) => block.clone(),
                            None => unreachable!(),
                        }
                    }
                    StacksChainEvent::ChainUpdatedWithNonConsensusEvents(_) => {
                        continue;
                    }
                };

                let _ = devnet_event_tx.send(DevnetEvent::StacksChainEvent(chain_event));

                // Count successful pox-5.stake calls in this block so we can
                // snapshot only after all stacking orders are confirmed on-chain.
                if create_new_snapshot && pox5_stakes_expected > 0 && !snapshot_created {
                    pox5_stakes_confirmed += stacks_block_update
                        .block
                        .transactions
                        .iter()
                        .filter(|tx| {
                            tx.metadata.success
                                && matches!(
                                    &tx.metadata.kind,
                                    StacksTransactionKind::ContractCall(c)
                                        if c.contract_identifier.ends_with(".pox-5")
                                            && c.method == "stake"
                                )
                        })
                        .count();
                }
                if create_new_snapshot
                    && !snapshot_created
                    && pox5_stakes_expected > 0
                    && pox5_stakes_confirmed >= pox5_stakes_expected
                {
                    snapshot_created = true;
                    let _ = create_global_snapshot(
                        &config,
                        &devnet_event_tx,
                        mining_command_tx.clone(),
                    )
                    .await;
                }

                // Partially update the UI. With current approach a full update
                // would require either cloning the block, or passing ownership.
                send_status_update(
                    &devnet_event_tx,
                    "stacks-node",
                    Status::Green,
                    &format!(
                        "mining blocks (chain_tip = #{})",
                        stacks_block_update.block.block_identifier.index
                    ),
                );

                // devnet_event_tx.send(DevnetEvent::send_status_update(status_update_data));

                let message = if stacks_block_update.block.block_identifier.index == 0 {
                    format!(
                        "Genesis Stacks block anchored in Bitcoin block #{} includes {} transactions",
                        stacks_block_update
                            .block
                            .metadata
                            .bitcoin_anchor_block_identifier
                            .index,
                        stacks_block_update.block.transactions.len(),
                    )
                } else {
                    format!(
                        "Stacks block #{} mined including {} transaction{}",
                        stacks_block_update.block.block_identifier.index,
                        stacks_block_update.block.transactions.len(),
                        if stacks_block_update.block.transactions.len() <= 1 {
                            ""
                        } else {
                            "s"
                        },
                    )
                };
                let _ = devnet_event_tx.send(DevnetEvent::info(message));
            }
            ObserverEvent::NotifyBitcoinTransactionProxied => {
                if !boot_completed.load(Ordering::SeqCst) {
                    let snapshot_target_height = config
                        .devnet_config
                        .epoch_4_1
                        .or(config.devnet_config.epoch_4_0)
                        .unwrap_or(config.devnet_config.epoch_3_0);
                    if snapshot_target_height.saturating_sub(current_burn_height) > 6 {
                        std::thread::sleep(std::time::Duration::from_millis(750));
                    } else {
                        // As the snapshot target gets closer, bitcoin blocks need to slow down.
                        std::thread::sleep(std::time::Duration::from_millis(4000));
                    }
                    let res = mining_gate
                        .mine(
                            &config.services_map_hosts.bitcoin_node_host,
                            &config.devnet_config.bitcoin_node_username,
                            &config.devnet_config.bitcoin_node_password,
                            &config.devnet_config.miner_btc_address,
                        )
                        .await;
                    if let Err(e) = res {
                        let _ = devnet_event_tx.send(DevnetEvent::error(e));
                    }
                }
            }
            ObserverEvent::Terminate => {
                break;
            }
            ObserverEvent::StacksChainMempoolEvent(mempool_event) => match mempool_event {
                StacksChainMempoolEvent::TransactionsAdmitted(transactions) => {
                    for tx in transactions.into_iter() {
                        let _ = devnet_event_tx.send(DevnetEvent::MempoolAdmission(tx));
                    }
                }
                StacksChainMempoolEvent::TransactionDropped(ref _transactions) => {}
            },
        }
    }
    Ok(())
}

pub fn perform_protocol_deployment(
    network_manifest: &NetworkManifest,
    deployment: &DeploymentSpecification,
    deployment_event_tx: Sender<DeploymentEvent>,
    deployment_command_rx: Receiver<DeploymentCommand>,
    override_bitcoin_rpc_url: Option<String>,
    override_stacks_rpc_url: Option<String>,
) {
    let deployment = deployment.clone();
    let network_manifest = network_manifest.clone();
    let _ = hiro_system_kit::thread_named("Deployment execution").spawn(move || {
        apply_on_chain_deployment(
            network_manifest,
            deployment,
            deployment_event_tx,
            deployment_command_rx,
            override_bitcoin_rpc_url,
            override_stacks_rpc_url,
        );
    });
}

pub fn relay_devnet_protocol_deployment(
    deployment_events_rx: Receiver<DeploymentEvent>,
    devnet_event_tx: &Sender<DevnetEvent>,
    bitcoin_mining_tx: Option<Sender<BitcoinMiningCommand>>,
    boot_completed: &Arc<AtomicBool>,
    mining_gate: &Arc<BootMiningGate>,
) {
    let devnet_event_tx = devnet_event_tx.clone();
    let boot_completed = boot_completed.clone();
    let mining_gate = mining_gate.clone();
    let _ = hiro_system_kit::thread_named("Deployment monitoring").spawn(move || {
        while let Ok(event) = deployment_events_rx.recv() {
            match event {
                DeploymentEvent::PreEpoch41PublishesCompleted => {
                    let mut deferred = mining_gate.deferred.blocking_lock();
                    mining_gate
                        .pre_epoch41_publishes_completed
                        .store(true, Ordering::SeqCst);
                    if *deferred {
                        *deferred = false;
                        if let Some(bitcoin_mining_tx) = &bitcoin_mining_tx {
                            let _ = bitcoin_mining_tx.send(BitcoinMiningCommand::Mine);
                        }
                    }
                }
                DeploymentEvent::TransactionUpdate(tracker) => {
                    if let TransactionStatus::Error(ref message) = tracker.status {
                        let _ = devnet_event_tx.send(DevnetEvent::error(message.into()));
                        break;
                    }
                }
                DeploymentEvent::Interrupted(message) => {
                    // Nothing else reports this, and boot will never complete.
                    let _ = devnet_event_tx.send(DevnetEvent::error(message));
                    break;
                }
                DeploymentEvent::DeploymentCompleted => {
                    boot_completed.store(true, Ordering::SeqCst);
                    if let Some(bitcoin_mining_tx) = bitcoin_mining_tx {
                        let _ = devnet_event_tx.send(DevnetEvent::BootCompleted(bitcoin_mining_tx));
                    }
                    break;
                }
            }
        }
    });
}

fn should_publish_stacking_orders(
    current_cycle: &u32,
    pox_stacking_order: &PoxStackingOrder,
) -> bool {
    let PoxStackingOrder {
        duration,
        start_at_cycle,
        ..
    } = pox_stacking_order;

    let is_higher_than_start_cycle = *current_cycle >= (start_at_cycle - 1);
    if !is_higher_than_start_cycle {
        return false;
    }

    let offset = (current_cycle + duration).saturating_sub(*start_at_cycle);
    (offset % duration) == (duration - 1)
}

fn remove_global_snapshot(
    global_snapshot_dir: &Path,
    devnet_event_tx: &Sender<DevnetEvent>,
) -> Result<(), String> {
    if !global_snapshot_dir.exists() {
        let _ = devnet_event_tx.send(DevnetEvent::info(
            "No existing global snapshot found to remove".to_string(),
        ));
        return Ok(());
    }

    let _ = devnet_event_tx.send(DevnetEvent::info(
        "Removing existing global snapshot...".to_string(),
    ));

    fs::remove_dir_all(global_snapshot_dir)
        .map_err(|e| format!("unable to remove global snapshot directory: {e:?}"))?;

    let _ = devnet_event_tx.send(DevnetEvent::success(
        "Existing global snapshot removed successfully".to_string(),
    ));

    Ok(())
}

pub async fn create_global_snapshot(
    devnet_event_observer_config: &DevnetEventObserverConfig,
    devnet_event_tx: &Sender<DevnetEvent>,
    mining_command_tx: Sender<BitcoinMiningCommand>,
) {
    let devnet_config = &devnet_event_observer_config.devnet_config;
    let global_snapshot_dir = get_global_snapshot_dir(devnet_config);
    if let Err(e) = remove_global_snapshot(&global_snapshot_dir, devnet_event_tx) {
        let _ = devnet_event_tx.send(DevnetEvent::warning(format!(
            "Failed to remove existing global snapshot: {e}. Continuing with new snapshot creation."
        )));
    }

    let project_snapshot_dir = get_project_snapshot_dir(devnet_config);
    let copied = [
        ("bitcoin", None),
        ("stacks", Some(EXCLUDED_STACKS_SNAPSHOT_FILES)),
    ]
    .into_iter()
    .all(|(name, excluded)| {
        copy_directory(
            &project_snapshot_dir.join(name),
            &global_snapshot_dir.join(name),
            excluded,
        )
        .inspect_err(|e| {
            let _ = devnet_event_tx.send(DevnetEvent::warning(format!(
                "Failed to copy {name} snapshot: {e}"
            )));
        })
        .is_ok()
    });

    let _ = devnet_event_tx.send(DevnetEvent::info(
        "Reached epoch 4.0 snapshot target, preparing to export Stacks API events...".to_string(),
    ));

    // To properly export, we need to:
    // 1. Stop mining to prevent further blocks
    let _ = mining_command_tx.send(BitcoinMiningCommand::Pause);
    // 2. Wait a moment for pausing to complete
    std::thread::sleep(Duration::from_secs(3));

    // Export the events
    match export_stacks_api_events(
        devnet_event_observer_config,
        &global_snapshot_dir,
        devnet_event_tx,
    )
    .await
    {
        Ok(_) => {
            let _ = devnet_event_tx.send(DevnetEvent::success(
                "Stacks API events exported successfully".to_string(),
            ));
        }
        Err(e) => {
            let _ = devnet_event_tx.send(DevnetEvent::warning(format!(
                "Failed to export Stacks API events: {e}. Continuing without export."
            )));
        }
    }

    // Written last, so a snapshot interrupted midway is never reused
    if copied {
        let marker = global_snapshot_dir.join(DEVNET_SNAPSHOT_READY_MARKER);
        match fs::write(marker, SnapshotImages::from(devnet_config).to_string()) {
            Ok(_) => {
                let _ = devnet_event_tx.send(DevnetEvent::success(
                    "Global template snapshot data prepared. Future project initializations will be faster.".to_string()
                ));
            }
            Err(e) => {
                let _ = devnet_event_tx.send(DevnetEvent::warning(format!(
                    "Failed to create global snapshot marker file: {e}"
                )));
            }
        }
    }
    // 3. Resume mining after presumed export completion
    let _ = mining_command_tx.send(BitcoinMiningCommand::Start);
}

pub async fn publish_stacking_orders(
    devnet_config: &DevnetConfig,
    devnet_event_tx: &Sender<DevnetEvent>,
    accounts: &[AccountConfig],
    services_map_hosts: &ServicesMapHosts,
    fee_rate: u64,
    bitcoin_block_height: u32,
    last_pox_contract: &mut String,
) -> Option<usize> {
    let node_rpc_url = format!("http://{}", services_map_hosts.stacks_node_host);
    let pox_info: PoxInfo = match reqwest::get(format!("{node_rpc_url}/v2/pox")).await {
        Ok(result) => match result.json().await {
            Ok(pox_info) => Some(pox_info),
            Err(e) => {
                let _ = devnet_event_tx.send(DevnetEvent::warning(format!(
                    "unable to parse pox info: {e}"
                )));
                None
            }
        },
        Err(e) => {
            let _ = devnet_event_tx.send(DevnetEvent::warning(format!(
                "unable to retrieve pox info: {e}"
            )));
            None
        }
    }?;

    let effective_height =
        u32::saturating_sub(bitcoin_block_height, pox_info.first_burnchain_block_height);

    let current_cycle = effective_height / pox_info.reward_cycle_length;
    let pox_cycle_length = pox_info.reward_cycle_length;
    let pox_cycle_position = effective_height % pox_cycle_length;

    let pox_contract_id = pox_info.contract_id;

    // Detect pox contract transition (e.g. pox-4 → pox-5). When the active
    // contract changes, stacking state resets and we must re-stack immediately
    // rather than waiting for the normal cycle-position trigger.
    let pox_transitioned = !last_pox_contract.is_empty() && *last_pox_contract != pox_contract_id;
    if pox_transitioned {
        let _ = devnet_event_tx.send(DevnetEvent::info(format!(
            "PoX contract changed from {} to {}, re-submitting stacking orders",
            last_pox_contract, pox_contract_id
        )));
    }
    *last_pox_contract = pox_contract_id.clone();

    if !pox_transitioned && pox_cycle_position != 10 {
        return None;
    }

    let pox_version = pox_contract_id
        .rsplit('-')
        .next()
        .and_then(|version| version.parse().ok())
        .unwrap_or(1); // pox 1 contract is `pox.clar`

    let mut transactions = 0;
    for (i, pox_stacking_order) in devnet_config.pox_stacking_orders.iter().enumerate() {
        // On pox transition, re-stack all active orders as new stacks (not extends).
        // The new pox contract has no prior stacking state.
        if !pox_transitioned && !should_publish_stacking_orders(&current_cycle, pox_stacking_order)
        {
            continue;
        }

        // if the is not the first cycle of this stacker, then stacking order will be extended
        let extend_stacking =
            !pox_transitioned && current_cycle != pox_stacking_order.start_at_cycle - 1;
        if extend_stacking && !pox_stacking_order.auto_extend.unwrap_or_default() {
            continue;
        }

        let Some(account) = accounts
            .iter()
            .find(|e| e.label == pox_stacking_order.wallet)
            .cloned()
        else {
            continue;
        };

        transactions += 1;

        let stx_amount = pox_info.next_cycle.min_threshold_ustx * pox_stacking_order.slots;

        let node_rpc_url_moved = node_rpc_url.clone();
        let pox_contract_id_moved = pox_contract_id.clone();
        let btc_address_moved = pox_stacking_order.btc_address.clone();
        let duration = pox_stacking_order.duration;

        let signer_key =
            devnet_config.stacks_signers_keys[i % devnet_config.stacks_signers_keys.len()].clone();

        let stacking_order_index = i;
        // pox-5 initial staking requires a bit of a wait for the mined txn
        let needs_deploy_wait = pox_version >= 5 && !extend_stacking;
        let devnet_event_tx_moved = devnet_event_tx.clone();
        let stacking_result =
            hiro_system_kit::thread_named("Stacking orders handler").spawn(move || {
                let default_fee = fee_rate * 1000;
                let stacks_rpc = StacksRpc::new(&node_rpc_url_moved);
                let nonce = stacks_rpc
                    .get_nonce(&account.stx_address)
                    .map_err(|e| format!("{e}"))?;

                let (_, _, account_secret_key) = clarinet_files::compute_addresses(
                    &account.mnemonic,
                    &account.derivation,
                    &StacksNetwork::Devnet.get_networks(),
                );

                let secret_key_bytes = hex_bytes(&account_secret_key).unwrap();

                if pox_version >= 5 {
                    publish_pox5_stacking_transactions(Pox5StackingTxns {
                        stacks_rpc: &stacks_rpc,
                        pox_contract_id: &pox_contract_id_moved,
                        secret_key_bytes: &secret_key_bytes,
                        signer_key: &signer_key,
                        nonce,
                        fee: default_fee,
                        stacking_order_index,
                        extend_stacking,
                        stx_amount,
                        duration,
                        bitcoin_block_height,
                        stx_address: &account.stx_address,
                    })
                } else {
                    let (method, arguments) = get_stacking_tx_method_and_args(
                        pox_version,
                        bitcoin_block_height,
                        current_cycle.into(),
                        &signer_key,
                        extend_stacking,
                        &btc_address_moved,
                        stx_amount,
                        duration,
                        stacking_order_index.try_into().unwrap(),
                    );

                    let tx = stacks_rpc_client::crypto::build_contract_call_transaction(
                        pox_contract_id_moved,
                        method,
                        arguments,
                        nonce,
                        default_fee,
                        &secret_key_bytes,
                    );

                    stacks_rpc
                        .post_transaction(&tx)
                        .map(|_| ())
                        .map_err(|e| format!("{e}"))
                }
            });

        if needs_deploy_wait {
            // Don't block the coordinator — let the thread report its own result.
            match stacking_result {
                Ok(handle) => {
                    let _ =
                        hiro_system_kit::thread_named("Stacking orders monitor").spawn(move || {
                            match handle.join() {
                                Ok(Ok(_)) => {
                                    let _ = devnet_event_tx_moved.send(DevnetEvent::success(
                                        format!("Stacking order for {stx_amount} µSTX submitted"),
                                    ));
                                }
                                Ok(Err(e)) => {
                                    let _ = devnet_event_tx_moved
                                        .send(DevnetEvent::error(format!("Unable to stack: {e}")));
                                }
                                Err(_) => {
                                    let _ = devnet_event_tx_moved.send(DevnetEvent::error(
                                        "Stacking order thread panicked".to_string(),
                                    ));
                                }
                            }
                        });
                }
                Err(e) => {
                    let _ = devnet_event_tx.send(DevnetEvent::error(format!(
                        "Unable to spawn stacking thread: {e}"
                    )));
                }
            }
        } else {
            match stacking_result {
                Ok(result) => {
                    if let Ok(result) = result.join() {
                        match result {
                            Ok(_) => {
                                let _ = devnet_event_tx.send(DevnetEvent::success(format!(
                                    "Stacking order for {stx_amount} µSTX submitted"
                                )));
                            }
                            Err(e) => {
                                let _ = devnet_event_tx
                                    .send(DevnetEvent::error(format!("Unable to stack: {e}")));
                            }
                        }
                    };
                }
                Err(e) => {
                    let _ =
                        devnet_event_tx.send(DevnetEvent::error(format!("Unable to stack: {e}")));
                }
            }
        }
    }
    if transactions > 0 {
        Some(transactions)
    } else {
        None
    }
}

fn fund_genesis_account(
    devnet_event_tx: &Sender<DevnetEvent>,
    services_map_hosts: &ServicesMapHosts,
    accounts: &[AccountConfig],
    fee_rate: u64,
    boot_completed: &Arc<AtomicBool>,
) {
    let Some(deployer) = accounts
        .iter()
        .find(|account| account.label == "deployer")
        .cloned()
    else {
        let _ = devnet_event_tx.send(DevnetEvent::warning(
            "No deployer account: skipping sBTC funding".to_string(),
        ));
        return;
    };
    let (_, _, deployer_secret_key) = clarinet_files::compute_addresses(
        &deployer.mnemonic,
        &deployer.derivation,
        &StacksNetwork::Devnet.get_networks(),
    );

    let accounts_moved = accounts.to_vec();
    let devnet_event_tx_moved = devnet_event_tx.clone();
    let stacks_node_host_moved = services_map_hosts.stacks_node_host.clone();
    let boot_completed_moved = Arc::clone(boot_completed);

    let _ = hiro_system_kit::thread_named("sBTC funding handler").spawn(move || {
        while !boot_completed_moved.load(Ordering::SeqCst) {
            std::thread::sleep(std::time::Duration::from_secs(3));
        }
        let stacks_rpc = StacksRpc::new(&format!("http://{stacks_node_host_moved}"));
        if let Err(e) = fund_accounts(
            &stacks_rpc,
            &deployer,
            &deployer_secret_key,
            &accounts_moved,
            fee_rate,
            &devnet_event_tx_moved,
        ) {
            let _ = devnet_event_tx_moved.send(DevnetEvent::error(e));
        }
    });
}

fn fund_accounts(
    stacks_rpc: &StacksRpc,
    deployer: &AccountConfig,
    deployer_secret_key: &str,
    accounts: &[AccountConfig],
    fee_rate: u64,
    devnet_event_tx: &Sender<DevnetEvent>,
) -> Result<(), String> {
    // Deployed by this run or carried by the snapshot; absent without sBTC requirements.
    if !is_contract_published(stacks_rpc, &deployer.stx_address, "sbtc-deposit")? {
        return Ok(());
    }

    let info = stacks_rpc
        .call_with_retry(|client| client.get_info(), 5)
        .map_err(|e| format!("Failed to retrieve info: {e}"))?;
    let burn_height_number = info.burn_block_height as u32;
    let burn_height = ClarityValue::UInt(burn_height_number.into());

    let sortition = stacks_rpc
        .call_with_retry(|client| client.get_sortition(burn_height_number), 5)
        .map_err(|e| format!("Failed to retrieve sortition: {e}"))?;
    let burn_block_hash = ClarityValue::buff_from(sortition.burn_block_hash.0.to_vec()).unwrap();

    let mut deployer_nonce = stacks_rpc
        .call_with_retry(|client| client.get_nonce(&deployer.stx_address), 5)
        .map_err(|e| format!("Failed to retrieve nonce: {e}"))?;

    let contract_id = format!("{}.sbtc-deposit", deployer.stx_address);
    let mut nb_of_founded_accounts = 0;

    for account in accounts {
        let held = match sbtc_balance_of(stacks_rpc, deployer, account) {
            Ok(held) => held,
            Err(e) => {
                // Skip rather than mint on top of a balance we could not read.
                let _ = devnet_event_tx.send(DevnetEvent::error(e));
                continue;
            }
        };
        let configured = u128::from(account.sbtc_balance);
        let Some(shortfall) = configured.checked_sub(held).filter(|amount| *amount > 0) else {
            if held > configured {
                let _ = devnet_event_tx.send(DevnetEvent::warning(format!(
                    "{} already holds more sBTC than configured; devnet cannot lower it",
                    account.stx_address
                )));
            }
            continue;
        };
        if shortfall < SBTC_DUST_LIMIT {
            let _ = devnet_event_tx.send(DevnetEvent::warning(format!(
                "{} is {shortfall} short of its configured sBTC, below the dust limit of {SBTC_DUST_LIMIT}",
                account.stx_address
            )));
            continue;
        }
        let args = vec![
            ClarityValue::buff_from(genesis_deposit_id("deposit", account)).unwrap(),
            ClarityValue::UInt(1),
            ClarityValue::UInt(shortfall),
            ClarityValue::Principal(PrincipalData::parse(&account.stx_address).unwrap()),
            burn_block_hash.clone(),
            burn_height.clone(),
            ClarityValue::buff_from(genesis_deposit_id("sweep", account)).unwrap(),
        ];
        let tx = stacks_rpc_client::crypto::build_contract_call_transaction(
            contract_id.clone(),
            "complete-deposit-wrapper".to_string(),
            args,
            deployer_nonce,
            fee_rate * 1000,
            &hex_bytes(deployer_secret_key).unwrap(),
        );
        match stacks_rpc.post_transaction(&tx) {
            Ok(_) => {
                deployer_nonce += 1;
                nb_of_founded_accounts += 1;
            }
            Err(e) => {
                let _ = devnet_event_tx.send(DevnetEvent::error(format!(
                    "Unable to fund {}: {}",
                    account.stx_address, e
                )));
            }
        }
    }
    let _ = devnet_event_tx.send(DevnetEvent::info(format!(
        "Funded {nb_of_founded_accounts} accounts with sBTC"
    )));
    Ok(())
}

/// Funding mints only the shortfall, topping an account up to at least its configured
/// balance. An excess cannot be removed, and a shortfall under the dust limit cannot
/// be minted; both are reported rather than applied.
fn sbtc_balance_of(
    stacks_rpc: &StacksRpc,
    deployer: &AccountConfig,
    account: &AccountConfig,
) -> Result<u128, String> {
    let recipient = PrincipalData::parse(&account.stx_address)
        .map_err(|e| format!("invalid address {}: {e}", account.stx_address))?;
    let balance = stacks_rpc
        .call_with_retry(
            |client| {
                client.call_read_only_fn(
                    &deployer.stx_address,
                    "sbtc-token",
                    "get-balance",
                    vec![ClarityValue::Principal(recipient.clone())],
                    &deployer.stx_address,
                )
            },
            5,
        )
        .map_err(|e| {
            format!(
                "unable to read the sBTC balance of {}: {e}",
                account.stx_address
            )
        })?;
    match balance {
        ClarityValue::Response(response) if response.committed => match *response.data {
            ClarityValue::UInt(held) => Ok(held),
            _ => Err("sbtc-token returned a non-integer balance".to_string()),
        },
        _ => Err("sbtc-token returned an unexpected balance response".to_string()),
    }
}

/// Distinct per recipient and amount, so an identical re-run replays and
/// `sbtc-deposit` rejects it. A backstop; the balance read above is the real guard.
fn genesis_deposit_id(purpose: &str, account: &AccountConfig) -> Vec<u8> {
    let seed = format!(
        "clarinet-devnet-{purpose}-{}-{}",
        account.stx_address, account.sbtc_balance
    );
    Sha256Sum::from_data(seed.as_bytes()).as_bytes().to_vec()
}

pub fn invalidate_bitcoin_chain_tip(
    _bitcoin_node_host: &str,
    _bitcoin_node_username: &str,
    _bitcoin_node_password: &str,
) {
    unimplemented!()
}

pub async fn mine_bitcoin_block(
    bitcoin_node_host: &str,
    bitcoin_node_username: &str,
    bitcoin_node_password: &str,
    miner_btc_address: &str,
) -> Result<(), String> {
    let miner_address = Address::from_str(miner_btc_address).unwrap();
    let _ = reqwest::Client::builder()
        .timeout(Duration::from_secs(2))
        .build()
        .expect("Unable to build http client")
        .post(format!("http://{bitcoin_node_host}"))
        .basic_auth(bitcoin_node_username, Some(bitcoin_node_password))
        .header("Content-Type", "application/json")
        .header("Host", bitcoin_node_host)
        .json(&serde_json::json!({
            "jsonrpc": "1.0",
            "id": "stacks-network",
            "method": "generatetoaddress",
            "params": [json!(1), json!(miner_address)]
        }))
        .send()
        .await
        .map_err(|e| format!("unable to send request ({e})"))?
        .json::<bitcoincore_rpc::jsonrpc::Response>()
        .await
        .map_err(|e| format!("unable to generate bitcoin block: ({e})"))?;
    Ok(())
}

/// Holds only the activation block until older publishes are confirmed.
pub struct BootMiningGate {
    epoch_4_1: Option<u64>,
    pre_epoch41_publishes_completed: AtomicBool,
    deferred: tokio::sync::Mutex<bool>,
}

impl BootMiningGate {
    async fn mine(
        &self,
        bitcoin_node_host: &str,
        bitcoin_node_username: &str,
        bitcoin_node_password: &str,
        miner_btc_address: &str,
    ) -> Result<(), String> {
        // The observer can lag Bitcoin, and both boot and controller paths can mine.
        let mut deferred = self.deferred.lock().await;
        if let Some(activation) = self.epoch_4_1 {
            if !self.pre_epoch41_publishes_completed.load(Ordering::SeqCst) {
                let response = reqwest::Client::builder()
                    .timeout(Duration::from_secs(2))
                    .build()
                    .map_err(|e| format!("unable to build bitcoin RPC client: {e}"))?
                    .post(format!("http://{bitcoin_node_host}"))
                    .basic_auth(bitcoin_node_username, Some(bitcoin_node_password))
                    .json(&json!({
                        "jsonrpc": "1.0",
                        "id": "stacks-network",
                        "method": "getblockcount",
                        "params": [],
                    }))
                    .send()
                    .await
                    .map_err(|e| format!("unable to read bitcoin height: {e}"))?
                    .json::<serde_json::Value>()
                    .await
                    .map_err(|e| format!("unable to parse bitcoin height: {e}"))?;
                let height = response["result"]
                    .as_u64()
                    .ok_or_else(|| format!("unable to read bitcoin height: {response}"))?;
                if height.checked_add(1) == Some(activation) {
                    *deferred = true;
                    return Ok(());
                }
            }
        }
        mine_bitcoin_block(
            bitcoin_node_host,
            bitcoin_node_username,
            bitcoin_node_password,
            miner_btc_address,
        )
        .await
    }
}

async fn handle_bitcoin_mining(
    mining_command_rx: Receiver<BitcoinMiningCommand>,
    config: &DevnetEventObserverConfig,
    devnet_event_tx: &Sender<DevnetEvent>,
    mining_gate: &Arc<BootMiningGate>,
) {
    let stop_miner = Arc::new(AtomicBool::new(false));
    loop {
        let command = match mining_command_rx.recv() {
            Ok(cmd) => cmd,
            Err(e) => {
                print!("{} {}", yellow!("unexpected error:"), e);
                break;
            }
        };
        match command {
            BitcoinMiningCommand::Start => {
                stop_miner.store(false, Ordering::SeqCst);
                let stop_miner_reader = stop_miner.clone();
                let devnet_event_tx_moved = devnet_event_tx.clone();
                let config_moved = config.clone();
                let mining_gate = mining_gate.clone();
                let _ = hiro_system_kit::thread_named("Bitcoin mining runloop").spawn(move || {
                    let rt = hiro_system_kit::create_basic_runtime();
                    loop {
                        std::thread::sleep(std::time::Duration::from_millis(
                            config_moved
                                .devnet_config
                                .bitcoin_controller_block_time
                                .into(),
                        ));
                        if stop_miner_reader.load(Ordering::SeqCst) {
                            break;
                        }
                        let res = rt.block_on(mining_gate.mine(
                            &config_moved.services_map_hosts.bitcoin_node_host,
                            &config_moved.devnet_config.bitcoin_node_username,
                            &config_moved.devnet_config.bitcoin_node_password,
                            &config_moved.devnet_config.miner_btc_address,
                        ));
                        if let Err(e) = res {
                            let _ = devnet_event_tx_moved.send(DevnetEvent::error(e));
                        }
                    }
                });
            }
            BitcoinMiningCommand::Pause => {
                stop_miner.store(true, Ordering::SeqCst);
            }
            BitcoinMiningCommand::Mine => {
                let res = mining_gate
                    .mine(
                        &config.services_map_hosts.bitcoin_node_host,
                        &config.devnet_config.bitcoin_node_username,
                        &config.devnet_config.bitcoin_node_password,
                        &config.devnet_config.miner_btc_address,
                    )
                    .await;
                if let Err(e) = res {
                    let _ = devnet_event_tx.send(DevnetEvent::error(e));
                }
            }
            BitcoinMiningCommand::InvalidateChainTip => {
                invalidate_bitcoin_chain_tip(
                    &config.services_map_hosts.bitcoin_node_host,
                    config.devnet_config.bitcoin_node_username.as_str(),
                    config.devnet_config.bitcoin_node_password.as_str(),
                );
            }
        }
    }
}

struct Pox5StackingTxns<'a> {
    stacks_rpc: &'a StacksRpc,
    pox_contract_id: &'a str,
    secret_key_bytes: &'a [u8],
    signer_key: &'a StacksPrivateKey,
    nonce: u64,
    fee: u64,
    stacking_order_index: usize,
    extend_stacking: bool,
    stx_amount: u64,
    duration: u32,
    bitcoin_block_height: u32,
    stx_address: &'a str,
}
/// Publishes the pox-5 stacking transactions for a single stacking order.
///
/// For the initial stake (not extending), this submits three sequential transactions:
/// 1. Deploy the signer-manager contract
/// 2. Call `register-self` on the signer-manager (grants signer key + registers)
/// 3. Call `pox-5.stake`
///
/// For extensions (`stake-update`), only one transaction is submitted.
fn publish_pox5_stacking_transactions(
    Pox5StackingTxns {
        stacks_rpc,
        pox_contract_id,
        secret_key_bytes,
        signer_key,
        mut nonce,
        fee,
        stacking_order_index,
        extend_stacking,
        stx_amount,
        duration,
        bitcoin_block_height,
        stx_address,
    }: Pox5StackingTxns,
) -> Result<(), String> {
    let signer_pub_key = StacksPublicKey::from_private(signer_key);
    let contract_name = pox5_signer_manager_name(stacking_order_index);
    let signer_manager_principal = PrincipalData::parse(&format!("{stx_address}.{contract_name}"))
        .expect("Invalid signer-manager principal");
    let signer_manager_cv = ClarityValue::Principal(signer_manager_principal.clone());

    if extend_stacking {
        // For extensions, submit a single stake-update transaction.
        // Uses the same signer-manager for both old and new.
        let arguments = vec![
            signer_manager_cv.clone(),           // signer-manager
            signer_manager_cv,                   // old-signer-manager
            ClarityValue::UInt(duration.into()), // cycles-to-extend
            ClarityValue::UInt(0),               // amount-increase (keep same amount)
            ClarityValue::none(),                // signer-calldata
        ];
        let tx = stacks_rpc_client::crypto::build_contract_call_transaction(
            pox_contract_id.to_string(),
            "stake-update".to_string(),
            arguments,
            nonce,
            fee,
            secret_key_bytes,
        );
        stacks_rpc
            .post_transaction(&tx)
            .map_err(|e| format!("{e}"))?;
        return Ok(());
    }

    // Initial stake: deploy signer-manager, register, then stake.

    // Step 1: Deploy the signer-manager contract
    let deploy_tx = stacks_rpc_client::crypto::build_contract_publish_transaction(
        &contract_name,
        POX5_SIGNER_MANAGER_SOURCE,
        None,
        nonce,
        fee,
        secret_key_bytes,
    );
    stacks_rpc
        .post_transaction(&deploy_tx)
        .map_err(|e| format!("{e}"))?;
    nonce += 1;

    // Wait for the signer-manager contract to be deployed on-chain.
    // The node rejects contract-call transactions if the target contract
    // is only in the mempool and not yet mined.
    let contract_url = format!(
        "{}/v2/contracts/source/{stx_address}/{contract_name}",
        stacks_rpc.url
    );
    let mut contract_deployed = false;
    for _ in 0..60 {
        std::thread::sleep(std::time::Duration::from_secs(2));
        if let Ok(resp) = reqwest::blocking::get(&contract_url) {
            if resp.status().is_success() {
                contract_deployed = true;
                break;
            }
        }
    }
    if !contract_deployed {
        return Err(format!(
            "Timed out waiting for signer-manager contract {stx_address}.{contract_name} to be mined"
        ));
    }

    // Step 2: Call register-self on the signer-manager contract.
    // This grants the signer key and registers the signer in pox-5.
    let auth_id: u128 = stacking_order_index.try_into().unwrap();
    let grant_sig = make_pox_5_signer_grant_signature(
        &signer_manager_principal,
        auth_id,
        CHAIN_ID_TESTNET,
        signer_key,
    )
    .expect("Unable to make pox-5 signer grant signature");

    let register_args = vec![
        signer_manager_cv.clone(), // signer-manager (self)
        ClarityValue::buff_from(signer_pub_key.to_bytes()).unwrap(), // signer-key
        ClarityValue::UInt(auth_id), // auth-id
        ClarityValue::buff_from(grant_sig.to_rsv()).unwrap(), // signer-sig
    ];
    let register_tx = stacks_rpc_client::crypto::build_contract_call_transaction(
        format!("{stx_address}.{contract_name}"),
        "register-self".to_string(),
        register_args,
        nonce,
        fee,
        secret_key_bytes,
    );
    stacks_rpc
        .post_transaction(&register_tx)
        .map_err(|e| format!("{e}"))?;
    nonce += 1;

    // Step 3: Call pox-5.stake
    let burn_block_height: u128 = (bitcoin_block_height - 1).into();
    let stake_args = vec![
        signer_manager_cv,                     // signer-manager
        ClarityValue::UInt(stx_amount.into()), // amount-ustx
        ClarityValue::UInt(duration.into()),   // num-cycles
        ClarityValue::UInt(burn_block_height), // start-burn-ht
        ClarityValue::none(),                  // signer-calldata
    ];
    let stake_tx = stacks_rpc_client::crypto::build_contract_call_transaction(
        pox_contract_id.to_string(),
        "stake".to_string(),
        stake_args,
        nonce,
        fee,
        secret_key_bytes,
    );
    stacks_rpc
        .post_transaction(&stake_tx)
        .map_err(|e| format!("{e}"))?;
    Ok(())
}

/// Contract name for the per-stacker signer-manager deployed during pox-5 stacking.
fn pox5_signer_manager_name(stacking_order_index: usize) -> String {
    format!("pox5-signer-{stacking_order_index}")
}

/// Minimal signer-manager contract implementing pox-5's signer-manager-trait.
///
/// This is a copy of `pox5_signer_manager_source()` from stacks-core
/// (`stacks-node/src/tests/signer/v0/mod.rs`). That function is `pub(crate)`
/// so we cannot import it directly. If the trait definition in pox-5.clar
/// changes, this source must be updated to match.
const POX5_SIGNER_MANAGER_SOURCE: &str = r#"
(impl-trait 'ST000000000000000000002AMW42H.pox-5.signer-manager-trait)
(use-trait signer-manager-trait 'ST000000000000000000002AMW42H.pox-5.signer-manager-trait)

(define-public (validate-stake!
        (staker principal)
        (first-index uint)
        (num-indexes uint)
        (amount-ustx uint)
        (amount-sats uint)
        (is-bond bool)
        (signer-calldata (optional (buff 500)))
    )
    (ok true)
)

(define-public (checkpoint-staker
        (staker principal)
        (first-index uint)
        (num-indexes uint)
        (is-bond bool)
    )
    (ok true)
)

(define-public (register-self
        (signer-manager <signer-manager-trait>)
        (signer-key (buff 33))
        (auth-id uint)
        (signer-sig (buff 65))
    )
    (as-contract? ()
        (try! (contract-call? 'ST000000000000000000002AMW42H.pox-5 grant-signer-key
            signer-key current-contract auth-id signer-sig
        ))
        (try! (contract-call? 'ST000000000000000000002AMW42H.pox-5 register-signer
            signer-manager signer-key
        ))
    )
)
"#;

fn get_stacking_tx_method_and_args(
    pox_version: u32,
    bitcoin_block_height: u32,
    cycle: u128,
    signer_key: &StacksPrivateKey,
    extend_stacking: bool,
    btc_address: &str,
    stx_amount: u64,
    duration: u32,
    auth_id: u128,
) -> (String, Vec<ClarityValue>) {
    let addr_bytes = base58::decode(btc_address).expect("Unable to get bytes from btc address");
    let pox_addr_tuple = ClarityValue::Tuple(
        TupleData::from_data(vec![
            (
                ClarityName::try_from("version".to_owned()).unwrap(),
                ClarityValue::buff_from_byte(AddressHashMode::SerializeP2PKH as u8),
            ),
            (
                ClarityName::try_from("hashbytes".to_owned()).unwrap(),
                ClarityValue::Sequence(SequenceData::Buffer(BuffData {
                    data: Hash160::from_bytes(&addr_bytes[1..21])
                        .unwrap()
                        .as_bytes()
                        .to_vec(),
                })),
            ),
        ])
        .unwrap(),
    );

    let burn_block_height: u128 = (bitcoin_block_height - 1).into();

    let method = if extend_stacking {
        "stack-extend"
    } else {
        "stack-stx"
    };

    let pox_addr = PoxAddress::try_from_pox_tuple(false, &pox_addr_tuple).unwrap();
    let mut arguments = if extend_stacking {
        vec![ClarityValue::UInt(duration.into()), pox_addr_tuple]
    } else {
        vec![
            ClarityValue::UInt(stx_amount.into()),
            pox_addr_tuple,
            ClarityValue::UInt(burn_block_height),
            ClarityValue::UInt(duration.into()),
        ]
    };

    if pox_version >= 4 {
        // extra arguments for pox-4 (for both stack-stx and stack-extend)
        //   (signer-sig (optional (buff 65)))
        //   (signer-key (buff 33))
        //   (max-amount uint)
        //   (auth-id uint)
        let topic = if extend_stacking {
            Pox4SignatureTopic::StackExtend
        } else {
            Pox4SignatureTopic::StackStx
        };

        let signature = make_pox_4_signer_key_signature(
            &pox_addr,
            signer_key,
            cycle,
            &topic,
            CHAIN_ID_TESTNET,
            duration.into(),
            stx_amount.into(),
            auth_id,
        )
        .expect("Unable to make pox 4 signature");

        let signer_sig = signature.to_rsv();

        let pub_key = StacksPublicKey::from_private(signer_key);
        arguments.push(ClarityValue::some(ClarityValue::buff_from(signer_sig).unwrap()).unwrap());
        arguments.push(ClarityValue::buff_from(pub_key.to_bytes()).unwrap());
        arguments.push(ClarityValue::UInt(stx_amount.into()));
        arguments.push(ClarityValue::UInt(auth_id));
    };

    (method.to_string(), arguments)
}

async fn export_stacks_api_events(
    config: &DevnetEventObserverConfig,
    global_snapshot_dir: &Path,
    devnet_event_tx: &Sender<DevnetEvent>,
) -> Result<(), String> {
    let container_name = &config.stacks_api_container_name;

    let _ = devnet_event_tx.send(DevnetEvent::info(
        "Exporting Stacks API events...".to_string(),
    ));

    let docker = &config.docker_client;
    exec_in_container(
        docker,
        container_name,
        &[
            "node",
            "/app/lib/index.js",
            "export-events",
            "--file",
            STACKS_API_EVENTS_FILE,
            "--overwrite-file",
        ],
    )
    .await
    .map_err(|e| format!("Export command failed: {e}"))?;

    let export_path = global_snapshot_dir.join("events_export");
    fs::create_dir_all(&export_path)
        .map_err(|e| format!("unable to create events export directory: {e:?}"))?;

    copy_file_from_container(
        docker,
        container_name,
        STACKS_API_EVENTS_FILE,
        &export_path.join("events_cache.tsv"),
    )
    .await
    .map_err(|e| format!("Failed to copy events file: {e}"))?;

    let _ = devnet_event_tx.send(DevnetEvent::success(
        "Successfully exported Stacks API events".to_string(),
    ));

    Ok(())
}

#[cfg(test)]
mod tests_stacking_orders {

    use super::*;

    fn build_pox_stacking_order(duration: u32, start_at_cycle: u32) -> PoxStackingOrder {
        PoxStackingOrder {
            duration,
            start_at_cycle,
            wallet: "wallet_1".to_string(),
            slots: 1,
            btc_address: "address_1".to_string(),
            auto_extend: Some(true),
        }
    }

    #[test]
    fn test_should_publish_stacking_orders_basic() {
        let pox_stacking_order = build_pox_stacking_order(12, 6);

        // cycle just before start_at_cycle
        assert!(should_publish_stacking_orders(&5, &pox_stacking_order));
        // cycle before start_at_cycle + duration
        assert!(should_publish_stacking_orders(&17, &pox_stacking_order),);
        // cycle before start_at_cycle + duration * 42
        assert!(should_publish_stacking_orders(&509, &pox_stacking_order));
        // cycle equal to start_at_cycle
        assert!(!should_publish_stacking_orders(&6, &pox_stacking_order));
        // cycle after start_at_cycle
        assert!(!should_publish_stacking_orders(&8, &pox_stacking_order));
    }

    #[test]
    fn test_should_publish_stacking_orders_edge_cases() {
        // duration is one cycle
        let pox_stacking_order = build_pox_stacking_order(1, 4);
        assert!(!should_publish_stacking_orders(&2, &pox_stacking_order));

        for i in 3..=20 {
            assert!(should_publish_stacking_orders(&i, &pox_stacking_order));
        }
        // duration is low and start_at_cycle is high
        let pox_stacking_order = build_pox_stacking_order(2, 100);
        for i in 0..=98 {
            assert!(!should_publish_stacking_orders(&i, &pox_stacking_order));
        }
        assert!(should_publish_stacking_orders(&99, &pox_stacking_order));
        assert!(!should_publish_stacking_orders(&100, &pox_stacking_order));
        assert!(should_publish_stacking_orders(&101, &pox_stacking_order));
    }
}

#[cfg(test)]
mod test_rpc_client {
    use clarinet_files::DEFAULT_DERIVATION_PATH;
    use stacks_rpc_client::mock_stacks_rpc::MockStacksRpc;
    use stacks_rpc_client::rpc_client::{NodeInfo, RpcError};

    use super::*;

    const TEST_DEPLOYER_ADDRESS: &str = "ST2JHG361ZXG51QTKY2NQCVBPPRRE2KZB1HR05NNC";

    fn test_deployer() -> AccountConfig {
        AccountConfig {
            label: "deployer".to_string(),
            mnemonic: "cycle puppy glare enroll cost improve round trend wrist mushroom scorpion tower claim oppose clever elephant dinosaur eight problem before frozen dune wagon high".to_string(),
            derivation: DEFAULT_DERIVATION_PATH.to_string(),
            balance: 10000000,
            sbtc_balance: 100000000,
            stx_address: TEST_DEPLOYER_ADDRESS.to_string(),
            btc_address: "mvZtbibDAAA3WLpY7zXXFqRa3T4XSknBX7".to_string(),
            is_mainnet: false,
        }
    }

    fn test_services_map_hosts(mock_url: &str) -> ServicesMapHosts {
        ServicesMapHosts {
            stacks_node_host: mock_url.trim_prefix("http://").to_string(),
            bitcoin_node_host: "localhost".to_string(),
            bitcoin_explorer_host: "localhost".to_string(),
            stacks_explorer_host: "localhost".to_string(),
            postgres_host: "localhost".to_string(),
        }
    }

    fn collect_events(
        rx: &Receiver<DevnetEvent>,
        expected: usize,
        timeout: Duration,
    ) -> Vec<DevnetEvent> {
        let deadline = std::time::Instant::now() + timeout;
        let mut events = Vec::new();
        while events.len() < expected {
            match rx.recv_timeout(deadline.saturating_duration_since(std::time::Instant::now())) {
                Ok(event) => events.push(event),
                Err(_) => break,
            }
        }
        events
    }

    #[test]
    fn test_fund_genesis_account_skips_already_funded() {
        let mut stacks_rpc = MockStacksRpc::new();
        let deposit_contract_mock =
            stacks_rpc.get_contract_source_mock(TEST_DEPLOYER_ADDRESS, "sbtc-deposit");
        // test_deployer is configured for 100_000_000 and already holds more.
        let balance_mock = stacks_rpc.sbtc_balance_mock(TEST_DEPLOYER_ADDRESS, 1_000_000_000);
        let info_mock = stacks_rpc.get_info_mock(NodeInfo {
            burn_block_height: 100,
            stacks_tip_height: 47,
            ..Default::default()
        });
        let sortition_mock = stacks_rpc.get_sortition_mock(100);
        let nonce_mock = stacks_rpc.get_nonce_mock(TEST_DEPLOYER_ADDRESS, 0);

        let (devnet_event_tx, devnet_event_rx) = channel();
        let boot_completed = Arc::new(AtomicBool::new(true));

        fund_genesis_account(
            &devnet_event_tx,
            &test_services_map_hosts(&stacks_rpc.url),
            &[test_deployer()],
            10,
            &boot_completed,
        );

        let received_events = collect_events(&devnet_event_rx, 2, Duration::from_secs(3));

        assert!(
            received_events.iter().any(|event| matches!(
                event,
                DevnetEvent::Log(msg) if msg.message.contains("Funded 0 accounts")
            )),
            "an already-funded account should not be funded again, got: {received_events:?}"
        );
        deposit_contract_mock.assert();
        balance_mock.assert();
        info_mock.assert();
        sortition_mock.assert();
        nonce_mock.assert();
    }

    /// Top up to the configured balance, rather than minting it again on top.
    #[test]
    fn test_fund_genesis_account_mints_only_the_shortfall() {
        let mut stacks_rpc = MockStacksRpc::new();
        let _deposit_contract =
            stacks_rpc.get_contract_source_mock(TEST_DEPLOYER_ADDRESS, "sbtc-deposit");
        // test_deployer is configured for 100_000_000 and already holds 40_000_000.
        let balance_mock = stacks_rpc.sbtc_balance_mock(TEST_DEPLOYER_ADDRESS, 40_000_000);
        let _info = stacks_rpc.get_info_mock(NodeInfo {
            burn_block_height: 100,
            stacks_tip_height: 47,
            ..Default::default()
        });
        let _sortition = stacks_rpc.get_sortition_mock(100);
        let _nonce = stacks_rpc.get_nonce_mock(TEST_DEPLOYER_ADDRESS, 0);
        let shortfall_mock = stacks_rpc.tx_carrying_amount_mock(60_000_000, "0xdeadbeef");

        let (devnet_event_tx, devnet_event_rx) = channel();
        fund_genesis_account(
            &devnet_event_tx,
            &test_services_map_hosts(&stacks_rpc.url),
            &[test_deployer()],
            10,
            &Arc::new(AtomicBool::new(true)),
        );

        let received_events = collect_events(&devnet_event_rx, 1, Duration::from_secs(3));
        assert!(
            received_events.iter().any(|event| matches!(
                event,
                DevnetEvent::Log(msg) if msg.message.contains("Funded 1 accounts")
            )),
            "the account should be topped up"
        );
        balance_mock.assert();
        // Only matches a deposit of exactly the missing 60_000_000.
        shortfall_mock.assert();
    }

    /// Lowering a target to zero is still a target: the excess must be reported.
    #[test]
    fn test_fund_genesis_account_reports_an_excess_against_a_zero_target() {
        let mut stacks_rpc = MockStacksRpc::new();
        let _deposit_contract =
            stacks_rpc.get_contract_source_mock(TEST_DEPLOYER_ADDRESS, "sbtc-deposit");
        let _balance = stacks_rpc.sbtc_balance_mock(TEST_DEPLOYER_ADDRESS, 1_000_000_000);
        let _info = stacks_rpc.get_info_mock(NodeInfo {
            burn_block_height: 100,
            stacks_tip_height: 47,
            ..Default::default()
        });
        let _sortition = stacks_rpc.get_sortition_mock(100);
        let _nonce = stacks_rpc.get_nonce_mock(TEST_DEPLOYER_ADDRESS, 0);
        let broadcast_mock = stacks_rpc.get_tx_mock("0xdeadbeef").expect(0);

        let account = AccountConfig {
            sbtc_balance: 0,
            ..test_deployer()
        };
        let (devnet_event_tx, devnet_event_rx) = channel();
        fund_genesis_account(
            &devnet_event_tx,
            &test_services_map_hosts(&stacks_rpc.url),
            &[account],
            10,
            &Arc::new(AtomicBool::new(true)),
        );

        let received_events = collect_events(&devnet_event_rx, 2, Duration::from_secs(5));
        assert!(
            received_events.iter().any(|event| matches!(
                event,
                DevnetEvent::Log(msg) if msg.message.contains("cannot lower it")
            )),
            "the excess should be reported, got: {received_events:?}"
        );
        broadcast_mock.assert();
    }

    /// A shortfall the deposit contract would reject as dust must not be broadcast.
    #[test]
    fn test_fund_genesis_account_skips_a_sub_dust_shortfall() {
        let mut stacks_rpc = MockStacksRpc::new();
        let _deposit_contract =
            stacks_rpc.get_contract_source_mock(TEST_DEPLOYER_ADDRESS, "sbtc-deposit");
        // test_deployer is configured for 100_000_000 and is 100 short, under the 546 limit.
        let _balance = stacks_rpc.sbtc_balance_mock(TEST_DEPLOYER_ADDRESS, 99_999_900);
        let _info = stacks_rpc.get_info_mock(NodeInfo {
            burn_block_height: 100,
            stacks_tip_height: 47,
            ..Default::default()
        });
        let _sortition = stacks_rpc.get_sortition_mock(100);
        let _nonce = stacks_rpc.get_nonce_mock(TEST_DEPLOYER_ADDRESS, 0);
        let broadcast_mock = stacks_rpc.get_tx_mock("0xdeadbeef").expect(0);

        let (devnet_event_tx, devnet_event_rx) = channel();
        fund_genesis_account(
            &devnet_event_tx,
            &test_services_map_hosts(&stacks_rpc.url),
            &[test_deployer()],
            10,
            &Arc::new(AtomicBool::new(true)),
        );

        let received_events = collect_events(&devnet_event_rx, 2, Duration::from_secs(5));
        assert!(
            received_events.iter().any(|event| matches!(
                event,
                DevnetEvent::Log(msg) if msg.message.contains("below the dust limit")
            )),
            "the shortfall should be reported, got: {received_events:?}"
        );
        broadcast_mock.assert();
    }

    /// Minting blind would double an account the snapshot already funded.
    #[test]
    fn test_fund_genesis_account_skips_when_balance_is_unreadable() {
        let mut stacks_rpc = MockStacksRpc::new();
        let _deposit_contract =
            stacks_rpc.get_contract_source_mock(TEST_DEPLOYER_ADDRESS, "sbtc-deposit");
        let _info = stacks_rpc.get_info_mock(NodeInfo {
            burn_block_height: 100,
            stacks_tip_height: 47,
            ..Default::default()
        });
        let _sortition = stacks_rpc.get_sortition_mock(100);
        let _nonce = stacks_rpc.get_nonce_mock(TEST_DEPLOYER_ADDRESS, 0);
        // No balance mock: the read fails, so no deposit may be broadcast.
        let broadcast_mock = stacks_rpc.get_tx_mock("0xdeadbeef").expect(0);

        let (devnet_event_tx, devnet_event_rx) = channel();
        fund_genesis_account(
            &devnet_event_tx,
            &test_services_map_hosts(&stacks_rpc.url),
            &[test_deployer()],
            10,
            &Arc::new(AtomicBool::new(true)),
        );

        let received_events = collect_events(&devnet_event_rx, 2, Duration::from_secs(20));
        assert!(
            received_events.iter().any(|event| matches!(
                event,
                DevnetEvent::Log(msg) if msg.message.contains("unable to read the sBTC balance")
            )),
            "the failure should be reported, got: {received_events:?}"
        );
        broadcast_mock.assert();
    }

    #[test]
    fn test_fund_genesis_account_without_sbtc_contracts() {
        let mut stacks_rpc = MockStacksRpc::new();
        let missing_contract_mock =
            stacks_rpc.contract_source_not_found_mock(TEST_DEPLOYER_ADDRESS, "sbtc-deposit");

        let (devnet_event_tx, devnet_event_rx) = channel();
        let services_map_hosts = test_services_map_hosts(&stacks_rpc.url);
        let accounts = vec![test_deployer()];
        let boot_completed = Arc::new(AtomicBool::new(true));

        fund_genesis_account(
            &devnet_event_tx,
            &services_map_hosts,
            &accounts,
            10,
            &boot_completed,
        );

        let received_events = collect_events(&devnet_event_rx, 1, Duration::from_millis(500));

        assert_eq!(
            received_events.len(),
            0,
            "with no deposit contract on chain, funding should report nothing"
        );
        missing_contract_mock.assert();
    }

    #[test]
    fn test_fund_genesis_account() {
        let mut stacks_rpc = MockStacksRpc::new();
        let info_mock = stacks_rpc.get_info_mock(NodeInfo {
            burn_block_height: 100,
            stacks_tip_height: 47,
            ..Default::default()
        });
        let sortition_mock = stacks_rpc.get_sortition_mock(100);
        let nonce_mock = stacks_rpc.get_nonce_mock(TEST_DEPLOYER_ADDRESS, 0);
        let balance_mock = stacks_rpc.sbtc_balance_mock(TEST_DEPLOYER_ADDRESS, 0);
        let deposit_contract_mock =
            stacks_rpc.get_contract_source_mock(TEST_DEPLOYER_ADDRESS, "sbtc-deposit");
        let tx_mock = stacks_rpc
            .get_tx_mock("0x1234567890abcdef1234567890abcdef1234567890abcdef1234567890abcdef");

        let fee_rate = 10;
        let (devnet_event_tx, devnet_event_rx) = channel();
        let services_map_hosts = test_services_map_hosts(&stacks_rpc.url);
        let accounts = vec![test_deployer()];

        let boot_completed = Arc::new(AtomicBool::new(true));

        fund_genesis_account(
            &devnet_event_tx,
            &services_map_hosts,
            &accounts,
            fee_rate,
            &boot_completed,
        );

        let received_events = collect_events(&devnet_event_rx, 1, Duration::from_secs(3));

        assert_eq!(received_events.len(), 1);
        assert!(received_events.iter().any(|event| {
            if let DevnetEvent::Log(msg) = event {
                msg.message.contains("Funded 1 accounts with sBTC")
            } else {
                false
            }
        }));

        info_mock.assert();
        deposit_contract_mock.assert();
        balance_mock.assert();
        nonce_mock.assert();
        sortition_mock.assert();
        tx_mock.assert();
    }

    #[test]
    fn get_sortition_fails_when_the_node_has_no_snapshot() {
        let mut stacks_rpc = MockStacksRpc::new();
        let _sortition = stacks_rpc.sortition_not_found_mock(100);

        let error = StacksRpc::new(&stacks_rpc.url)
            .get_sortition(100)
            .unwrap_err();

        assert!(matches!(error, RpcError::StatusCode(404)));
    }

    #[test]
    fn get_sortition_fails_on_an_empty_list() {
        let mut stacks_rpc = MockStacksRpc::new();
        let _sortition = stacks_rpc.empty_sortition_list_mock(100);

        let error = StacksRpc::new(&stacks_rpc.url)
            .get_sortition(100)
            .unwrap_err();

        assert_eq!(error.to_string(), "no sortition at burn height 100");
    }
}

#[cfg(test)]
mod tests_boot_mining {
    use super::*;

    const MINER_ADDRESS: &str = "mvZtbibDAAA3WLpY7zXXFqRa3T4XSknBX7";

    #[test]
    fn activation_waits_for_legacy_publishes_but_not_epoch41_deployment() {
        let mut server = mockito::Server::new();
        let height = server
            .mock("POST", "/")
            .match_body(mockito::Matcher::PartialJson(
                json!({"method": "getblockcount"}),
            ))
            .with_body(r#"{"result":169,"error":null,"id":"stacks-network"}"#)
            .expect(1)
            .create();
        let mined = server
            .mock("POST", "/")
            .match_body(mockito::Matcher::PartialJson(
                json!({"method": "generatetoaddress"}),
            ))
            .with_body(r#"{"result":[],"error":null,"id":"stacks-network"}"#)
            .expect(1)
            .create();
        let gate = Arc::new(BootMiningGate {
            epoch_4_1: Some(170),
            pre_epoch41_publishes_completed: AtomicBool::new(false),
            deferred: tokio::sync::Mutex::new(false),
        });
        let runtime = hiro_system_kit::create_basic_runtime();
        let host = server.host_with_port();
        runtime
            .block_on(gate.mine(&host, "", "", MINER_ADDRESS))
            .unwrap();
        assert!(!mined.matched());
        let (events, event_rx) = channel();
        let (devnet_events, _) = channel();
        let (mining, mining_rx) = channel();
        let boot_completed = Arc::new(AtomicBool::new(false));
        relay_devnet_protocol_deployment(
            event_rx,
            &devnet_events,
            Some(mining),
            &boot_completed,
            &gate,
        );
        events
            .send(DeploymentEvent::PreEpoch41PublishesCompleted)
            .unwrap();
        assert!(matches!(
            mining_rx.recv_timeout(Duration::from_secs(2)).unwrap(),
            BitcoinMiningCommand::Mine
        ));
        assert!(!boot_completed.load(Ordering::SeqCst));
        runtime
            .block_on(gate.mine(&host, "", "", MINER_ADDRESS))
            .unwrap();
        height.assert();
        mined.assert();
    }

    #[test]
    fn epoch41_at_snapshot_tip_does_not_block_mining() {
        let mut server = mockito::Server::new();
        let height = server
            .mock("POST", "/")
            .match_body(mockito::Matcher::PartialJson(
                json!({"method": "getblockcount"}),
            ))
            .with_body(r#"{"result":163,"error":null,"id":"stacks-network"}"#)
            .create();
        let mined = server
            .mock("POST", "/")
            .match_body(mockito::Matcher::PartialJson(
                json!({"method": "generatetoaddress"}),
            ))
            .with_body(r#"{"result":[],"error":null,"id":"stacks-network"}"#)
            .expect(1)
            .create();
        let gate = BootMiningGate {
            epoch_4_1: Some(163),
            pre_epoch41_publishes_completed: AtomicBool::new(false),
            deferred: tokio::sync::Mutex::new(false),
        };
        hiro_system_kit::create_basic_runtime()
            .block_on(gate.mine(&server.host_with_port(), "", "", MINER_ADDRESS))
            .unwrap();
        height.assert();
        mined.assert();
    }

    #[test]
    fn signer_manager_publishes_unversioned_and_deploys_under_clarity7() {
        use clarity::codec::StacksMessageCodec;
        use clarity::types::StacksEpochId;
        use clarity::vm::ClarityVersion;
        use clarity_repl::repl::post_conditions::PostConditionCheck;
        use clarity_repl::repl::{
            ClarityCodeSource, ClarityContract, ContractDeployer, Epoch, Session, SessionSettings,
        };

        let mut session = Session::new(SessionSettings {
            epoch_id: Some(StacksEpochId::Epoch41),
            ..Default::default()
        });
        let contract = ClarityContract {
            code_source: ClarityCodeSource::ContractInMemory(POX5_SIGNER_MANAGER_SOURCE.into()),
            name: pox5_signer_manager_name(0).parse().unwrap(),
            deployer: ContractDeployer::DefaultDeployer,
            clarity_version: ClarityVersion::Clarity7,
            epoch: Epoch::Specific(StacksEpochId::Epoch41),
            skip_analysis: false,
        };
        session
            .deploy_contract(&contract, false, None, PostConditionCheck::Unchecked)
            .unwrap();

        let mut server = mockito::Server::new();
        let expected = stacks_rpc_client::crypto::build_contract_publish_transaction(
            &pox5_signer_manager_name(0),
            POX5_SIGNER_MANAGER_SOURCE,
            None,
            0,
            1000,
            &[1; 32],
        );
        let mut bytes = Vec::new();
        expected.consensus_serialize(&mut bytes).unwrap();
        let publish = server
            .mock("POST", "/v2/transactions")
            .match_body(bytes)
            .with_body(r#""publish-txid""#)
            .expect(1)
            .create();
        let calls = server
            .mock("POST", "/v2/transactions")
            .with_body(r#""call-txid""#)
            .expect(2)
            .create();
        let source = server
            .mock(
                "GET",
                "/v2/contracts/source/ST000000000000000000002AMW42H/pox5-signer-0",
            )
            .with_body("{}")
            .expect(1)
            .create();
        let signer_key = StacksPrivateKey::from_slice(&[2; 32]).unwrap();
        publish_pox5_stacking_transactions(Pox5StackingTxns {
            stacks_rpc: &StacksRpc::new(&server.url()),
            pox_contract_id: "ST000000000000000000002AMW42H.pox-5",
            secret_key_bytes: &[1; 32],
            signer_key: &signer_key,
            nonce: 0,
            fee: 1000,
            stacking_order_index: 0,
            extend_stacking: false,
            stx_amount: 100_000_000,
            duration: 1,
            bitcoin_block_height: 166,
            stx_address: "ST000000000000000000002AMW42H",
        })
        .unwrap();
        publish.assert();
        source.assert();
        calls.assert();
    }
}
