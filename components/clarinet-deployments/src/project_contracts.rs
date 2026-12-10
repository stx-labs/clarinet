//! Describes a project's contracts as data: what each one is to the project,
//! its interface, and the contract id it has on each network.

use std::collections::{BTreeMap, BTreeSet};

use clarinet_defaults::DEFAULT_EPOCH;
use clarinet_files::{FileAccessor, NetworkManifest, ProjectManifest, StacksNetwork};
use clarity::boot_util::boot_code_id;
use clarity::vm::analysis::contract_interface_builder::ContractInterface;
use clarity::vm::ast::ContractAST;
use clarity::vm::types::{QualifiedContractIdentifier, StandardPrincipalData};
use clarity_repl::analysis::ast_dependency_detector::DependencySet;
use clarity_repl::repl::boot::{remap_mainnet_boot_contract_id, BOOT_TESTNET_PRINCIPAL};
use clarity_repl::repl::ContractDeployer;
use clarity_repl::utils::Environment;
use serde::Serialize;

use crate::contract_remaps::{resolve_contract_remaps, use_testnet_requirement_in_place};
use crate::diagnostic_digest::DiagnosticsDigest;
use crate::types::{ContractRemaps, DeploymentGenerationArtifacts, DeploymentSpecification};
use crate::{
    contract_interface_from_result, dependency_closure, generate_default_deployment,
    listed_requirements, needed_on_testnet, setup_session_with_deployment, DEFAULT_DEPLOYER,
};

#[derive(Serialize, Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
#[serde(rename_all = "lowercase")]
pub enum ContractKind {
    /// Declared under `[contracts]`.
    Project,
    /// Listed under `requirements`, or a dependency of one.
    Requirement,
    /// Available on simnet without being declared.
    Boot,
}

/// The id of a contract on each network. A network is `None` when the contract
/// is not known to be there, such as a project contract whose deployer cannot
/// be read from the settings file.
#[derive(Serialize, Debug, Clone, PartialEq, Eq)]
pub struct ContractIds {
    pub simnet: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub devnet: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub testnet: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub mainnet: Option<String>,
}

#[derive(Serialize, Debug, Clone, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct ProjectContract {
    pub name: String,
    pub kind: ContractKind,
    pub contract_id: ContractIds,
    /// The contract as published on chain, without its `#[env(simnet)]` code.
    pub interface: ContractInterface,
    /// The contract as simnet runs it, when that is a different interface.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub simnet_interface: Option<ContractInterface>,
}

/// Lists the contracts of a project, the requirements they need and the boot
/// contracts of every epoch up to the default one, ordered by kind and then
/// by name.
///
/// The project is read as a simnet session reads it: a requirement missing
/// from the cache is fetched and cached, and `Devnet.toml` is loaded in full.
/// The settings of testnet and mainnet are only read for their accounts.
pub async fn list_project_contracts(
    manifest: &ProjectManifest,
    file_accessor: Option<&dyn FileAccessor>,
    api_base_url: Option<&str>,
) -> Result<Vec<ProjectContract>, String> {
    let on_chain =
        Analysis::run(manifest, file_accessor, api_base_url, Environment::OnChain).await?;
    let mut simnet_interfaces = if on_chain.found_env_simnet {
        Analysis::run(manifest, file_accessor, api_base_url, Environment::Simnet)
            .await?
            .interfaces
    } else {
        BTreeMap::new()
    };

    let requirements = dependency_closure(
        listed_requirements(manifest),
        &on_chain.dependencies,
        |_| false,
    );
    let load_network = |network| {
        NetworkContracts::load(network, manifest, file_accessor, &requirements, &on_chain)
    };
    let devnet = load_network(StacksNetwork::Devnet).await?;
    // Without a mnemonic, an account gets a new address in every session.
    for (name, contract) in &manifest.contracts {
        let account = deployer_account(&contract.deployer);
        if let Some(account) = account.filter(|account| !devnet.accounts.contains_key(*account)) {
            return Err(format!(
                "the account `{account}` of settings/Devnet.toml deploys `{name}` but has no \
                 plain mnemonic to derive its address from"
            ));
        }
    }
    let testnet = load_network(StacksNetwork::Testnet).await?;
    let mainnet = load_network(StacksNetwork::Mainnet).await?;

    let Analysis {
        deployment,
        interfaces,
        ..
    } = on_chain;
    let mut contracts: Vec<_> = interfaces
        .into_iter()
        .filter_map(|(contract_id, interface)| {
            let (kind, origin) = if deployment.contracts.contains_key(&contract_id) {
                let contract = manifest.contracts.get(contract_id.name.as_str())?;
                (ContractKind::Project, Origin::Project(&contract.deployer))
            } else if remap_mainnet_boot_contract_id(&contract_id).is_some() {
                // Listed once, under the principal that simnet runs.
                return None;
            } else if contract_id.issuer == *BOOT_TESTNET_PRINCIPAL {
                let overridden = manifest
                    .project
                    .override_boot_contracts_source
                    .contains_key(contract_id.name.as_str());
                let origin = if overridden {
                    Origin::SimnetOnly
                } else {
                    Origin::Boot
                };
                (ContractKind::Boot, origin)
            } else if requirements.contains(&contract_id) {
                (ContractKind::Requirement, Origin::Dependency)
            } else {
                // The sBTC contracts, which simnet loads with the boot contracts.
                (ContractKind::Boot, Origin::Dependency)
            };
            let id_on = |network: &NetworkContracts| {
                network
                    .contract_id(&contract_id, &origin)
                    .map(|contract_id| contract_id.to_string())
            };
            let simnet_interface = simnet_interfaces
                .remove(&contract_id)
                .filter(|simnet_interface| *simnet_interface != interface);
            Some(ProjectContract {
                name: contract_id.name.to_string(),
                kind,
                contract_id: ContractIds {
                    simnet: contract_id.to_string(),
                    devnet: id_on(&devnet),
                    testnet: id_on(&testnet),
                    mainnet: id_on(&mainnet),
                },
                interface,
                simnet_interface,
            })
        })
        .collect();
    contracts.sort_by(|a, b| {
        (a.kind, &a.name, &a.contract_id.simnet).cmp(&(b.kind, &b.name, &b.contract_id.simnet))
    });
    Ok(contracts)
}

type Interfaces = BTreeMap<QualifiedContractIdentifier, ContractInterface>;

/// The interfaces of every contract of a simnet session, for one environment.
struct Analysis {
    deployment: DeploymentSpecification,
    dependencies: BTreeMap<QualifiedContractIdentifier, DependencySet>,
    interfaces: Interfaces,
    found_env_simnet: bool,
}

impl Analysis {
    async fn run(
        manifest: &ProjectManifest,
        file_accessor: Option<&dyn FileAccessor>,
        api_base_url: Option<&str>,
        environment: Environment,
    ) -> Result<Self, String> {
        let (mut deployment, generated, found_env_simnet) = generate_default_deployment(
            manifest,
            &StacksNetwork::Simnet,
            false,
            file_accessor,
            api_base_url,
            environment,
        )
        .await?;
        DiagnosticsDigest::check(&generated, &deployment)?;

        let DeploymentGenerationArtifacts { asts, deps, .. } = generated;
        let manifest = manifest.clone();
        let (deployment, interfaces) = run_blocking(move || {
            let interfaces = deploy_on_simnet(&manifest, &mut deployment, &asts, environment);
            (deployment, interfaces)
        })
        .await?;

        Ok(Self {
            deployment,
            dependencies: deps,
            interfaces: interfaces?,
            found_env_simnet,
        })
    }
}

/// Runs `task` where it is free to block. A session with remote data makes
/// blocking requests, which the threads of an async runtime do not allow.
#[cfg(not(target_arch = "wasm32"))]
async fn run_blocking<T: Send + 'static>(
    task: impl FnOnce() -> T + Send + 'static,
) -> Result<T, String> {
    tokio::task::spawn_blocking(task)
        .await
        .map_err(|e| format!("unable to run the simnet session: {e}"))
}

/// There is no other thread to run `task` on.
#[cfg(target_arch = "wasm32")]
async fn run_blocking<T>(task: impl FnOnce() -> T) -> Result<T, String> {
    Ok(task())
}

/// Runs `deployment` in a simnet session, and returns the interface of every
/// contract that the session then has.
fn deploy_on_simnet(
    manifest: &ProjectManifest,
    deployment: &mut DeploymentSpecification,
    asts: &BTreeMap<QualifiedContractIdentifier, ContractAST>,
    environment: Environment,
) -> Result<Interfaces, String> {
    let mut analyzed =
        setup_session_with_deployment(manifest, deployment, Some(asts), false, environment);

    let session = &mut analyzed.session;
    if session.settings.repl_settings.remote_data.enabled {
        // The boot contracts are the ones of the remote chain. The session
        // still deploys those of the epochs that the plan moves it through.
        session.boot_contracts = Default::default();
    } else if session.interpreter.datastore.get_current_epoch() < DEFAULT_EPOCH {
        // The plan stops at the epoch of its last contract. Simnet deploys the
        // boot contracts of the later epochs when a test moves to them.
        session.update_epoch(DEFAULT_EPOCH);
    }

    // The digest only reports the contracts of the project.
    let failed_boot_contracts = analyzed
        .session
        .boot_contracts
        .iter()
        .filter(|(id, _)| remap_mainnet_boot_contract_id(id).is_none())
        .filter_map(|(id, result)| {
            let diagnostics = result.as_ref().err()?;
            Some((id, diagnostics.iter().map(|d| &d.diagnostic).collect()))
        });
    let failed_requirements = analyzed
        .diags
        .iter()
        .filter(|(id, _)| {
            !analyzed.analysis.contains_key(id) && !deployment.contracts.contains_key(id)
        })
        .map(|(id, diagnostics)| (id, diagnostics.iter().collect()));
    let mut errors: Vec<_> = failed_boot_contracts
        .chain(failed_requirements)
        .collect::<BTreeMap<_, Vec<_>>>()
        .into_iter()
        .map(|(id, diagnostics)| {
            let details: String = diagnostics
                .iter()
                .map(|d| format!("\n  - {}", d.to_string().trim_end()))
                .collect();
            format!("{id} failed to deploy on simnet:{details}")
        })
        .collect();
    // Last, as a project contract often fails for lack of one of these.
    errors.extend(DiagnosticsDigest::check(&analyzed, deployment).err());
    if !errors.is_empty() {
        return Err(errors.join("\n"));
    }

    let DeploymentGenerationArtifacts {
        session, analysis, ..
    } = analyzed;
    let boot_interfaces = session
        .boot_contracts
        .values()
        .filter_map(|result| contract_interface_from_result(result.as_ref().ok()?));
    let deployed_interfaces = analysis
        .into_iter()
        .filter_map(|(id, analysis)| Some((id, analysis.contract_interface?)));
    Ok(boot_interfaces.chain(deployed_interfaces).collect())
}

/// What decides the id of a contract on the on-chain networks.
enum Origin<'a> {
    Project(&'a ContractDeployer),
    /// A boot contract of the chain.
    Boot,
    /// A boot contract that the project replaces: the chain has another one
    /// under that name.
    SimnetOnly,
    /// A contract that the project uses and does not own.
    Dependency,
}

/// The account of the settings files that publishes a project contract.
fn deployer_account(deployer: &ContractDeployer) -> Option<&str> {
    match deployer {
        ContractDeployer::DefaultDeployer => Some(DEFAULT_DEPLOYER),
        ContractDeployer::LabeledDeployer(account) => Some(account),
        _ => None,
    }
}

/// What decides the id of a contract on one on-chain network.
struct NetworkContracts {
    network: StacksNetwork,
    accounts: BTreeMap<String, StandardPrincipalData>,
    remaps: ContractRemaps,
    /// The requirements that a testnet plan publishes. Other plans publish
    /// all of them or none, so this stays empty.
    published_requirements: BTreeSet<QualifiedContractIdentifier>,
}

impl NetworkContracts {
    async fn load(
        network: StacksNetwork,
        manifest: &ProjectManifest,
        file_accessor: Option<&dyn FileAccessor>,
        requirements: &BTreeSet<QualifiedContractIdentifier>,
        analysis: &Analysis,
    ) -> Result<Self, String> {
        let mut remaps = resolve_contract_remaps(manifest, &network)?;
        for contract_id in requirements {
            use_testnet_requirement_in_place(&mut remaps, contract_id, &network);
        }
        let published_requirements = if matches!(network, StacksNetwork::Testnet) {
            let project_contracts = analysis.deployment.contracts.keys().cloned();
            let needed =
                needed_on_testnet(manifest, project_contracts, &analysis.dependencies, &remaps);
            requirements & &needed
        } else {
            BTreeSet::new()
        };
        // Each key has the address of its own network: `use_mainnet_wallets`
        // only changes the accounts of a simnet session.
        let accounts =
            NetworkManifest::account_addresses(&manifest.root_dir, &network, file_accessor).await?;
        Ok(Self {
            network,
            accounts,
            remaps,
            published_requirements,
        })
    }

    fn contract_id(
        &self,
        simnet_id: &QualifiedContractIdentifier,
        origin: &Origin,
    ) -> Option<QualifiedContractIdentifier> {
        let issued_by = |issuer: &StandardPrincipalData| {
            QualifiedContractIdentifier::new(issuer.clone(), simnet_id.name.clone())
        };
        let published_by = |account: &str| self.accounts.get(account).map(issued_by);

        match origin {
            Origin::Project(deployer) => published_by(deployer_account(deployer)?),
            Origin::SimnetOnly => None,
            Origin::Boot => Some(boot_code_id(
                simnet_id.name.as_str(),
                matches!(self.network, StacksNetwork::Mainnet),
            )),
            Origin::Dependency => self.remaps.get(simnet_id).or_else(|| match self.network {
                StacksNetwork::Testnet if !self.published_requirements.contains(simnet_id) => None,
                StacksNetwork::Devnet | StacksNetwork::Testnet => published_by(DEFAULT_DEPLOYER),
                // A mainnet plan publishes no requirement.
                StacksNetwork::Mainnet => simnet_id.issuer.is_mainnet().then(|| simnet_id.clone()),
                StacksNetwork::Simnet => Some(simnet_id.clone()),
            }),
        }
    }
}
