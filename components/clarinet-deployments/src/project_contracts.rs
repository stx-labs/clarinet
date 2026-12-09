//! Describes a project's contracts as data: what each one is to the project,
//! its interface, and the contract id it has on each network.

use std::collections::{BTreeMap, BTreeSet};

use clarinet_files::{FileAccessor, NetworkManifest, ProjectManifest, StacksNetwork};
use clarity::boot_util::boot_code_id;
use clarity::vm::analysis::contract_interface_builder::ContractInterface;
use clarity::vm::types::{QualifiedContractIdentifier, StandardPrincipalData};
use clarity::vm::EvaluationResult;
use clarity_repl::analysis::ast_dependency_detector::DependencySet;
use clarity_repl::repl::boot::{remap_mainnet_boot_contract_id, BOOT_TESTNET_PRINCIPAL};
use clarity_repl::repl::ContractDeployer;
use clarity_repl::utils::Environment;
use serde::Serialize;

use crate::contract_remaps::{resolve_contract_remaps, use_testnet_requirement_in_place};
use crate::diagnostic_digest::DiagnosticsDigest;
use crate::types::{ContractRemaps, DeploymentGenerationArtifacts, DeploymentSpecification};
use crate::{
    dependency_closure, generate_default_deployment, listed_requirements, needed_on_testnet,
    setup_session_with_deployment,
};

const DEFAULT_DEPLOYER: &str = "deployer";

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
/// contracts, ordered by kind and then by name.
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
    let testnet = load_network(StacksNetwork::Testnet).await?;
    let mainnet = load_network(StacksNetwork::Mainnet).await?;

    let Analysis {
        deployment,
        interfaces,
        boot_contracts,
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
            } else if boot_contracts.contains(&contract_id) {
                // The sBTC contracts, which simnet loads with the boot contracts.
                (ContractKind::Boot, Origin::Dependency)
            } else {
                return None;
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

/// The interfaces of every contract of a simnet session, for one environment.
struct Analysis {
    deployment: DeploymentSpecification,
    dependencies: BTreeMap<QualifiedContractIdentifier, DependencySet>,
    interfaces: BTreeMap<QualifiedContractIdentifier, ContractInterface>,
    /// The contracts that the session loaded by itself.
    boot_contracts: BTreeSet<QualifiedContractIdentifier>,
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
        check_diagnostics(&generated, &deployment)?;

        let analyzed = setup_session_with_deployment(
            manifest,
            &mut deployment,
            Some(&generated.asts),
            false,
            environment,
        );
        check_diagnostics(&analyzed, &deployment)?;

        let DeploymentGenerationArtifacts {
            session, analysis, ..
        } = analyzed;
        let boot_interfaces = session.boot_contracts.iter().filter_map(|(id, result)| {
            let EvaluationResult::Contract(contract) =
                &result.as_ref().ok()?.execution_result.result
            else {
                return None;
            };
            let interface = contract.contract.analysis.contract_interface.clone()?;
            Some((id.clone(), interface))
        });
        let deployed_interfaces = analysis
            .into_iter()
            .filter_map(|(id, analysis)| Some((id, analysis.contract_interface?)));
        let interfaces = boot_interfaces.chain(deployed_interfaces).collect();

        Ok(Self {
            deployment,
            dependencies: generated.deps,
            interfaces,
            boot_contracts: session.boot_contracts.keys().cloned().collect(),
            found_env_simnet,
        })
    }
}

fn check_diagnostics(
    artifacts: &DeploymentGenerationArtifacts,
    deployment: &DeploymentSpecification,
) -> Result<(), String> {
    if artifacts.success {
        return Ok(());
    }
    let digest = DiagnosticsDigest::new(&artifacts.diags, &artifacts.lint_diags, deployment);
    if digest.errors > 0 {
        return Err(digest.message);
    }
    Ok(())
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
            Origin::Project(ContractDeployer::DefaultDeployer) => published_by(DEFAULT_DEPLOYER),
            Origin::Project(ContractDeployer::LabeledDeployer(account)) => published_by(account),
            Origin::Project(_) | Origin::SimnetOnly => None,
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

#[cfg(test)]
mod tests {
    use clarity::vm::types::PrincipalData;

    use super::*;

    const DEPLOYER: &str = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM";
    const WALLET_1: &str = "ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5";
    const MAINNET_REQUIREMENT: &str = "SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.nft-trait";
    const TESTNET_REQUIREMENT: &str = "ST1NXBK3K5YYMD6FD41MVNP3JS1GABZ8TRVX023PT.nft-trait";
    const REMAPPED_REQUIREMENT: &str = "ST3QFME3CANQFQNR86TYVKQYCFT7QX4PRXM1V9W6H.nft-trait";

    fn id(contract_id: &str) -> QualifiedContractIdentifier {
        QualifiedContractIdentifier::parse(contract_id).unwrap()
    }

    fn network(network: StacksNetwork, accounts: &[(&str, &str)]) -> NetworkContracts {
        NetworkContracts {
            network,
            accounts: accounts
                .iter()
                .map(|(name, address)| {
                    let address = PrincipalData::parse_standard_principal(address).unwrap();
                    (name.to_string(), address)
                })
                .collect(),
            remaps: ContractRemaps::default(),
            published_requirements: BTreeSet::new(),
        }
    }

    fn resolved(network: &NetworkContracts, simnet_id: &str, origin: &Origin) -> Option<String> {
        network
            .contract_id(&id(simnet_id), origin)
            .map(|contract_id| contract_id.to_string())
    }

    #[test]
    fn project_contract_follows_its_deployer_account() {
        let simnet_id = format!("{DEPLOYER}.counter");
        let default_deployer = Origin::Project(&ContractDeployer::DefaultDeployer);
        let labeled_deployer = ContractDeployer::LabeledDeployer("wallet_1".into());
        let labeled_deployer = Origin::Project(&labeled_deployer);

        let testnet = network(
            StacksNetwork::Testnet,
            &[("deployer", DEPLOYER), ("wallet_1", WALLET_1)],
        );
        assert_eq!(
            resolved(&testnet, &simnet_id, &default_deployer),
            Some(format!("{DEPLOYER}.counter"))
        );
        assert_eq!(
            resolved(&testnet, &simnet_id, &labeled_deployer),
            Some(format!("{WALLET_1}.counter"))
        );

        let without_accounts = network(StacksNetwork::Mainnet, &[]);
        assert_eq!(
            resolved(&without_accounts, &simnet_id, &default_deployer),
            None
        );
        assert_eq!(
            resolved(&without_accounts, &simnet_id, &labeled_deployer),
            None
        );
    }

    #[test]
    fn boot_contract_uses_the_boot_principal_of_the_network() {
        let simnet_id = "ST000000000000000000002AMW42H.pox-4";
        for stacks_network in [StacksNetwork::Devnet, StacksNetwork::Testnet] {
            assert_eq!(
                resolved(&network(stacks_network, &[]), simnet_id, &Origin::Boot).as_deref(),
                Some(simnet_id)
            );
        }
        assert_eq!(
            resolved(
                &network(StacksNetwork::Mainnet, &[]),
                simnet_id,
                &Origin::Boot
            )
            .as_deref(),
            Some("SP000000000000000000002Q6VF78.pox-4")
        );
    }

    #[test]
    fn requirement_is_republished_on_devnet() {
        let devnet = network(StacksNetwork::Devnet, &[("deployer", DEPLOYER)]);
        for requirement in [MAINNET_REQUIREMENT, TESTNET_REQUIREMENT] {
            assert_eq!(
                resolved(&devnet, requirement, &Origin::Dependency),
                Some(format!("{DEPLOYER}.nft-trait"))
            );
        }
    }

    #[test]
    fn requirement_on_testnet_is_remapped_or_published() {
        let mut testnet = network(StacksNetwork::Testnet, &[("deployer", DEPLOYER)]);
        assert_eq!(
            resolved(&testnet, MAINNET_REQUIREMENT, &Origin::Dependency),
            None,
            "a requirement that the plan does not publish has no testnet id"
        );

        testnet
            .published_requirements
            .insert(id(MAINNET_REQUIREMENT));
        assert_eq!(
            resolved(&testnet, MAINNET_REQUIREMENT, &Origin::Dependency),
            Some(format!("{DEPLOYER}.nft-trait"))
        );

        testnet
            .remaps
            .insert_str(MAINNET_REQUIREMENT, REMAPPED_REQUIREMENT)
            .unwrap();
        assert_eq!(
            resolved(&testnet, MAINNET_REQUIREMENT, &Origin::Dependency).as_deref(),
            Some(REMAPPED_REQUIREMENT)
        );
    }

    #[test]
    fn published_requirement_needs_a_known_deployer() {
        for stacks_network in [StacksNetwork::Devnet, StacksNetwork::Testnet] {
            let mut network = network(stacks_network, &[]);
            network
                .published_requirements
                .insert(id(MAINNET_REQUIREMENT));
            assert_eq!(
                resolved(&network, MAINNET_REQUIREMENT, &Origin::Dependency),
                None
            );
        }
    }

    #[test]
    fn requirement_on_mainnet_is_used_in_place_or_remapped() {
        let mut mainnet = network(StacksNetwork::Mainnet, &[("deployer", DEPLOYER)]);
        assert_eq!(
            resolved(&mainnet, MAINNET_REQUIREMENT, &Origin::Dependency).as_deref(),
            Some(MAINNET_REQUIREMENT)
        );
        assert_eq!(
            resolved(&mainnet, TESTNET_REQUIREMENT, &Origin::Dependency),
            None,
            "a testnet contract has no mainnet id of its own"
        );

        mainnet
            .remaps
            .insert_str(TESTNET_REQUIREMENT, MAINNET_REQUIREMENT)
            .unwrap();
        assert_eq!(
            resolved(&mainnet, TESTNET_REQUIREMENT, &Origin::Dependency).as_deref(),
            Some(MAINNET_REQUIREMENT)
        );
    }
}
