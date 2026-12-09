//! The contracts of a project, listed with their interface and the contract id
//! they have on each network.

use std::collections::BTreeMap;
use std::fs;

use clarinet_deployments::generate_default_deployment;
use clarinet_deployments::project_contracts::{
    list_project_contracts, ContractKind, ProjectContract,
};
use clarinet_deployments::types::TransactionSpecification;
use clarinet_files::{compute_addresses, ProjectManifest, StacksNetwork, DEFAULT_DERIVATION_PATH};
use clarinet_utils::DEFAULT_DEPLOYER_MNEMONIC as TEST_MNEMONIC;
use clarity::vm::analysis::contract_interface_builder::ContractInterface;
use clarity_repl::utils::Environment;
use indoc::{formatdoc, indoc};
use mockito::{Server, ServerGuard};
use tempfile::TempDir;

const DEPLOYER: &str = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM";
const SBTC_MAINNET_DEPLOYER: &str = "SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4";
const SBTC_TESTNET_DEPLOYER: &str = "SN3VMHXEN64ZZF71JQ5VESXDWTR301XTTXGF4J8F1";
const BOOT_TESTNET_DEPLOYER: &str = "ST000000000000000000002AMW42H";
const BOOT_MAINNET_DEPLOYER: &str = "SP000000000000000000002Q6VF78";

const NFT_TRAIT: &str = "SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.nft-trait";
const TESTNET_NFT_TRAIT: &str = "ST1NXBK3K5YYMD6FD41MVNP3JS1GABZ8TRVX023PT.nft-trait";

const REQUIREMENT_SOURCE: &str = "(define-read-only (get-one) (ok u1))";

const PLAIN_SETTINGS: &[&str] = &["Devnet", "Testnet", "Mainnet"];

const APP_CALLING_NFT_TRAIT: &str = indoc! {"
    (define-read-only (get-one)
      (contract-call? 'SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.nft-trait get-one))
"};

const APP_WITH_SIMNET_CODE: &str = indoc! {"
    (define-data-var count uint u0)

    (define-private (add (amount uint))
      (ok (var-set count (+ (var-get count) amount))))

    (define-public (increment)
      (add u1))

    ;; #[env(simnet)]
    (define-public (set-count (value uint))
      (ok (var-set count value)))
"};

const APP_WITHOUT_SIMNET_CODE: &str = "(define-read-only (get-two) (ok u2))";

const APP_CALLING_NFT_TRAIT_AND_SBTC: &str = indoc! {"
    (define-read-only (get-one)
      (contract-call? 'SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.nft-trait get-one))

    (define-read-only (get-supply)
      (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token get-total-supply))
"};

struct Project {
    dir: TempDir,
}

impl Project {
    /// A project with `project_toml` appended to its `[project]` table, the
    /// `contracts` given as `(name, source)`, and a deployer in each of the
    /// `settings` files.
    fn new(project_toml: &str, contracts: &[(&str, &str)], settings: &[&str]) -> Self {
        let dir = TempDir::new().unwrap();
        let root = dir.path();
        fs::create_dir_all(root.join("settings")).unwrap();
        fs::create_dir_all(root.join("contracts")).unwrap();

        let contracts: String = contracts
            .iter()
            .map(|(name, source)| {
                fs::write(root.join(format!("contracts/{name}.clar")), source).unwrap();
                formatdoc! {r#"
                    [contracts.{name}]
                    path = "contracts/{name}.clar"
                    clarity_version = 4
                    epoch = 3.3
                "#}
            })
            .collect();

        let manifest = formatdoc! {r#"
            [project]
            name = "project-contracts-test"
            authors = []
            description = ""
            cache_dir = "./.cache"
            {project_toml}

            {contracts}
        "#};
        fs::write(root.join("Clarinet.toml"), manifest).unwrap();

        let project = Self { dir };
        for network in settings {
            project.write_settings(network, &format!("mnemonic = \"{TEST_MNEMONIC}\""));
        }
        project
    }

    fn write_settings(&self, network: &str, deployer: &str) {
        let name = network.to_lowercase();
        let settings = formatdoc! {r#"
            [network]
            name = "{name}"
            deployment_fee_rate = 10

            [accounts.deployer]
            {deployer}
        "#};
        let path = self.dir.path().join(format!("settings/{network}.toml"));
        fs::write(path, settings).unwrap();
    }

    fn manifest(&self) -> ProjectManifest {
        ProjectManifest::from_location(&self.dir.path().join("Clarinet.toml"), false).unwrap()
    }

    async fn list(&self, server: &ServerGuard) -> Vec<ProjectContract> {
        list_project_contracts(&self.manifest(), None, Some(&server.url()))
            .await
            .expect("project contracts should be listed")
    }

    /// Where the generated plan of `network` puts the contracts it publishes
    /// or remaps, keyed by their simnet id.
    async fn plan_ids(
        &self,
        network: &StacksNetwork,
        server: &ServerGuard,
    ) -> BTreeMap<String, String> {
        let (deployment, _, _) = generate_default_deployment(
            &self.manifest(),
            network,
            false,
            None,
            Some(&server.url()),
            Environment::OnChain,
        )
        .await
        .expect("deployment plan should be generated");

        let published = deployment
            .plan
            .batches
            .iter()
            .flat_map(|batch| &batch.transactions)
            .filter_map(|tx| match tx {
                TransactionSpecification::ContractPublish(spec) => Some((
                    format!("{DEPLOYER}.{}", spec.contract_name),
                    format!("{}.{}", spec.expected_sender, spec.contract_name),
                )),
                TransactionSpecification::RequirementPublish(spec) => Some((
                    spec.contract_id.to_string(),
                    format!("{}.{}", spec.remap_sender, spec.contract_id.name),
                )),
                _ => None,
            });
        let remapped = deployment
            .contract_remaps
            .iter()
            .flat_map(|remaps| remaps.pairs());
        published.chain(remapped).collect()
    }
}

/// Serve `REQUIREMENT_SOURCE` for each of `contract_ids` from a mock API.
async fn mock_contracts(contract_ids: &[&str]) -> ServerGuard {
    let mut server = Server::new_async().await;
    for contract_id in contract_ids {
        server
            .mock(
                "GET",
                format!("/extended/v3/smart-contracts/{contract_id}?include=source_code").as_str(),
            )
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(
                serde_json::json!({
                    "source_code": REQUIREMENT_SOURCE,
                    // An epoch 3.0 height on mainnet.
                    "block": { "height": 175232 },
                    "clarity_version": 3
                })
                .to_string(),
            )
            .create_async()
            .await;
    }
    server
}

fn mainnet_deployer() -> String {
    let (address, _, _) = compute_addresses(
        TEST_MNEMONIC,
        DEFAULT_DERIVATION_PATH,
        &StacksNetwork::Mainnet.get_networks(),
    );
    address
}

fn find<'a>(contracts: &'a [ProjectContract], simnet_id: &str) -> &'a ProjectContract {
    contracts
        .iter()
        .find(|contract| contract.contract_id.simnet == simnet_id)
        .unwrap_or_else(|| panic!("{simnet_id} should be listed"))
}

fn id_on<'a>(contract: &'a ProjectContract, network: &StacksNetwork) -> Option<&'a str> {
    match network {
        StacksNetwork::Simnet => Some(&contract.contract_id.simnet),
        StacksNetwork::Devnet => contract.contract_id.devnet.as_ref(),
        StacksNetwork::Testnet => contract.contract_id.testnet.as_ref(),
        StacksNetwork::Mainnet => contract.contract_id.mainnet.as_ref(),
    }
    .map(String::as_str)
}

fn function_names(interface: &ContractInterface) -> Vec<&str> {
    let mut names: Vec<_> = interface
        .functions
        .iter()
        .map(|function| function.name.as_str())
        .collect();
    names.sort_unstable();
    names
}

#[tokio::test]
async fn each_kind_is_listed_with_its_id_on_every_network() {
    let project = Project::new(
        &formatdoc! {r#"
            [[project.requirements]]
            contract_id = "{NFT_TRAIT}"
        "#},
        &[("app", APP_CALLING_NFT_TRAIT)],
        PLAIN_SETTINGS,
    );
    let server = mock_contracts(&[NFT_TRAIT]).await;
    let contracts = project.list(&server).await;

    let kinds: Vec<_> = contracts.iter().map(|contract| contract.kind).collect();
    assert!(kinds.is_sorted(), "{kinds:?}");

    let app = find(&contracts, &format!("{DEPLOYER}.app"));
    assert_eq!(app.name, "app");
    assert_eq!(app.kind, ContractKind::Project);
    assert_eq!(app.contract_id.devnet, Some(format!("{DEPLOYER}.app")));
    assert_eq!(app.contract_id.testnet, Some(format!("{DEPLOYER}.app")));
    assert_eq!(
        app.contract_id.mainnet,
        Some(format!("{}.app", mainnet_deployer()))
    );
    assert_eq!(function_names(&app.interface), ["get-one"]);
    assert_eq!(app.simnet_interface, None);

    let requirement = find(&contracts, NFT_TRAIT);
    assert_eq!(requirement.kind, ContractKind::Requirement);
    assert_eq!(
        requirement.contract_id.devnet,
        Some(format!("{DEPLOYER}.nft-trait"))
    );
    assert_eq!(
        requirement.contract_id.testnet,
        Some(format!("{DEPLOYER}.nft-trait"))
    );
    assert_eq!(requirement.contract_id.mainnet.as_deref(), Some(NFT_TRAIT));
    assert_eq!(function_names(&requirement.interface), ["get-one"]);

    let pox_4: Vec<_> = contracts
        .iter()
        .filter(|contract| contract.name == "pox-4")
        .collect();
    let [pox_4] = pox_4[..] else {
        panic!("pox-4 should be listed once, got {pox_4:?}");
    };
    assert_eq!(pox_4.kind, ContractKind::Boot);
    let testnet_pox_4 = Some(format!("{BOOT_TESTNET_DEPLOYER}.pox-4"));
    assert_eq!(Some(&pox_4.contract_id.simnet), testnet_pox_4.as_ref());
    assert_eq!(pox_4.contract_id.devnet, testnet_pox_4);
    assert_eq!(pox_4.contract_id.testnet, testnet_pox_4);
    assert_eq!(
        pox_4.contract_id.mainnet,
        Some(format!("{BOOT_MAINNET_DEPLOYER}.pox-4"))
    );

    let sbtc_token = find(&contracts, &format!("{SBTC_MAINNET_DEPLOYER}.sbtc-token"));
    assert_eq!(sbtc_token.kind, ContractKind::Boot);
    assert_eq!(
        sbtc_token.contract_id.devnet,
        Some(format!("{DEPLOYER}.sbtc-token"))
    );
    assert_eq!(
        sbtc_token.contract_id.testnet,
        Some(format!("{SBTC_TESTNET_DEPLOYER}.sbtc-token"))
    );
    assert_eq!(
        sbtc_token.contract_id.mainnet,
        Some(format!("{SBTC_MAINNET_DEPLOYER}.sbtc-token"))
    );
}

#[tokio::test]
async fn ids_agree_with_the_generated_plan_of_each_network() {
    let project = Project::new(
        &formatdoc! {r#"
            [[project.requirements]]
            contract_id = "{NFT_TRAIT}"

            [[project.requirements]]
            contract_id = "{SBTC_MAINNET_DEPLOYER}.sbtc-token"
        "#},
        &[("app", APP_CALLING_NFT_TRAIT_AND_SBTC)],
        PLAIN_SETTINGS,
    );
    let server = mock_contracts(&[NFT_TRAIT]).await;
    let contracts = project.list(&server).await;

    let sbtc_token = find(&contracts, &format!("{SBTC_MAINNET_DEPLOYER}.sbtc-token"));
    assert_eq!(sbtc_token.kind, ContractKind::Requirement);

    for (network, deployer) in [
        (StacksNetwork::Devnet, DEPLOYER.to_string()),
        (StacksNetwork::Testnet, DEPLOYER.to_string()),
        (StacksNetwork::Mainnet, mainnet_deployer()),
    ] {
        let plan_ids = project.plan_ids(&network, &server).await;
        assert!(!plan_ids.is_empty(), "{network:?}");

        for (simnet_id, plan_id) in &plan_ids {
            assert_eq!(
                id_on(find(&contracts, simnet_id), &network),
                Some(plan_id.as_str()),
                "{simnet_id} on {network:?}"
            );
        }
        for contract in &contracts {
            let published_by_the_project = id_on(contract, &network)
                .is_some_and(|contract_id| contract_id.starts_with(&deployer));
            assert_eq!(
                published_by_the_project,
                plan_ids
                    .get(&contract.contract_id.simnet)
                    .is_some_and(|plan_id| plan_id.starts_with(&deployer)),
                "{} on {network:?}",
                contract.contract_id.simnet
            );
        }
    }
}

#[tokio::test]
async fn remapped_requirement_points_at_its_destination() {
    let project = Project::new(
        &formatdoc! {r#"
            [[project.requirements]]
            contract_id = "{NFT_TRAIT}"

            [remaps]
            "{NFT_TRAIT}" = {{ testnet = "{TESTNET_NFT_TRAIT}" }}
        "#},
        &[("app", APP_CALLING_NFT_TRAIT)],
        PLAIN_SETTINGS,
    );
    let server = mock_contracts(&[NFT_TRAIT]).await;
    let contracts = project.list(&server).await;

    let requirement = find(&contracts, NFT_TRAIT);
    assert_eq!(
        requirement.contract_id.testnet.as_deref(),
        Some(TESTNET_NFT_TRAIT)
    );
    assert_eq!(
        requirement.contract_id.devnet,
        Some(format!("{DEPLOYER}.nft-trait")),
        "a testnet remap does not apply to devnet"
    );
    assert_eq!(requirement.contract_id.mainnet.as_deref(), Some(NFT_TRAIT));
}

#[tokio::test]
async fn testnet_requirement_is_used_in_place_and_has_no_mainnet_id() {
    let project = Project::new(
        &formatdoc! {r#"
            [[project.requirements]]
            contract_id = "{TESTNET_NFT_TRAIT}"
        "#},
        &[],
        PLAIN_SETTINGS,
    );
    let server = mock_contracts(&[TESTNET_NFT_TRAIT]).await;
    let contracts = project.list(&server).await;

    let requirement = find(&contracts, TESTNET_NFT_TRAIT);
    assert_eq!(
        requirement.contract_id.testnet.as_deref(),
        Some(TESTNET_NFT_TRAIT)
    );
    assert_eq!(requirement.contract_id.mainnet, None);
}

#[tokio::test]
async fn network_without_a_readable_deployer_is_left_out() {
    let project = Project::new(
        &formatdoc! {r#"
            [[project.requirements]]
            contract_id = "{NFT_TRAIT}"
        "#},
        &[("app", APP_CALLING_NFT_TRAIT)],
        &["Devnet"],
    );
    project.write_settings("Testnet", "encrypted_mnemonic = \"0a1b2c\"");
    let server = mock_contracts(&[NFT_TRAIT]).await;
    let contracts = project.list(&server).await;

    let app = find(&contracts, &format!("{DEPLOYER}.app"));
    assert_eq!(app.contract_id.devnet, Some(format!("{DEPLOYER}.app")));
    assert_eq!(app.contract_id.testnet, None, "encrypted mnemonic");
    assert_eq!(app.contract_id.mainnet, None, "no settings file");

    let requirement = find(&contracts, NFT_TRAIT);
    assert_eq!(requirement.contract_id.testnet, None);
    assert_eq!(
        requirement.contract_id.mainnet.as_deref(),
        Some(NFT_TRAIT),
        "a mainnet requirement is used in place, whoever deploys the project"
    );
}

#[tokio::test]
async fn overridden_boot_contract_is_only_on_simnet() {
    let project = Project::new(
        indoc! {r#"
            [project.override_boot_contracts_source]
            pox-4 = "pox-4.clar"
        "#},
        &[],
        PLAIN_SETTINGS,
    );
    fs::write(project.dir.path().join("pox-4.clar"), REQUIREMENT_SOURCE).unwrap();
    let server = mock_contracts(&[]).await;
    let contracts = project.list(&server).await;

    let pox_4 = find(&contracts, &format!("{BOOT_TESTNET_DEPLOYER}.pox-4"));
    assert_eq!(pox_4.kind, ContractKind::Boot);
    assert_eq!(function_names(&pox_4.interface), ["get-one"]);
    assert_eq!(pox_4.contract_id.devnet, None);
    assert_eq!(pox_4.contract_id.testnet, None);
    assert_eq!(pox_4.contract_id.mainnet, None);

    let pox_3 = find(&contracts, &format!("{BOOT_TESTNET_DEPLOYER}.pox-3"));
    assert_eq!(
        pox_3.contract_id.mainnet,
        Some(format!("{BOOT_MAINNET_DEPLOYER}.pox-3"))
    );
}

#[tokio::test]
async fn simnet_interface_is_set_only_when_simnet_code_changes_it() {
    let project = Project::new(
        "",
        &[
            ("with-simnet-code", APP_WITH_SIMNET_CODE),
            ("without-simnet-code", APP_WITHOUT_SIMNET_CODE),
        ],
        PLAIN_SETTINGS,
    );
    let server = mock_contracts(&[]).await;
    let contracts = project.list(&server).await;

    let with_simnet_code = find(&contracts, &format!("{DEPLOYER}.with-simnet-code"));
    assert_eq!(
        function_names(&with_simnet_code.interface),
        ["add", "increment"],
        "private functions are kept, simnet-only ones are not"
    );
    let simnet_interface = with_simnet_code
        .simnet_interface
        .as_ref()
        .expect("simnet code adds a function");
    assert_eq!(
        function_names(simnet_interface),
        ["add", "increment", "set-count"]
    );

    let without_simnet_code = find(&contracts, &format!("{DEPLOYER}.without-simnet-code"));
    assert_eq!(without_simnet_code.simnet_interface, None);
}
