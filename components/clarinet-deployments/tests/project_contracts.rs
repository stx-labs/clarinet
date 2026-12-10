//! The contracts of a project, listed with their interface and the contract id
//! they have on each network.

use std::collections::BTreeMap;
use std::fs;

use clarinet_defaults::DEFAULT_EPOCH;
use clarinet_deployments::generate_default_deployment;
use clarinet_deployments::project_contracts::{
    list_project_contracts, ContractKind, ProjectContract,
};
use clarinet_deployments::types::TransactionSpecification;
use clarinet_files::{compute_addresses, ProjectManifest, StacksNetwork, DEFAULT_DERIVATION_PATH};
use clarinet_utils::DEFAULT_DEPLOYER_MNEMONIC as TEST_MNEMONIC;
use clarity::types::StacksEpochId;
use clarity::vm::analysis::contract_interface_builder::ContractInterface;
use clarity_repl::utils::Environment;
use indoc::{formatdoc, indoc};
use mockito::{Server, ServerGuard};
use tempfile::TempDir;
use test_case::test_case;

const DEPLOYER: &str = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM";
const SBTC_MAINNET_DEPLOYER: &str = "SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4";
const SBTC_TESTNET_DEPLOYER: &str = "SN3VMHXEN64ZZF71JQ5VESXDWTR301XTTXGF4J8F1";
const BOOT_TESTNET_DEPLOYER: &str = "ST000000000000000000002AMW42H";
const BOOT_MAINNET_DEPLOYER: &str = "SP000000000000000000002Q6VF78";

const NFT_TRAIT: &str = "SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.nft-trait";
const TESTNET_NFT_TRAIT: &str = "ST1NXBK3K5YYMD6FD41MVNP3JS1GABZ8TRVX023PT.nft-trait";

const REQUIREMENT_SOURCE: &str = "(define-read-only (get-one) (ok u1))";

const NFT_WRAPPER: &str = "SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.nft-wrapper";
const TESTNET_NFT_WRAPPER: &str = "ST1NXBK3K5YYMD6FD41MVNP3JS1GABZ8TRVX023PT.nft-wrapper";
const NFT_WRAPPER_SOURCE: &str = indoc! {"
    (define-read-only (get-wrapped)
      (contract-call? 'SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.nft-trait get-one))
"};

const WALLET_1_DERIVATION: &str = "m/44'/5757'/0'/0/1";

const PLAIN_SETTINGS: &[&str] = &["Devnet", "Testnet", "Mainnet"];

const REMOTE_TIP_HEIGHT: u32 = 556_946;
const TESTNET_NETWORK_ID: u32 = 0x8000_0000;
// A session that moves from this epoch to the default one deploys boot
// contracts on the way.
const EARLIER_EPOCH: StacksEpochId = StacksEpochId::Epoch30;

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

const SOURCE_FAILING_ANALYSIS: &str = "(define-read-only (get-sum) (ok (+ u1 true)))";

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
                    epoch = "latest"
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

    /// A project that replaces the boot contract `name` with `source`.
    fn overriding_boot_contract(name: &str, source: &str) -> Self {
        let project = Self::new(
            &formatdoc! {r#"
                [project.override_boot_contracts_source]
                {name} = "{name}.clar"
            "#},
            &[("app", APP_WITHOUT_SIMNET_CODE)],
            PLAIN_SETTINGS,
        );
        fs::write(project.dir.path().join(format!("{name}.clar")), source).unwrap();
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

    async fn try_list(&self, server: &ServerGuard) -> Result<Vec<ProjectContract>, String> {
        list_project_contracts(&self.manifest(), None, Some(&server.url())).await
    }

    async fn list(&self, server: &ServerGuard) -> Vec<ProjectContract> {
        self.try_list(server)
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

/// Serve each of the `contracts`, given as `(contract_id, source)`, from a
/// mock API.
async fn mock_api(contracts: &[(&str, &str)]) -> ServerGuard {
    let mut server = Server::new_async().await;
    server
        .mock("GET", "/v2/pox")
        .with_status(200)
        .with_header("content-type", "application/json")
        .with_body(r#"{"epochs": [{"epoch_id": "Epoch30", "start_height": 867867}]}"#)
        .create_async()
        .await;
    for (contract_id, source) in contracts {
        server
            .mock(
                "GET",
                format!("/extended/v3/smart-contracts/{contract_id}?include=source_code").as_str(),
            )
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(
                serde_json::json!({
                    "source_code": source,
                    "bitcoin_block": { "height": 868_000 },
                    "clarity_version": 3
                })
                .to_string(),
            )
            .create_async()
            .await;
    }
    server
}

/// Serve `REQUIREMENT_SOURCE` for each of `contract_ids` from a mock API.
async fn mock_contracts(contract_ids: &[&str]) -> ServerGuard {
    let contracts: Vec<_> = contract_ids
        .iter()
        .map(|contract_id| (*contract_id, REQUIREMENT_SOURCE))
        .collect();
    mock_api(&contracts).await
}

/// A testnet node at `REMOTE_TIP_HEIGHT`, in `epoch`, serving what a
/// session with remote data reads when it starts and nothing else.
async fn mock_node(epoch: StacksEpochId) -> ServerGuard {
    let mut server = Server::new_async().await;
    // The client retries on the 501 that mockito answers by default.
    server
        .mock("GET", mockito::Matcher::Any)
        .with_status(404)
        .expect_at_least(0)
        .create_async()
        .await;
    let block = serde_json::json!({
        "height": REMOTE_TIP_HEIGHT,
        "tenure_height": 184_037,
        "time": 1_735_934_294,
        "hash": "0xaff3b535a135348ed00023ec1bdc3da9005253a9ce80a4906ade03ea6685d342",
        "index_hash": "0x201cf66636e693d95998b40ddd0cbe038432806046eed11866052f15a9fa8fc5",
        "bitcoin_block": {
            "height": 882_262,
            "time": 1_735_451_504,
            "hash": "0x57f3e2bd4519e4263353bf6b7614a9cee7f2d36fe61409852d42e41afe5e6cad",
        },
    });
    let responses = [
        (
            mockito::Matcher::from("/v2/info"),
            serde_json::json!({
                "network_id": TESTNET_NETWORK_ID,
                "stacks_tip_height": REMOTE_TIP_HEIGHT,
            }),
        ),
        (
            mockito::Matcher::from("/v2/pox"),
            serde_json::json!({"epochs": [{"epoch_id": epoch, "start_height": 875_000}]}),
        ),
        (
            mockito::Matcher::Regex("^/extended/v3/blocks/.*$".to_string()),
            block,
        ),
    ];
    for (path, body) in responses {
        server
            .mock("GET", path)
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(body.to_string())
            .expect_at_least(0)
            .create_async()
            .await;
    }
    server
}

fn address(derivation: &str, network: &StacksNetwork) -> String {
    let (address, _, _) = compute_addresses(TEST_MNEMONIC, derivation, &network.get_networks());
    address
}

fn mainnet_deployer() -> String {
    address(DEFAULT_DERIVATION_PATH, &StacksNetwork::Mainnet)
}

/// The ids of the listing are the ones of the plan generated for each
/// on-chain network, and the project publishes the same contracts in both.
async fn assert_ids_agree_with_plans(
    project: &Project,
    contracts: &[ProjectContract],
    server: &ServerGuard,
) {
    for (network, deployer) in [
        (StacksNetwork::Devnet, DEPLOYER.to_string()),
        (StacksNetwork::Testnet, DEPLOYER.to_string()),
        (StacksNetwork::Mainnet, mainnet_deployer()),
    ] {
        let plan_ids = project.plan_ids(&network, server).await;
        assert!(!plan_ids.is_empty(), "{network:?}");

        for (simnet_id, plan_id) in &plan_ids {
            assert_eq!(
                id_on(find(contracts, simnet_id), &network),
                Some(plan_id.as_str()),
                "{simnet_id} on {network:?}"
            );
        }
        for contract in contracts {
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

fn boot_contract_ids(contracts: &[ProjectContract]) -> Vec<&str> {
    contracts
        .iter()
        .filter(|contract| contract.kind == ContractKind::Boot)
        .map(|contract| contract.contract_id.simnet.as_str())
        .collect()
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

    assert_ids_agree_with_plans(&project, &contracts, &server).await;
}

#[tokio::test]
async fn requirement_of_a_requirement_is_listed_as_one() {
    let project = Project::new(
        &formatdoc! {r#"
            [[project.requirements]]
            contract_id = "{NFT_WRAPPER}"
        "#},
        &[("app", APP_WITHOUT_SIMNET_CODE)],
        PLAIN_SETTINGS,
    );
    let server = mock_api(&[
        (NFT_WRAPPER, NFT_WRAPPER_SOURCE),
        (NFT_TRAIT, REQUIREMENT_SOURCE),
    ])
    .await;
    let contracts = project.list(&server).await;

    let dependency = find(&contracts, NFT_TRAIT);
    assert_eq!(dependency.kind, ContractKind::Requirement);
    assert_eq!(
        dependency.contract_id.testnet,
        Some(format!("{DEPLOYER}.nft-trait"))
    );
    assert_eq!(dependency.contract_id.mainnet.as_deref(), Some(NFT_TRAIT));

    assert_ids_agree_with_plans(&project, &contracts, &server).await;
}

#[tokio::test]
async fn requirement_that_only_a_remapped_one_needs_is_not_on_testnet() {
    let project = Project::new(
        &formatdoc! {r#"
            [[project.requirements]]
            contract_id = "{NFT_WRAPPER}"

            [remaps]
            "{NFT_WRAPPER}" = {{ testnet = "{TESTNET_NFT_WRAPPER}" }}
        "#},
        &[("app", APP_WITHOUT_SIMNET_CODE)],
        PLAIN_SETTINGS,
    );
    let server = mock_api(&[
        (NFT_WRAPPER, NFT_WRAPPER_SOURCE),
        (NFT_TRAIT, REQUIREMENT_SOURCE),
    ])
    .await;
    let contracts = project.list(&server).await;

    let wrapper = find(&contracts, NFT_WRAPPER);
    assert_eq!(
        wrapper.contract_id.testnet.as_deref(),
        Some(TESTNET_NFT_WRAPPER)
    );
    let dependency = find(&contracts, NFT_TRAIT);
    assert_eq!(dependency.contract_id.testnet, None);
    assert_eq!(
        dependency.contract_id.devnet,
        Some(format!("{DEPLOYER}.nft-trait"))
    );

    assert_ids_agree_with_plans(&project, &contracts, &server).await;
}

#[tokio::test]
async fn project_contract_follows_the_deployer_of_its_manifest_entry() {
    let project = Project::new(
        indoc! {r#"
            [contracts.labelled]
            path = "contracts/labelled.clar"
            deployer = "wallet_1"
            epoch = "latest"
        "#},
        &[],
        &["Mainnet"],
    );
    let root = project.dir.path();
    fs::write(
        root.join("contracts/labelled.clar"),
        APP_WITHOUT_SIMNET_CODE,
    )
    .unwrap();
    let with_wallet_1 = formatdoc! {r#"
        mnemonic = "{TEST_MNEMONIC}"

        [accounts.wallet_1]
        mnemonic = "{TEST_MNEMONIC}"
        derivation = "{WALLET_1_DERIVATION}"
    "#};
    project.write_settings("Devnet", &with_wallet_1);
    project.write_settings("Testnet", &with_wallet_1);
    let server = mock_contracts(&[]).await;
    let contracts = project.list(&server).await;

    let wallet_1 = address(WALLET_1_DERIVATION, &StacksNetwork::Testnet);
    assert_ne!(wallet_1, DEPLOYER);
    let labelled = find(&contracts, &format!("{wallet_1}.labelled"));
    assert_eq!(labelled.kind, ContractKind::Project);
    assert_eq!(
        labelled.contract_id.devnet,
        Some(format!("{wallet_1}.labelled"))
    );
    assert_eq!(
        labelled.contract_id.testnet,
        Some(format!("{wallet_1}.labelled"))
    );
    assert_eq!(
        labelled.contract_id.mainnet, None,
        "Mainnet.toml has no wallet_1 account"
    );
}

#[tokio::test]
async fn contract_that_fails_analysis_is_an_error() {
    let project = Project::new("", &[("app", SOURCE_FAILING_ANALYSIS)], PLAIN_SETTINGS);
    let server = mock_contracts(&[]).await;

    let error = project.try_list(&server).await.unwrap_err();
    assert!(error.contains("contracts/app.clar"), "{error}");
}

#[tokio::test]
async fn requirement_that_fails_analysis_is_an_error() {
    let project = Project::new(
        &formatdoc! {r#"
            [[project.requirements]]
            contract_id = "{NFT_TRAIT}"
        "#},
        &[("app", APP_WITHOUT_SIMNET_CODE)],
        PLAIN_SETTINGS,
    );
    let server = mock_api(&[(NFT_TRAIT, SOURCE_FAILING_ANALYSIS)]).await;

    let error = project.try_list(&server).await.unwrap_err();
    assert!(error.contains(NFT_TRAIT), "{error}");
}

#[tokio::test]
async fn error_names_the_failed_requirement_that_a_contract_needs() {
    let project = Project::new(
        &formatdoc! {r#"
            [[project.requirements]]
            contract_id = "{NFT_TRAIT}"
        "#},
        &[("app", APP_CALLING_NFT_TRAIT)],
        PLAIN_SETTINGS,
    );
    let server = mock_api(&[(NFT_TRAIT, SOURCE_FAILING_ANALYSIS)]).await;

    let error = project.try_list(&server).await.unwrap_err();
    let requirement_failure = format!("{NFT_TRAIT} failed to deploy");
    assert!(error.contains(&requirement_failure), "{error}");
    assert!(error.contains("contracts/app.clar"), "{error}");
}

#[tokio::test]
async fn overridden_boot_contract_that_fails_analysis_is_an_error() {
    let project = Project::overriding_boot_contract("pox-4", SOURCE_FAILING_ANALYSIS);
    let server = mock_contracts(&[]).await;

    let error = project.try_list(&server).await.unwrap_err();
    let pox_4 =
        format!("{BOOT_TESTNET_DEPLOYER}.pox-4 failed to deploy on simnet:\n  - Error (line 1");
    assert!(error.contains(&pox_4), "{error}");
    assert!(
        !error.contains(BOOT_MAINNET_DEPLOYER),
        "each boot contract is reported once: {error}"
    );
}

#[tokio::test]
async fn devnet_deployer_without_a_mnemonic_is_an_error() {
    let project = Project::new("", &[("app", APP_WITH_SIMNET_CODE)], PLAIN_SETTINGS);
    project.write_settings("Devnet", "balance = 100000");
    let server = mock_contracts(&[]).await;

    let error = project.try_list(&server).await.unwrap_err();
    assert!(
        error.contains("the account `deployer` of settings/Devnet.toml deploys `app`"),
        "{error}"
    );
}

#[tokio::test]
async fn settings_file_that_does_not_parse_is_an_error() {
    let project = Project::new("", &[("app", APP_WITHOUT_SIMNET_CODE)], &["Devnet"]);
    project.write_settings("Testnet", "mnemonic = \"unterminated");
    let server = mock_contracts(&[]).await;

    let error = project.try_list(&server).await.unwrap_err();
    assert!(error.contains("Testnet.toml"), "{error}");
}

#[test_case(DEFAULT_EPOCH; "on a chain in the epoch of its contracts")]
#[test_case(EARLIER_EPOCH; "on a chain in an earlier epoch")]
#[tokio::test]
async fn project_with_remote_data_lists_only_its_own_contracts(remote_epoch: StacksEpochId) {
    let server = mock_node(remote_epoch).await;
    let project = Project::new(
        &formatdoc! {r#"
            [repl.remote_data]
            enabled = true
            api_url = "{}"
            initial_height = {REMOTE_TIP_HEIGHT}
        "#, server.url()},
        &[("app", APP_WITHOUT_SIMNET_CODE)],
        PLAIN_SETTINGS,
    );
    let manifest_path = project.dir.path().join("Clarinet.toml");
    let manifest = ProjectManifest::from_location(&manifest_path, true).unwrap();
    let contracts = list_project_contracts(&manifest, None, None)
        .await
        .expect("project contracts should be listed");

    let listed: Vec<_> = contracts
        .iter()
        .map(|contract| (contract.name.as_str(), contract.kind))
        .collect();
    assert_eq!(listed, [("app", ContractKind::Project)]);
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
async fn testnet_requirement_remapped_on_mainnet_points_at_its_destination() {
    let project = Project::new(
        &formatdoc! {r#"
            [[project.requirements]]
            contract_id = "{TESTNET_NFT_TRAIT}"

            [remaps]
            "{TESTNET_NFT_TRAIT}" = {{ mainnet = "{NFT_TRAIT}" }}
        "#},
        &[],
        PLAIN_SETTINGS,
    );
    let server = mock_contracts(&[TESTNET_NFT_TRAIT]).await;
    let contracts = project.list(&server).await;

    let requirement = find(&contracts, TESTNET_NFT_TRAIT);
    assert_eq!(requirement.contract_id.mainnet.as_deref(), Some(NFT_TRAIT));
    assert_eq!(
        requirement.contract_id.testnet.as_deref(),
        Some(TESTNET_NFT_TRAIT),
        "a mainnet remap does not apply to testnet"
    );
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
    let project = Project::overriding_boot_contract("signers-voting", REQUIREMENT_SOURCE);
    let server = mock_contracts(&[]).await;
    let contracts = project.list(&server).await;

    let signers_voting = find(
        &contracts,
        &format!("{BOOT_TESTNET_DEPLOYER}.signers-voting"),
    );
    assert_eq!(signers_voting.kind, ContractKind::Boot);
    assert_eq!(function_names(&signers_voting.interface), ["get-one"]);
    assert_eq!(signers_voting.contract_id.devnet, None);
    assert_eq!(signers_voting.contract_id.testnet, None);
    assert_eq!(signers_voting.contract_id.mainnet, None);

    let pox_3 = find(&contracts, &format!("{BOOT_TESTNET_DEPLOYER}.pox-3"));
    assert_eq!(
        pox_3.contract_id.mainnet,
        Some(format!("{BOOT_MAINNET_DEPLOYER}.pox-3"))
    );
}

#[tokio::test]
async fn boot_contracts_do_not_depend_on_the_epochs_of_the_project() {
    // A contract with no epoch is deployed in one of the first epochs.
    let early = Project::new(
        indoc! {r#"
            [contracts.early]
            path = "contracts/early.clar"
        "#},
        &[],
        PLAIN_SETTINGS,
    );
    let source_path = early.dir.path().join("contracts/early.clar");
    fs::write(source_path, APP_WITHOUT_SIMNET_CODE).unwrap();
    let latest = Project::new("", &[("app", APP_WITHOUT_SIMNET_CODE)], PLAIN_SETTINGS);
    let server = mock_contracts(&[]).await;

    let early_contracts = early.list(&server).await;
    let latest_contracts = latest.list(&server).await;
    assert_eq!(
        boot_contract_ids(&early_contracts),
        boot_contract_ids(&latest_contracts)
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
