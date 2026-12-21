use std::fs;
use std::path::Path;

use clarinet_deployments::{
    generate_default_deployment, generate_default_deployment_with_cache, FetchRetries,
};
use clarinet_files::{ProjectManifest, StacksNetwork};
use clarinet_utils::DEFAULT_DEPLOYER_MNEMONIC as TEST_MNEMONIC;
use clarity_repl::utils::Environment;
use indoc::formatdoc;
use mockito::Server;
use tempfile::TempDir;

const PARENT: &str = "SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.parent";
const CHILD: &str = "SP3FBR2AGK5H9QBDH3EEN6DF8EK8JY7RX8QJ5SVTE.child";

fn path(contract_id: &str) -> String {
    format!("/extended/v3/smart-contracts/{contract_id}?include=source_code")
}

/// A testnet project that requires `PARENT`.
fn project(root: &Path) -> ProjectManifest {
    fs::create_dir_all(root.join("settings")).unwrap();
    #[rustfmt::skip]
    let manifest = formatdoc!(r#"
        [project]
        name = "fetch-errors"
        authors = []
        description = ""
        requirements = [{{ contract_id = "{PARENT}" }}]
    "#);
    fs::write(root.join("Clarinet.toml"), manifest).unwrap();
    #[rustfmt::skip]
    let settings = formatdoc!(r#"
        [network]
        name = "testnet"
        deployment_fee_rate = 10

        [accounts.deployer]
        mnemonic = "{TEST_MNEMONIC}"
    "#);
    fs::write(root.join("settings/Testnet.toml"), settings).unwrap();
    ProjectManifest::from_location(&root.join("Clarinet.toml"), false).unwrap()
}

#[tokio::test]
async fn missing_dependency_names_the_requirement_that_needs_it() {
    let mut server = Server::new_async().await;
    let epochs =
        serde_json::json!({ "epochs": [{ "epoch_id": "Epoch30", "start_height": 867_867 }] });
    let _epochs = server
        .mock("GET", "/v2/pox")
        .with_body(epochs.to_string())
        .create_async()
        .await;
    let body = serde_json::json!({
        "source_code": format!("(define-public (go) (contract-call? '{CHILD} ping))"),
        "bitcoin_block": { "height": 868_000 },
        "clarity_version": 3
    });
    let _parent = server
        .mock("GET", path(PARENT).as_str())
        .with_body(body.to_string())
        .create_async()
        .await;
    let _child = server
        .mock("GET", path(CHILD).as_str())
        .with_status(404)
        .create_async()
        .await;
    let dir = TempDir::new().unwrap();
    let manifest = project(dir.path());

    let Err(error) = generate_default_deployment(
        &manifest,
        &StacksNetwork::Testnet,
        false,
        None,
        Some(&server.url()),
        Environment::OnChain,
    )
    .await
    else {
        panic!("a missing dependency should fail the plan");
    };

    assert!(
        error.contains(&format!("{CHILD} is not deployed")),
        "{error}"
    );
    assert!(
        error.contains(&format!("{CHILD} is required by {PARENT}")),
        "{error}"
    );
}

#[tokio::test]
async fn fail_fast_plan_never_retries() {
    let mut server = Server::new_async().await;
    let failing = server
        .mock("GET", path(PARENT).as_str())
        .with_status(503)
        .expect(1)
        .create_async()
        .await;
    let dir = TempDir::new().unwrap();
    let manifest = project(dir.path());

    let _ = generate_default_deployment_with_cache(
        &manifest,
        &StacksNetwork::Testnet,
        false,
        None,
        Some(&server.url()),
        Environment::OnChain,
        FetchRetries::FailFast,
        None,
    )
    .await;

    failing.assert_async().await;
}
