//! Contracts that already exist on the target network are pointed at that
//! deployment instead of being redeployed under the project's deployer.

use std::collections::{BTreeMap, HashMap};

use clarinet_files::{ProjectManifest, StacksNetwork};
use clarity::vm::types::QualifiedContractIdentifier;
use clarity_repl::repl::boot::{SBTC_BOOT_CONTRACTS, SBTC_TESTNET_ADDRESS_PRINCIPAL};

use crate::requirement_fetch::ApiKey;
use crate::requirements::{fetch_published_source, verification_client};
use crate::source_remap::{qualify_remapped_relative_references, remap_contract_ids};
use crate::types::ContractRemaps;

/// Well-known contracts and where they are deployed on `network`.
///
/// Applied unless the project sets `builtin_remaps = false` to redeploy its
/// requirements instead of reusing these deployments. Explicit `[remaps]`
/// entries still apply and take precedence, even with built-ins disabled.
/// Only list contracts whose deployment on that network is maintained.
fn default_contract_remaps(network: &StacksNetwork) -> ContractRemaps {
    match network {
        StacksNetwork::Testnet => SBTC_BOOT_CONTRACTS
            .iter()
            .map(|(mainnet_id, _)| {
                let testnet_id = QualifiedContractIdentifier::new(
                    SBTC_TESTNET_ADDRESS_PRINCIPAL.clone(),
                    mainnet_id.name.clone(),
                );
                (mainnet_id.clone(), testnet_id)
            })
            .collect(),
        StacksNetwork::Simnet | StacksNetwork::Devnet | StacksNetwork::Mainnet => {
            ContractRemaps::default()
        }
    }
}

/// The `[remaps]` entries the project itself declares for `network`.
pub fn project_remaps(
    manifest: &ProjectManifest,
    network: &StacksNetwork,
) -> Result<ContractRemaps, String> {
    let mut remaps = ContractRemaps::default();
    for (source, config) in &manifest.remaps {
        if let Some(destination) = config.for_network(network) {
            remaps.insert_str(source, destination)?;
        }
    }
    Ok(remaps)
}

/// Every remap that applies on `network`: the defaults, then the project's own
/// on top.
pub fn resolve_contract_remaps(
    manifest: &ProjectManifest,
    network: &StacksNetwork,
) -> Result<ContractRemaps, String> {
    let mut remaps = if manifest.project.builtin_remaps {
        default_contract_remaps(network)
    } else {
        ContractRemaps::default()
    };
    remaps.extend(project_remaps(manifest, network)?);
    Ok(remaps)
}

/// On testnet, remap a requirement at a testnet address to itself, unless
/// another remap covers it. The plan then uses the deployed contract in place
/// and does not publish a copy. This applies to listed requirements and to
/// discovered dependencies alike, so that every reference to a contract uses
/// the same instance. Mainnet plans never publish requirements, so they need
/// no such remap.
pub fn use_testnet_requirement_in_place(
    remaps: &mut ContractRemaps,
    contract_id: &QualifiedContractIdentifier,
    network: &StacksNetwork,
) {
    if matches!(network, StacksNetwork::Testnet)
        && !contract_id.issuer.is_mainnet()
        && !remaps.contains(contract_id)
    {
        remaps.extend(ContractRemaps::from_iter([(
            contract_id.clone(),
            contract_id.clone(),
        )]));
    }
}

/// Warnings for project remaps whose destination is not published, or whose
/// published source differs from the contract it stands in for.
///
/// Best effort: a network failure becomes a warning too, so an offline plan
/// generation still succeeds.
pub async fn check_requirement_remaps(
    remaps: &BTreeMap<QualifiedContractIdentifier, QualifiedContractIdentifier>,
    sources: &HashMap<QualifiedContractIdentifier, String>,
    all_remaps: &ContractRemaps,
    api_base_url: Option<&str>,
) -> Vec<String> {
    let client = verification_client();
    let api_key = ApiKey::from_env();
    let mut warnings = vec![];
    for (contract_id, remap) in remaps {
        match fetch_published_source(&client, api_key.as_ref(), remap, api_base_url).await {
            Ok(None) => warnings.push(format!(
                "requirement {contract_id} is remapped to {remap}, which is not published"
            )),
            Ok(Some(remap_source)) => {
                if sources.get(contract_id).is_some_and(|source| {
                    !is_remapped_copy(source, &remap_source, contract_id, all_remaps)
                }) {
                    warnings.push(format!("requirement {contract_id} is remapped to {remap}, whose source differs; check that it provides the same interface"));
                }
            }
            Err(e) => warnings.push(format!(
                "unable to verify remap of {contract_id} to {remap}: {e}"
            )),
        }
    }
    warnings
}

/// Whether `remap_source` is `source` pointed at the remapped contracts.
///
/// Whoever deployed the copy may have kept relative references (`.base`) or
/// qualified them to their remap destination, so either form matches.
fn is_remapped_copy(
    source: &str,
    remap_source: &str,
    contract_id: &QualifiedContractIdentifier,
    all_remaps: &ContractRemaps,
) -> bool {
    let normalize = |source: &str| remap_contract_ids(source, all_remaps.pairs());
    normalize(source) == remap_source
        || qualify_remapped_relative_references(source, contract_id, all_remaps)
            .is_some_and(|qualified| normalize(&qualified) == remap_source)
}

#[cfg(test)]
mod tests {
    use clarity_repl::repl::boot::{SBTC_MAINNET_ADDRESS, SBTC_TESTNET_ADDRESS};

    use super::*;

    fn parse_contract_id(contract_id: &str) -> Result<QualifiedContractIdentifier, String> {
        QualifiedContractIdentifier::parse(contract_id)
            .map_err(|_| format!("malformatted contract_id: {contract_id}"))
    }

    #[test]
    fn sbtc_is_remapped_to_its_testnet_deployment() {
        let remaps = default_contract_remaps(&StacksNetwork::Testnet);
        for name in ["sbtc-registry", "sbtc-token", "sbtc-deposit"] {
            let mainnet_id = parse_contract_id(&format!("{SBTC_MAINNET_ADDRESS}.{name}")).unwrap();
            assert_eq!(
                remaps.get(&mainnet_id).unwrap().to_string(),
                format!("{SBTC_TESTNET_ADDRESS}.{name}")
            );
        }
    }

    #[test]
    fn defaults_only_apply_to_testnet() {
        for network in [
            StacksNetwork::Simnet,
            StacksNetwork::Devnet,
            StacksNetwork::Mainnet,
        ] {
            assert!(default_contract_remaps(&network).is_empty(), "{network:?}");
        }
    }

    #[test]
    fn layered_remaps_resolve_by_precedence() {
        let id = |id: &str| parse_contract_id(id).unwrap();
        let token = id(&format!("{SBTC_MAINNET_ADDRESS}.sbtc-token"));
        let registry = id(&format!("{SBTC_MAINNET_ADDRESS}.sbtc-registry"));
        let mock_token = id("ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.mock-token");

        let mut project = ContractRemaps::default();
        project
            .insert_str(
                SBTC_MAINNET_ADDRESS,
                "ST1NXBK3K5YYMD6FD41MVNP3JS1GABZ8TRVX023PT",
            )
            .unwrap();
        project
            .insert_str(&token.to_string(), &mock_token.to_string())
            .unwrap();
        let mut remaps = default_contract_remaps(&StacksNetwork::Testnet);
        remaps.extend(project);

        assert_eq!(
            remaps.get(&token),
            Some(mock_token),
            "a contract entry beats the address entry of its issuer"
        );
        assert_eq!(
            remaps.get(&registry).unwrap().to_string(),
            "ST1NXBK3K5YYMD6FD41MVNP3JS1GABZ8TRVX023PT.sbtc-registry",
            "a project address entry replaces the defaults of that address"
        );
        assert_eq!(
            remaps.get(&id("SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.nft-trait")),
            None
        );
    }

    #[test]
    fn an_address_only_remaps_to_an_address() {
        let mut remaps = ContractRemaps::default();
        let err = remaps
            .insert_str(
                "SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9",
                "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.nft-trait",
            )
            .unwrap_err();
        assert!(err.contains("an address remaps to an address"), "{err}");
        assert!(remaps.is_empty());
    }

    #[tokio::test]
    async fn unpublished_or_different_destinations_are_reported() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock(
                "GET",
                "/extended/v3/smart-contracts/ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.missing?include=source_code",
            )
            .with_status(404)
            .create_async()
            .await;
        server
            .mock(
                "GET",
                "/extended/v3/smart-contracts/ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.other?include=source_code",
            )
            .with_status(200)
            .with_body(r#"{"source_code": "(define-read-only (b) u2)", "bitcoin_block": {"height": 1}}"#)
            .create_async()
            .await;
        server
            .mock(
                "GET",
                "/extended/v3/smart-contracts/ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.same?include=source_code",
            )
            .with_status(200)
            .with_body(r#"{"source_code": "(define-read-only (a) u1)", "bitcoin_block": {"height": 1}}"#)
            .create_async()
            .await;

        let id = |id: &str| parse_contract_id(id).unwrap();
        let remaps = BTreeMap::from([
            (
                id("SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.missing"),
                id("ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.missing"),
            ),
            (
                id("SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.other"),
                id("ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.other"),
            ),
            (
                id("SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.same"),
                id("ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.same"),
            ),
        ]);
        let sources = HashMap::from([
            (
                id("SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.other"),
                "(define-read-only (a) u1)".to_string(),
            ),
            (
                id("SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.same"),
                "(define-read-only (a) u1)".to_string(),
            ),
        ]);

        let warnings = check_requirement_remaps(
            &remaps,
            &sources,
            &ContractRemaps::from_iter(remaps.clone()),
            Some(&server.url()),
        )
        .await;

        assert_eq!(warnings.len(), 2, "{warnings:?}");
        assert!(
            warnings[0].ends_with(".missing, which is not published"),
            "{warnings:?}"
        );
        assert!(
            warnings[1].contains(".other, whose source differs"),
            "{warnings:?}"
        );
    }

    #[test]
    fn a_copy_may_keep_or_qualify_relative_references() {
        let id = |id: &str| parse_contract_id(id).unwrap();
        let wrapper = id("SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.wrapper");
        let remaps = ContractRemaps::from_iter([(
            id("SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.base"),
            id("ST1NXBK3K5YYMD6FD41MVNP3JS1GABZ8TRVX023PT.canonical-base"),
        )]);
        let source = "(contract-call? .base f)";
        let qualified =
            "(contract-call? 'ST1NXBK3K5YYMD6FD41MVNP3JS1GABZ8TRVX023PT.canonical-base f)";
        assert!(is_remapped_copy(source, source, &wrapper, &remaps));
        assert!(is_remapped_copy(source, qualified, &wrapper, &remaps));
        assert!(!is_remapped_copy(
            source,
            "(contract-call? .other f)",
            &wrapper,
            &remaps
        ));
    }

    #[tokio::test]
    async fn a_copy_pointing_at_remapped_contracts_matches() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock(
                "GET",
                "/extended/v3/smart-contracts/ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.wrapper?include=source_code",
            )
            .with_status(200)
            .with_body(
                serde_json::json!({
                    "source_code": "(contract-call? 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.base f)",
                    "bitcoin_block": { "height": 1 }
                })
                .to_string(),
            )
            .create_async()
            .await;

        let id = |id: &str| parse_contract_id(id).unwrap();
        let wrapper = id("SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.wrapper");
        let wrapper_remap = id("ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.wrapper");
        let remaps = BTreeMap::from([(wrapper.clone(), wrapper_remap.clone())]);
        let all_remaps = ContractRemaps::from_iter([
            (wrapper.clone(), wrapper_remap),
            (
                id("SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.base"),
                id("ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.base"),
            ),
        ]);
        let sources = HashMap::from([(
            wrapper,
            "(contract-call? 'SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.base f)".to_string(),
        )]);

        let warnings =
            check_requirement_remaps(&remaps, &sources, &all_remaps, Some(&server.url())).await;

        assert_eq!(warnings, Vec::<String>::new());
    }
}
