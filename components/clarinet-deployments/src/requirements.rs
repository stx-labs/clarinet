use std::collections::HashMap;
use std::path::{Path, PathBuf};

use clarinet_defaults::{DEFAULT_CLARITY_VERSION, DEFAULT_EPOCH};
use clarinet_files::{paths, FileAccessor};
use clarity::types::chainstate::StacksAddress;
use clarity::types::{Address, StacksEpochId};
use clarity::vm::types::QualifiedContractIdentifier;
use clarity::vm::ClarityVersion;
use clarity_repl::repl::clarity_version_from_u8;
use clarity_repl::repl::remote_data::EpochSchedule;
use clarity_repl::ueprint;
use reqwest::Url;
use serde::{Deserialize, Serialize};

use crate::requirement_fetch::{
    attempt, client_builder, contract_url, is_hiro_host, ApiKey, Contract, Failure,
    RequirementFetcher, Resource,
};

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ContractMetadata {
    pub epoch: StacksEpochId,
    pub clarity_version: ClarityVersion,
}

impl Default for ContractMetadata {
    fn default() -> Self {
        ContractMetadata {
            epoch: DEFAULT_EPOCH,
            clarity_version: DEFAULT_CLARITY_VERSION,
        }
    }
}

/// The epoch schedules fetched so far, by API base URL, so that the
/// requirements of one deployment plan share them.
#[derive(Default)]
pub struct EpochSchedules(HashMap<String, EpochSchedule>);

impl EpochSchedules {
    async fn get(
        &mut self,
        api_base_url: &str,
        fetcher: &mut RequirementFetcher,
    ) -> Result<&EpochSchedule, String> {
        if !self.0.contains_key(api_base_url) {
            let schedule = fetch_epoch_schedule(api_base_url, fetcher).await?;
            self.0.insert(api_base_url.to_string(), schedule);
        }
        Ok(&self.0[api_base_url])
    }
}

pub(crate) async fn retrieve_contract(
    contract_id: &QualifiedContractIdentifier,
    cache_location: &Path,
    file_accessor: &Option<&dyn FileAccessor>,
    api_base_url: Option<&str>,
    epoch_schedules: &mut EpochSchedules,
    fetcher: &mut RequirementFetcher,
) -> Result<(String, StacksEpochId, ClarityVersion, PathBuf), String> {
    let contract_deployer = contract_id.issuer.to_address();
    let contract_name = contract_id.name.to_string();

    let requirements_dir = cache_location.join("requirements");
    let contract_location =
        requirements_dir.join(format!("{contract_deployer}.{contract_name}.clar"));
    let metadata_location =
        requirements_dir.join(format!("{contract_deployer}.{contract_name}.json"));

    let (contract_source, metadata_json) = match file_accessor {
        None => (
            paths::read_content_as_utf8(&contract_location),
            paths::read_content_as_utf8(&metadata_location),
        ),
        Some(file_accessor) => (
            file_accessor
                .read_file(contract_location.to_string_lossy().into_owned())
                .await,
            file_accessor
                .read_file(metadata_location.to_string_lossy().into_owned())
                .await,
        ),
    };

    if let (Ok(contract_source), Ok(metadata_json)) = (contract_source, metadata_json) {
        // Writes aren't atomic: torn metadata is a cache miss.
        match serde_json::from_str::<ContractMetadata>(&metadata_json) {
            Ok(metadata) => {
                return Ok((
                    contract_source,
                    metadata.epoch,
                    metadata.clarity_version,
                    contract_location,
                ))
            }
            Err(e) => ueprint!(
                "warning: refetching {contract_id}, its cached metadata is unreadable: {e}"
            ),
        }
    }

    let is_mainnet = StacksAddress::from_string(&contract_deployer)
        .unwrap()
        .is_mainnet();

    let api_base_url = api_base_url.unwrap_or_else(|| default_api_base_url(is_mainnet));
    let contract = fetcher
        .fetch(api_base_url, &contract_deployer, &contract_name)
        .await
        .map_err(|e| e.to_string())?;

    let burn_height = contract.bitcoin_block.height;
    let epoch = epoch_schedules
        .get(api_base_url, fetcher)
        .await?
        .epoch_at(burn_height)
        .ok_or_else(|| format!("No Stacks epoch at Bitcoin height {burn_height}"))?;
    let clarity_version = match contract.clarity_version {
        Some(v) => clarity_version_from_u8(v).ok_or_else(|| {
            format!("contract {contract_id} uses Clarity version {v}, which this version of Clarinet does not support. Upgrade Clarinet.")
        })?,
        None => ClarityVersion::default_for_epoch(epoch),
    };

    match file_accessor {
        None => {
            paths::write_content(&contract_location, contract.source_code.as_bytes())?;
            paths::write_content(
                &metadata_location,
                serde_json::to_string_pretty(&ContractMetadata {
                    epoch,
                    clarity_version,
                })
                .unwrap()
                .as_bytes(),
            )?;
        }
        Some(file_accessor) => {
            file_accessor
                .write_file(
                    contract_location.to_string_lossy().into_owned(),
                    contract.source_code.as_bytes(),
                )
                .await?;
            file_accessor
                .write_file(
                    metadata_location.to_string_lossy().into_owned(),
                    serde_json::to_string_pretty(&ContractMetadata {
                        epoch,
                        clarity_version,
                    })
                    .unwrap()
                    .as_bytes(),
                )
                .await?;
        }
    };

    Ok((
        contract.source_code,
        epoch,
        clarity_version,
        contract_location,
    ))
}

fn default_api_base_url(is_mainnet: bool) -> &'static str {
    if is_mainnet {
        "https://api.hiro.so"
    } else {
        "https://api.testnet.hiro.so"
    }
}

async fn fetch_epoch_schedule(
    api_base_url: &str,
    fetcher: &mut RequirementFetcher,
) -> Result<EpochSchedule, String> {
    let url = format!("{api_base_url}/v2/pox");
    fetcher
        .fetch_json(url, Resource::EpochSchedule)
        .await
        .map_err(|e| e.to_string())
}

/// A client for optional checks: a slow node must not hold up a plan.
pub(crate) fn verification_client() -> reqwest::Client {
    let builder = client_builder();
    #[cfg(not(target_arch = "wasm32"))]
    let builder = builder.timeout(std::time::Duration::from_secs(5));
    builder.build().unwrap_or_default()
}

/// Fetch the source of `contract_id` from the network its address belongs
/// to, or `None` if no such contract is published there. One attempt, for
/// optional checks.
pub(crate) async fn fetch_published_source(
    client: &reqwest::Client,
    api_key: Option<&ApiKey>,
    contract_id: &QualifiedContractIdentifier,
    api_base_url: Option<&str>,
) -> Result<Option<String>, String> {
    let api_base_url =
        api_base_url.unwrap_or_else(|| default_api_base_url(contract_id.issuer.is_mainnet()));
    let url = contract_url(
        api_base_url,
        &contract_id.issuer.to_address(),
        contract_id.name.as_str(),
    );
    let parsed = Url::parse(&url).map_err(|e| format!("invalid API URL {url}: {e}"))?;
    let api_key = api_key.filter(|_| is_hiro_host(&parsed));
    match attempt(client, &parsed, api_key).await {
        Ok(body) => serde_json::from_str::<Contract>(&body)
            .map(|contract| Some(contract.source_code))
            .map_err(|e| format!("Unable to parse contract json data {url}: {e}")),
        Err(Failure::NotFound) => Ok(None),
        Err(failure) => Err(format!("Unable to retrieve contract {url}: {failure}")),
    }
}

#[cfg(test)]
mod tests {
    use mockito::Server;

    use super::*;
    use crate::requirement_fetch::Sleeper;

    const TEST_DEPLOYER: &str = "SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4";
    const TEST_CONTRACT_NAME: &str = "test-contract";
    const TEST_SOURCE: &str = "(define-public (hello) (ok u1))";

    /// A contract published in epoch 3.0, per `mock_epochs`.
    fn contract_body() -> String {
        serde_json::json!({
            "source_code": TEST_SOURCE,
            "bitcoin_block": { "height": 868_000 },
            "clarity_version": 3
        })
        .to_string()
    }

    async fn mock_epochs(server: &mut mockito::ServerGuard) -> mockito::Mock {
        let epochs = serde_json::json!({ "epochs": [
            { "epoch_id": "Epoch25", "start_height": 840_360 },
            { "epoch_id": "Epoch30", "start_height": 867_867 },
            { "epoch_id": "Epoch31", "start_height": 875_000 },
        ]});
        server
            .mock("GET", "/v2/pox")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(epochs.to_string())
            .expect(1)
            .create_async()
            .await
    }

    fn contract_path() -> String {
        format!(
            "/extended/v3/smart-contracts/{TEST_DEPLOYER}.{TEST_CONTRACT_NAME}?include=source_code"
        )
    }

    fn fetcher() -> RequirementFetcher {
        RequirementFetcher::new(None, Sleeper::Recorded(Default::default())).unwrap()
    }

    /// The error from retrieving the test contract when `/v2/pox` answers
    /// with `status` and `body`.
    async fn retrieve_error_with_pox(status: usize, body: &str) -> String {
        let mut server = Server::new_async().await;
        server
            .mock("GET", contract_path().as_str())
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(contract_body())
            .create_async()
            .await;
        server
            .mock("GET", "/v2/pox")
            .with_status(status)
            .with_body(body)
            .create_async()
            .await;
        let cache_dir = tempfile::tempdir().unwrap();
        let contract_id =
            QualifiedContractIdentifier::parse(&format!("{TEST_DEPLOYER}.{TEST_CONTRACT_NAME}"))
                .unwrap();

        retrieve_contract(
            &contract_id,
            cache_dir.path(),
            &None,
            Some(&server.url()),
            &mut EpochSchedules::default(),
            &mut fetcher(),
        )
        .await
        .unwrap_err()
    }

    #[tokio::test]
    async fn an_unusable_epoch_schedule_fails_the_requirement() {
        let unavailable = retrieve_error_with_pox(404, "").await;
        assert!(unavailable.contains("/v2/pox: 404"), "{unavailable}");
        assert!(!unavailable.contains("not deployed"), "{unavailable}");

        let malformed = retrieve_error_with_pox(200, "{}").await;
        assert!(
            malformed.contains("unexpected response from"),
            "{malformed}"
        );

        // `contract_body` is published before this epoch starts.
        let only_later_epoch = r#"{"epochs": [{"epoch_id": "Epoch31", "start_height": 875000}]}"#;
        let no_epoch = retrieve_error_with_pox(200, only_later_epoch).await;
        assert!(
            no_epoch.contains("No Stacks epoch at Bitcoin height 868000"),
            "{no_epoch}"
        );
    }

    #[tokio::test]
    async fn epoch_schedule_fetch_is_retried() {
        let mut server = Server::new_async().await;
        server
            .mock("GET", contract_path().as_str())
            .with_body(contract_body())
            .create_async()
            .await;
        let _failing = server
            .mock("GET", "/v2/pox")
            .with_status(503)
            .expect(1)
            .create_async()
            .await;
        let _epochs = mock_epochs(&mut server).await;
        let cache_dir = tempfile::tempdir().unwrap();
        let contract_id =
            QualifiedContractIdentifier::parse(&format!("{TEST_DEPLOYER}.{TEST_CONTRACT_NAME}"))
                .unwrap();

        retrieve_contract(
            &contract_id,
            cache_dir.path(),
            &None,
            Some(&server.url()),
            &mut EpochSchedules::default(),
            &mut fetcher(),
        )
        .await
        .unwrap();
    }

    #[tokio::test]
    async fn requirements_of_one_plan_share_the_epoch_schedule() {
        let mut server = Server::new_async().await;
        let names = ["first", "second"];
        for name in names {
            let path =
                format!("/extended/v3/smart-contracts/{TEST_DEPLOYER}.{name}?include=source_code");
            server
                .mock("GET", path.as_str())
                .with_status(200)
                .with_header("content-type", "application/json")
                .with_body(contract_body())
                .create_async()
                .await;
        }
        let epochs_mock = mock_epochs(&mut server).await;
        let cache_dir = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(cache_dir.path().join("requirements")).unwrap();

        let mut epoch_schedules = EpochSchedules::default();
        let mut fetcher = fetcher();
        for name in names {
            let contract_id =
                QualifiedContractIdentifier::parse(&format!("{TEST_DEPLOYER}.{name}")).unwrap();
            retrieve_contract(
                &contract_id,
                cache_dir.path(),
                &None,
                Some(&server.url()),
                &mut epoch_schedules,
                &mut fetcher,
            )
            .await
            .unwrap();
        }

        epochs_mock.assert_async().await;
    }

    #[tokio::test]
    async fn test_retrieve_contract_fetches_and_caches() {
        let mut server = Server::new_async().await;

        let mock = server
            .mock("GET", contract_path().as_str())
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(contract_body())
            .expect(1)
            .create_async()
            .await;
        let epochs_mock = mock_epochs(&mut server).await;

        let cache_dir = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(cache_dir.path().join("requirements")).unwrap();

        let contract_id =
            QualifiedContractIdentifier::parse(&format!("{TEST_DEPLOYER}.{TEST_CONTRACT_NAME}"))
                .unwrap();
        let api_url = server.url();
        let retrieve = || async {
            let mut epoch_schedules = EpochSchedules::default();
            retrieve_contract(
                &contract_id,
                cache_dir.path(),
                &None,
                Some(&api_url),
                &mut epoch_schedules,
                &mut fetcher(),
            )
            .await
            .unwrap()
        };

        // First call: fetches from mock server and caches
        let (source, epoch, clarity_version, location) = retrieve().await;

        assert_eq!(source, TEST_SOURCE);
        assert_eq!(epoch, StacksEpochId::Epoch30);
        assert_eq!(clarity_version, ClarityVersion::Clarity3);
        assert!(location.to_string_lossy().contains(TEST_CONTRACT_NAME));

        // Verify cache files were written
        let cached_source = std::fs::read_to_string(
            cache_dir
                .path()
                .join("requirements")
                .join(format!("{TEST_DEPLOYER}.{TEST_CONTRACT_NAME}.clar")),
        )
        .unwrap();
        assert_eq!(cached_source, TEST_SOURCE);

        // Second call: should use cache (mocks expect exactly 1 call)
        let (source2, epoch2, clarity_version2, _) = retrieve().await;

        assert_eq!(source2, TEST_SOURCE);
        assert_eq!(epoch2, StacksEpochId::Epoch30);
        assert_eq!(clarity_version2, ClarityVersion::Clarity3);
        mock.assert_async().await;
        epochs_mock.assert_async().await;
    }

    #[tokio::test]
    async fn torn_cached_metadata_is_refetched() {
        let mut server = Server::new_async().await;
        let mock = server
            .mock("GET", contract_path().as_str())
            .with_body(contract_body())
            .expect(1)
            .create_async()
            .await;
        let _epochs = mock_epochs(&mut server).await;
        let cache_dir = tempfile::tempdir().unwrap();
        let cached = |extension: &str| {
            cache_dir
                .path()
                .join("requirements")
                .join(format!("{TEST_DEPLOYER}.{TEST_CONTRACT_NAME}.{extension}"))
        };
        paths::write_content(&cached("clar"), b"(stale").unwrap();
        paths::write_content(&cached("json"), br#"{"epoch":"#).unwrap();
        let contract_id =
            QualifiedContractIdentifier::parse(&format!("{TEST_DEPLOYER}.{TEST_CONTRACT_NAME}"))
                .unwrap();

        let (source, ..) = retrieve_contract(
            &contract_id,
            cache_dir.path(),
            &None,
            Some(&server.url()),
            &mut EpochSchedules::default(),
            &mut fetcher(),
        )
        .await
        .unwrap();

        mock.assert_async().await;
        assert_eq!(source, TEST_SOURCE);
    }
}
