use clarity::types::chainstate::{
    BlockHeaderHash, BurnchainHeaderHash, ConsensusHash, SortitionId, StacksBlockId, VRFSeed,
};
use clarity::types::StacksEpochId;
use clarity::vm::errors::VmExecutionError;
use clarity_types::types::QualifiedContractIdentifier;
use serde::de::{DeserializeOwned, Error as SerdeError, IgnoredAny};
use serde::{Deserialize, Deserializer};

use crate::repl::settings::ApiUrl;

pub mod context;
pub mod fs;
mod http_request;

/// The Bitcoin height each of a network's epochs starts at.
#[derive(Clone, Debug, Deserialize)]
#[serde(from = "PoxResponse")]
pub struct EpochSchedule(Vec<EpochStart>);

#[derive(Clone, Debug)]
struct EpochStart {
    epoch: StacksEpochId,
    burn_height: u64,
}

impl EpochSchedule {
    /// The epoch of a Stacks block anchored to the Bitcoin block at `burn_height`.
    pub fn epoch_at(&self, burn_height: u32) -> Option<StacksEpochId> {
        self.0
            .iter()
            .rev()
            .find(|start| start.burn_height <= u64::from(burn_height))
            .map(|start| start.epoch)
    }
}

/// Body of `GET /v2/pox`, which lists the epochs in ascending order.
#[derive(Deserialize)]
struct PoxResponse {
    epochs: Vec<PoxEpoch>,
}

#[derive(Deserialize)]
struct PoxEpoch {
    epoch_id: PoxEpochId,
    start_height: u64,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum PoxEpochId {
    Known(StacksEpochId),
    /// An epoch added to the node after this build.
    Unknown(IgnoredAny),
}

impl From<PoxResponse> for EpochSchedule {
    fn from(PoxResponse { epochs }: PoxResponse) -> Self {
        let starts = epochs
            .into_iter()
            .filter_map(|pox_epoch| match pox_epoch.epoch_id {
                // Epoch 1.0 has no Stacks blocks. Dropping an unknown epoch runs
                // its blocks in the latest one this build knows.
                PoxEpochId::Known(StacksEpochId::Epoch10) | PoxEpochId::Unknown(_) => None,
                PoxEpochId::Known(epoch) => Some(EpochStart {
                    epoch,
                    burn_height: pox_epoch.start_height,
                }),
            })
            .collect();
        Self(starts)
    }
}

#[derive(Deserialize)]
pub struct ClarityDataResponse {
    pub data: String,
}

#[derive(Deserialize)]
pub struct ContractSource {
    pub source: String,
    pub publish_height: u32,
}

#[derive(Clone, Debug, Deserialize)]
pub struct Info {
    pub network_id: u32,
    pub stacks_tip_height: u32,
}

fn deserialize_burnchain_header_hash<'de, D>(
    deserializer: D,
) -> Result<BurnchainHeaderHash, D::Error>
where
    D: Deserializer<'de>,
{
    let s: String = String::deserialize(deserializer)?;
    BurnchainHeaderHash::from_hex(s.trim_start_matches("0x")).map_err(SerdeError::custom)
}

fn deserialize_consensus_hash<'de, D>(deserializer: D) -> Result<ConsensusHash, D::Error>
where
    D: Deserializer<'de>,
{
    let s: String = String::deserialize(deserializer)?;
    ConsensusHash::from_hex(s.trim_start_matches("0x")).map_err(SerdeError::custom)
}

fn deserialize_sortition_id<'de, D>(deserializer: D) -> Result<SortitionId, D::Error>
where
    D: Deserializer<'de>,
{
    let s: String = String::deserialize(deserializer)?;
    SortitionId::from_hex(s.trim_start_matches("0x")).map_err(SerdeError::custom)
}

fn deserialize_stacks_block_id<'de, D>(deserializer: D) -> Result<StacksBlockId, D::Error>
where
    D: Deserializer<'de>,
{
    let s: String = String::deserialize(deserializer)?;
    StacksBlockId::from_hex(s.trim_start_matches("0x")).map_err(SerdeError::custom)
}

fn deserialize_block_header_hash<'de, D>(deserializer: D) -> Result<BlockHeaderHash, D::Error>
where
    D: Deserializer<'de>,
{
    let s: String = String::deserialize(deserializer)?;
    BlockHeaderHash::from_hex(s.trim_start_matches("0x")).map_err(SerdeError::custom)
}

fn deserialize_vrf_seed<'de, D>(deserializer: D) -> Result<Option<VRFSeed>, D::Error>
where
    D: Deserializer<'de>,
{
    let s: Option<String> = Option::deserialize(deserializer)?;
    match s {
        Some(s) => VRFSeed::from_hex(s.trim_start_matches("0x"))
            .map_err(SerdeError::custom)
            .map(Some),
        None => Ok(None),
    }
}

#[derive(Clone, Debug, Deserialize)]
pub struct Sortition {
    #[serde(deserialize_with = "deserialize_burnchain_header_hash")]
    pub burn_block_hash: BurnchainHeaderHash,
    pub burn_block_height: u32,
    #[serde(deserialize_with = "deserialize_consensus_hash")]
    pub consensus_hash: ConsensusHash,
    #[serde(deserialize_with = "deserialize_sortition_id")]
    pub sortition_id: SortitionId,
    #[serde(deserialize_with = "deserialize_sortition_id")]
    pub parent_sortition_id: SortitionId,
    // @todo: remove serde(default) and Option<> when stacks-network#5772 is merged
    #[serde(default, deserialize_with = "deserialize_vrf_seed")]
    pub vrf_seed: Option<VRFSeed>,
}

#[derive(Clone, Debug, Deserialize)]
#[serde(from = "BlockResponse")]
pub struct Block {
    pub height: u32,
    pub burn_block_height: u32,
    pub tenure_height: u32,
    pub block_time: u64,
    pub burn_block_time: u64,
    pub hash: BlockHeaderHash,
    pub index_block_hash: StacksBlockId,
    pub burn_block_hash: BurnchainHeaderHash,
}

/// Body of `GET /extended/v3/blocks/{height_or_hash}`.
#[derive(Deserialize)]
struct BlockResponse {
    height: u32,
    tenure_height: u32,
    time: u64,
    #[serde(deserialize_with = "deserialize_block_header_hash")]
    hash: BlockHeaderHash,
    #[serde(deserialize_with = "deserialize_stacks_block_id")]
    index_hash: StacksBlockId,
    bitcoin_block: BitcoinBlock,
}

#[derive(Deserialize)]
struct BitcoinBlock {
    height: u32,
    time: u64,
    #[serde(deserialize_with = "deserialize_burnchain_header_hash")]
    hash: BurnchainHeaderHash,
}

impl From<BlockResponse> for Block {
    fn from(block: BlockResponse) -> Self {
        Self {
            height: block.height,
            burn_block_height: block.bitcoin_block.height,
            tenure_height: block.tenure_height,
            block_time: block.time,
            burn_block_time: block.bitcoin_block.time,
            hash: block.hash,
            index_block_hash: block.index_hash,
            burn_block_hash: block.bitcoin_block.hash,
        }
    }
}

#[derive(Clone, Debug)]
pub struct HttpClient {
    url: ApiUrl,
}

impl HttpClient {
    pub fn new(url: ApiUrl) -> Self {
        HttpClient { url }
    }

    fn get<T: DeserializeOwned>(&self, path: &str) -> Result<T, String> {
        let url = format!("{}{}", self.url, path);
        http_request::http_request(url.as_str())
    }

    pub fn fetch_info(&self) -> Info {
        self.get::<Info>("/v2/info").unwrap()
    }

    pub fn fetch_epoch_schedule(&self) -> EpochSchedule {
        self.get::<EpochSchedule>("/v2/pox").unwrap()
    }

    pub fn fetch_sortition(&self, height: u32) -> Sortition {
        let url = format!("/v3/sortitions/burn_height/{height}");
        if let Ok(sortitions) = self.get::<Vec<Sortition>>(&url) {
            if let Some(s) = sortitions.into_iter().next() {
                return s;
            }
        }
        // Fallback for when the sortitions endpoint requires auth (e.g. testnet).
        // Fetch burn_block_hash from the extended API (no auth required) and derive
        // deterministic but consistent values for consensus_hash and sortition_id.
        let burn_block_hash = self.fetch_burn_block_hash(height).unwrap_or_else(|| {
            // Last resort: generate deterministically from height so callers never panic.
            let mut bytes = [0u8; 32];
            bytes[0..4].copy_from_slice(&height.to_be_bytes());
            BurnchainHeaderHash(bytes)
        });
        let mut consensus_bytes = [0u8; 20];
        consensus_bytes.copy_from_slice(&burn_block_hash.0[0..20]);
        Sortition {
            burn_block_hash: burn_block_hash.clone(),
            burn_block_height: height,
            consensus_hash: ConsensusHash(consensus_bytes),
            sortition_id: SortitionId(burn_block_hash.0),
            parent_sortition_id: SortitionId([0u8; 32]),
            vrf_seed: None,
        }
    }

    fn fetch_burn_block_hash(&self, burn_height: u32) -> Option<BurnchainHeaderHash> {
        // `hash` is null for a height above the Bitcoin tip.
        #[derive(Deserialize)]
        struct BitcoinBlockResponse {
            hash: Option<String>,
        }
        self.get::<BitcoinBlockResponse>(&format!("/extended/v3/bitcoin-blocks/{burn_height}"))
            .ok()
            .and_then(|block| block.hash)
            .and_then(|hash| BurnchainHeaderHash::from_hex(hash.trim_start_matches("0x")).ok())
    }

    pub fn fetch_block_at_height(&self, height: u32) -> Block {
        self.fetch_block(&height.to_string())
    }

    pub fn fetch_block_by_hash(&self, index_block_hash: &StacksBlockId) -> Block {
        self.fetch_block(&format!("0x{index_block_hash}"))
    }

    fn fetch_block(&self, height_or_hash: &str) -> Block {
        self.get::<Block>(&format!("/extended/v3/blocks/{height_or_hash}"))
            .unwrap()
    }

    pub fn fetch_clarity_data(&self, path: &str) -> Result<Option<String>, VmExecutionError> {
        match self.get::<ClarityDataResponse>(path) {
            Ok(data) => Ok(Some(data.data.trim_start_matches("0x").to_string())),
            Err(_) => Ok(None),
        }
    }

    pub fn fetch_contract(
        &self,
        contract: &QualifiedContractIdentifier,
    ) -> Result<ContractSource, String> {
        self.get::<ContractSource>(&format!(
            "/v2/contracts/source/{}/{}?proof=false",
            contract.issuer, contract.name
        ))
    }
}
#[cfg(test)]
mod tests {
    use indoc::indoc;

    use super::*;

    #[test]
    fn testnet_epoch_4_1_activation_boundary() {
        let body = serde_json::json!({ "epochs": [
            { "epoch_id": "Epoch34", "start_height": 1_806 },
            { "epoch_id": "Epoch40", "start_height": 2_702 },
            { "epoch_id": "Epoch41", "start_height": 45_300 },
        ]});
        let schedule: EpochSchedule = serde_json::from_value(body).unwrap();

        for (height, expected) in [
            (2_701, StacksEpochId::Epoch34),
            (2_702, StacksEpochId::Epoch40),
            (45_299, StacksEpochId::Epoch40),
            (45_300, StacksEpochId::Epoch41),
            (45_301, StacksEpochId::Epoch41),
            (u32::MAX, StacksEpochId::Epoch41),
        ] {
            assert_eq!(schedule.epoch_at(height), Some(expected), "{height}");
        }
    }

    #[test]
    fn test_http_client_fetch_info() {
        let mut server = mockito::Server::new();
        #[rustfmt::skip]
        let body = indoc!(r#"
            {
                "peer_version": 402653196,
                "pox_consensus": "0ce291b675bb0148b435a884e250aafc3fd6bc86",
                "burn_block_height": 882262,
                "stable_pox_consensus": "f517f5aced5be836f9fe10980ff06108a6a2acec",
                "stable_burn_block_height": 882255,
                "network_id": 1,
                "parent_network_id": 3652501241,
                "stacks_tip_height": 556946,
                "stacks_tip": "70526983b920b31d5e0d65750033a4dc2f328f31a3ffeb1f8780bfb164d50502",
                "stacks_tip_consensus_hash": "0ce291b675bb0148b435a884e250aafc3fd6bc86",
                "genesis_chainstate_hash": "74237aa39aa50a83de11a4f53e9d3bb7d43461d1de9873f402e5453ae60bc59b",
                "unanchored_tip": null,
                "unanchored_seq": null,
                "tenure_height": 184037,
                "is_fully_synced": true,
                "node_public_key": "02e0ce39375d699d164f90cc815427943c5acccca02069e394f9ed28d2c2bca317",
                "node_public_key_hash": "d5b1f3c7f9b2ffa8ac610170d1352550d240197c",
                "stackerdbs": []
            }
        "#);
        let _ = server
            .mock("GET", "/v2/info")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(body)
            .create();

        let client = HttpClient::new(ApiUrl(server.url()));
        let info = client.fetch_info();
        assert_eq!(info.network_id, 1);
        assert_eq!(info.stacks_tip_height, 556946);
    }

    /// The epochs of a mainnet `/v2/pox`, trimmed to the fields that are read.
    fn mainnet_pox_body() -> String {
        serde_json::json!({ "epochs": [
            { "epoch_id": "Epoch10", "start_height": 0 },
            { "epoch_id": "Epoch20", "start_height": 666_050 },
            { "epoch_id": "Epoch2_05", "start_height": 713_000 },
            { "epoch_id": "Epoch21", "start_height": 781_551 },
            { "epoch_id": "Epoch34", "start_height": 943_333 },
            { "epoch_id": "Epoch40", "start_height": 960_230 },
            { "epoch_id": "Epoch41", "start_height": 979_500 },
        ]})
        .to_string()
    }

    #[test]
    fn fetch_epoch_schedule_maps_bitcoin_heights_to_epochs() {
        let mut server = mockito::Server::new();
        server
            .mock("GET", "/v2/pox")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(mainnet_pox_body())
            .create();

        let schedule = HttpClient::new(ApiUrl(server.url())).fetch_epoch_schedule();

        assert_eq!(schedule.epoch_at(666_049), None);
        assert_eq!(schedule.epoch_at(666_050), Some(StacksEpochId::Epoch20));
        assert_eq!(schedule.epoch_at(712_999), Some(StacksEpochId::Epoch20));
        assert_eq!(schedule.epoch_at(713_000), Some(StacksEpochId::Epoch2_05));
        assert_eq!(schedule.epoch_at(960_229), Some(StacksEpochId::Epoch34));
        assert_eq!(schedule.epoch_at(960_230), Some(StacksEpochId::Epoch40));
        assert_eq!(schedule.epoch_at(979_500), Some(StacksEpochId::Epoch41));
        assert_eq!(schedule.epoch_at(u32::MAX), Some(StacksEpochId::Epoch41));
    }

    #[test]
    fn an_epoch_unknown_to_this_build_runs_in_the_latest_known_one() {
        let body = serde_json::json!({ "epochs": [
            { "epoch_id": "Epoch41", "start_height": 979_500 },
            { "epoch_id": "Epoch99", "start_height": 1_000_000 },
        ]});

        let schedule: EpochSchedule = serde_json::from_value(body).unwrap();

        assert_eq!(schedule.epoch_at(1_000_000), Some(StacksEpochId::Epoch41));
    }

    #[test]
    fn test_http_client_fetch_sortition() {
        let mut server = mockito::Server::new();

        #[rustfmt::skip]
        let body = indoc!(r#"
            [{
                "burn_block_hash": "0x000000000000000000012f34a6727bf7dc9ceae203022cb14a3b37fe8de0e6ad",
                "burn_block_height": 882262,
                "burn_header_timestamp": 1738666756,
                "sortition_id": "0x6e79b604db6d97b9289f04f446e78ec871a6b16972b02674bc3ea2bdec200fb9",
                "parent_sortition_id": "0x8b2dedebf5b8c72c1e8ede00abd1f417d755ac7f513dbf3c3d007494404115d3",
                "consensus_hash": "0x0ce291b675bb0148b435a884e250aafc3fd6bc86",
                "was_sortition": true,
                "miner_pk_hash160": "0x37e79a837b4071a1fc6c1b49208e7d2141a25905",
                "stacks_parent_ch": "0xcd18600459e4da24ede6662cc4df6bcece61b5f9",
                "last_sortition_ch": "0xcd18600459e4da24ede6662cc4df6bcece61b5f9",
                "committed_block_hash": "0xbf7e26ee22b18461dfed70cc114372a0f8a61249de2f20b120e6fe63da5a45e4"
            }]
        "#);
        let _ = server
            .mock("GET", "/v3/sortitions/burn_height/882262")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(body)
            .create();

        let client = HttpClient::new(ApiUrl(server.url()));
        let sortition = client.fetch_sortition(882262);

        assert_eq!(sortition.burn_block_height, 882262);
        assert_eq!(
            sortition.consensus_hash,
            ConsensusHash::from_hex("0ce291b675bb0148b435a884e250aafc3fd6bc86").unwrap()
        );
        assert_eq!(
            sortition.sortition_id,
            SortitionId::from_hex(
                "6e79b604db6d97b9289f04f446e78ec871a6b16972b02674bc3ea2bdec200fb9"
            )
            .unwrap()
        );
        assert_eq!(
            sortition.parent_sortition_id,
            SortitionId::from_hex(
                "8b2dedebf5b8c72c1e8ede00abd1f417d755ac7f513dbf3c3d007494404115d3"
            )
            .unwrap()
        );
    }

    const BURN_HASH: &str = "000000000000000000012f34a6727bf7dc9ceae203022cb14a3b37fe8de0e6ad";

    /// A server whose sortitions route needs auth and whose Bitcoin block has `hash`.
    fn server_without_sortitions(hash: serde_json::Value) -> mockito::ServerGuard {
        let mut server = mockito::Server::new();
        server
            .mock("GET", "/v3/sortitions/burn_height/882262")
            .with_status(401)
            .create();
        server
            .mock("GET", "/extended/v3/bitcoin-blocks/882262")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(serde_json::json!({ "height": 882262, "hash": hash }).to_string())
            .create();
        server
    }

    #[test]
    fn fetch_sortition_falls_back_to_the_bitcoin_block_hash() {
        let server = server_without_sortitions(format!("0x{BURN_HASH}").into());

        let sortition = HttpClient::new(ApiUrl(server.url())).fetch_sortition(882262);

        assert_eq!(
            sortition.burn_block_hash,
            BurnchainHeaderHash::from_hex(BURN_HASH).unwrap()
        );
    }

    #[test]
    fn fetch_sortition_derives_a_hash_when_the_bitcoin_block_has_none() {
        let server = server_without_sortitions(serde_json::Value::Null);

        let sortition = HttpClient::new(ApiUrl(server.url())).fetch_sortition(882262);

        assert_eq!(sortition.burn_block_hash.0[0..4], 882262_u32.to_be_bytes());
    }

    #[test]
    fn test_http_client_fetch_block() {
        let mut server = mockito::Server::new();
        #[rustfmt::skip]
        let body = indoc!(r#"
            {
                "height": 556946,
                "hash": "0x70526983b920b31d5e0d65750033a4dc2f328f31a3ffeb1f8780bfb164d50502",
                "index_hash": "0xa246be7256de49aa6923074a53507a839b2ba356f8809f8e7448c87b5c1891e9",
                "time": 1738667305,
                "time_iso": "2025-02-04T11:08:25.000Z",
                "tenure_height": 184037,
                "tx_count": 1,
                "bitcoin_block": {
                    "height": 882262,
                    "hash": "0x000000000000000000012f34a6727bf7dc9ceae203022cb14a3b37fe8de0e6ad",
                    "time": 1738666756,
                    "time_iso": "2025-02-04T10:59:16.000Z"
                },
                "parent_block": {
                    "hash": "0x06dd38d5315c133b08cefdedb5c51f2e91fd8a0474e07b3d1a740c19bc21842e",
                    "index_hash": "0x1d39f5eb45aa0e78cc256ea6ed180dcb9e8c87bea11ecf8102ef9bced5f3f73b"
                },
                "size": 233,
                "execution_cost": {
                    "read_count": 0,
                    "read_length": 0,
                    "runtime": 0,
                    "write_count": 0,
                    "write_length": 0
                }
            }
        "#);
        let _ = server
            .mock("GET", "/extended/v3/blocks/556946")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(body)
            .create();
        let _ = server
            .mock(
                "GET",
                "/extended/v3/blocks/0xa246be7256de49aa6923074a53507a839b2ba356f8809f8e7448c87b5c1891e9",
            )
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(body)
            .create();

        let client = HttpClient::new(ApiUrl(server.url()));
        let block = client.fetch_block_at_height(556946);
        assert_eq!(
            client.fetch_block_by_hash(&block.index_block_hash).height,
            556946
        );
        assert_eq!(block.height, 556946);
        assert_eq!(block.burn_block_height, 882262);
        assert_eq!(block.tenure_height, 184037);
        assert_eq!(block.block_time, 1738667305);
        assert_eq!(block.burn_block_time, 1738666756);
        assert_eq!(
            block.hash,
            BlockHeaderHash::from_hex(
                "70526983b920b31d5e0d65750033a4dc2f328f31a3ffeb1f8780bfb164d50502"
            )
            .unwrap()
        );
        assert_eq!(
            block.index_block_hash,
            StacksBlockId::from_hex(
                "a246be7256de49aa6923074a53507a839b2ba356f8809f8e7448c87b5c1891e9"
            )
            .unwrap()
        );
        assert_eq!(
            block.burn_block_hash,
            BurnchainHeaderHash::from_hex(
                "000000000000000000012f34a6727bf7dc9ceae203022cb14a3b37fe8de0e6ad"
            )
            .unwrap()
        );
    }

    #[test]
    fn it_crashes_if_rate_limit_is_reached() {
        let mut server = mockito::Server::new();

        let _rate_limit_mock = server
            .mock("GET", "/v2/info")
            .with_status(429)
            .with_header("content-type", "application/json")
            .with_header("ratelimit-remaining", "0")
            .with_header("retry-after", "1")
            .with_body(r#"{"error":"Rate limit exceeded","message":"Too many requests"}"#)
            .create();

        let client = HttpClient::new(ApiUrl(server.url()));
        let info_result = std::panic::catch_unwind(|| client.fetch_info());
        assert!(
            info_result.is_err(),
            "Expected fetch_info to panic after exhausting rate limit retries"
        );
    }

    #[test]
    fn it_retries_when_reaching_rate_limit() {
        let mut server = mockito::Server::new();

        let _rate_limit_mock = server
            .mock("GET", "/v2/info")
            .with_status(429)
            .with_header("content-type", "application/json")
            .with_header("ratelimit-remaining", "0")
            .with_header("retry-after", "1")
            .with_body(r#"{"error":"Rate limit exceeded","message":"Too many requests"}"#)
            .expect(2)
            .create();

        // The third call returns a 200
        #[rustfmt::skip]
        let body = indoc!(r#"
            {
                "peer_version": 402653196,
                "pox_consensus": "0ce291b675bb0148b435a884e250aafc3fd6bc86",
                "burn_block_height": 882262,
                "stable_pox_consensus": "f517f5aced5be836f9fe10980ff06108a6a2acec",
                "stable_burn_block_height": 882255,
                "network_id": 1,
                "parent_network_id": 3652501241,
                "stacks_tip_height": 556946,
                "stacks_tip": "70526983b920b31d5e0d65750033a4dc2f328f31a3ffeb1f8780bfb164d50502",
                "stacks_tip_consensus_hash": "0ce291b675bb0148b435a884e250aafc3fd6bc86",
                "genesis_chainstate_hash": "74237aa39aa50a83de11a4f53e9d3bb7d43461d1de9873f402e5453ae60bc59b",
                "unanchored_tip": null,
                "unanchored_seq": null,
                "tenure_height": 184037,
                "is_fully_synced": true,
                "node_public_key": "02e0ce39375d699d164f90cc815427943c5acccca02069e394f9ed28d2c2bca317",
                "node_public_key_hash": "d5b1f3c7f9b2ffa8ac610170d1352550d240197c",
                "stackerdbs": []
            }
        "#);
        let _ = server
            .mock("GET", "/v2/info")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(body)
            .create();

        let client = HttpClient::new(ApiUrl(server.url()));
        let info = client.fetch_info();
        assert_eq!(info.network_id, 1);
        assert_eq!(info.stacks_tip_height, 556946);
    }

    // we should better handle network errors. tracked in #1646
    #[test]
    #[should_panic]
    fn test_http_client_error() {
        let mut server = mockito::Server::new();
        let _ = server
            .mock("GET", "/extended/v3/blocks/999999999")
            .with_status(404)
            .with_header("content-type", "application/json")
            .with_body(r#"{"statusCode":404,"error":"Not Found","message":"Block not found"}"#)
            .create();

        let client = HttpClient::new(ApiUrl(server.url()));

        let _block = client.fetch_block_at_height(999_999_999);
    }
}
