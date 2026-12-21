//! Requirement source fetches: API key, bounded retries, typed failures.

use std::fmt;
use std::future::Future;

use clarity_repl::ueprint;
use reqwest::header::{HeaderMap, HeaderValue, RETRY_AFTER};
use reqwest::{StatusCode, Url};
use serde::de::DeserializeOwned;
use serde::Deserialize;

pub const API_KEY_ENV: &str = "HIRO_API_KEY";
const API_KEY_HEADER: &str = "x-api-key";

pub(crate) const MAX_ATTEMPTS: u32 = 5;
/// Hiro rate limit windows are one minute.
pub(crate) const MAX_DELAY_MS: u64 = 60_000;
/// Sleep between attempts per plan generation, request time excluded.
pub(crate) const RETRY_BUDGET_MS: u64 = 300_000;
const RATE_LIMIT_BASE_DELAY_MS: u64 = 5_000;
const SERVER_ERROR_BASE_DELAY_MS: u64 = 1_000;
#[cfg(not(target_arch = "wasm32"))]
const REQUEST_TIMEOUT_MS: u64 = 30_000;

const _: () = assert!(MAX_DELAY_MS <= RETRY_BUDGET_MS);
// Backoff without `retry-after` outlasts one rate limit window.
const _: () = assert!(RATE_LIMIT_BASE_DELAY_MS * ((1 << (MAX_ATTEMPTS - 1)) - 1) >= MAX_DELAY_MS);

#[derive(Deserialize, Debug)]
pub(crate) struct Contract {
    pub source_code: String,
    pub bitcoin_block: BitcoinBlock,
    pub clarity_version: Option<u8>,
}

#[derive(Deserialize, Debug)]
pub(crate) struct BitcoinBlock {
    pub height: u32,
}

pub(crate) fn contract_url(api_base_url: &str, deployer: &str, name: &str) -> String {
    format!("{api_base_url}/extended/v3/smart-contracts/{deployer}.{name}?include=source_code")
}

#[derive(Clone, Debug)]
pub struct ApiKey(HeaderValue);

impl TryFrom<&str> for ApiKey {
    type Error = &'static str;

    fn try_from(key: &str) -> Result<Self, Self::Error> {
        let mut value = HeaderValue::from_str(key.trim())
            .map_err(|_| "it contains characters not allowed in an HTTP header")?;
        value.set_sensitive(true);
        Ok(ApiKey(value))
    }
}

impl ApiKey {
    pub fn from_env() -> Option<Self> {
        let raw = read_env_key().filter(|key| !key.trim().is_empty())?;
        ApiKey::try_from(raw.as_str())
            .inspect_err(|reason| ueprint!("warning: ignoring {API_KEY_ENV} because {reason}"))
            .ok()
    }
}

#[cfg(not(target_arch = "wasm32"))]
fn read_env_key() -> Option<String> {
    match std::env::var(API_KEY_ENV) {
        Ok(key) => Some(key),
        Err(std::env::VarError::NotPresent) => None,
        Err(std::env::VarError::NotUnicode(_)) => {
            ueprint!("warning: ignoring {API_KEY_ENV} because it is not valid unicode");
            None
        }
    }
}

/// Node only: browsers have no `process`.
#[cfg(target_arch = "wasm32")]
fn read_env_key() -> Option<String> {
    use wasm_bindgen::JsValue;
    let process = js_sys::Reflect::get(&js_sys::global(), &JsValue::from_str("process")).ok()?;
    let env = js_sys::Reflect::get(&process, &JsValue::from_str("env")).ok()?;
    js_sys::Reflect::get(&env, &JsValue::from_str(API_KEY_ENV))
        .ok()?
        .as_string()
}

/// A user-chosen API must not receive the key.
pub(crate) fn is_hiro_host(url: &Url) -> bool {
    url.scheme() == "https"
        && url
            .host_str()
            .is_some_and(|host| host.ends_with(".hiro.so"))
}

/// reqwest's default.
#[cfg(not(target_arch = "wasm32"))]
const MAX_REDIRECTS: usize = 10;

/// Redirects stay on one origin or among Hiro hosts, because reqwest keeps
/// `x-api-key` across hosts. Wasm `fetch` follows redirects on its own.
pub(crate) fn client_builder() -> reqwest::ClientBuilder {
    let builder = reqwest::Client::builder();
    #[cfg(not(target_arch = "wasm32"))]
    let builder = builder.redirect(reqwest::redirect::Policy::custom(|attempt| {
        let next = attempt.url();
        let stays = attempt.previous().last().is_some_and(|from| {
            from.origin() == next.origin() || (is_hiro_host(from) && is_hiro_host(next))
        });
        if stays && attempt.previous().len() < MAX_REDIRECTS {
            attempt.follow()
        } else {
            attempt.stop()
        }
    }));
    builder
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Failure {
    NotFound,
    RateLimited {
        retry_after_ms: Option<u64>,
    },
    Server {
        status: StatusCode,
    },
    /// Connection error, timeout or truncated body.
    Unreachable {
        cause: String,
    },
    Refused {
        status: StatusCode,
    },
}

impl fmt::Display for Failure {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Failure::NotFound => write!(f, "{}", StatusCode::NOT_FOUND),
            Failure::RateLimited { .. } => write!(f, "{}", StatusCode::TOO_MANY_REQUESTS),
            Failure::Server { status } | Failure::Refused { status } => write!(f, "{status}"),
            Failure::Unreachable { cause } => write!(f, "{cause}"),
        }
    }
}

fn classify(status: StatusCode, headers: &HeaderMap) -> Failure {
    match status {
        StatusCode::NOT_FOUND => Failure::NotFound,
        StatusCode::TOO_MANY_REQUESTS => Failure::RateLimited {
            retry_after_ms: retry_after_ms(headers),
        },
        status if status.is_server_error() => Failure::Server { status },
        status => Failure::Refused { status },
    }
}

/// Seconds form only. Anything else falls back to backoff.
fn retry_after_ms(headers: &HeaderMap) -> Option<u64> {
    let seconds: u64 = headers
        .get(RETRY_AFTER)?
        .to_str()
        .ok()?
        .trim()
        .parse()
        .ok()?;
    Some(seconds.saturating_mul(1000))
}

/// `None` to stop.
pub(crate) fn retry_delay_ms(
    failure: &Failure,
    attempts_made: u32,
    budget_left_ms: u64,
) -> Option<u64> {
    if attempts_made == MAX_ATTEMPTS {
        return None;
    }
    let delay_ms = match failure {
        Failure::NotFound | Failure::Refused { .. } => return None,
        Failure::RateLimited {
            retry_after_ms: Some(retry_after_ms),
        } => (*retry_after_ms).min(MAX_DELAY_MS),
        Failure::RateLimited {
            retry_after_ms: None,
        } => backoff_ms(RATE_LIMIT_BASE_DELAY_MS, attempts_made),
        Failure::Server { .. } | Failure::Unreachable { .. } => {
            backoff_ms(SERVER_ERROR_BASE_DELAY_MS, attempts_made)
        }
    };
    (delay_ms <= budget_left_ms).then_some(delay_ms)
}

fn backoff_ms(base_delay_ms: u64, attempts_made: u32) -> u64 {
    base_delay_ms
        .saturating_mul(1 << (attempts_made - 1))
        .min(MAX_DELAY_MS)
}

/// Tests record waits instead of sleeping.
#[derive(Debug)]
pub(crate) enum Sleeper {
    Real,
    #[cfg(test)]
    Recorded(std::cell::RefCell<Vec<u64>>),
}

impl Sleeper {
    async fn sleep(&self, delay_ms: u64) -> Result<(), String> {
        match self {
            Sleeper::Real => real_sleep(delay_ms).await,
            #[cfg(test)]
            Sleeper::Recorded(delays_ms) => {
                delays_ms.borrow_mut().push(delay_ms);
                Ok(())
            }
        }
    }
}

#[cfg(not(target_arch = "wasm32"))]
async fn real_sleep(delay_ms: u64) -> Result<(), String> {
    tokio::time::sleep(std::time::Duration::from_millis(delay_ms)).await;
    Ok(())
}

#[cfg(target_arch = "wasm32")]
async fn real_sleep(delay_ms: u64) -> Result<(), String> {
    use wasm_bindgen::{JsCast, JsValue};
    let global = js_sys::global();
    let set_timeout = js_sys::Reflect::get(&global, &JsValue::from_str("setTimeout"))
        .ok()
        .and_then(|function| function.dyn_into::<js_sys::Function>().ok())
        .ok_or("setTimeout is not available")?;
    // Exact below 2^53.
    let delay = JsValue::from_f64(delay_ms as f64);
    let mut scheduled = Ok(JsValue::UNDEFINED);
    // The executor runs synchronously.
    let promise = js_sys::Promise::new(&mut |resolve, _reject| {
        scheduled = set_timeout.call2(&global, &resolve, &delay);
    });
    scheduled.map_err(|e| format!("unable to start a timer: {e:?}"))?;
    wasm_bindgen_futures::JsFuture::from(promise)
        .await
        .map(|_| ())
        .map_err(|e| format!("timer failed: {e:?}"))
}

pub(crate) async fn with_retries<F, Fut>(
    mut attempt: F,
    budget_left_ms: &mut u64,
    sleeper: &Sleeper,
    resource: &Resource,
) -> Result<String, (Failure, u32)>
where
    F: FnMut() -> Fut,
    Fut: Future<Output = Result<String, Failure>>,
{
    let mut attempts_made: u32 = 0;
    loop {
        attempts_made += 1;
        assert!(attempts_made <= MAX_ATTEMPTS);
        let failure = match attempt().await {
            Ok(body) => return Ok(body),
            Err(failure) => failure,
        };
        let Some(delay_ms) = retry_delay_ms(&failure, attempts_made, *budget_left_ms) else {
            return Err((failure, attempts_made));
        };
        *budget_left_ms -= delay_ms;
        ueprint!(
            "note: fetching {resource} failed ({failure}), retrying in {}s",
            delay_ms.div_ceil(1000)
        );
        if let Err(cause) = sleeper.sleep(delay_ms).await {
            ueprint!("warning: unable to wait before retrying: {cause}");
            return Err((failure, attempts_made));
        }
    }
}

pub(crate) async fn attempt(
    client: &reqwest::Client,
    url: &Url,
    api_key: Option<&ApiKey>,
) -> Result<String, Failure> {
    let mut request = client.get(url.clone());
    if let Some(ApiKey(key)) = api_key {
        assert!(is_hiro_host(url) || cfg!(test));
        request = request.header(API_KEY_HEADER, key.clone());
    }
    let unreachable = |e: reqwest::Error| Failure::Unreachable { cause: describe(e) };
    let response = request.send().await.map_err(unreachable)?;
    let status = response.status();
    if !status.is_success() {
        return Err(classify(status, response.headers()));
    }
    response.text().await.map_err(unreachable)
}

const MAX_ERROR_CHAIN: usize = 8;

/// Without the URL, which the caller shows.
fn describe(error: reqwest::Error) -> String {
    let error = error.without_url();
    std::iter::successors(Some(&error as &dyn std::error::Error), |e| e.source())
        .take(MAX_ERROR_CHAIN)
        .map(ToString::to_string)
        .collect::<Vec<_>>()
        .join(": ")
}

#[derive(Debug)]
pub(crate) enum Resource {
    Contract(String),
    EpochSchedule,
}

impl fmt::Display for Resource {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Resource::Contract(contract_id) => write!(f, "{contract_id}"),
            Resource::EpochSchedule => write!(f, "the epoch schedule"),
        }
    }
}

#[derive(Debug)]
pub(crate) enum FetchError {
    /// After any retries.
    Failed {
        failure: Failure,
        attempts: u32,
        key_sent: bool,
        resource: Resource,
        url: String,
    },
    InvalidResponse {
        url: String,
        cause: String,
    },
    InvalidUrl {
        url: String,
        cause: String,
    },
}

const RESUME_HINT: &str =
    "Contracts fetched so far stay in the cache, so the next run continues from there.";

impl fmt::Display for FetchError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let (failure, attempts, key_sent, resource, url) = match self {
            FetchError::Failed {
                failure,
                attempts,
                key_sent,
                resource,
                url,
            } => (failure, *attempts, *key_sent, resource, url),
            FetchError::InvalidResponse { url, cause } => {
                return write!(f, "unexpected response from {url}: {cause}")
            }
            FetchError::InvalidUrl { url, cause } => {
                return write!(f, "invalid API URL {url}: {cause}")
            }
        };
        let attempts = match attempts {
            1 => "1 attempt".to_string(),
            n => format!("{n} attempts"),
        };
        match failure {
            Failure::NotFound if matches!(resource, Resource::Contract(_)) => write!(
                f,
                "contract {resource} is not deployed: {url} returned {failure}. Check its address and network, or replace it with a local contract."
            ),
            Failure::RateLimited { .. } if key_sent => write!(
                f,
                "rate limited while fetching {resource} ({attempts}), with the API key from {API_KEY_ENV}. {RESUME_HINT}"
            ),
            Failure::RateLimited { .. } => write!(
                f,
                "rate limited while fetching {resource} ({attempts}). Set {API_KEY_ENV} to a free Hiro API key (https://platform.hiro.so) to raise the limit. {RESUME_HINT}"
            ),
            Failure::Refused {
                status: StatusCode::UNAUTHORIZED | StatusCode::FORBIDDEN,
            } if key_sent => write!(
                f,
                "unable to retrieve {url}: {failure}. Check the API key in {API_KEY_ENV}."
            ),
            Failure::NotFound | Failure::Refused { .. } => {
                write!(f, "unable to retrieve {url}: {failure}")
            }
            Failure::Server { .. } | Failure::Unreachable { .. } => write!(
                f,
                "unable to retrieve {url} ({attempts}): {failure}. {RESUME_HINT}"
            ),
        }
    }
}

/// Whether a plan waits to retry failed requirement fetches.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FetchRetries {
    /// Within the plan's retry budget.
    Wait,
    /// Never waits, so a language server build doesn't stall.
    FailFast,
}

/// One per plan generation: it holds the retry budget.
#[derive(Debug)]
pub struct RequirementFetcher {
    client: reqwest::Client,
    api_key: Option<ApiKey>,
    budget_left_ms: u64,
    sleeper: Sleeper,
}

impl RequirementFetcher {
    pub fn from_env(retries: FetchRetries) -> Result<Self, String> {
        let budget_left_ms = match retries {
            FetchRetries::Wait => RETRY_BUDGET_MS,
            FetchRetries::FailFast => 0,
        };
        Ok(Self {
            budget_left_ms,
            ..Self::new(ApiKey::from_env(), Sleeper::Real)?
        })
    }

    pub(crate) fn new(api_key: Option<ApiKey>, sleeper: Sleeper) -> Result<Self, String> {
        let builder = client_builder();
        #[cfg(not(target_arch = "wasm32"))]
        let builder = builder.timeout(std::time::Duration::from_millis(REQUEST_TIMEOUT_MS));
        let client = builder
            .build()
            .map_err(|e| format!("unable to build the HTTP client: {e}"))?;
        Ok(Self {
            client,
            api_key,
            budget_left_ms: RETRY_BUDGET_MS,
            sleeper,
        })
    }

    pub(crate) async fn fetch(
        &mut self,
        api_base_url: &str,
        deployer: &str,
        name: &str,
    ) -> Result<Contract, FetchError> {
        let url = contract_url(api_base_url, deployer, name);
        let resource = Resource::Contract(format!("{deployer}.{name}"));
        self.fetch_json(url, resource).await
    }

    pub(crate) async fn fetch_json<T: DeserializeOwned>(
        &mut self,
        url: String,
        resource: Resource,
    ) -> Result<T, FetchError> {
        let parsed = Url::parse(&url).map_err(|e| FetchError::InvalidUrl {
            url: url.clone(),
            cause: e.to_string(),
        })?;
        let api_key = self.api_key.as_ref().filter(|_| is_hiro_host(&parsed));
        let client = &self.client;
        let body = with_retries(
            || attempt(client, &parsed, api_key),
            &mut self.budget_left_ms,
            &self.sleeper,
            &resource,
        )
        .await;
        let body = body.map_err(|(failure, attempts)| FetchError::Failed {
            failure,
            attempts,
            key_sent: api_key.is_some(),
            resource,
            url: url.clone(),
        })?;
        serde_json::from_str(&body).map_err(|e| FetchError::InvalidResponse {
            url,
            cause: e.to_string(),
        })
    }

    #[cfg(test)]
    pub(crate) fn recorded_delays_ms(&self) -> Vec<u64> {
        match &self.sleeper {
            Sleeper::Recorded(delays_ms) => delays_ms.borrow().clone(),
            Sleeper::Real => vec![],
        }
    }
}

#[cfg(test)]
mod tests {
    use std::net::TcpListener;

    use mockito::{Matcher, Server};

    use super::*;

    const DEPLOYER: &str = "SP3FBR2AGK5H9QBDH3EEN6DF8EK8JY7RX8QJ5SVTE";
    const NAME: &str = "token";
    const BODY: &str =
        r#"{"source_code":"(ok u1)","bitcoin_block":{"height":1},"clarity_version":1}"#;

    fn path() -> String {
        format!("/extended/v3/smart-contracts/{DEPLOYER}.{NAME}?include=source_code")
    }

    fn fetcher(api_key: Option<&str>) -> RequirementFetcher {
        let api_key = api_key.map(|key| ApiKey::try_from(key).unwrap());
        RequirementFetcher::new(api_key, Sleeper::Recorded(Default::default())).unwrap()
    }

    #[tokio::test]
    async fn api_key_is_sent_as_x_api_key() {
        let mut server = Server::new_async().await;
        let mock = server
            .mock("GET", path().as_str())
            .match_header("x-api-key", "secret-key")
            .create_async()
            .await;
        let url = Url::parse(&format!("{}{}", server.url(), path())).unwrap();
        let key = ApiKey::try_from("secret-key").unwrap();
        let _ = attempt(&reqwest::Client::new(), &url, Some(&key)).await;
        mock.assert_async().await;
    }

    #[tokio::test]
    async fn api_key_never_goes_to_a_host_outside_hiro() {
        let mut server = Server::new_async().await;
        let mock = server
            .mock("GET", path().as_str())
            .match_header("x-api-key", Matcher::Missing)
            .with_body(BODY)
            .create_async()
            .await;
        let mut fetcher = fetcher(Some("secret-key"));
        let _ = fetcher.fetch(&server.url(), DEPLOYER, NAME).await;
        mock.assert_async().await;
        assert!(!format!("{fetcher:?}").contains("secret-key"));
    }

    #[tokio::test]
    async fn redirect_to_another_host_is_not_followed() {
        let mut elsewhere = Server::new_async().await;
        let moved = elsewhere
            .mock("GET", path().as_str())
            .with_body(BODY)
            .expect(0)
            .create_async()
            .await;
        let mut server = Server::new_async().await;
        server
            .mock("GET", path().as_str())
            .with_status(302)
            .with_header("location", &format!("{}{}", elsewhere.url(), path()))
            .create_async()
            .await;
        let _ = fetcher(None).fetch(&server.url(), DEPLOYER, NAME).await;
        moved.assert_async().await;
    }

    #[test]
    fn hiro_host_rule_rejects_lookalikes() {
        let allowed = ["https://api.hiro.so", "https://api.testnet.hiro.so/x"];
        let rejected = [
            "http://api.hiro.so",
            "https://api.hiro.so.evil.com",
            "https://evilhiro.so",
            "https://evil.com/?h=api.hiro.so",
            "https://api.hiro.so@evil.com",
        ];
        for url in allowed {
            assert!(is_hiro_host(&Url::parse(url).unwrap()), "{url}");
        }
        for url in rejected {
            assert!(!is_hiro_host(&Url::parse(url).unwrap()), "{url}");
        }
    }

    #[tokio::test]
    async fn rate_limit_waits_for_retry_after_then_succeeds() {
        let mut server = Server::new_async().await;
        let _limited = server
            .mock("GET", path().as_str())
            .with_status(429)
            .with_header("retry-after", "2")
            .expect(1)
            .create_async()
            .await;
        let ok = server
            .mock("GET", path().as_str())
            .with_body(BODY)
            .expect(1)
            .create_async()
            .await;
        let mut fetcher = fetcher(None);
        let _ = fetcher.fetch(&server.url(), DEPLOYER, NAME).await;
        ok.assert_async().await;
        assert_eq!(fetcher.recorded_delays_ms(), [2_000]);
    }

    #[tokio::test]
    async fn persistent_rate_limit_stops_and_asks_for_a_key() {
        let mut server = Server::new_async().await;
        let mock = server
            .mock("GET", path().as_str())
            .with_status(429)
            .expect(MAX_ATTEMPTS as usize)
            .create_async()
            .await;
        let mut fetcher = fetcher(None);
        let error = fetcher
            .fetch(&server.url(), DEPLOYER, NAME)
            .await
            .unwrap_err();
        mock.assert_async().await;
        assert!(matches!(
            error,
            FetchError::Failed {
                failure: Failure::RateLimited { .. },
                attempts: MAX_ATTEMPTS,
                key_sent: false,
                ..
            }
        ));
        assert!(error.to_string().contains(API_KEY_ENV));
        assert_eq!(
            fetcher.recorded_delays_ms(),
            [5_000, 10_000, 20_000, 40_000]
        );
    }

    #[tokio::test]
    async fn server_error_is_retried() {
        let mut server = Server::new_async().await;
        let _failing = server
            .mock("GET", path().as_str())
            .with_status(503)
            .expect(1)
            .create_async()
            .await;
        let ok = server
            .mock("GET", path().as_str())
            .with_body(BODY)
            .expect(1)
            .create_async()
            .await;
        let mut fetcher = fetcher(None);
        let _ = fetcher.fetch(&server.url(), DEPLOYER, NAME).await;
        ok.assert_async().await;
        assert_eq!(fetcher.recorded_delays_ms(), [1_000]);
    }

    #[tokio::test]
    async fn unreachable_api_is_not_reported_as_not_deployed() {
        // Closed port.
        let port = TcpListener::bind("127.0.0.1:0")
            .unwrap()
            .local_addr()
            .unwrap()
            .port();
        let error = fetcher(None)
            .fetch(&format!("http://127.0.0.1:{port}"), DEPLOYER, NAME)
            .await
            .unwrap_err();
        assert!(
            matches!(
                error,
                FetchError::Failed {
                    failure: Failure::Unreachable { .. },
                    attempts: MAX_ATTEMPTS,
                    ..
                }
            ),
            "{error:?}"
        );
    }

    /// SplitMix64, to avoid a dependency.
    struct Rng(u64);

    impl Rng {
        fn next(&mut self) -> u64 {
            self.0 = self.0.wrapping_add(0x9E37_79B9_7F4A_7C15);
            let mut z = self.0;
            z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
            z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
            z ^ (z >> 31)
        }

        fn below(&mut self, bound: u64) -> u64 {
            self.next() % bound
        }
    }

    fn random_outcome(rng: &mut Rng) -> Result<String, Failure> {
        match rng.below(7) {
            0 => Ok(String::new()),
            1 => Err(Failure::NotFound),
            2 => Err(Failure::RateLimited {
                retry_after_ms: None,
            }),
            3 => Err(Failure::RateLimited {
                retry_after_ms: Some(rng.below(3 * MAX_DELAY_MS)),
            }),
            4 => Err(Failure::Server {
                status: StatusCode::SERVICE_UNAVAILABLE,
            }),
            5 => Err(Failure::Unreachable {
                cause: "timed out".to_string(),
            }),
            _ => Err(Failure::Refused {
                status: StatusCode::FORBIDDEN,
            }),
        }
    }

    /// Independent restatement of the policy: expected waits, last attempt.
    fn reference(
        script: &[Result<String, Failure>],
        budget_left_ms: &mut u64,
    ) -> (Vec<u64>, usize) {
        let mut delays_ms = vec![];
        for (index, outcome) in script.iter().enumerate() {
            let attempt = index + 1;
            let Err(failure) = outcome else {
                return (delays_ms, attempt);
            };
            if attempt == MAX_ATTEMPTS as usize {
                return (delays_ms, attempt);
            }
            let doubling = 1u64 << index;
            let delay_ms = match failure {
                Failure::NotFound | Failure::Refused { .. } => return (delays_ms, attempt),
                Failure::RateLimited {
                    retry_after_ms: Some(ms),
                } => (*ms).min(60_000),
                Failure::RateLimited {
                    retry_after_ms: None,
                } => (5_000 * doubling).min(60_000),
                Failure::Server { .. } | Failure::Unreachable { .. } => {
                    (1_000 * doubling).min(60_000)
                }
            };
            if delay_ms > *budget_left_ms {
                return (delays_ms, attempt);
            }
            *budget_left_ms -= delay_ms;
            delays_ms.push(delay_ms);
        }
        unreachable!("scripts hold MAX_ATTEMPTS outcomes")
    }

    #[tokio::test]
    async fn retry_loop_matches_reference_under_random_faults() {
        for seed in 0..2_000u64 {
            let mut rng = Rng(seed);
            let mut budget_left_ms = RETRY_BUDGET_MS;
            let mut reference_budget_ms = RETRY_BUDGET_MS;
            let sleeper = Sleeper::Recorded(Default::default());
            let fetches = 1 + rng.below(40);
            for fetch in 0..fetches {
                let script: Vec<_> = (0..MAX_ATTEMPTS)
                    .map(|_| random_outcome(&mut rng))
                    .collect();
                let (expected_delays_ms, expected_attempts) =
                    reference(&script, &mut reference_budget_ms);
                let Sleeper::Recorded(recorded) = &sleeper else {
                    unreachable!()
                };
                let delays_before = recorded.borrow().len();
                let mut attempts_made = 0usize;
                let result = with_retries(
                    || {
                        attempts_made += 1;
                        assert!(attempts_made <= script.len(), "seed {seed}");
                        std::future::ready(script[attempts_made - 1].clone())
                    },
                    &mut budget_left_ms,
                    &sleeper,
                    &Resource::EpochSchedule,
                )
                .await;
                let delays_ms = recorded.borrow();
                let context = format!("seed {seed}, fetch {fetch}, script {script:?}");
                assert_eq!(attempts_made, expected_attempts, "{context}");
                assert_eq!(delays_ms[delays_before..], expected_delays_ms, "{context}");
                match (&result, &script[attempts_made - 1]) {
                    (Ok(_), Ok(_)) => {}
                    (Err((failure, attempts)), Err(last)) => {
                        assert_eq!(failure, last, "{context}");
                        assert_eq!(*attempts as usize, attempts_made, "{context}");
                    }
                    _ => panic!("result {result:?} does not match the last outcome, {context}"),
                }
            }
        }
    }
}
