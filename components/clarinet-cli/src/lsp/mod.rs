mod native_bridge;

use std::sync::mpsc;

use crossbeam_channel::unbounded;
use tower_lsp_server::{LspService, Server};

use self::native_bridge::LspNativeBridge;

pub fn run_lsp() {
    hiro_system_kit::create_basic_runtime().block_on(do_run_lsp());
}

async fn do_run_lsp() {
    let stdin = tokio::io::stdin();
    let stdout = tokio::io::stdout();

    let (notification_tx, notification_rx) = unbounded();
    let (request_tx, request_rx) = unbounded();
    let (response_tx, response_rx) = mpsc::channel();
    native_bridge::spawn_language_server(
        notification_rx,
        request_rx,
        response_tx,
        crate::frontend::tooling::cli_host(),
    );

    let (service, socket) = LspService::new(|client| {
        LspNativeBridge::new(client, notification_tx, request_tx, response_rx)
    });
    Server::new(stdin, stdout, socket).serve(service).await;
}

#[test]
fn test_opening_counter_contract_should_return_fresh_analysis() {
    use std::sync::mpsc::channel;

    use clarity_lsp::backend::{LspNotification, LspNotificationResponse};
    use crossbeam_channel::unbounded;

    use crate::lsp::native_bridge::LspResponse;

    let (notification_tx, notification_rx) = unbounded();
    let (_request_tx, request_rx) = unbounded();
    let (response_tx, response_rx) = channel();
    native_bridge::spawn_language_server(notification_rx, request_rx, response_tx, None);

    let contract_location = {
        let mut counter_path = std::env::current_dir().expect("Unable to get current dir");
        counter_path.push("examples");
        counter_path.push("counter");
        counter_path.push("contracts");
        counter_path.push("counter.clar");
        counter_path
    };

    let _ = notification_tx.send(LspNotification::ContractOpened(contract_location.clone()));
    let response = response_rx.recv().expect("Unable to get response");
    let LspResponse::Notification(response) = response else {
        panic!("Unable to get response")
    };

    // Both open paths should publish the same diagnostics for the project.
    let manifest_location = contract_location
        .parent()
        .and_then(|p| p.parent())
        .expect("Unable to get project dir")
        .join("Clarinet.toml");
    assert_counter_diagnostics(&response, &manifest_location);

    // re-opening this contract should not trigger a full analysis
    let _ = notification_tx.send(LspNotification::ContractOpened(contract_location));
    let response = response_rx.recv().expect("Unable to get response");
    let LspResponse::Notification(response) = response else {
        panic!("Unable to get response")
    };

    assert_eq!(response, LspNotificationResponse::default());
}

#[test]
fn test_opening_counter_manifest_should_return_fresh_analysis() {
    use std::sync::mpsc::channel;

    use clarity_lsp::backend::{LspNotification, LspNotificationResponse};
    use crossbeam_channel::unbounded;

    use crate::lsp::native_bridge::LspResponse;

    let (notification_tx, notification_rx) = unbounded();
    let (_request_tx, request_rx) = unbounded();
    let (response_tx, response_rx) = channel();
    native_bridge::spawn_language_server(notification_rx, request_rx, response_tx, None);

    let manifest_location = {
        let mut manifest_path = std::env::current_dir().expect("Unable to get current dir");
        manifest_path.push("examples");
        manifest_path.push("counter");
        manifest_path.push("Clarinet.toml");
        manifest_path
    };

    let _ = notification_tx.send(LspNotification::ManifestOpened(manifest_location.clone()));
    let response = response_rx.recv().expect("Unable to get response");
    let LspResponse::Notification(response) = response else {
        panic!("Unable to get response")
    };

    assert_counter_diagnostics(&response, &manifest_location);

    // re-opening this manifest should not trigger a full analysis
    let _ = notification_tx.send(LspNotification::ManifestOpened(manifest_location));
    let response = response_rx.recv().expect("Unable to get response");
    let LspResponse::Notification(response) = response else {
        panic!("Unable to get response")
    };
    assert_eq!(response, LspNotificationResponse::default());
}

#[cfg(test)]
fn assert_counter_diagnostics(
    response: &clarity_lsp::backend::LspNotificationResponse,
    manifest: &std::path::Path,
) {
    assert_eq!(response.aggregated_diagnostics.len(), 3);
    let (_, warnings) = response
        .aggregated_diagnostics
        .iter()
        .find(|(path, _)| path == manifest)
        .expect("missing counter manifest diagnostics");
    assert_eq!(warnings.len(), 2);
    for name in ["counter", "counter-2"] {
        assert!(warnings.iter().any(|w| {
            w.diagnostic.message.contains(&format!("`{name}`"))
                && w.diagnostic
                    .message
                    .contains("new deployments require the latest Clarity version")
        }));
    }
    assert!(response
        .aggregated_diagnostics
        .iter()
        .filter(|(path, _)| path != manifest)
        .all(|(_, diags)| diags.is_empty()));
}

#[test]
fn test_opening_simple_nft_manifest_should_return_fresh_analysis() {
    use std::sync::mpsc::channel;

    use clarity_lsp::backend::LspNotification;
    use crossbeam_channel::unbounded;

    use crate::lsp::native_bridge::LspResponse;

    let (notification_tx, notification_rx) = unbounded();
    let (_request_tx, request_rx) = unbounded();
    let (response_tx, response_rx) = channel();
    native_bridge::spawn_language_server(notification_rx, request_rx, response_tx, None);

    let mut manifest_location = std::env::current_dir().expect("Unable to get current dir");
    manifest_location.push("examples");
    manifest_location.push("simple-nft");
    manifest_location.push("Clarinet.toml");

    let _ = notification_tx.send(LspNotification::ManifestOpened(manifest_location.clone()));
    let response = response_rx.recv().expect("Unable to get response");
    let LspResponse::Notification(response) = response else {
        panic!("Unable to get response")
    };

    // one entry for simple-nft.clar and one for the manifest
    assert_eq!(response.aggregated_diagnostics.len(), 2);
    let (contract_diags, manifest_diags): (Vec<_>, Vec<_>) = response
        .aggregated_diagnostics
        .iter()
        .partition(|(path, _)| path != &manifest_location);
    assert_eq!(manifest_diags.len(), 1);
    let warnings = &manifest_diags[0].1;
    assert_eq!(warnings.len(), 1);
    assert!(warnings[0].diagnostic.message.contains("`simple-nft`"));
    assert!(warnings[0]
        .diagnostic
        .message
        .contains("new deployments require the latest Clarity version"));
    // default lints emit 2 warnings and 3 notes for simple-nft.clar
    assert_eq!(contract_diags[0].1.len(), 5);
}

/// Helper: build an `initialize` JSON-RPC request.  When `code_lens_refresh`
/// is true the client capabilities advertise `workspace.codeLens.refreshSupport`.
#[cfg(test)]
fn build_initialize_request(
    id: i64,
    code_lens_refresh: bool,
) -> tower_lsp_server::jsonrpc::Request {
    let capabilities = if code_lens_refresh {
        serde_json::json!({
            "capabilities": {
                "workspace": { "codeLens": { "refreshSupport": true } }
            }
        })
    } else {
        serde_json::json!({ "capabilities": {} })
    };
    tower_lsp_server::jsonrpc::Request::build("initialize")
        .params(capabilities)
        .id(id)
        .finish()
}

/// Helper: build a `textDocument/didOpen` JSON-RPC notification for a .clar file.
#[cfg(test)]
fn build_did_open_notification(uri: &str) -> tower_lsp_server::jsonrpc::Request {
    tower_lsp_server::jsonrpc::Request::build("textDocument/didOpen")
        .params(serde_json::json!({
            "textDocument": {
                "uri": uri,
                "languageId": "clarity",
                "version": 1,
                "text": "(define-read-only (hello) (ok u1))"
            }
        }))
        .finish()
}

/// Drives the LspService: sends initialize → didOpen, then collects any
/// server-to-client requests (like `workspace/codeLens/refresh`) from the
/// socket, responding to each so the server doesn't block.
/// Returns the list of server-to-client request method names observed.
#[cfg(test)]
async fn run_did_open_and_collect_server_requests(code_lens_refresh: bool) -> Vec<String> {
    use std::sync::mpsc::channel;
    use std::time::Duration;

    use crossbeam_channel::unbounded;
    use futures::sink::SinkExt;
    use futures::stream::StreamExt;
    use tower::{Service, ServiceExt};

    let (notification_tx, notification_rx) = unbounded();
    let (request_tx, request_rx) = unbounded();
    let (response_tx, response_rx) = channel();
    native_bridge::spawn_language_server(notification_rx, request_rx, response_tx, None);

    let (mut service, socket) = LspService::new(|client| {
        native_bridge::LspNativeBridge::new(client, notification_tx, request_tx, response_rx)
    });
    let (mut request_stream, mut response_sink) = socket.split();

    // 1. Initialize
    let _init_resp = service
        .ready()
        .await
        .unwrap()
        .call(build_initialize_request(1, code_lens_refresh))
        .await;

    // 2. Build a file URI for the counter contract
    let contract_path = std::env::current_dir()
        .unwrap()
        .join("examples/counter/contracts/counter.clar");
    let uri =
        clarinet_files::paths::path_to_url_string(&contract_path).expect("failed to build URI");

    // 3. Send didOpen and concurrently handle server-to-client requests
    let did_open = build_did_open_notification(&uri);
    let did_open_fut = async {
        let _ = service.ready().await.unwrap().call(did_open).await;
    };

    let collect_requests_fut = async {
        let mut methods = vec![];
        // Use a longer timeout for the first request (server may need time to
        // process didOpen under CI load), then a short drain timeout for any
        // subsequent requests.
        let mut timeout_secs = 10;
        while let Ok(Some(req)) =
            tokio::time::timeout(Duration::from_secs(timeout_secs), request_stream.next()).await
        {
            timeout_secs = 1;
            let method = req.method().to_string();
            if let Some(id) = req.id().cloned() {
                let _ = response_sink
                    .send(tower_lsp_server::jsonrpc::Response::from_ok(
                        id,
                        serde_json::json!(null),
                    ))
                    .await;
            }
            methods.push(method);
        }
        methods
    };

    let (_, methods) = tokio::join!(did_open_fut, collect_requests_fut);
    methods
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn test_code_lens_refresh_sent_when_client_supports_it() {
    let methods = run_did_open_and_collect_server_requests(true).await;
    assert!(
        methods.iter().any(|m| m == "workspace/codeLens/refresh"),
        "expected workspace/codeLens/refresh in server requests, got: {methods:?}"
    );
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn test_code_lens_refresh_not_sent_when_client_does_not_support_it() {
    let methods = run_did_open_and_collect_server_requests(false).await;
    assert!(
        !methods.iter().any(|m| m == "workspace/codeLens/refresh"),
        "unexpected workspace/codeLens/refresh in server requests: {methods:?}"
    );
}
