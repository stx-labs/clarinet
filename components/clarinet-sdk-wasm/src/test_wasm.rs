use clarinet_defaults::DEFAULT_EPOCH;
use clarity::vm::Value as ClarityValue;
use clarity_repl::repl::settings::{ApiUrl, RemoteDataSettings};
use gloo_utils::format::JsValueSerdeExt;
use js_sys::Function as JsFunction;
use wasm_bindgen::JsValue;
use wasm_bindgen_test::*;

use super::core::DeployContractArgs;
use crate::core::{CallFnArgs, ContractOptions, EpochString, TransactionRes, SDK};

async fn init_sdk() -> SDK {
    let js_noop = JsFunction::new_no_args("return");
    let mut sdk = SDK::new(js_noop, None);
    let _ = sdk.init_empty_session(JsValue::undefined()).await;
    // `DEFAULT_EPOCH`, not `StacksEpochId::latest()`: clarinet trails upstream
    // until an epoch is adopted here, and `set_epoch` falls back to the default
    // for one it does not know — which would make these tests assert against an
    // epoch they did not actually select.
    sdk.set_epoch(EpochString::new(&DEFAULT_EPOCH.to_string()));
    sdk
}

#[track_caller]
fn assert_tx_result(tx: &TransactionRes, expected: ClarityValue) {
    assert_eq!(
        tx.result,
        format!("0x{}", expected.serialize_to_hex().unwrap())
    );
}

#[track_caller]
fn deploy_basic_contract(sdk: &mut SDK) -> TransactionRes {
    let contract = DeployContractArgs::new(
        "basic-contract".into(),
        "(define-private (two) (+ u1 u1))".into(),
        ContractOptions::new(None),
        "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM".into(),
        None,
        None,
    );
    sdk.deploy_contract(&contract).unwrap()
}

#[wasm_bindgen_test]
async fn it_can_execute_clarity_code() {
    let mut sdk = init_sdk().await;
    let tx = sdk.execute("(+ u41 u1)".into()).unwrap();
    let expected = format!("0x{}", ClarityValue::UInt(42).serialize_to_hex().unwrap());
    assert_eq!(tx.result, expected);
}

/// The Wasm secp256k1 backend used to accept high-S signatures here, which
/// mainnet's `secp256k1-verify` rejects. Fixed upstream by stacks-core #7546.
#[wasm_bindgen_test]
async fn it_rejects_a_high_s_signature_in_secp256k1_verify() {
    let mut sdk = init_sdk().await;
    let message = "0x89171d7815da4bc1f644665a3234bc99d1680afa0b3285eff4878f4275fbfa89";
    let pubkey = "0x0256b328b30c8bf5839e24058747879408bdb36241dc9c2e7c619faa12b2920967";
    // The same signature with `s` replaced by `n - s`, so exactly one of the
    // pair is high-S. The low-S twin verifying rules out a verifier that
    // rejects everything.
    let low_s = "0x54cd3f378a424a3e50ff1c911b7d80cf424e1b86dddecadbcf39077e62fa1e54119aebcb83e9f720d3c66a18ca90d29e18b426de372759f9ac84e5bf3df95ec7";
    let high_s = "0x54cd3f378a424a3e50ff1c911b7d80cf424e1b86dddecadbcf39077e62fa1e54ee6514347c1608df2c3995e7356f2d60a1fab60878214642134d78cd923ce27a";

    for (signature, expected) in [(low_s, true), (high_s, false)] {
        let tx = sdk
            .execute(format!("(secp256k1-verify {message} {signature} {pubkey})"))
            .unwrap();
        assert_tx_result(&tx, ClarityValue::Bool(expected));
    }
}

#[wasm_bindgen_test]
async fn it_can_set_epoch() {
    let mut sdk = init_sdk().await;
    // `set_epoch` transitions from Epoch2_05, which advances the burn chain tip by 1.
    assert_eq!(sdk.block_height(), 1);
    assert_eq!(sdk.current_epoch(), DEFAULT_EPOCH.to_string());
}

#[wasm_bindgen_test]
async fn it_can_deploy_contract() {
    let mut sdk = init_sdk().await;
    let tx = deploy_basic_contract(&mut sdk);
    let expected = format!(
        "0x{}",
        ClarityValue::okay_true().serialize_to_hex().unwrap()
    );
    assert_eq!(tx.result, expected);
}

#[wasm_bindgen_test]
async fn it_gates_transient_contract_deployments_at_epoch_41() {
    const SENDER: &str = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM";
    for (epoch, version) in [("4.0", 6), ("4.1", 7)] {
        let mut sdk = init_sdk().await;
        sdk.set_epoch(EpochString::new(epoch));
        assert_eq!(sdk.current_epoch(), epoch);
        let initial_sender = sdk.execute("tx-sender".into()).unwrap().result;
        assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), 0);

        let deploy = |name: &str| {
            DeployContractArgs::new(
                name.into(),
                "(define-read-only (get-value) u1)".into(),
                ContractOptions::new(Some(version)),
                SENDER.into(),
                None,
                None,
            )
        };
        let result = sdk.deploy_contract(&deploy("__transient"));
        if epoch == "4.1" {
            let error = result.unwrap_err();
            assert!(
                error.contains("Transient contract not supported in Epoch 4.1"),
                "{error}"
            );
            assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), 0);
        } else {
            assert_tx_result(&result.unwrap(), ClarityValue::okay_true());
            assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), 1);
        }
        assert_eq!(
            sdk.execute("tx-sender".into()).unwrap().result,
            initial_sender
        );

        let before = sdk.get_account_nonce(SENDER).unwrap();
        assert_tx_result(
            &sdk.deploy_contract(&deploy("ordinary")).unwrap(),
            ClarityValue::okay_true(),
        );
        assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), before + 1);
        assert_tx_result(
            &sdk.execute("(+ u1 u2)".into()).unwrap(),
            ClarityValue::UInt(3),
        );
        assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), before + 1);
    }
}

#[wasm_bindgen_test]
async fn it_can_call_a_private_function() {
    let mut sdk = init_sdk().await;
    let _ = deploy_basic_contract(&mut sdk);
    let tx = sdk
        .call_private_fn(&CallFnArgs::new(
            "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.basic-contract".into(),
            "two".into(),
            vec![],
            "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM".into(),
            None,
            None,
        ))
        .unwrap();
    let expected = format!("0x{}", ClarityValue::UInt(2).serialize_to_hex().unwrap());
    assert_eq!(tx.result, expected);
}

#[wasm_bindgen_test]
async fn it_bumps_the_sender_nonce_only_for_contract_call_transactions() {
    const SENDER: &str = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM";
    let mut sdk = init_sdk().await;

    let call = |method: &str| {
        CallFnArgs::new(
            format!("{SENDER}.nonce-contract"),
            method.into(),
            vec![],
            SENDER.into(),
            None,
            None,
        )
    };

    assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), 0);

    sdk.deploy_contract(&DeployContractArgs::new(
        "nonce-contract".into(),
        "(define-read-only (peek) u1)
         (define-public (poke) (ok u1))
         (define-private (hidden) u1)
         (define-public (boom) (ok (/ u1 u0)))"
            .into(),
        ContractOptions::new(None),
        SENDER.into(),
        None,
        None,
    ))
    .unwrap();

    // The deploy is itself a transaction. Landing on exactly 1 also proves the
    // boot contracts deployed by `init_sdk` consumed nothing.
    assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), 1);

    // Assert results as well as nonces so calls cannot pass as no-ops.
    assert_tx_result(
        &sdk.call_read_only_fn(&call("peek")).unwrap(),
        ClarityValue::UInt(1),
    );
    assert_eq!(
        sdk.get_account_nonce(SENDER).unwrap(),
        1,
        "a read-only call sends nothing and must not consume a nonce"
    );

    assert_tx_result(
        &sdk.call_public_fn(&call("poke")).unwrap(),
        ClarityValue::okay(ClarityValue::UInt(1)).unwrap(),
    );
    assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), 2);

    // simnet models a private call as a transaction, even though mainnet has no
    // way to reach a private function from one.
    assert_tx_result(
        &sdk.call_private_fn(&call("hidden")).unwrap(),
        ClarityValue::UInt(1),
    );
    assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), 3);

    // Included runtime failures still consume a nonce.
    let err = sdk
        .call_public_fn(&call("boom"))
        .expect_err("dividing by zero must surface as an error");
    assert!(err.contains("DivisionByZero"), "got: {err}");
    assert_eq!(
        sdk.get_account_nonce(SENDER).unwrap(),
        4,
        "a failed-but-included contract call still consumes a nonce"
    );
}

#[wasm_bindgen_test]
async fn it_charges_a_nonce_for_a_call_the_access_preflight_rejects() {
    // Cached-interface and VM paths must agree on nonce consumption.
    const SENDER: &str = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM";
    let mut sdk = init_sdk().await;

    let call = |method: &str| {
        CallFnArgs::new(
            format!("{SENDER}.access-contract"),
            method.into(),
            vec![],
            SENDER.into(),
            None,
            None,
        )
    };

    sdk.deploy_contract(&DeployContractArgs::new(
        "access-contract".into(),
        "(define-read-only (peek) u1)
         (define-public (poke) (ok u1))
         (define-private (hidden) u1)"
            .into(),
        ContractOptions::new(None),
        SENDER.into(),
        None,
        None,
    ))
    .unwrap();
    assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), 1);

    // Epoch 4.1 refuses a read-only target, but still includes the transaction
    // and charges its nonce.
    let before = sdk.get_account_nonce(SENDER).unwrap();
    let err = sdk.call_public_fn(&call("peek")).unwrap_err();
    assert!(err.ends_with("is not public"), "got: {err}");
    assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), before + 1);

    let before = sdk.get_account_nonce(SENDER).unwrap();
    let err = sdk.call_public_fn(&call("hidden")).unwrap_err();
    assert_eq!(err, "hidden is not a public function");
    assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), before + 1);

    // The same failure reached through the VM: no interface entry exists for a
    // name the contract does not define, so the preflight has nothing to say.
    let before = sdk.get_account_nonce(SENDER).unwrap();
    sdk.call_public_fn(&call("no-such-fn"))
        .expect_err("a call to an undefined function must fail");
    assert_eq!(
        sdk.get_account_nonce(SENDER).unwrap(),
        before + 1,
        "the VM route must charge the same nonce the preflight route does"
    );

    // simnet models a private call as a transaction, so its preflight follows
    // the same rule.
    let before = sdk.get_account_nonce(SENDER).unwrap();
    let err = sdk.call_private_fn(&call("poke")).unwrap_err();
    assert_eq!(err, "poke is not a private function");
    assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), before + 1);

    // A read-only call sends nothing, so neither route charges anything.
    let before = sdk.get_account_nonce(SENDER).unwrap();
    let err = sdk.call_read_only_fn(&call("poke")).unwrap_err();
    assert_eq!(err, "poke is not a read-only function");
    sdk.call_read_only_fn(&call("no-such-fn"))
        .expect_err("a read-only call to an undefined function must fail");
    assert_eq!(
        sdk.get_account_nonce(SENDER).unwrap(),
        before,
        "a read-only call is not a transaction by either route"
    );
}

#[wasm_bindgen_test]
async fn it_gates_the_preflight_nonce_on_the_epoch_like_the_vm_does() {
    // Calling a private function as a public function produces
    // `RuntimeCheckErrorKind::NoSuchPublicFunction`. Such transactions are
    // only included from epoch 2.1 onward. Verify that the cached-interface
    // preflight applies the same epoch rule as the VM. Read-only targets stay
    // callable until epoch 4.1.
    const SENDER: &str = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM";

    for (epoch, is_included) in [
        ("2.0", false),
        ("2.05", false),
        ("2.1", true),
        ("2.4", true),
        ("4.0", true),
    ] {
        let js_noop = JsFunction::new_no_args("return");
        let mut sdk = SDK::new(js_noop, None);
        let _ = sdk.init_empty_session(JsValue::undefined()).await;
        sdk.set_epoch(EpochString::new(epoch));
        // Ensure `set_epoch` did not fall back to the default epoch.
        assert_eq!(sdk.current_epoch(), epoch, "epoch {epoch} was not selected");

        sdk.deploy_contract(&DeployContractArgs::new(
            "access-contract".into(),
            "(define-read-only (peek) u1)
             (define-public (poke) (ok u1))
             (define-private (hidden) u1)"
                .into(),
            ContractOptions::new(None),
            SENDER.into(),
            None,
            None,
        ))
        .unwrap();

        let call = |method: &str| {
            CallFnArgs::new(
                format!("{SENDER}.access-contract"),
                method.into(),
                vec![],
                SENDER.into(),
                None,
                None,
            )
        };

        let before = sdk.get_account_nonce(SENDER).unwrap();
        let result = sdk.call_public_fn(&call("peek")).unwrap();
        assert_tx_result(&result, ClarityValue::UInt(1));
        assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), before + 1);

        // Private targets still fail the cached-interface access check.
        let before = sdk.get_account_nonce(SENDER).unwrap();
        let err = sdk.call_public_fn(&call("hidden")).unwrap_err();
        assert_eq!(err, "hidden is not a public function");
        let preflight_delta = sdk.get_account_nonce(SENDER).unwrap() - before;

        // An unknown function reaches the VM and produces the equivalent error.
        let before = sdk.get_account_nonce(SENDER).unwrap();
        sdk.call_public_fn(&call("no-such-fn"))
            .expect_err("a call to an undefined function must fail");
        let vm_delta = sdk.get_account_nonce(SENDER).unwrap() - before;

        let expected = u64::from(is_included);
        assert_eq!(
            preflight_delta, expected,
            "{epoch}: the preflight route disagrees with the mainnet gate"
        );
        assert_eq!(
            vm_delta, expected,
            "{epoch}: the VM route disagrees with the mainnet gate"
        );
    }
}

#[wasm_bindgen_test]
async fn it_rejects_a_nonce_lookup_for_an_invalid_address() {
    let mut sdk = init_sdk().await;

    let err = sdk.get_account_nonce("not-an-address").unwrap_err();
    assert!(err.contains("Invalid address"), "got: {err}");
}

#[wasm_bindgen_test]
async fn it_can_call_remote_data() {
    let js_noop = JsFunction::new_no_args("return");
    let mut sdk = SDK::new(js_noop, None);
    let options = RemoteDataSettings {
        enabled: true,
        api_url: ApiUrl("https://api.testnet.hiro.so".to_string()),
        initial_height: Some(50000),
        use_mainnet_wallets: false,
    };
    let _ = sdk
        .init_empty_session(JsValue::from_serde(&options).unwrap())
        .await;

    // height 50000 is in Epoch 4.0 on the current krypton testnet
    assert_eq!(sdk.current_epoch(), "4.0");

    // testnet addresses (ST prefix) are standard on testnet
    let tx = sdk.execute("(is-standard 'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5)".into());
    let expected = format!("0x{}", ClarityValue::Bool(true).serialize_to_hex().unwrap());
    assert_eq!(tx.unwrap().result, expected);
}

#[wasm_bindgen_test]
async fn it_handles_invalid_sender_address() {
    let mut sdk = init_sdk().await;
    let _ = deploy_basic_contract(&mut sdk);

    // Test with invalid sender address (full contract address instead of just sender)
    let result = sdk.call_public_fn(&CallFnArgs::new(
        "basic-contract".into(),
        "two".into(),
        vec![],
        "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.basic-contract".into(), // Invalid: full contract address
        None,
        None,
    ));

    assert!(result.is_err());
    let error_msg = result.unwrap_err();
    assert!(error_msg.contains("Invalid sender address"));
}

#[wasm_bindgen_test]
async fn contract_calls_reject_arguments_with_leftover_bytes() {
    let mut sdk = init_sdk().await;
    let sender = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM";
    sdk.deploy_contract(&DeployContractArgs::new(
        "echo".into(),
        "(define-public (echo (x uint)) (ok x)) (define-read-only (peek (x uint)) x) (define-private (hidden (x uint)) (ok x))".into(),
        ContractOptions::new(None),
        sender.into(),
        None,
        None,
    ))
    .unwrap();
    let nonce = sdk.get_account_nonce(sender).unwrap();
    let mut leftover = ClarityValue::UInt(1).serialize_to_vec().unwrap();
    leftover.push(0xff);
    let args = |method: &str| {
        CallFnArgs::new(
            "echo".into(),
            method.into(),
            vec![js_sys::Uint8Array::from(leftover.as_slice())],
            sender.into(),
            None,
            None,
        )
    };

    // `hidden` fails the public access check, which would otherwise charge a nonce.
    for result in [
        sdk.call_public_fn(&args("echo")),
        sdk.call_public_fn(&args("hidden")),
        sdk.call_private_fn(&args("hidden")),
        sdk.call_read_only_fn(&args("peek")),
    ] {
        let error = result.err().unwrap();
        assert!(error.contains("bytes left over"), "{error}");
    }
    assert_eq!(sdk.get_account_nonce(sender).unwrap(), nonce);
}

#[wasm_bindgen_test]
async fn it_gates_transfer_recipient_name_length_at_epoch_41() {
    const SENDER: &str = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM";
    for epoch in ["4.0", "4.1"] {
        for name_len in [40, 41] {
            let mut sdk = init_sdk().await;
            sdk.set_epoch(EpochString::new(epoch));
            sdk.mint_stx(SENDER.into(), 1000).unwrap();
            let recipient = format!("{SENDER}.{}", "a".repeat(name_len));
            let result = sdk.transfer_stx(&crate::core::TransferSTXArgs::new(
                1000,
                recipient,
                SENDER.into(),
                None,
                None,
            ));
            if epoch == "4.1" && name_len == 41 {
                result.unwrap_err();
                assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), 0);
            } else {
                assert_tx_result(&result.unwrap(), ClarityValue::okay_true());
                assert_eq!(sdk.get_account_nonce(SENDER).unwrap(), 1);
            }
        }
    }
}

#[wasm_bindgen_test]
async fn it_handles_invalid_deployer_address() {
    let mut sdk = init_sdk().await;

    // Test with invalid deployer address
    let contract = DeployContractArgs::new(
        "basic-contract".into(),
        "(define-private (two) (+ u1 u1))".into(),
        ContractOptions::new(None),
        "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.invalid-contract".into(), // Invalid: contract address
        None,
        None,
    );

    let result = sdk.deploy_contract(&contract);
    assert!(result.is_err());
    let error_msg = result.unwrap_err();
    assert!(error_msg.contains("Invalid sender address"));
}

#[wasm_bindgen_test]
async fn it_handles_contract_address_as_sender() {
    let mut sdk = init_sdk().await;
    let _ = deploy_basic_contract(&mut sdk);

    let contract_address = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.test";
    let result = sdk.call_public_fn(&CallFnArgs::new(
        "basic-contract".into(),
        "two".into(),
        vec![],
        contract_address.into(), // Invalid: contract address instead of sender address
        None,
        None,
    ));

    assert!(result.is_err());
    let error_msg = result.unwrap_err();
    assert!(error_msg.contains("Invalid sender address"));
    assert!(error_msg.contains("ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.test"));
}

#[wasm_bindgen_test]
async fn it_handles_contract_address_as_recipient() {
    let mut sdk = init_sdk().await;
    sdk.mint_stx("ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM".into(), 1000)
        .unwrap();

    let contract_address = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.test";
    let result = sdk.transfer_stx(&crate::core::TransferSTXArgs::new(
        1000,
        contract_address.into(), // Valid: contract address instead of recipient address
        "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM".into(),
        None,
        None,
    ));

    // we support contract addresses as recipients
    assert_tx_result(&result.unwrap(), ClarityValue::okay_true());
}

#[wasm_bindgen_test]
async fn mine_block_reports_each_entry_and_continues_after_malformed_and_rejected_entries() {
    use serde_json::json;
    let mut sdk = init_sdk().await;
    let sender = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM";
    let before = sdk.get_account_nonce(sender).unwrap();
    let height = sdk.block_height();
    let contract = format!("{sender}.batch");
    let mut leftover = ClarityValue::UInt(1).serialize_to_vec().unwrap();
    leftover.push(0xff);
    let leftover: serde_json::Map<_, _> = leftover
        .into_iter()
        .enumerate()
        .map(|(i, byte)| (i.to_string(), json!(byte)))
        .collect();
    let txs = json!([
        {"deployContract": {"name": "batch", "content": "(define-public (fail) (err u7)) (define-public (yes) (ok true))", "sender": sender}},
        {"transferSTX": {"amount": 0, "recipient": sender, "sender": sender}},
        {"callPublicFn": {"contract": contract, "method": "fail", "args_maps": [], "sender": sender}},
        {"callPublicFn": {"contract": contract, "method": "missing", "args_maps": [], "sender": sender}},
        {"transferSTX": {"amount": "invalid"}},
        {},
        {"callPublicFn": {"contract": contract, "method": "yes", "args_maps": [], "sender": sender}, "deployContract": {"name": "extra", "content": "true", "sender": sender}},
        {"callPublicFn": {"contract": contract, "method": "yes", "args_maps": [{"99": 3}], "sender": sender}},
        {"callPublicFn": {"contract": contract, "method": "yes", "args_maps": [{"0": 255}], "sender": sender}},
        {"callPublicFn": {"contract": contract, "method": "yes", "args_maps": [leftover], "sender": sender}},
        {"deployContract": {"name": "bad-options", "content": "true", "options": false, "sender": sender}},
        {"deployContract": {"name": "bad-version", "content": "true", "options": {"clarityVersion": "3"}, "sender": sender}},
        {"callPublicFn": {"contract": contract, "method": "yes", "args_maps": [], "sender": sender}}
    ]);
    let array = js_sys::Array::from(&JsValue::from_serde(&txs).unwrap());
    let response = sdk.mine_block_js(array).unwrap();
    let failure = js_sys::Array::from(&response).get(3);
    assert!(
        js_sys::Reflect::get(&failure, &JsValue::from_str("execution"))
            .unwrap()
            .is_object()
    );
    let results: serde_json::Value = response.into_serde().unwrap();
    let statuses: Vec<_> = results
        .as_array()
        .unwrap()
        .iter()
        .map(|r| r["status"].as_str().unwrap())
        .collect();
    assert_eq!(
        statuses,
        [
            "success",
            "rejected",
            "included_failure",
            "included_failure",
            "rejected",
            "rejected",
            "rejected",
            "rejected",
            "rejected",
            "rejected",
            "rejected",
            "rejected",
            "success"
        ]
    );
    assert_eq!(
        results[2]["execution"]["result"],
        format!(
            "0x{}",
            ClarityValue::err_uint(7).serialize_to_hex().unwrap()
        )
    );
    assert_eq!(results[3]["kind"], "runtime_error");
    assert_eq!(
        results[3]["execution"]["result"],
        format!("0x{}", ClarityValue::err_none().serialize_to_hex().unwrap())
    );
    assert_eq!(sdk.get_account_nonce(sender).unwrap(), before + 4);
    assert_eq!(sdk.block_height(), height + 1);
}
