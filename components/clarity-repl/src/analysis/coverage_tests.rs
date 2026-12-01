use std::collections::BTreeMap;

use clarity::types::StacksEpochId;
use indoc::{formatdoc, indoc};

use crate::repl::session::Session;
use crate::repl::SessionSettings;

fn get_coverage_report(contract: &str, snippets: Vec<String>) -> String {
    let mut session = Session::new(SessionSettings::default());
    session.enable_coverage_hook();
    session.set_test_name("test_scenario".to_string());

    let _ = session.eval(contract.into(), false);
    for snippet in snippets {
        let _ = session.eval(snippet, false);
    }

    let (contract_id, contract) = session.contracts.pop_first().unwrap();
    let ast = contract.ast;

    let asts = BTreeMap::from([(contract_id.clone(), ast)]);
    let paths = BTreeMap::from([(contract_id.name.to_string(), "/contract-0.clar".into())]);

    session.collect_lcov_content(&asts, &paths)
}

fn get_expected_report(body: String) -> String {
    formatdoc! {"
        TN:test_scenario
        SF:/contract-0.clar
        {body}
        end_of_record
    "}
}

#[test]
fn line_is_executed() {
    let contract = "(define-read-only (add) (+ 1 2))";
    let snippet = "(contract-call? .contract-0 add)";
    let cov = get_coverage_report(contract, vec![snippet.into()]);

    let expect = get_expected_report(
        [
            "FN:1,add",
            "FNDA:1,add",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "BRF:0",
            "BRH:0",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn line_is_executed_twice() {
    let contract = "(define-read-only (add) (+ 1 2))";
    // call it twice
    let snippet = "(contract-call? .contract-0 add) (contract-call? .contract-0 add)";
    let cov = get_coverage_report(contract, vec![snippet.into()]);

    let expect = get_expected_report(
        [
            "FN:1,add",
            "FNDA:1,add",
            "FNF:1",
            "FNH:1",
            "DA:1,2",
            "BRF:0",
            "BRH:0",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn line_count_in_iterator() {
    let contract = [
        "(define-private (add-1 (n uint)) (+ n u1))",
        "(define-public (map-add-1)",
        "  (ok (map add-1 (list u2 u3)))",
        ")",
    ]
    .join("\n");
    let snippet = "(contract-call? .contract-0 map-add-1)";
    let cov = get_coverage_report(contract.as_str(), vec![snippet.into()]);

    let expect = get_expected_report(
        [
            "FN:1,add-1",
            "FN:2,map-add-1",
            "FNDA:1,add-1",
            "FNDA:1,map-add-1",
            "FNF:2",
            "FNH:2",
            "DA:1,2",
            "DA:2,1",
            "DA:3,1",
            "BRF:0",
            "BRH:0",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

// each FNDA should have a corresponding DA
#[test]
fn function_hit_should_have_line_hit() {
    let contract = ["(define-read-only (t)", "  true", ")"].join("\n");

    let snippet = "(contract-call? .contract-0 t)";
    let cov = get_coverage_report(contract.as_str(), vec![snippet.into()]);

    let expect = get_expected_report(
        [
            "FN:1,t", "FNDA:1,t", "FNF:1", "FNH:1", "DA:1,1", "DA:2,1", "BRF:0", "BRH:0",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn multiple_line_execution() {
    let contract = [
        "(define-read-only (add)",
        "  (begin",
        "    (+ (+ 1 1) (+ 1 2))",
        "    (+ 1 2 3)",
        "  )",
        ")",
    ]
    .join("\n");

    let snippet = "(contract-call? .contract-0 add)";
    let cov = get_coverage_report(contract.as_str(), vec![snippet.into()]);

    let expect = get_expected_report(
        [
            "FN:1,add",
            "FNDA:1,add",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "DA:2,1",
            "DA:3,1",
            "DA:4,1",
            "BRF:0",
            "BRH:0",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn let_binding() {
    let contract = [
        "(define-public (add-print)",
        "  (let (",
        "    (c (+ 1 1))",
        "  )",
        "    (ok c)",
        "  )",
        ")",
    ]
    .join("\n");

    let snippet = "(contract-call? .contract-0 add-print)";
    let cov = get_coverage_report(contract.as_str(), vec![snippet.into()]);

    let expect = get_expected_report(
        [
            "FN:1,add-print",
            "FNDA:1,add-print",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "DA:2,1",
            "DA:3,1",
            "DA:5,1",
            "BRF:0",
            "BRH:0",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn simple_if_branching() {
    let contract = [
        "(define-read-only (one-or-two (one bool))",
        "  (if one 1 2)",
        ")",
    ]
    .join("\n");

    let expect_base = [
        "FN:1,one-or-two",
        "FNDA:1,one-or-two",
        "FNF:1",
        "FNH:1",
        "DA:1,1",
        "DA:2,1",
        "BRF:2",
        "BRH:1",
    ];

    // left path
    let snippet = "(contract-call? .contract-0 one-or-two true)";
    let cov = get_coverage_report(contract.as_str(), vec![snippet.into()]);

    let expect = get_expected_report(
        [&expect_base[..], &["BRDA:2,0,0,1", "BRDA:2,0,1,0"]]
            .concat()
            .join("\n"),
    );
    assert_eq!(cov, expect);

    // right path
    let snippet = "(contract-call? .contract-0 one-or-two false)";
    let cov = get_coverage_report(contract.as_str(), vec![snippet.into()]);

    let expect = get_expected_report(
        [&expect_base[..], &["BRDA:2,0,0,0", "BRDA:2,0,1,1"]]
            .concat()
            .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn simple_if_branches_with_exprs() {
    let contract = [
        "(define-read-only (add-or-sub (add bool))",
        "  (if add (+ 1 1) (- 1 1))",
        ")",
    ]
    .join("\n");
    let snippet = "(contract-call? .contract-0 add-or-sub true)";
    let cov = get_coverage_report(contract.as_str(), vec![snippet.into()]);

    let expect = get_expected_report(
        [
            "FN:1,add-or-sub",
            "FNDA:1,add-or-sub",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "DA:2,1",
            "BRF:2",
            "BRH:1",
            "BRDA:2,0,0,1",
            "BRDA:2,0,1,0",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn hit_all_if_branches() {
    let contract = [
        "(define-read-only (add-or-sub (add bool))",
        "  (if add (+ 1 1) (- 1 1))",
        ")",
    ]
    .join("\n");

    // hit left branch 3 times and right branch 2
    let snippets: Vec<String> = vec![
        "(contract-call? .contract-0 add-or-sub true)".into(),
        "(contract-call? .contract-0 add-or-sub true)".into(),
        "(contract-call? .contract-0 add-or-sub true)".into(),
        "(contract-call? .contract-0 add-or-sub false)".into(),
        "(contract-call? .contract-0 add-or-sub false)".into(),
    ];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        [
            "FN:1,add-or-sub",
            "FNDA:5,add-or-sub",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "DA:2,5",
            "BRF:2",
            "BRH:2",
            "BRDA:2,0,0,3",
            "BRDA:2,0,1,2",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn simple_asserts_branching() {
    let contract = [
        "(define-read-only (is-one (v int))",
        "  (ok (asserts! (is-eq v 1) (err u1)))",
        ")",
    ]
    .join("\n");

    // asserts! succeeds: condition hit, error value not hit
    let snippets: Vec<String> = vec!["(contract-call? .contract-0 is-one 1)".into()];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        [
            "FN:1,is-one",
            "FNDA:1,is-one",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "DA:2,1",
            "BRF:2",
            "BRH:1",
            "BRDA:2,0,0,1", // condition hit (success path)
            "BRDA:2,0,1,0", // error value not hit
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);

    // asserts! fails: both condition and error value hit
    let snippets: Vec<String> = vec!["(contract-call? .contract-0 is-one 2)".into()];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        [
            "FN:1,is-one",
            "FNDA:1,is-one",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "DA:2,1",
            "BRF:2",
            "BRH:2",
            "BRDA:2,0,0,1", // condition hit
            "BRDA:2,0,1,1", // error value hit
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn asserts_both_paths_hit() {
    let contract = [
        "(define-read-only (is-one (v int))",
        "  (ok (asserts! (is-eq v 1) (err u1)))",
        ")",
    ]
    .join("\n");

    // hit success 2 times and error 1 time
    let snippets: Vec<String> = vec![
        "(contract-call? .contract-0 is-one 1)".into(),
        "(contract-call? .contract-0 is-one 1)".into(),
        "(contract-call? .contract-0 is-one 2)".into(),
    ];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        [
            "FN:1,is-one",
            "FNDA:3,is-one",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "DA:2,3",
            "BRF:2",
            "BRH:2",
            "BRDA:2,0,0,3", // condition hit 3 times (always evaluated)
            "BRDA:2,0,1,1", // error value hit 1 time
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn asserts_multiline() {
    let contract = [
        "(define-read-only (is-one (v int))",
        "  (ok (asserts!",
        "    (is-eq v 1)",
        "    (err u1)",
        "  ))",
        ")",
    ]
    .join("\n");

    // success path
    let snippets: Vec<String> = vec!["(contract-call? .contract-0 is-one 1)".into()];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        [
            "FN:1,is-one",
            "FNDA:1,is-one",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "DA:2,1",
            "DA:3,1",
            "DA:4,0", // error value not evaluated
            "BRF:2",
            "BRH:1",
            "BRDA:3,0,0,1", // condition hit
            "BRDA:4,0,1,0", // error value not hit
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);

    // failure path
    let snippets: Vec<String> = vec!["(contract-call? .contract-0 is-one 2)".into()];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        [
            "FN:1,is-one",
            "FNDA:1,is-one",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "DA:2,1",
            "DA:3,1",
            "DA:4,1", // error value evaluated
            "BRF:2",
            "BRH:2",
            "BRDA:3,0,0,1", // condition hit
            "BRDA:4,0,1,1", // error value hit
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

// Reproduces the exact scenario from issue #2437:
// asserts! in a begin block inside define-public
#[test]
fn asserts_in_begin_block() {
    let contract = [
        "(define-public (check (n uint))",
        "  (begin",
        "    (asserts! (> n u1) (err u501))",
        "    (ok true)",
        "  )",
        ")",
    ]
    .join("\n");

    // only success path hit — this was the failing case in the issue
    let snippets: Vec<String> = vec!["(contract-call? .contract-0 check u10)".into()];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        [
            "FN:1,check",
            "FNDA:1,check",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "DA:2,1",
            "DA:3,1",
            "DA:4,1",
            "BRF:2",
            "BRH:1",
            "BRDA:3,0,0,1", // condition hit (success)
            "BRDA:3,0,1,0", // error value not hit
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn branch_if_plus_and() {
    let contract = [
        "(define-read-only (unecessary-ifs (v int))",
        "  (if (and (> v 0) (> v 1) (> v 2) (> v 3))",
        "    (ok \"greater\")",
        "    (ok \"lower\")",
        "  )",
        ")",
    ]
    .join("\n");
    // calling with `2`, so that evualuation should stop at (> v 2) (which is false)
    let snippet = "(contract-call? .contract-0 unecessary-ifs 2)";
    let cov = get_coverage_report(contract.as_str(), vec![snippet.into()]);

    let expect = get_expected_report(
        vec![
            "FN:1,unecessary-ifs",
            "FNDA:1,unecessary-ifs",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "DA:2,1",
            "DA:3,0", // left if path
            "DA:4,1", // right if path
            "BRF:6",
            "BRH:4",
            "BRDA:2,0,0,1",
            "BRDA:2,0,1,1",
            "BRDA:2,0,2,1",
            "BRDA:2,0,3,0", // (> v 3) not hit
            "BRDA:3,0,0,0", // left if path not hit
            "BRDA:4,0,1,1",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn branch_if_plus_or() {
    let contract = [
        "(define-read-only (unecessary-ors (v int))",
        "  (if (or (is-eq v 0) (is-eq v 1) (is-eq v 2) (is-eq v 3))",
        "    (ok \"match\")",
        "    (ok \"no match\")",
        "  )",
        ")",
    ]
    .join("\n");
    // calling with 1, so that evualuation should stop at (is-eq v 1)
    let snippet = "(contract-call? .contract-0 unecessary-ors 1)";
    let cov = get_coverage_report(contract.as_str(), vec![snippet.into()]);

    let expect = get_expected_report(
        vec![
            "FN:1,unecessary-ors",
            "FNDA:1,unecessary-ors",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "DA:2,1",
            "DA:3,1", // left if path
            "DA:4,0", // right if path
            "BRF:6",
            "BRH:3",
            "BRDA:2,0,0,1",
            "BRDA:2,0,1,1", // stop
            "BRDA:2,0,2,0",
            "BRDA:2,0,3,0",
            "BRDA:3,0,0,1",
            "BRDA:4,0,1,0",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn match_opt_oneline() {
    let contract = [
        "(define-public (match-opt (opt? (optional int)))",
        "  (match opt? opt (ok opt) (err u1))",
        ")",
    ]
    .join("\n");

    let expect_base = [
        "FN:1,match-opt",
        "FNDA:1,match-opt",
        "FNF:1",
        "FNH:1",
        "DA:1,1",
        "DA:2,1",
        "BRF:2",
        "BRH:1",
    ];

    // left path
    let snippets: Vec<String> = vec!["(contract-call? .contract-0 match-opt (some 1))".into()];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        [&expect_base[..], &["BRDA:2,0,0,1", "BRDA:2,0,1,0"]]
            .concat()
            .join("\n"),
    );
    assert_eq!(cov, expect);

    // right path
    let snippets: Vec<String> = vec!["(contract-call? .contract-0 match-opt none)".into()];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        [&expect_base[..], &["BRDA:2,0,0,0", "BRDA:2,0,1,1"]]
            .concat()
            .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn match_opt_multiline() {
    let contract = [
        "(define-public (match-opt (opt? (optional int)))",
        "  (match opt?",
        "    opt",
        "    (ok opt)",
        "    (err u1)",
        "  )",
        ")",
    ]
    .join("\n");

    let expect_base = [
        "FN:1,match-opt",
        "FNDA:1,match-opt",
        "FNF:1",
        "FNH:1",
        "DA:1,1",
        "DA:2,1",
    ];

    // left path
    let snippets: Vec<String> = vec!["(contract-call? .contract-0 match-opt (some 1))".into()];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        [
            &expect_base[..],
            &[
                "DA:4,1",
                "DA:5,0",
                "BRF:2",
                "BRH:1",
                "BRDA:4,0,0,1",
                "BRDA:5,0,1,0",
            ],
        ]
        .concat()
        .join("\n"),
    );
    assert_eq!(cov, expect);

    // right path
    let snippets: Vec<String> = vec!["(contract-call? .contract-0 match-opt none)".into()];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        [
            &expect_base[..],
            &[
                "DA:4,0",
                "DA:5,1",
                "BRF:2",
                "BRH:1",
                "BRDA:4,0,0,0",
                "BRDA:5,0,1,1",
            ],
        ]
        .concat()
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn match_res_oneline() {
    // very similar to match opt
    // lighter test strategy, only test one liner and call both paths in same session
    let contract = [
        "(define-public (match-res (res (response int uint)))",
        "  (match res o (ok o) e (err e))",
        ")",
    ]
    .join("\n");

    // call left path twice and right path once
    let snippets: Vec<String> = vec![
        "(contract-call? .contract-0 match-res (ok 1))".into(),
        "(contract-call? .contract-0 match-res (ok 2))".into(),
        "(contract-call? .contract-0 match-res (err u1))".into(),
    ];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        [
            "FN:1,match-res",
            "FNDA:3,match-res",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "DA:2,3",
            "BRF:2",
            "BRH:2",
            "BRDA:2,0,0,2",
            "BRDA:2,0,1,1",
        ]
        .join("\n"),
    );

    assert_eq!(cov, expect);
}

#[test]
fn fold_iterator() {
    let contract = [
        "(define-private (inner-sum (a int) (b int)) (+ a b))",
        "(define-public (sum)",
        "  (ok",
        "    (fold",
        "      inner-sum",
        "      (list 0 1 2)",
        "      0",
        "    )",
        "  )",
        ")",
    ]
    .join("\n");

    let snippets: Vec<String> = vec!["(contract-call? .contract-0 sum)".into()];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        vec![
            "FN:1,inner-sum",
            "FN:2,sum",
            "FNDA:1,inner-sum",
            "FNDA:1,sum",
            "FNF:2",
            "FNH:2",
            "DA:1,3", // the list has 3 items
            "DA:2,1",
            "DA:3,1",
            "DA:4,1",
            "DA:5,1", // inner-sum func call
            "DA:6,1",
            "DA:7,1",
            "BRF:0",
            "BRH:0",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn map_iterator() {
    let contract = [
        "(define-private (inner-square (n int)) (* n n))",
        "(define-public (square (ns (list 10 int)))",
        "  (ok (map",
        "    inner-square",
        "    ns",
        "  ))",
        ")",
    ]
    .join("\n");

    let snippets: Vec<String> = vec!["(contract-call? .contract-0 square (list 1 2 3))".into()];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        [
            "FN:1,inner-square",
            "FN:2,square",
            "FNDA:1,inner-square",
            "FNDA:1,square",
            "FNF:2",
            "FNH:2",
            "DA:1,3",
            "DA:2,1",
            "DA:3,1",
            "DA:4,1",
            "DA:5,1",
            "BRF:0",
            "BRH:0",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn filter_iterator() {
    let contract = [
        "(define-private (is-positive (n int)) (>= n 0))",
        "(define-public (get-positive (ns (list 10 int)))",
        "  (ok (filter",
        "    is-positive",
        "    ns",
        "  ))",
        ")",
    ]
    .join("\n");

    let snippets: Vec<String> =
        vec!["(contract-call? .contract-0 get-positive (list -1 2 3))".into()];
    let cov = get_coverage_report(&contract, snippets);

    let expect = get_expected_report(
        [
            "FN:1,is-positive",
            "FN:2,get-positive",
            "FNDA:1,get-positive",
            "FNDA:1,is-positive",
            "FNF:2",
            "FNH:2",
            "DA:1,3",
            "DA:2,1",
            "DA:3,1",
            "DA:4,1",
            "DA:5,1",
            "BRF:0",
            "BRH:0",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn multiple_test_files() {
    let mut session = Session::new(SessionSettings::default());
    session.enable_coverage_hook();

    let contract = "(define-read-only (add) (+ 1 2))";

    // insert 2 contracts
    // contract-0
    let _ = session.eval(contract.into(), false);
    // contract-1
    let _ = session.eval(contract.into(), false);

    // call contract-0 twice in test-1
    session.set_test_name("test-1".to_string());
    let snippet = "(contract-call? .contract-0 add)";
    let _ = session.eval(snippet.to_owned(), false);
    let snippet = "(contract-call? .contract-0 add)";
    let _ = session.eval(snippet.to_owned(), false);

    // call contract-0 once and contract-1 once in test-2
    session.set_test_name("test-2".to_string());
    let snippet = "(contract-call? .contract-0 add)";
    let _ = session.eval(snippet.to_owned(), false);
    let snippet = "(contract-call? .contract-1 add)";
    let _ = session.eval(snippet.to_owned(), false);

    let mut asts = BTreeMap::new();
    let mut paths = BTreeMap::new();
    for (i, (contract_id, contract)) in session.contracts.iter().enumerate() {
        asts.insert(contract_id.clone(), contract.ast.clone());
        paths.insert(contract_id.name.to_string(), format!("/contract-{i}.clar"));
    }

    let cov = session.collect_lcov_content(&asts, &paths);

    assert_eq!(
        [
            "TN:",
            "SF:/contract-0.clar",
            "FN:1,add",
            "FNF:1",
            "FNH:0",
            "BRF:0",
            "BRH:0",
            "end_of_record",
            "SF:/contract-1.clar",
            "FN:1,add",
            "FNF:1",
            "FNH:0",
            "BRF:0",
            "BRH:0",
            "end_of_record",
            "TN:test-1",
            "SF:/contract-0.clar",
            "FN:1,add",
            "FNDA:2,add",
            "FNF:1",
            "FNH:1",
            "DA:1,2",
            "BRF:0",
            "BRH:0",
            "end_of_record",
            "SF:/contract-1.clar",
            "FN:1,add",
            "FNF:1",
            "FNH:0",
            "BRF:0",
            "BRH:0",
            "end_of_record",
            "TN:test-2",
            "SF:/contract-0.clar",
            "FN:1,add",
            "FNDA:1,add",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "BRF:0",
            "BRH:0",
            "end_of_record",
            "SF:/contract-1.clar",
            "FN:1,add",
            "FNDA:1,add",
            "FNF:1",
            "FNH:1",
            "DA:1,1",
            "BRF:0",
            "BRH:0",
            "end_of_record",
            ""
        ]
        .join("\n"),
        cov
    );
}

// names and types are never evaluated, so they are counted with their call
#[test]
fn syntax_lines_count_with_their_call() {
    let mut session = Session::new(SessionSettings::default());
    session.enable_coverage_hook();
    session.update_epoch(StacksEpochId::Epoch40);
    session.set_test_name("test_scenario".to_string());

    let callee = "(define-public (callee (a uint)) (ok a))";
    let contract = indoc! {"
        (define-data-var counter uint u0)
        (define-public (call)
          (contract-call?
            .contract-0
            callee
            u1
          )
        )
        (define-read-only (decode (b (buff 8)))
          (from-consensus-buff? {
            max-fee: uint
          } b)
        )
        (define-read-only (bindings)
          (let (
            (x
              u1)
          )
            (get
              a
              {
                a:
                  x
              })
          )
        )
        (define-read-only (data)
          (var-get
            counter)
        )
        (define-read-only (bounded (l (list 10 uint)))
          (as-max-len?
            l
            u5)
        )
        (define-public (owned)
          (restrict-assets? tx-sender (
            (with-stx
              u1)
          )
            u1)
        )
        (define-public (unsafe)
          (as-contract? (
            (with-all-assets-unsafe)
          )
            u1)
        )
    "};
    session.eval(callee.into(), false).unwrap();
    session.eval(contract.into(), false).unwrap();
    for args in [
        "call",
        "decode 0x00",
        "bindings",
        "data",
        "bounded (list u1)",
        "owned",
        "unsafe",
    ] {
        let snippet = format!("(contract-call? .contract-1 {args})");
        session.eval(snippet, false).unwrap();
    }

    let (contract_id, contract) = session.contracts.pop_last().unwrap();
    let asts = BTreeMap::from([(contract_id.clone(), contract.ast)]);
    let paths = BTreeMap::from([(contract_id.name.to_string(), "/contract-0.clar".into())]);
    let cov = session.collect_lcov_content(&asts, &paths);

    let expect = get_expected_report(
        [
            "FN:2,call",
            "FN:9,decode",
            "FN:14,bindings",
            "FN:27,data",
            "FN:31,bounded",
            "FN:36,owned",
            "FN:43,unsafe",
            "FNDA:1,bindings",
            "FNDA:1,bounded",
            "FNDA:1,call",
            "FNDA:1,data",
            "FNDA:1,decode",
            "FNDA:1,owned",
            "FNDA:1,unsafe",
            "FNF:7",
            "FNH:7",
            "DA:2,1",
            "DA:3,1",
            "DA:4,1",
            "DA:5,1",
            "DA:6,1",
            "DA:9,1",
            "DA:10,1",
            "DA:11,1",
            "DA:12,1",
            "DA:14,1",
            "DA:15,1",
            "DA:16,1",
            "DA:17,1",
            "DA:19,1",
            "DA:20,1",
            "DA:22,1",
            "DA:23,1",
            "DA:27,1",
            "DA:28,1",
            "DA:29,1",
            "DA:31,1",
            "DA:32,1",
            "DA:33,1",
            "DA:34,1",
            "DA:36,1",
            "DA:37,1",
            "DA:38,1",
            "DA:39,1",
            "DA:41,1",
            "DA:43,1",
            "DA:44,1",
            "DA:45,1",
            "DA:47,1",
            "BRF:0",
            "BRH:0",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

// a name's line only runs when its value does, so an early exit leaves it unhit
#[test]
fn syntax_lines_do_not_mask_skipped_values() {
    let contract = indoc! {"
        (define-public (bindings (x (optional uint)))
          (let (
            (a (unwrap! x (err u1)))
            (b a)
          )
            (ok b)
          )
        )
        (define-public (keys (x (optional uint)))
          (ok {
            a: (unwrap! x (err u1)),
            b: u1
          })
        )
    "};
    let snippets = ["bindings", "keys"]
        .map(|f| format!("(contract-call? .contract-0 {f} none)"))
        .to_vec();
    let cov = get_coverage_report(contract, snippets);

    let expect = get_expected_report(
        [
            "FN:1,bindings",
            "FN:9,keys",
            "FNDA:1,bindings",
            "FNDA:1,keys",
            "FNF:2",
            "FNH:2",
            "DA:1,1",
            "DA:2,1",
            "DA:3,1",
            "DA:4,0",
            "DA:6,0",
            "DA:9,1",
            "DA:10,1",
            "DA:11,1",
            "DA:12,0",
            "BRF:0",
            "BRH:0",
        ]
        .join("\n"),
    );
    assert_eq!(cov, expect);
}

#[test]
fn syntax_lines_follow_argument_evaluation() {
    let bounded = indoc! {"
        (define-read-only (run (x (optional (list 10 uint))))
          (as-max-len?
            (unwrap! x none)
            u5))
    "};
    let owner = indoc! {"
        (define-public (run (x (optional principal)))
          (restrict-assets?
            (unwrap! x (err u7))
            ((with-pox)
             (with-stx
               u0))
            u1))
    "};
    let nested = indoc! {"
        (define-read-only (run (x (optional (list 10 uint))))
          (as-max-len?
            (unwrap! (as-max-len? (unwrap! x none)
              u5) none)
            u3))
    "};
    let unsafe_body = indoc! {"
        (define-public (run (x (optional uint)))
          (as-contract? (
            (with-all-assets-unsafe))
            (unwrap! x (err u8))))
    "};
    let allowances = |call| {
        format!(
            indoc! {"
                (define-public (run (x (optional uint)) (y (optional uint)))
                  ({call} (
                    (with-stx
                      (unwrap! x (err u7)))
                    (with-pox)
                    (with-staking
                      u0))
                    (unwrap! y (err u8))))
            "},
            call = call
        )
    };
    let restricted = allowances("restrict-assets? tx-sender");
    let owned = allowances("as-contract?");

    for (source, inputs, expected_lines) in [
        (bounded, vec!["none"], vec![(4, 0)]),
        (
            bounded,
            vec!["none", "(some (list u1))", "(some (list u1))"],
            vec![(4, 2)],
        ),
        (owner, vec!["none"], vec![(4, 0), (5, 0), (6, 0)]),
        (
            owner,
            vec!["(some tx-sender)"],
            vec![(4, 1), (5, 1), (6, 1)],
        ),
        (nested, vec!["none"], vec![(4, 0), (5, 0)]),
        (
            nested,
            vec![
                "none",
                "(some (list u1 u2 u3 u4 u5 u6))",
                "(some (list u1))",
            ],
            vec![(4, 2), (5, 1)],
        ),
        (unsafe_body, vec!["none"], vec![(3, 1)]),
        (
            &restricted,
            vec!["none none"],
            vec![(3, 1), (5, 0), (6, 0), (7, 0)],
        ),
        (
            &owned,
            vec!["none none"],
            vec![(3, 1), (5, 0), (6, 0), (7, 0)],
        ),
        (
            &restricted,
            vec!["none none", "(some u0) none", "(some u0) (some u1)"],
            vec![(3, 3), (5, 2), (6, 2), (7, 2), (8, 2)],
        ),
        (
            &owned,
            vec!["none none", "(some u0) none", "(some u0) (some u1)"],
            vec![(3, 3), (5, 2), (6, 2), (7, 2), (8, 2)],
        ),
    ] {
        let mut session = Session::new(SessionSettings::default());
        session.update_epoch(clarinet_defaults::DEFAULT_EPOCH);
        session.enable_coverage_hook();
        session.set_test_name("syntax-order".into());
        session.eval(source.into(), false).unwrap();
        for input in inputs {
            session
                .eval(format!("(contract-call? .contract-0 run {input})"), false)
                .unwrap();
        }
        let (contract_id, contract) = session.contracts.pop_first().unwrap();
        let asts = BTreeMap::from([(contract_id.clone(), contract.ast)]);
        let paths = BTreeMap::from([(contract_id.name.to_string(), "/contract-0.clar".into())]);
        let coverage = session.collect_lcov_content(&asts, &paths);
        for (line, hits) in expected_lines {
            let prefix = format!("DA:{line},");
            let actual = coverage.lines().find(|row| row.starts_with(&prefix));
            let expected = format!("{prefix}{hits}");
            assert_eq!(actual, Some(expected.as_str()), "{source}\n{coverage}");
        }
    }
}
