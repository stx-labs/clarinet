use std::fs;
use std::path::Path;
use std::process::{Command, Output};

use clarinet_deployments::load_deployment;
use clarinet_deployments::types::TransactionSpecification;
use clarinet_files::tooling::VERSION_CHECK_OPT_OUT_ENV;
use clarinet_files::{ProjectManifest, ProjectManifestFile, StacksNetwork};
use clarinet_lib::deployments::generate_devnet_deployment;
use clarinet_lib::frontend::cli::load_manifest_or_exit;
use indoc::{formatdoc, indoc};

const ENV_SIMNET_CONTRACT_SOURCE: &str = indoc! {r#"
    (define-public (double (n uint))
      (ok (* n u2))
    )

    ;; #[env(simnet)]
    (define-private (test-double)
      (ok (asserts! (is-eq (ok u8) (double u4)) (err "fail")))
    )
"#};

/// Create a new project with a contract containing `#[env(simnet)]` code.
/// Returns `(temp_dir, project_path)`.
#[track_caller]
fn create_project_with_env_simnet(project_name: &str) -> (tempfile::TempDir, std::path::PathBuf) {
    let temp_dir = create_new_project(project_name);
    let project_path = temp_dir.path().join(project_name);

    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["contract", "new", "my-contract"])
        .current_dir(&project_path)
        .output()
        .unwrap();
    assert!(output.status.success(), "clarinet contract new failed");

    let contract_path = project_path.join("contracts").join("my-contract.clar");
    fs::write(&contract_path, ENV_SIMNET_CONTRACT_SOURCE).unwrap();

    (temp_dir, project_path)
}

#[track_caller]
fn parse_manifest(project_dir: &Path) -> ProjectManifest {
    let manifest_path = project_dir.join("Clarinet.toml");
    let manifest_str = fs::read_to_string(&manifest_path).expect("Failed to read Clarinet.toml");
    let manifest_file: ProjectManifestFile = toml::from_str(&manifest_str).unwrap();
    ProjectManifest::from_project_manifest_file(manifest_file, &manifest_path, false).unwrap()
}

#[track_caller]
fn create_new_project(project_name: &str) -> tempfile::TempDir {
    let temp_dir = tempfile::tempdir().expect("Failed to create temp dir");
    let status = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["new", project_name])
        .current_dir(&temp_dir)
        .status();
    assert!(status.unwrap().success());
    temp_dir
}

#[test]
fn deployment_warnings_are_once_per_contract_across_check_environments() {
    let (_temp, project) = create_project_with_env_simnet("deployment_warnings");
    let manifest_path = project.join("Clarinet.toml");
    let mut manifest = fs::read_to_string(&manifest_path).unwrap();
    manifest.push_str(indoc! {r#"

        [contracts.historical]
        path = "contracts/historical.clar"
        epoch = "2.1"

        [contracts.latest]
        path = "contracts/latest.clar"
        epoch = "4.1"
        clarity_version = 7
    "#});
    fs::write(manifest_path, manifest).unwrap();
    for name in ["historical", "latest"] {
        fs::write(
            project.join(format!("contracts/{name}.clar")),
            "(define-read-only (get-value) u1)",
        )
        .unwrap();
    }

    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["check", "--use-computed-deployment-plan"])
        .current_dir(&project)
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "{stdout}\n{stderr}");
    assert!(stdout.contains("Checking contracts with #[env(simnet)]"));
    assert!(stdout.contains("Checking contracts without #[env(simnet)]"));
    assert_eq!(
        stderr
            .matches("new deployments require the latest Clarity version")
            .count(),
        1,
        "{stderr}"
    );
    assert_eq!(
        stderr.matches("Contract `historical`").count(),
        1,
        "{stderr}"
    );
    for name in ["latest", "my-contract"] {
        assert!(!stderr.contains(&format!("Contract `{name}`")), "{stderr}");
    }
    assert!(
        !stdout.contains("new deployments require the latest Clarity version"),
        "{stdout}"
    );

    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args([
            "check",
            "--output",
            "json",
            "--use-computed-deployment-plan",
        ])
        .current_dir(&project)
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "{stdout}\n{stderr}");
    let reports: Vec<serde_json::Value> = serde_json::Deserializer::from_str(&stdout)
        .into_iter()
        .map(Result::unwrap)
        .collect();
    assert_eq!(reports.len(), 2, "{stdout}");
    let warnings = reports
        .iter()
        .flat_map(|report| report["diagnostics"].as_object().unwrap().values())
        .flat_map(|diagnostics| diagnostics.as_array().unwrap())
        .filter(|diagnostic| {
            diagnostic["message"]
                .as_str()
                .unwrap()
                .contains("new deployments require the latest Clarity version")
        })
        .count();
    assert_eq!(warnings, 1, "{stdout}");
    assert!(
        !stderr.contains("new deployments require the latest Clarity version"),
        "{stderr}"
    );
}

#[test]
fn test_new_project() {
    let project_name = "test_project";
    let temp_dir = tempfile::tempdir().expect("Failed to create temp dir");
    let cmd = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["new", project_name])
        .current_dir(&temp_dir)
        .output()
        .expect("Failed to execute clarinet new");
    assert!(cmd.status.success());

    let expected_lines = [
        "Created directory test_project",
        "Created directory contracts",
        "Created directory settings",
        "Created directory tests",
        "Created file Clarinet.toml",
        "Created file settings/Mainnet.toml",
        "Created file settings/Testnet.toml",
        "Created file settings/Devnet.toml",
        "Created directory .vscode",
        "Created file .vscode/settings.json",
        "Created file .vscode/tasks.json",
        "Created file .gitignore",
        "Created file .gitattributes",
        "Created file package.json",
        "Created file tsconfig.json",
        "Created file vitest.config.ts",
    ];
    let stdout = String::from_utf8_lossy(&cmd.stdout);
    let stdout_lines: Vec<_> = stdout.lines().map(str::trim).collect();
    let actual = &stdout_lines[..expected_lines.len()];
    assert_eq!(actual, expected_lines);

    let project_path = temp_dir.path().join(project_name);
    assert!(project_path.is_dir(), "Project directory missing");
    let clarinet_toml = project_path.join("Clarinet.toml");
    assert!(clarinet_toml.is_file(), "Clarinet.toml missing");

    let manifest_str = fs::read_to_string(&clarinet_toml).expect("Failed to read Clarinet.toml");
    let expected = formatdoc! {"
        [project]
        name = \"{}\"", project_name};
    let actual = manifest_str.lines().take(2).collect::<Vec<_>>().join("\n");
    assert_eq!(actual, expected, "Clarinet.toml header mismatch");

    let expected_files = [
        "Clarinet.toml",
        "settings/Mainnet.toml",
        "settings/Testnet.toml",
        "settings/Devnet.toml",
        ".vscode/settings.json",
        ".vscode/tasks.json",
        ".gitignore",
        ".gitattributes",
        "package.json",
        "tsconfig.json",
        "vitest.config.ts",
    ];
    for file in expected_files.iter() {
        let file_path = project_path.join(file);
        assert!(file_path.is_file(), "'{file}' is missing");
        let metadata = fs::metadata(&file_path).expect("Failed to get file metadata");
        assert!(metadata.len() > 0, "'{file}' is empty");
    }
}

#[test]
fn test_contract_new() {
    let project_name = "test_contract_new";
    let temp_dir = create_new_project(project_name);
    let project_path = temp_dir.path().join(project_name);
    let contract_name = "test_contract";
    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["contract", "new", contract_name])
        .current_dir(&project_path)
        .output()
        .unwrap();
    assert!(output.status.success(), "clarinet contract new failed");

    let expected_lines = [
        format!("Created file contracts/{contract_name}.clar"),
        format!("Created file tests/{contract_name}.test.ts"),
        format!("Updated Clarinet.toml with contract {contract_name}"),
    ];
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stdout_lines: Vec<_> = stdout.lines().map(str::trim).collect();
    let actual = &stdout_lines[..expected_lines.len()];
    assert_eq!(actual, expected_lines);

    let contract_path = project_path
        .join("contracts")
        .join(format!("{contract_name}.clar"));
    assert!(contract_path.is_file(), "Contract file missing");

    let contract_str = fs::read_to_string(&contract_path).expect("Failed to read contract file");
    let expected = format!(";; title: {contract_name}");
    assert_eq!(contract_str.lines().next().unwrap_or(""), expected);

    let expected_files = [
        "contracts/test_contract.clar",
        "tests/test_contract.test.ts",
    ];
    for file in expected_files.iter() {
        let file_path = project_path.join(file);
        assert!(file_path.is_file(), "'{file}' is missing");
        let metadata = fs::metadata(&file_path).expect("Failed to get file metadata");
        assert!(metadata.len() > 0, "'{file}' is empty");
    }
}

#[test]
fn test_contract_names_must_be_deployable() {
    let project_name = "test_contract_names";
    let temp_dir = create_new_project(project_name);
    let project_path = temp_dir.path().join(project_name);
    let clarinet = |args: &[&str]| {
        Command::new(env!("CARGO_BIN_EXE_clarinet"))
            .args(args)
            .current_dir(&project_path)
            .output()
            .unwrap()
    };
    let too_long = "a".repeat(41);

    let output = clarinet(&["contract", "new", &too_long]);
    assert!(!output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("is 41 bytes long, the limit is 40"),
        "{stderr}"
    );
    assert!(!project_path
        .join(format!("contracts/{too_long}.clar"))
        .exists());
    assert!(clarinet(&["contract", "new", &"a".repeat(40)])
        .status
        .success());
    assert!(clarinet(&["check"]).status.success());

    // A name added by hand is caught when the manifest loads.
    fs::write(project_path.join(format!("contracts/{too_long}.clar")), "").unwrap();
    append_to_manifest(
        &project_path,
        &format!("[contracts.{too_long}]\npath = \"contracts/{too_long}.clar\"\n"),
    );
    let output = clarinet(&["check"]);
    assert!(!output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("is 41 bytes long"), "{stderr}");

    // `contract rm` still works, so the project can be repaired.
    assert!(clarinet(&["contract", "rm", &too_long, "--force"])
        .status
        .success());
    assert!(clarinet(&["check"]).status.success());

    // A manifest that doesn't parse stops it before any file is deleted.
    let kept = "a".repeat(40);
    append_to_manifest(&project_path, "[contracts\n");
    let output = clarinet(&["contract", "rm", &kept, "--force"]);
    assert!(!output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("Failed to parse manifest file"), "{stderr}");
    assert!(project_path.join(format!("contracts/{kept}.clar")).exists());
}

#[test]
fn test_requirement_add() {
    let project_name = "test_requirement_add";
    let temp_dir = create_new_project(project_name);
    let project_path = temp_dir.path().join(project_name);
    let requirement_name = "SP3FBR2AGK5H9QBDH3EEN6DF8EK8JY7RX8QJ5SVTE.sip-010-trait-ft-standard";
    let status = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["requirement", "add", requirement_name])
        .current_dir(&project_path)
        .status();
    assert!(status.unwrap().success());

    let manifest = parse_manifest(&project_path);
    let found = manifest
        .project
        .requirements
        .iter()
        .flatten()
        .any(|c| c.contract_id == requirement_name);
    assert!(found, "Requirement not found in manifest");
}

#[test]
fn test_formatter_check() {
    let project_name = "test_formatter_check";
    let temp_dir = create_new_project(project_name);
    let project_path = temp_dir.path().join(project_name);

    // Create a contract with unformatted code
    let contract_name = "test_contract";
    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["contract", "new", contract_name])
        .current_dir(&project_path)
        .output()
        .unwrap();
    assert!(output.status.success(), "clarinet contract new failed");

    let contract_path = project_path
        .join("contracts")
        .join(format!("{contract_name}.clar"));

    // Write unformatted code to the contract file
    let unformatted_code = indoc::indoc! {"
        ;; title: test_contract
        ;; description: A test contract for formatter check

        (define-public (test-function (amount uint))
        (ok amount))

        (define-private (another-function)
        (begin
        (ok true)
        (ok false)))
    "};
    fs::write(&contract_path, unformatted_code).expect("Failed to write unformatted code");

    // Test that --check flag detects unformatted files
    let check_output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["format", "--check"])
        .current_dir(&project_path)
        .output()
        .unwrap();

    // Should fail because files need formatting
    assert!(
        !check_output.status.success(),
        "Check should fail for unformatted files"
    );

    let stderr = String::from_utf8_lossy(&check_output.stderr);
    assert!(stderr.contains("✗"), "Should show error symbol");
    assert!(
        stderr.contains("file needs formatting"),
        "Should indicate file needs formatting"
    );
    assert!(
        stderr.contains("test_contract.clar"),
        "Should list the unformatted file"
    );

    // Format the file in-place
    let format_output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["format", "--in-place"])
        .current_dir(&project_path)
        .output()
        .unwrap();
    assert!(
        format_output.status.success(),
        "Format in-place should succeed"
    );

    // Test that --check flag now passes
    let check_output_after = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["format", "--check"])
        .current_dir(&project_path)
        .output()
        .unwrap();

    // Should succeed because files are now formatted
    assert!(
        check_output_after.status.success(),
        "Check should pass for formatted files"
    );

    let stdout = String::from_utf8_lossy(&check_output_after.stdout);
    assert!(stdout.contains("✔"), "Should show success symbol");
    assert!(
        stdout.contains("All files are properly formatted"),
        "Should indicate all files are formatted"
    );

    // Test --check with a specific file
    let check_specific_output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args([
            "format",
            "--check",
            "--file",
            "contracts/test_contract.clar",
        ])
        .current_dir(&project_path)
        .output()
        .unwrap();

    assert!(
        check_specific_output.status.success(),
        "Check specific file should pass"
    );

    let stdout_specific = String::from_utf8_lossy(&check_specific_output.stdout);
    assert!(
        stdout_specific.contains("✔"),
        "Should show success symbol for specific file"
    );
    assert!(
        stdout_specific.contains("All files are properly formatted"),
        "Should indicate file is formatted"
    );

    // Test --check with non-existent file
    let check_nonexistent_output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["format", "--check", "--file", "contracts/nonexistent.clar"])
        .current_dir(&project_path)
        .output()
        .unwrap();

    // Should fail because file doesn't exist
    assert!(
        !check_nonexistent_output.status.success(),
        "Check should fail for non-existent file"
    );
}

#[test]
fn test_formatter_reports_stdin_read_error() {
    let project_name = "test_formatter_stdin";
    let temp_dir = create_new_project(project_name);
    let input = temp_dir.path().join("input.clar");
    fs::write(&input, b"(ok u1)\n\xff").unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["format", "--stdin"])
        .current_dir(temp_dir.path().join(project_name))
        .stdin(fs::File::open(input).unwrap())
        .output()
        .unwrap();
    assert_eq!(output.status.code(), Some(1));
    assert!(output.stdout.is_empty());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("unable to read stdin: "), "{stderr}");
}

#[test]
fn test_formatter_requires_mode_flag() {
    let project_name = "test_formatter_mode_flag";
    let temp_dir = create_new_project(project_name);
    let project_path = temp_dir.path().join(project_name);
    let status = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["contract", "new", "broken"])
        .current_dir(&project_path)
        .status()
        .unwrap();
    assert!(status.success());
    fs::write(project_path.join("contracts/broken.clar"), "(ok").unwrap();

    // The missing flag is reported even when no contract parses
    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .arg("format")
        .current_dir(&project_path)
        .output()
        .unwrap();
    assert_eq!(output.status.code(), Some(1));
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("required flags: in-place, dry-run, or check"),
        "{stderr}"
    );
    assert!(!stderr.contains("could not be read or parsed"), "{stderr}");
}

#[test]
fn test_formatter_continues_after_failed_files() {
    let project_name = "test_formatter_continues";
    let temp_dir = create_new_project(project_name);
    let project_path = temp_dir.path().join(project_name);
    let contracts = project_path.join("contracts");

    // Contracts are formatted in name order, so both failures come first
    for name in ["broken", "deleted", "unformatted"] {
        let status = Command::new(env!("CARGO_BIN_EXE_clarinet"))
            .args(["contract", "new", name])
            .current_dir(&project_path)
            .status()
            .unwrap();
        assert!(status.success(), "clarinet contract new {name} failed");
    }
    let broken_code = indoc! {"
        (define-public (f)
          (ok u1)
    "};
    fs::write(contracts.join("broken.clar"), broken_code).unwrap();
    fs::remove_file(contracts.join("deleted.clar")).unwrap();
    let unformatted_code = indoc! {"
        (define-public (g)
        (ok   u2))
    "};
    fs::write(contracts.join("unformatted.clar"), unformatted_code).unwrap();

    let run_format = |args: &[&str]| {
        Command::new(env!("CARGO_BIN_EXE_clarinet"))
            .arg("format")
            .args(args)
            .current_dir(&project_path)
            .output()
            .unwrap()
    };

    let output = run_format(&["--check"]);
    assert_eq!(output.status.code(), Some(1));
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("expected closing ')'"), "{stderr}");
    assert!(stderr.contains("broken.clar:2:11"), "{stderr}");
    assert!(stderr.contains("unable to read file: '"), "{stderr}");
    assert!(stderr.contains("deleted.clar': "), "{stderr}");
    assert!(
        stderr.contains("2 files could not be read or parsed"),
        "{stderr}"
    );
    assert!(stderr.contains("1 file needs formatting"), "{stderr}");
    assert!(stderr.contains("unformatted.clar"), "{stderr}");

    let output = run_format(&["--in-place"]);
    assert_eq!(output.status.code(), Some(1));
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("2 files could not be read or parsed"),
        "{stderr}"
    );
    assert_eq!(
        fs::read_to_string(contracts.join("broken.clar")).unwrap(),
        broken_code
    );

    assert_eq!(
        fs::read_to_string(contracts.join("unformatted.clar")).unwrap(),
        indoc! {"
            (define-public (g)
              (ok u2)
            )
        "}
    );
}

/// Run `clarinet check` with JSON output in the given directory and return the parsed JSON.
#[track_caller]
fn run_clarinet_check_json(args: &[&str], working_dir: &Path) -> serde_json::Value {
    let mut full_args = vec!["check"];
    full_args.extend_from_slice(args);
    full_args.extend_from_slice(&["--output", "json"]);

    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(&full_args)
        .current_dir(working_dir)
        .output()
        .expect("Failed to execute clarinet check");

    let stdout = String::from_utf8_lossy(&output.stdout);
    serde_json::from_str(&stdout).expect("clarinet check should produce valid JSON")
}

/// Extract all diagnostic messages from `clarinet check --output json` output.
#[track_caller]
fn collect_check_diagnostic_messages(json: &serde_json::Value) -> Vec<String> {
    json["diagnostics"]
        .as_object()
        .expect("diagnostics should be an object")
        .values()
        .filter_map(|v| v.as_array())
        .flatten()
        .filter_map(|d| d["message"].as_str())
        .map(String::from)
        .collect()
}

/// `clarinet check <file>` with no Clarinet.toml should emit lint warnings by default.
#[test]
fn test_check_single_file_default_lints() {
    let temp_dir = tempfile::tempdir().expect("Failed to create temp dir");

    let contract_path = temp_dir.path().join("unused.clar");
    fs::write(&contract_path, "(define-constant MY_UNUSED_CONST u42)\n")
        .expect("Failed to write contract");

    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["check", contract_path.to_str().unwrap(), "--output", "json"])
        .current_dir(temp_dir.path())
        .output()
        .unwrap();
    assert!(output.status.success());
    let json = serde_json::from_slice(&output.stdout).unwrap();
    let lints = collect_lint_names(&json);
    assert!(
        lints.contains(&(Some("unused_const"), "Warning")),
        "expected the default unused-constant lint, got: {lints:?}"
    );
}

/// `clarinet check` in a project with no `[linter]` section should emit lint warnings.
#[test]
fn test_check_project_default_lints() {
    let project_name = "test_default_lints";
    let temp_dir = create_new_project(project_name);
    let project_path = temp_dir.path().join(project_name);

    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["contract", "new", "my-contract"])
        .current_dir(&project_path)
        .output()
        .unwrap();
    assert!(output.status.success(), "clarinet contract new failed");

    let contract_path = project_path.join("contracts").join("my-contract.clar");
    fs::write(&contract_path, "(define-constant MY_UNUSED_CONST u42)\n")
        .expect("Failed to write contract");

    let json = run_clarinet_check_json(&[], &project_path);
    let messages = collect_check_diagnostic_messages(&json);

    assert!(
        messages.iter().any(|m| m.contains("never used")),
        "expected an unused constant lint warning from default lints, got: {messages:?}"
    );
}

/// `clarinet check` should emit lint warnings for project contracts but not for requirements,
/// even when a requirement has the same contract name as a project contract.
#[test]
fn test_check_skips_requirement_lint_warnings() {
    let project_name = "test_skip_req_warnings";
    let temp_dir = create_new_project(project_name);
    let project_path = temp_dir.path().join(project_name);

    // Create a project contract
    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["contract", "new", "my-contract"])
        .current_dir(&project_path)
        .output()
        .unwrap();
    assert!(output.status.success(), "clarinet contract new failed");

    // Write lint-triggering code (unused constant) to the project contract
    let project_contract = project_path.join("contracts").join("my-contract.clar");
    fs::write(
        &project_contract,
        "(define-constant PROJECT_UNUSED_CONST u42)\n",
    )
    .unwrap();

    // Create requirement contract files in the cache directory.
    // Requirement A: a uniquely-named requirement.
    // Requirement B: a requirement with the SAME contract name as the project contract
    //   but deployed from a different address. This tests that we don't confuse
    //   two contracts that share a name but differ in sender and path.
    let cache_req_dir = project_path.join(".cache").join("requirements");
    fs::create_dir_all(&cache_req_dir).unwrap();

    fs::write(
        cache_req_dir.join("other-req.clar"),
        "(define-constant REQ_A_UNUSED u99)\n",
    )
    .unwrap();

    fs::write(
        cache_req_dir.join("my-contract.clar"),
        "(define-constant REQ_B_UNUSED u100)\n",
    )
    .unwrap();

    // Write a deployment plan that includes all three contracts.
    // Requirements are listed as emulated-contract-publish entries with a different
    // emulated-sender and paths under .cache/requirements/.
    // Using --use-on-disk-deployment-plan forces clarinet to use this file directly,
    // which (unlike computed deployments) includes ALL contracts in the diagnostics output.
    let deployment_yaml = indoc! {r#"
        ---
        id: 0
        name: "Test deployment with requirements"
        network: simnet
        genesis:
          wallets:
            - name: deployer
              address: ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
              balance: "100000000000000"
              sbtc-balance: "0"
          contracts:
            - genesis
            - lockup
            - bns
            - cost-voting
            - costs
            - pox
            - costs-2
            - pox-2
            - costs-3
            - pox-3
            - pox-4
            - signers
            - signers-voting
            - costs-4
        plan:
          batches:
            - id: 0
              transactions:
                - transaction-type: emulated-contract-publish
                  contract-name: other-req
                  emulated-sender: SP3FBR2AGK5H9QBDH3EEN6DF8EK8JY7RX8QJ5SVTE
                  path: .cache/requirements/other-req.clar
                  clarity-version: 1
                - transaction-type: emulated-contract-publish
                  contract-name: my-contract
                  emulated-sender: SP3FBR2AGK5H9QBDH3EEN6DF8EK8JY7RX8QJ5SVTE
                  path: .cache/requirements/my-contract.clar
                  clarity-version: 1
                - transaction-type: emulated-contract-publish
                  contract-name: my-contract
                  emulated-sender: ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
                  path: contracts/my-contract.clar
                  clarity-version: 1
              epoch: "2.0"
    "#};
    let deployment_dir = project_path.join("deployments");
    fs::create_dir_all(&deployment_dir).unwrap();
    fs::write(
        deployment_dir.join("default.simnet-plan.yaml"),
        deployment_yaml,
    )
    .unwrap();

    // Run clarinet check with JSON output and the on-disk deployment plan
    let json = run_clarinet_check_json(&["--use-on-disk-deployment-plan"], &project_path);

    let diagnostics = json["diagnostics"]
        .as_object()
        .expect("diagnostics should be an object");

    // Project contract should have lint warnings
    let has_project_warning = diagnostics
        .iter()
        .filter(|(path, _)| path.ends_with("contracts/my-contract.clar"))
        .flat_map(|(_, diags)| diags.as_array().unwrap())
        .any(|d| {
            d["message"]
                .as_str()
                .is_some_and(|m| m.contains("never used"))
        });
    assert!(
        has_project_warning,
        "expected an unused constant lint warning for the project contract, got diagnostics: {diagnostics:?}"
    );

    // Requirement contracts should NOT have any diagnostics.
    // Since requirements have skip_analysis=true, REPL analysis (lints) is skipped.
    // They only get standard Clarity analysis (which produces no warnings for unused
    // constants), so they should not appear in the JSON output at all (entries with
    // empty diagnostics are filtered out).
    for (path, diags) in diagnostics {
        if path.contains("requirements") {
            let diag_list = diags.as_array().unwrap();
            assert!(
                diag_list.is_empty(),
                "expected no diagnostics for requirement at {path}, got: {diag_list:?}"
            );
        }
    }
}

/// `clarinet check` (project-wide, standard output) should display lint warnings
/// from `DiagnosticsDigest`, not just in JSON mode.
#[test]
fn test_check_project_standard_output_shows_lint_warnings() {
    let project_name = "test_std_lint_output";
    let temp_dir = create_new_project(project_name);
    let project_path = temp_dir.path().join(project_name);

    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["contract", "new", "my-contract"])
        .current_dir(&project_path)
        .output()
        .unwrap();
    assert!(output.status.success(), "clarinet contract new failed");

    let contract_path = project_path.join("contracts").join("my-contract.clar");
    fs::write(&contract_path, "(define-constant MY_UNUSED_CONST u42)\n")
        .expect("Failed to write contract");

    // Run clarinet check with standard output (no --output json)
    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["check"])
        .env("NO_COLOR", "1")
        .current_dir(&project_path)
        .output()
        .expect("Failed to execute clarinet check");

    let stdout = String::from_utf8_lossy(&output.stdout);

    assert!(
        stdout.contains("warning") && stdout.contains("never used"),
        "expected lint warning in standard output, got:\n{stdout}"
    );
    assert!(
        stdout.contains("warning detected"),
        "expected warning count in standard output, got:\n{stdout}"
    );
}

#[test]
fn test_check_project_standard_output_shows_notes_without_warnings() {
    let project_name = "test_std_note_output";
    let temp_dir = create_new_project(project_name);
    let project_path = temp_dir.path().join(project_name);

    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["contract", "new", "my-contract"])
        .current_dir(&project_path)
        .output()
        .unwrap();
    assert!(output.status.success(), "clarinet contract new failed");

    let contract_path = project_path.join("contracts").join("my-contract.clar");
    fs::write(&contract_path, "(define-read-only (getValue) u42)\n")
        .expect("Failed to write contract");

    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["check"])
        .env("NO_COLOR", "1")
        .current_dir(&project_path)
        .output()
        .expect("Failed to execute clarinet check");

    let stdout = String::from_utf8_lossy(&output.stdout);

    assert!(output.status.success(), "clarinet check failed:\n{stdout}");
    assert!(
        !stdout.contains("warning"),
        "expected no warnings in standard output, got:\n{stdout}"
    );
    assert!(
        stdout.contains("note") && stdout.contains("getValue"),
        "expected style note in standard output, got:\n{stdout}"
    );
}

/// Create a project with one contract that both trips a lint and is rejected by
/// `call_checker`, and return its path.
fn create_project_with_rejected_contract(
    project_name: &str,
) -> (tempfile::TempDir, std::path::PathBuf) {
    let temp_dir = create_new_project(project_name);
    let project_path = temp_dir.path().join(project_name);

    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["contract", "new", "arity"])
        .current_dir(&project_path)
        .output()
        .unwrap();
    assert!(output.status.success(), "clarinet contract new failed");

    fs::write(
        project_path.join("contracts").join("arity.clar"),
        "(define-constant MY_UNUSED u42)\n(define-private (foo (a uint)) (ok a))\n(define-public (main) (ok (foo u1 u2)))\n",
    )
    .expect("Failed to write contract");

    (temp_dir, project_path)
}

/// Append a TOML section to the project's manifest.
fn append_to_manifest(project_path: &Path, section: &str) {
    let manifest_path = project_path.join("Clarinet.toml");
    let mut content = fs::read_to_string(&manifest_path).expect("Failed to read Clarinet.toml");
    content.push('\n');
    content.push_str(section);
    fs::write(&manifest_path, content).expect("Failed to write Clarinet.toml");
}

/// Collect `(lint_name, level)` for every diagnostic in a `check --output json` run.
fn collect_lint_names(json: &serde_json::Value) -> Vec<(Option<&str>, &str)> {
    json["diagnostics"]
        .as_object()
        .expect("diagnostics should be an object")
        .values()
        .flat_map(|v| v.as_array().unwrap())
        .map(|d| {
            (
                d["lint_name"].as_str(),
                d["level"].as_str().expect("diagnostic should have a level"),
            )
        })
        .collect()
}

/// A lint that rejects the contract must keep its name in the output, and must not
/// hide the diagnostics of the lints that would have run after it.
#[test]
fn test_check_project_rejection_keeps_lint_names() {
    let (_temp_dir, project_path) = create_project_with_rejected_contract("test_reject_names");

    let json = run_clarinet_check_json(&[], &project_path);
    assert_eq!(
        json["success"],
        serde_json::json!(false),
        "the wrong-arity call must reject the contract"
    );

    let names = collect_lint_names(&json);
    assert!(
        names.contains(&(Some("call_checker"), "Error")),
        "expected a named `call_checker` error, got: {names:?}"
    );
    assert!(
        names.contains(&(Some("unused_const"), "Warning")),
        "the rejecting lint hid `unused_const`, got: {names:?}"
    );
}

/// `[linter.groups] all = false` silences the lints, but cannot turn off the
/// `correctness` lints, so the wrong-arity call is still rejected.
#[test]
fn test_check_project_all_off_keeps_rejecting_lint() {
    let (_temp_dir, project_path) = create_project_with_rejected_contract("test_all_off");
    append_to_manifest(&project_path, "[linter.groups]\nall = false\n");

    let json = run_clarinet_check_json(&[], &project_path);
    assert_eq!(
        json["success"],
        serde_json::json!(false),
        "`all = false` must not let a wrong-arity call through"
    );
    assert!(
        collect_lint_names(&json).contains(&(Some("call_checker"), "Error")),
        "expected `call_checker` to stay at error level"
    );
}

/// `clarinet check <file>` must use the project's `[linter]` section, like
/// `clarinet check` does.
#[test]
fn test_check_single_file_uses_project_linter_config() {
    let (_temp_dir, project_path) = create_project_with_rejected_contract("test_file_linter");

    let check = || {
        Command::new(env!("CARGO_BIN_EXE_clarinet"))
            .args(["check", "contracts/arity.clar"])
            .env("NO_COLOR", "1")
            .current_dir(&project_path)
            .output()
            .expect("Failed to execute clarinet check")
    };

    // Defaults: the wrong-arity call is an error.
    let output = check();
    assert!(
        !output.status.success(),
        "expected the default configuration to reject the contract, got:\n{}",
        String::from_utf8_lossy(&output.stdout)
    );

    // Explicit files use configured lint levels, even outside the project filters.
    // Correctness lints stay at error level.
    append_to_manifest(
        &project_path,
        "[linter]\ninclude = [\"other/*.clar\"]\nexclude = [\"contracts/*.clar\"]\n[linter.lints]\nunused_const = \"error\"\ncall_checker = \"warning\"\n",
    );
    let output = check();
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("error[unused_const]"),
        "expected the project's `[linter.lints]` to apply, got:\n{stdout}"
    );
    assert!(
        !output.status.success() && stdout.contains("error[call_checker]"),
        "expected `call_checker` to ignore the config, got:\n{stdout}"
    );
}

#[test]
fn test_check_single_file_rejects_invalid_explicit_manifest() {
    let temp_dir = tempfile::tempdir().unwrap();
    fs::write(temp_dir.path().join("standalone.clar"), "(ok true)\n").unwrap();
    fs::write(temp_dir.path().join("invalid.toml"), "[project\n").unwrap();

    for manifest in ["missing.toml", "invalid.toml"] {
        let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
            .args(["check", "standalone.clar", "--manifest-path", manifest])
            .env("NO_COLOR", "1")
            .current_dir(temp_dir.path())
            .output()
            .unwrap();
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(!output.status.success(), "accepted {manifest}: {stderr}");
        assert!(
            !stderr.contains("starting with default settings"),
            "silently defaulted for {manifest}: {stderr}"
        );
    }
}

/// A broken manifest found by search must not stop `clarinet check <file>`.
#[test]
fn test_check_single_file_ignores_invalid_implicit_manifest() {
    let temp_dir = tempfile::tempdir().unwrap();
    fs::write(temp_dir.path().join("Clarinet.toml"), "[project\n").unwrap();
    let sub_dir = temp_dir.path().join("sub");
    fs::create_dir(&sub_dir).unwrap();
    fs::write(sub_dir.join("standalone.clar"), "(ok true)\n").unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["check", "standalone.clar"])
        .env("NO_COLOR", "1")
        .current_dir(&sub_dir)
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "rejected the file: {stderr}");
    assert!(
        stderr.contains("using default lints"),
        "expected a warning about the manifest: {stderr}"
    );
}

#[test]
fn test_check_single_file_reports_removed_analysis_settings() {
    for explicit_manifest in [false, true] {
        let temp_dir = tempfile::tempdir().unwrap();
        let manifest_name = if explicit_manifest {
            "legacy.toml"
        } else {
            "Clarinet.toml"
        };
        let manifest_path = temp_dir.path().canonicalize().unwrap().join(manifest_name);
        fs::write(
            &manifest_path,
            "[project]\nname = \"legacy\"\n[repl.analysis.lint_groups]\nall = false\n",
        )
        .unwrap();
        let sub_dir = temp_dir.path().join("sub");
        fs::create_dir(&sub_dir).unwrap();
        fs::write(
            sub_dir.join("standalone.clar"),
            "(define-constant UNUSED u1)\n",
        )
        .unwrap();

        for format in ["standard", "json", "json-pretty"] {
            let mut command = Command::new(env!("CARGO_BIN_EXE_clarinet"));
            command.args(["check", "standalone.clar", "--output", format]);
            if explicit_manifest {
                command.arg("--manifest-path").arg(&manifest_path);
            }
            let output = command
                .env("NO_COLOR", "1")
                .current_dir(&sub_dir)
                .output()
                .unwrap();
            let stdout = String::from_utf8_lossy(&output.stdout);
            let stderr = String::from_utf8_lossy(&output.stderr);
            assert!(output.status.success(), "{stdout}\n{stderr}");
            let warning = "[repl.analysis] is no longer supported";
            if format == "standard" {
                assert_eq!(stderr.matches(warning).count(), 1, "{stderr}");
                assert!(!stdout.contains(warning), "{stdout}");
                assert!(stdout.contains("warning[unused_const]"), "{stdout}");
            } else {
                assert!(!stderr.contains(warning), "{stderr}");
                let json: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
                assert_eq!(json["success"], true);
                let manifest_diags = json["diagnostics"]
                    .as_object()
                    .unwrap()
                    .iter()
                    .find(|(path, _)| fs::canonicalize(path).is_ok_and(|p| p == manifest_path))
                    .and_then(|(_, diagnostics)| diagnostics.as_array())
                    .expect("manifest diagnostics must be keyed by the manifest path");
                assert_eq!(manifest_diags.len(), 1, "{json}");
                assert_eq!(manifest_diags[0]["level"], "Warning");
                let message = manifest_diags[0]["message"].as_str().unwrap();
                assert!(message.contains(warning), "{message}");
                assert!(message.contains("[linter.groups]"), "{message}");
                assert!(
                    collect_lint_names(&json).contains(&(Some("unused_const"), "Warning")),
                    "{json}"
                );
            }
        }
    }
}

#[test]
fn test_check_show_lints_reports_removed_analysis_settings() {
    for explicit_manifest in [false, true] {
        let temp_dir = tempfile::tempdir().unwrap();
        let manifest_name = if explicit_manifest {
            "legacy.toml"
        } else {
            "Clarinet.toml"
        };
        let manifest_path = temp_dir.path().join(manifest_name);
        fs::write(
            &manifest_path,
            "[project]\nname = \"legacy\"\n[repl.analysis.lint_groups]\nall = false\n",
        )
        .unwrap();
        let sub_dir = temp_dir.path().join("sub");
        fs::create_dir(&sub_dir).unwrap();
        let mut command = Command::new(env!("CARGO_BIN_EXE_clarinet"));
        command.args(["check", "--show-lints"]);
        if explicit_manifest {
            command.arg("--manifest-path").arg(&manifest_path);
        }
        let output = command
            .env("NO_COLOR", "1")
            .current_dir(&sub_dir)
            .output()
            .unwrap();
        let stdout = String::from_utf8_lossy(&output.stdout);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(output.status.success(), "{stdout}\n{stderr}");
        let warning = "[repl.analysis] is no longer supported";
        assert_eq!(stderr.matches(warning).count(), 1, "{stderr}");
        assert!(stderr.contains("[linter.groups]"), "{stderr}");
        assert!(!stdout.contains(warning), "{stdout}");
        assert!(stdout.contains("Lint groups:"), "{stdout}");
        let active = stdout.split("Active lint configuration:").nth(1).unwrap();
        assert!(active.contains("unused_const"), "{stdout}");
    }
}

/// Devnet deployments should strip `#[env(simnet)]` code from contract sources.
/// This tests the fix for https://github.com/hirosystems/clarinet/issues/2338.
#[test]
fn test_devnet_deployment_strips_env_simnet() {
    let (_temp_dir, project_path) = create_project_with_env_simnet("test_env_simnet_devnet");

    let manifest_path = project_path
        .join("Clarinet.toml")
        .to_string_lossy()
        .to_string();
    let manifest = load_manifest_or_exit(Some(manifest_path), false);

    let (deployment, _, found_env_simnet) =
        generate_devnet_deployment(&manifest).expect("Failed to generate devnet deployment");

    assert!(
        found_env_simnet,
        "should detect #[env(simnet)] annotations in the source"
    );

    // Devnet uses ContractPublish (real transactions), not EmulatedContractPublish.
    // Verify the simnet-only code was stripped from every contract source.
    let mut publish_txs_inspected = 0;
    for batch in &deployment.plan.batches {
        for tx in &batch.transactions {
            if let TransactionSpecification::ContractPublish(spec) = tx {
                publish_txs_inspected += 1;
                assert!(
                    spec.source.contains("double"),
                    "non-simnet code should be preserved, got:\n{}",
                    spec.source
                );
                assert!(
                    !spec.source.contains("test-double"),
                    "#[env(simnet)] code should be stripped from devnet ContractPublish source, got:\n{}",
                    spec.source
                );
            }
        }
    }
    assert!(
        publish_txs_inspected > 0,
        "expected at least one ContractPublish transaction in the devnet plan"
    );

    // Also check the contracts map used for analysis.
    assert!(
        !deployment.contracts.is_empty(),
        "expected at least one contract in the deployment"
    );
    for (source, _) in deployment.contracts.values() {
        assert!(
            !source.contains("test-double"),
            "#[env(simnet)] code should be stripped from devnet contracts map, got:\n{source}"
        );
    }
}

/// `clarinet deployments generate --devnet` produces a YAML plan; loading that
/// plan back via `load_deployment` must strip `#[env(simnet)]` from the source
/// that ends up in `ContractPublish` transactions. `ContractPublishSpecificationFile`
/// has no `source` field — the YAML only stores `path` — so source is re-read
/// from disk on every load. Stripping has to happen at load time, otherwise
/// `clarinet deployments apply --use-on-disk-deployment-plan` ships simnet code
/// on-chain (see https://github.com/hirosystems/clarinet/issues/2343).
#[test]
fn test_deployments_generate_devnet_strips_env_simnet() {
    let (_temp_dir, project_path) =
        create_project_with_env_simnet("test_deploy_gen_devnet_env_simnet");

    let output = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["deployments", "generate", "--devnet"])
        .current_dir(&project_path)
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "clarinet deployments generate --devnet failed: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    let yaml_path = project_path
        .join("deployments")
        .join("default.devnet-plan.yaml");
    let deployment = load_deployment(&project_path, &yaml_path)
        .expect("failed to load generated devnet deployment");

    let full_source =
        fs::read_to_string(project_path.join("contracts").join("my-contract.clar")).unwrap();
    let default_fee_rate: u64 = 10;
    let full_cost = default_fee_rate * full_source.len() as u64;

    let mut publish_txs_inspected = 0;
    for batch in &deployment.plan.batches {
        for tx in &batch.transactions {
            if let TransactionSpecification::ContractPublish(spec) = tx {
                publish_txs_inspected += 1;
                assert!(
                    spec.source.contains("double"),
                    "non-simnet code should be preserved after load, got:\n{}",
                    spec.source
                );
                assert!(
                    !spec.source.contains("test-double"),
                    "#[env(simnet)] code should be stripped from ContractPublish source after load_deployment, got:\n{}",
                    spec.source
                );
                assert!(
                    spec.cost < full_cost,
                    "cost should reflect stripped source (expected < {full_cost}, got {})",
                    spec.cost
                );
            }
        }
    }
    assert!(
        publish_txs_inspected > 0,
        "expected at least one ContractPublish transaction in the loaded plan"
    );

    assert!(
        !deployment.contracts.is_empty(),
        "expected at least one contract in the loaded deployment"
    );
    for (source, _) in deployment.contracts.values() {
        assert!(
            !source.contains("test-double"),
            "#[env(simnet)] code should be stripped from contracts map after load, got:\n{source}"
        );
    }
}

/// `deployment_environment()` should return `OnChain` for all non-simnet networks.
/// This ensures `#[env(simnet)]` code is stripped for devnet, testnet, and mainnet.
#[test]
fn test_deployment_environment_mapping() {
    use clarity_repl::utils::Environment;

    assert_eq!(
        StacksNetwork::Simnet.deployment_environment(),
        Environment::Simnet,
        "simnet should keep #[env(simnet)] code"
    );
    assert_eq!(
        StacksNetwork::Devnet.deployment_environment(),
        Environment::OnChain,
        "devnet should strip #[env(simnet)] code"
    );
    assert_eq!(
        StacksNetwork::Testnet.deployment_environment(),
        Environment::OnChain,
        "testnet should strip #[env(simnet)] code"
    );
    assert_eq!(
        StacksNetwork::Mainnet.deployment_environment(),
        Environment::OnChain,
        "mainnet should strip #[env(simnet)] code"
    );
}

/// Own home, so the update notice stays out of stderr.
fn run_check_isolated(project_path: &Path, args: &[&str], envs: &[(&str, &str)]) -> Output {
    let home = tempfile::tempdir().unwrap();
    let config_dir = home.path().join(".clarinet");
    fs::create_dir(&config_dir).unwrap();
    fs::write(
        config_dir.join(".latest_version"),
        env!("CARGO_PKG_VERSION"),
    )
    .unwrap();
    Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .arg("check")
        .args(args)
        .current_dir(project_path)
        .env("HOME", home.path())
        .env("USERPROFILE", home.path())
        .env_remove(VERSION_CHECK_OPT_OUT_ENV)
        .envs(envs.iter().copied())
        .output()
        .unwrap()
}

#[test]
fn version_skew_warning_leaves_check_output_and_exit_code_alone() {
    let temp_dir = create_new_project("skew");
    let project_path = temp_dir.path().join("skew");
    let status = Command::new(env!("CARGO_BIN_EXE_clarinet"))
        .args(["contract", "new", "broken"])
        .current_dir(&project_path)
        .status()
        .unwrap();
    assert!(status.success());
    // A type error, so check exits early with 1.
    fs::write(
        project_path.join("contracts").join("broken.clar"),
        "(define-public (oops) (ok (+ 1 u1)))\n",
    )
    .unwrap();
    let json = ["--output", "json"];
    let parse = |output: &Output| -> serde_json::Value {
        serde_json::from_slice(&output.stdout).expect("stdout is not JSON")
    };
    let stderr = |output: &Output| String::from_utf8_lossy(&output.stderr).into_owned();

    let baseline = run_check_isolated(&project_path, &json, &[]);
    assert_eq!(baseline.status.code(), Some(1), "{}", stderr(&baseline));
    assert!(
        !stderr(&baseline).contains("out of step"),
        "{}",
        stderr(&baseline)
    );

    // Only the installed copy is skewed.
    let installed = project_path.join("node_modules/@stacks/clarinet-sdk");
    fs::create_dir_all(&installed).unwrap();
    fs::write(installed.join("package.json"), r#"{ "version": "3.9.0" }"#).unwrap();
    fs::write(
        project_path.join("pnpm-lock.yaml"),
        "lockfileVersion: '9.0'\n",
    )
    .unwrap();
    let cli_version = env!("CARGO_PKG_VERSION");
    let expected = [
        format!(
            "@stacks/clarinet-sdk 3.9.0 (node_modules) is on another major version than clarinet {cli_version}"
        ),
        format!("pnpm add --save-dev @stacks/clarinet-sdk@{cli_version}"),
    ];

    let skewed = run_check_isolated(&project_path, &json, &[]);
    assert_eq!(skewed.status.code(), baseline.status.code());
    assert_eq!(parse(&skewed), parse(&baseline));
    for line in &expected {
        assert!(
            stderr(&skewed).contains(line.as_str()),
            "{}",
            stderr(&skewed)
        );
    }

    // Single-file check doesn't type-check, so it passes.
    let single_file = run_check_isolated(&project_path, &["contracts/broken.clar"], &[]);
    assert!(stderr(&single_file).contains(expected[0].as_str()));

    let opted_out = run_check_isolated(&project_path, &json, &[(VERSION_CHECK_OPT_OUT_ENV, "1")]);
    assert_eq!(opted_out.status.code(), baseline.status.code());
    assert_eq!(parse(&opted_out), parse(&baseline));
    assert!(
        !stderr(&opted_out).contains("out of step"),
        "{}",
        stderr(&opted_out)
    );
}
