//! Finds Clarinet packages out of step with the running tool. Reads local files only.

use std::fmt;
use std::path::{Path, PathBuf};

pub use semver::Version;
use semver::VersionReq;
use serde_json::Value as JsonValue;

use crate::FileAccessor;

/// Set to `1` to disable the check.
pub const VERSION_CHECK_OPT_OUT_ENV: &str = "CLARINET_DISABLE_VERSION_CHECK";

pub const SDK_PACKAGE: &str = "@stacks/clarinet-sdk";
pub const SDK_WASM_PACKAGE: &str = "@stacks/clarinet-sdk-wasm";
pub const VITEST_ENVIRONMENT_PACKAGE: &str = "vitest-environment-clarinet";
/// Written by `clarinet new`, installed by the fix.
pub const VITEST_ENVIRONMENT_RANGE: &str = "^4.0.0";
/// Older releases import `@hirosystems/clarinet-sdk`.
const VITEST_ENVIRONMENT_MAJOR_MIN: u64 = 3;

const DEPRECATED_SDK_PACKAGE: &str = "@hirosystems/clarinet-sdk";
const DEPRECATED_SDK_WASM_PACKAGE: &str = "@hirosystems/clarinet-sdk-wasm";
/// Frozen at 3.8.1, with their replacements.
const DEPRECATED_PACKAGES: [(&str, &str); 2] = [
    (DEPRECATED_SDK_PACKAGE, SDK_PACKAGE),
    (DEPRECATED_SDK_WASM_PACKAGE, SDK_WASM_PACKAGE),
];
const TRACKED_PACKAGES: [&str; 5] = [
    SDK_PACKAGE,
    SDK_WASM_PACKAGE,
    VITEST_ENVIRONMENT_PACKAGE,
    DEPRECATED_SDK_PACKAGE,
    DEPRECATED_SDK_WASM_PACKAGE,
];

/// Parents searched above the project, enough to reach a monorepo root.
pub const PARENT_DIRS_MAX: usize = 3;
pub const PACKAGE_JSON_BYTES_MAX: usize = 512 * 1024;
const NPM_RANGE_ALTERNATIVES_MAX: usize = 16;

const INSTALL_DOCS_URL: &str = "https://docs.stacks.co/clarinet/overview#installation";

/// The tool running the check.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Host {
    /// `clarinet`, including `clarinet lsp`
    Cli {
        version: Version,
        install: CliInstall,
    },
    /// The extension's bundled language server
    Extension {
        version: Version,
    },
    Sdk {
        version: Version,
    },
}

impl Host {
    fn version(&self) -> &Version {
        match self {
            Host::Cli { version, .. } | Host::Extension { version } | Host::Sdk { version } => {
                version
            }
        }
    }
}

impl fmt::Display for Host {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Host::Cli { version, .. } => write!(f, "clarinet {version}"),
            Host::Extension { version } => write!(f, "the Clarity extension {version}"),
            Host::Sdk { version } => write!(f, "{SDK_WASM_PACKAGE} {version}"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CliInstall {
    Homebrew,
    Winget,
    Unknown,
}

impl From<&Path> for CliInstall {
    /// Guessed from the executable path.
    fn from(executable: &Path) -> Self {
        let path = executable.to_string_lossy().to_ascii_lowercase();
        if path.contains("/cellar/") || path.contains("homebrew") || path.contains("linuxbrew") {
            CliInstall::Homebrew
        } else if path.contains("winget") {
            CliInstall::Winget
        } else {
            CliInstall::Unknown
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum PackageManager {
    #[default]
    Npm,
    Pnpm,
    Yarn,
    Bun,
}

/// In priority order, so pnpm wins over a stray `package-lock.json`.
const LOCKFILES: [(&str, PackageManager); 5] = [
    ("pnpm-lock.yaml", PackageManager::Pnpm),
    ("yarn.lock", PackageManager::Yarn),
    ("bun.lock", PackageManager::Bun),
    ("bun.lockb", PackageManager::Bun),
    ("package-lock.json", PackageManager::Npm),
];

impl PackageManager {
    fn add(self, package: &str, version: &str, section: Section) -> String {
        let (add, dev_flag) = match self {
            PackageManager::Npm => ("npm install", "--save-dev"),
            PackageManager::Pnpm => ("pnpm add", "--save-dev"),
            PackageManager::Yarn => ("yarn add", "--dev"),
            PackageManager::Bun => ("bun add", "--dev"),
        };
        match section {
            Section::DevDependencies => format!("{add} {dev_flag} {package}@{version}"),
            Section::Dependencies => format!("{add} {package}@{version}"),
        }
    }

    fn remove(self, package: &str) -> String {
        let remove = match self {
            PackageManager::Npm => "npm uninstall",
            PackageManager::Pnpm => "pnpm remove",
            PackageManager::Yarn => "yarn remove",
            PackageManager::Bun => "bun remove",
        };
        format!("{remove} {package}")
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Section {
    Dependencies,
    #[default]
    DevDependencies,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Declared {
    pub name: &'static str,
    pub range: String,
    pub section: Section,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PackageState {
    Absent,
    /// From `node_modules`, preferred over the declared range
    Installed {
        version: Version,
        section: Option<Section>,
    },
    /// Declared, not installed
    Declared {
        range: String,
        section: Section,
    },
    /// Installed, version unreadable
    Unknown {
        reason: String,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ProjectTooling {
    pub package_manager: PackageManager,
    /// Tracked packages only
    pub declared: Vec<Declared>,
    pub sdk: PackageState,
    pub vitest_environment: PackageState,
}

impl ProjectTooling {
    fn declaration(&self, name: &str) -> Option<&Declared> {
        self.declared.iter().find(|declared| declared.name == name)
    }
}

/// An unreadable file is its own outcome, never a match.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ToolingScan {
    NoPackageJson,
    Unreadable { path: PathBuf, reason: String },
    Found(ProjectTooling),
}

enum ReadOutcome {
    Missing,
    Content(String),
    Failed(String),
}

impl ToolingScan {
    /// Searches up to [`PARENT_DIRS_MAX`] parents. `None` reads the local disk.
    pub async fn gather(project_dir: &Path, file_accessor: Option<&dyn FileAccessor>) -> Self {
        let dirs: Vec<&Path> = project_dir.ancestors().take(1 + PARENT_DIRS_MAX).collect();
        assert!(!dirs.is_empty() && dirs.len() <= 1 + PARENT_DIRS_MAX);

        let mut package_json = None;
        for (index, dir) in dirs.iter().enumerate() {
            let path = dir.join("package.json");
            match read_bounded(&path, file_accessor).await {
                ReadOutcome::Missing => continue,
                ReadOutcome::Failed(reason) => return ToolingScan::Unreadable { path, reason },
                ReadOutcome::Content(content) => {
                    package_json = Some((index, path, content));
                    break;
                }
            }
        }
        let Some((package_dir_index, path, content)) = package_json else {
            return ToolingScan::NoPackageJson;
        };
        let declared = match parse_declared(&content) {
            Ok(declared) => declared,
            Err(reason) => return ToolingScan::Unreadable { path, reason },
        };

        let package_manager =
            detect_package_manager(&dirs[package_dir_index..], file_accessor).await;
        let sdk = package_state(SDK_PACKAGE, &declared, &dirs, file_accessor).await;
        let vitest_environment =
            package_state(VITEST_ENVIRONMENT_PACKAGE, &declared, &dirs, file_accessor).await;
        ToolingScan::Found(ProjectTooling {
            package_manager,
            declared,
            sdk,
            vitest_environment,
        })
    }
}

async fn read_bounded(path: &Path, file_accessor: Option<&dyn FileAccessor>) -> ReadOutcome {
    let outcome = match file_accessor {
        None => read_native(path),
        Some(file_accessor) => {
            let location = path.to_string_lossy().into_owned();
            match file_accessor.file_exists(location.clone()).await {
                Ok(false) => ReadOutcome::Missing,
                Err(reason) => ReadOutcome::Failed(reason),
                Ok(true) => match file_accessor.read_file(location).await {
                    Ok(content) => ReadOutcome::Content(content),
                    Err(reason) => ReadOutcome::Failed(reason),
                },
            }
        }
    };
    match outcome {
        ReadOutcome::Content(content) if content.len() > PACKAGE_JSON_BYTES_MAX => {
            ReadOutcome::Failed(format!("larger than {PACKAGE_JSON_BYTES_MAX} bytes"))
        }
        outcome => outcome,
    }
}

#[cfg(not(target_arch = "wasm32"))]
fn read_native(path: &Path) -> ReadOutcome {
    use std::io::Read;

    let file = match std::fs::File::open(path) {
        Ok(file) => file,
        Err(err) if err.kind() == std::io::ErrorKind::NotFound => return ReadOutcome::Missing,
        Err(err) => return ReadOutcome::Failed(err.to_string()),
    };
    // One byte past the cap marks the file as too large.
    let mut content = String::new();
    match file
        .take(PACKAGE_JSON_BYTES_MAX as u64 + 1)
        .read_to_string(&mut content)
    {
        Ok(_) => ReadOutcome::Content(content),
        Err(err) => ReadOutcome::Failed(err.to_string()),
    }
}

#[cfg(target_arch = "wasm32")]
fn read_native(_path: &Path) -> ReadOutcome {
    ReadOutcome::Failed("no file accessor on wasm32".to_string())
}

fn parse_declared(content: &str) -> Result<Vec<Declared>, String> {
    let json: JsonValue = serde_json::from_str(content).map_err(|err| err.to_string())?;
    let mut declared = vec![];
    for (key, section) in [
        ("dependencies", Section::Dependencies),
        ("devDependencies", Section::DevDependencies),
    ] {
        let Some(entries) = json.get(key) else {
            continue;
        };
        let entries = entries
            .as_object()
            .ok_or_else(|| format!("`{key}` is not an object"))?;
        for name in TRACKED_PACKAGES {
            let Some(range) = entries.get(name) else {
                continue;
            };
            let range = range
                .as_str()
                .ok_or_else(|| format!("`{key}.{name}` is not a string"))?;
            declared.push(Declared {
                name,
                range: range.to_string(),
                section,
            });
        }
    }
    assert!(declared.len() <= 2 * TRACKED_PACKAGES.len());
    Ok(declared)
}

async fn detect_package_manager(
    dirs: &[&Path],
    file_accessor: Option<&dyn FileAccessor>,
) -> PackageManager {
    for dir in dirs {
        for (lockfile, package_manager) in LOCKFILES {
            let path = dir.join(lockfile);
            // Presence only, lockfiles can be large. An error only changes the command.
            let exists = match file_accessor {
                None => path.try_exists().unwrap_or(false),
                Some(file_accessor) => file_accessor
                    .file_exists(path.to_string_lossy().into_owned())
                    .await
                    .unwrap_or(false),
            };
            if exists {
                return package_manager;
            }
        }
    }
    PackageManager::default()
}

/// The first copy found upward, as Node resolves it.
async fn package_state(
    name: &'static str,
    declared: &[Declared],
    dirs: &[&Path],
    file_accessor: Option<&dyn FileAccessor>,
) -> PackageState {
    let declaration = declared.iter().find(|declared| declared.name == name);
    for dir in dirs {
        let path = dir.join("node_modules").join(name).join("package.json");
        match read_bounded(&path, file_accessor).await {
            ReadOutcome::Missing => continue,
            ReadOutcome::Failed(reason) => return PackageState::Unknown { reason },
            ReadOutcome::Content(content) => {
                return match installed_version(&content) {
                    Ok(version) => PackageState::Installed {
                        version,
                        section: declaration.map(|declared| declared.section),
                    },
                    Err(reason) => PackageState::Unknown { reason },
                };
            }
        }
    }
    match declaration {
        Some(declared) => PackageState::Declared {
            range: declared.range.clone(),
            section: declared.section,
        },
        None => PackageState::Absent,
    }
}

fn installed_version(content: &str) -> Result<Version, String> {
    let json: JsonValue = serde_json::from_str(content).map_err(|err| err.to_string())?;
    let version = json
        .get("version")
        .and_then(JsonValue::as_str)
        .ok_or("no `version` string")?;
    Version::parse(version).map_err(|err| err.to_string())
}

/// `None` for ranges it can't parse: tags, `workspace:`, `file:`, git URLs, hyphen ranges.
pub fn npm_range_accepts(range: &str, version: &Version) -> Option<bool> {
    // A prerelease tool must still match `^4.0.0`.
    let version = Version::new(version.major, version.minor, version.patch);
    let alternatives: Vec<&str> = range.split("||").map(str::trim).collect();
    if alternatives.len() > NPM_RANGE_ALTERNATIVES_MAX {
        return None;
    }
    let mut accepts = false;
    for alternative in alternatives {
        accepts |= npm_comparators(alternative)?.matches(&version);
    }
    Some(accepts)
}

fn npm_comparators(alternative: &str) -> Option<VersionReq> {
    if alternative.is_empty() || alternative == "x" || alternative == "X" {
        return Some(VersionReq::STAR);
    }
    let comparators: Vec<String> = alternative
        .split_whitespace()
        .map(|comparator| {
            // Bare is exact in npm, caret in Cargo. `=` restores npm's meaning.
            if comparator.starts_with(|c: char| c.is_ascii_digit()) {
                format!("={comparator}")
            } else {
                comparator.to_string()
            }
        })
        .collect();
    VersionReq::parse(&comparators.join(", ")).ok()
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Severity {
    Incompatible,
    /// Works, but epoch and Clarity support may differ
    OutOfStep,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum FindingKind {
    Deprecated {
        package: &'static str,
        replacement: &'static str,
        section: Section,
        replacement_declared: bool,
    },
    /// Installed SDK on another major.minor
    SdkInstalled {
        version: Version,
        section: Option<Section>,
    },
    /// Declared range excludes the host, nothing installed
    SdkDeclared { range: String, section: Section },
    VitestEnvironmentTooOld {
        version: Version,
        section: Option<Section>,
    },
    /// JS package and wasm build versions differ
    SdkWasmMismatch {
        version: Version,
        section: Option<Section>,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Finding {
    pub severity: Severity,
    pub kind: FindingKind,
}

pub fn check(host: &Host, tooling: &ProjectTooling) -> Vec<Finding> {
    let mut findings: Vec<Finding> = DEPRECATED_PACKAGES
        .iter()
        .filter_map(|&(package, replacement)| {
            let declared = tooling.declaration(package)?;
            Some(Finding {
                severity: Severity::Incompatible,
                kind: FindingKind::Deprecated {
                    package,
                    replacement,
                    section: declared.section,
                    replacement_declared: tooling.declaration(replacement).is_some(),
                },
            })
        })
        .collect();
    findings.extend(match host {
        Host::Cli { version, .. } | Host::Extension { version } => {
            sdk_against_tool(version, &tooling.sdk)
        }
        Host::Sdk { version } => sdk_against_wasm(version, &tooling.sdk),
    });
    findings.extend(vitest_environment_finding(&tooling.vitest_environment));
    findings.sort_by_key(|finding| finding.severity);
    // One per deprecated package, plus one SDK and one Vitest finding.
    assert!(findings.len() <= DEPRECATED_PACKAGES.len() + 2);
    findings
}

fn sdk_against_tool(tool: &Version, sdk: &PackageState) -> Option<Finding> {
    match sdk {
        PackageState::Installed { version, section } => {
            if (version.major, version.minor) == (tool.major, tool.minor) {
                return None;
            }
            let severity = if version.major == tool.major {
                Severity::OutOfStep
            } else {
                Severity::Incompatible
            };
            Some(Finding {
                severity,
                kind: FindingKind::SdkInstalled {
                    version: version.clone(),
                    section: *section,
                },
            })
        }
        PackageState::Declared { range, section } => match npm_range_accepts(range, tool) {
            Some(false) => Some(Finding {
                severity: Severity::OutOfStep,
                kind: FindingKind::SdkDeclared {
                    range: range.clone(),
                    section: *section,
                },
            }),
            Some(true) | None => None,
        },
        PackageState::Absent | PackageState::Unknown { .. } => None,
    }
}

fn sdk_against_wasm(wasm: &Version, sdk: &PackageState) -> Option<Finding> {
    match sdk {
        PackageState::Installed { version, section } if version != wasm => Some(Finding {
            severity: Severity::Incompatible,
            kind: FindingKind::SdkWasmMismatch {
                version: version.clone(),
                section: *section,
            },
        }),
        _ => None,
    }
}

fn vitest_environment_finding(environment: &PackageState) -> Option<Finding> {
    match environment {
        PackageState::Installed { version, section }
            if version.major < VITEST_ENVIRONMENT_MAJOR_MIN =>
        {
            Some(Finding {
                severity: Severity::Incompatible,
                kind: FindingKind::VitestEnvironmentTooOld {
                    version: version.clone(),
                    section: *section,
                },
            })
        }
        _ => None,
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ToolingReport {
    pub host: Host,
    pub package_manager: PackageManager,
    pub findings: Vec<Finding>,
}

/// `commands` are alternatives.
struct Advice {
    problem: String,
    action: String,
    commands: Vec<String>,
}

impl ToolingReport {
    pub fn new(host: Host, scan: &ToolingScan) -> Self {
        let (package_manager, findings) = match scan {
            ToolingScan::Found(tooling) => (tooling.package_manager, check(&host, tooling)),
            ToolingScan::NoPackageJson | ToolingScan::Unreadable { .. } => {
                (PackageManager::default(), vec![])
            }
        };
        ToolingReport {
            host,
            package_manager,
            findings,
        }
    }

    pub fn is_empty(&self) -> bool {
        self.findings.is_empty()
    }

    /// One line, for editor notifications.
    pub fn inline(&self) -> String {
        assert!(!self.is_empty(), "an empty report is not rendered");
        let mut parts = vec!["Clarinet tools are out of step.".to_string()];
        for Advice {
            problem,
            action,
            commands,
        } in self.advice()
        {
            parts.push(format!("{problem} {action} {}", commands.join(" or ")));
        }
        parts.extend(self.opt_out());
        parts.join(" ")
    }

    fn advice(&self) -> Vec<Advice> {
        self.findings
            .iter()
            .map(|finding| advise(&self.host, self.package_manager, &finding.kind))
            .collect()
    }

    fn opt_out(&self) -> Option<String> {
        // The extension has "Don't show again".
        match self.host {
            Host::Cli { .. } | Host::Sdk { .. } => Some(format!(
                "Set {VERSION_CHECK_OPT_OUT_ENV}=1 to turn this check off."
            )),
            Host::Extension { .. } => None,
        }
    }
}

impl fmt::Display for ToolingReport {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        assert!(!self.is_empty(), "an empty report is not rendered");
        write!(f, "Clarinet tools are out of step")?;
        for Advice {
            problem,
            action,
            commands,
        } in self.advice()
        {
            write!(f, "\n- {problem} {action}")?;
            for command in commands {
                write!(f, "\n    {command}")?;
            }
        }
        if let Some(opt_out) = self.opt_out() {
            write!(f, "\n{opt_out}")?;
        }
        Ok(())
    }
}

fn advise(host: &Host, package_manager: PackageManager, kind: &FindingKind) -> Advice {
    let host_version = host.version().to_string();
    match kind {
        FindingKind::Deprecated {
            package,
            replacement,
            section,
            replacement_declared,
        } => {
            let remove = package_manager.remove(package);
            let command = if *replacement_declared {
                remove
            } else {
                let add = package_manager.add(replacement, &host_version, *section);
                format!("{remove} && {add}")
            };
            Advice {
                problem: format!(
                    "{package} (package.json) is deprecated: it stopped at 3.8.1, before Clarity 4, and moved to {replacement}."
                ),
                action: "Run:".to_string(),
                commands: vec![command],
            }
        }
        FindingKind::SdkInstalled { version, section } => {
            advise_sdk_installed(host, package_manager, version, *section)
        }
        FindingKind::SdkDeclared { range, section } => Advice {
            problem: format!(
                "{SDK_PACKAGE} {range} (package.json, not installed) excludes {host}, and the two must share a major.minor version."
            ),
            action: "Run:".to_string(),
            commands: vec![package_manager.add(SDK_PACKAGE, &host_version, *section)],
        },
        FindingKind::VitestEnvironmentTooOld { version, section } => Advice {
            problem: format!(
                "{VITEST_ENVIRONMENT_PACKAGE} {version} (node_modules) predates {SDK_PACKAGE} and loads the deprecated {DEPRECATED_SDK_PACKAGE}."
            ),
            action: "Run:".to_string(),
            commands: vec![package_manager.add(
                VITEST_ENVIRONMENT_PACKAGE,
                VITEST_ENVIRONMENT_RANGE,
                section.unwrap_or_default(),
            )],
        },
        FindingKind::SdkWasmMismatch { version, section } => Advice {
            problem: format!(
                "{SDK_PACKAGE} {version} (node_modules) runs {host}. Both ship at one version, so the install is broken or an override pins one of them."
            ),
            action: "Remove any override of either package, then run:".to_string(),
            commands: vec![package_manager.add(
                SDK_PACKAGE,
                &version.to_string(),
                section.unwrap_or_default(),
            )],
        },
    }
}

fn advise_sdk_installed(
    host: &Host,
    package_manager: PackageManager,
    sdk: &Version,
    section: Option<Section>,
) -> Advice {
    let tool = host.version();
    let relation = match (sdk.major == tool.major, sdk < tool) {
        (false, _) => "is on another major version than",
        (true, true) => "is behind",
        (true, false) => "is ahead of",
    };
    let problem = format!(
        "{SDK_PACKAGE} {sdk} (node_modules) {relation} {host}, and the two must share a major.minor version."
    );
    let pin = package_manager.add(SDK_PACKAGE, &tool.to_string(), section.unwrap_or_default());
    if sdk < tool {
        return Advice {
            problem,
            action: "Run:".to_string(),
            commands: vec![pin],
        };
    }
    let (action, mut commands) = match host {
        Host::Cli {
            install: CliInstall::Homebrew,
            ..
        } => (
            "Upgrade clarinet, or pin the SDK to match it. Run one of:".to_string(),
            vec!["brew upgrade clarinet".to_string()],
        ),
        Host::Cli {
            install: CliInstall::Winget,
            ..
        } => (
            "Upgrade clarinet, or pin the SDK to match it. Run one of:".to_string(),
            vec!["winget upgrade StacksLabs.Clarinet".to_string()],
        ),
        Host::Cli {
            install: CliInstall::Unknown,
            ..
        } => (
            format!("Upgrade clarinet ({INSTALL_DOCS_URL}), or pin the SDK to match it:"),
            vec![],
        ),
        Host::Extension { .. } => (
            "Update the Clarity - Stacks Labs extension, or pin the SDK to match it:".to_string(),
            vec![],
        ),
        Host::Sdk { .. } => unreachable!("the SDK compares itself with its wasm build only"),
    };
    commands.push(pin);
    Advice {
        problem,
        action,
        commands,
    }
}

#[cfg(test)]
mod tests {
    use std::collections::{HashMap, HashSet};
    use std::future::Future;
    use std::pin::pin;
    use std::task::{Context, Poll, Waker};

    use super::*;
    use crate::FileAccessorResult;

    const PROJECT_DIR: &str = "/repo/packages/app";

    fn block_on<F: Future>(future: F) -> F::Output {
        let mut context = Context::from_waker(Waker::noop());
        match pin!(future).poll(&mut context) {
            Poll::Ready(output) => output,
            Poll::Pending => panic!("in-memory reads never wait"),
        }
    }

    fn version(text: &str) -> Version {
        Version::parse(text).unwrap()
    }

    fn cli(text: &str) -> Host {
        Host::Cli {
            version: version(text),
            install: CliInstall::Unknown,
        }
    }

    /// In-memory project, keyed like `gather` builds paths.
    #[derive(Default)]
    struct Project {
        files: HashMap<String, String>,
        failing: HashSet<String>,
    }

    impl Project {
        fn path(dir: &str, file: &str) -> String {
            Path::new(dir).join(file).to_string_lossy().into_owned()
        }

        fn installed_path(dir: &str, package: &str) -> String {
            Path::new(dir)
                .join("node_modules")
                .join(package)
                .join("package.json")
                .to_string_lossy()
                .into_owned()
        }

        fn package_json(mut self, dir: &str, dev_dependencies: &[(&str, &str)]) -> Self {
            let entries: serde_json::Map<String, JsonValue> = dev_dependencies
                .iter()
                .map(|(name, range)| (name.to_string(), JsonValue::from(*range)))
                .collect();
            let content = serde_json::json!({ "devDependencies": entries }).to_string();
            self.files.insert(Self::path(dir, "package.json"), content);
            self
        }

        fn file(mut self, dir: &str, file: &str, content: &str) -> Self {
            self.files
                .insert(Self::path(dir, file), content.to_string());
            self
        }

        fn installed(mut self, dir: &str, package: &str, version: &str) -> Self {
            let content = serde_json::json!({ "name": package, "version": version }).to_string();
            self.files
                .insert(Self::installed_path(dir, package), content);
            self
        }

        fn scan(&self) -> ToolingScan {
            block_on(ToolingScan::gather(Path::new(PROJECT_DIR), Some(self)))
        }

        fn report(&self, host: Host) -> ToolingReport {
            ToolingReport::new(host, &self.scan())
        }
    }

    impl FileAccessor for Project {
        fn file_exists(&self, path: String) -> FileAccessorResult<bool> {
            let exists = self.files.contains_key(&path) || self.failing.contains(&path);
            Box::pin(async move { Ok(exists) })
        }

        fn read_file(&self, path: String) -> FileAccessorResult<String> {
            let content = match self.files.get(&path) {
                _ if self.failing.contains(&path) => Err("permission denied".to_string()),
                Some(content) => Ok(content.clone()),
                None => Err(format!("{path} not found")),
            };
            Box::pin(async move { content })
        }

        fn read_files(&self, _paths: Vec<String>) -> FileAccessorResult<HashMap<String, String>> {
            Box::pin(async { Err("the check reads files one at a time".to_string()) })
        }

        fn write_file(&self, _path: String, _content: &[u8]) -> FileAccessorResult<()> {
            Box::pin(async { Err("the check never writes".to_string()) })
        }
    }

    fn sdk_severity(host: &str, installed: &str) -> Option<Severity> {
        let report = Project::default()
            .package_json(PROJECT_DIR, &[(SDK_PACKAGE, "^4.0.0")])
            .installed(PROJECT_DIR, SDK_PACKAGE, installed)
            .report(cli(host));
        assert!(report.findings.len() <= 1);
        report.findings.first().map(|finding| {
            assert!(matches!(finding.kind, FindingKind::SdkInstalled { .. }));
            finding.severity
        })
    }

    #[test]
    fn skew_severity_follows_major_then_minor_and_ignores_patch() {
        let cases = [
            ("4.2.0", "4.2.7", None),
            ("4.2.9", "4.2.0", None),
            ("4.2.0", "4.1.9", Some(Severity::OutOfStep)),
            ("4.2.0", "4.3.0", Some(Severity::OutOfStep)),
            ("4.2.0", "3.9.0", Some(Severity::Incompatible)),
            ("4.2.0", "5.0.0", Some(Severity::Incompatible)),
            ("4.2.0-rc.1", "4.2.0", None),
            ("4.2.0", "4.2.0-beta.1", None),
            ("4.2.0-rc.1", "4.1.0", Some(Severity::OutOfStep)),
        ];
        for (host, installed, expected) in cases {
            assert_eq!(
                sdk_severity(host, installed),
                expected,
                "host {host}, installed {installed}"
            );
        }
    }

    #[test]
    fn installed_version_wins_over_the_declared_range() {
        // Range accepts, install doesn't.
        let report = Project::default()
            .package_json(PROJECT_DIR, &[(SDK_PACKAGE, "^4.0.0")])
            .installed(PROJECT_DIR, SDK_PACKAGE, "4.0.1")
            .report(cli("4.2.0"));
        assert_eq!(report.findings.len(), 1);
        assert!(matches!(
            report.findings[0].kind,
            FindingKind::SdkInstalled { .. }
        ));

        // Range excludes, install matches.
        let report = Project::default()
            .package_json(PROJECT_DIR, &[(SDK_PACKAGE, "~4.0.0")])
            .installed(PROJECT_DIR, SDK_PACKAGE, "4.2.3")
            .report(cli("4.2.0"));
        assert!(report.is_empty(), "{:?}", report.findings);

        // Nothing installed: the range decides.
        let report = Project::default()
            .package_json(PROJECT_DIR, &[(SDK_PACKAGE, "~4.0.0")])
            .report(cli("4.2.0"));
        assert_eq!(report.findings.len(), 1);
        assert!(report.to_string().contains(
            "@stacks/clarinet-sdk ~4.0.0 (package.json, not installed) excludes clarinet 4.2.0"
        ));
        assert!(report
            .to_string()
            .contains("npm install --save-dev @stacks/clarinet-sdk@4.2.0"));

        // Unparsed range: unknown, not a mismatch.
        let report = Project::default()
            .package_json(PROJECT_DIR, &[(SDK_PACKAGE, "workspace:*")])
            .report(cli("4.2.0"));
        assert!(report.is_empty());
    }

    #[test]
    fn deprecated_sdk_gets_the_fix_for_the_project_package_manager() {
        let cases = [
            (None, "npm uninstall @hirosystems/clarinet-sdk && npm install --save-dev @stacks/clarinet-sdk@4.2.0"),
            (Some("package-lock.json"), "npm uninstall @hirosystems/clarinet-sdk && npm install --save-dev @stacks/clarinet-sdk@4.2.0"),
            (Some("pnpm-lock.yaml"), "pnpm remove @hirosystems/clarinet-sdk && pnpm add --save-dev @stacks/clarinet-sdk@4.2.0"),
            (Some("yarn.lock"), "yarn remove @hirosystems/clarinet-sdk && yarn add --dev @stacks/clarinet-sdk@4.2.0"),
            (Some("bun.lock"), "bun remove @hirosystems/clarinet-sdk && bun add --dev @stacks/clarinet-sdk@4.2.0"),
            (Some("bun.lockb"), "bun remove @hirosystems/clarinet-sdk && bun add --dev @stacks/clarinet-sdk@4.2.0"),
        ];
        for (lockfile, command) in cases {
            let mut project =
                Project::default().package_json(PROJECT_DIR, &[(DEPRECATED_SDK_PACKAGE, "^3.8.1")]);
            if let Some(lockfile) = lockfile {
                project = project.file(PROJECT_DIR, lockfile, "");
            }
            let report = project.report(cli("4.2.0"));
            assert_eq!(report.findings.len(), 1, "{lockfile:?}");
            assert_eq!(report.findings[0].severity, Severity::Incompatible);
            let rendered = report.to_string();
            assert!(rendered.contains(&format!("\n    {command}")), "{rendered}");
            assert!(report.inline().contains(command));
        }

        // Root lockfile counts, pnpm beats npm.
        let report = Project::default()
            .package_json(PROJECT_DIR, &[(DEPRECATED_SDK_PACKAGE, "^3.8.1")])
            .file("/repo", "package-lock.json", "")
            .file("/repo", "pnpm-lock.yaml", "")
            .report(cli("4.2.0"));
        assert_eq!(report.package_manager, PackageManager::Pnpm);

        // Replacement declared: removal only.
        let report = Project::default()
            .package_json(
                PROJECT_DIR,
                &[(DEPRECATED_SDK_PACKAGE, "^3.8.1"), (SDK_PACKAGE, "~4.2.0")],
            )
            .report(cli("4.2.0"));
        let rendered = report.to_string();
        assert!(rendered.contains("\n    npm uninstall @hirosystems/clarinet-sdk\n"));
        assert!(!rendered.contains("&&"), "{rendered}");
    }

    #[test]
    fn sdk_ahead_of_the_tool_offers_the_upgrade_for_how_it_was_installed() {
        let project = Project::default()
            .package_json(PROJECT_DIR, &[(SDK_PACKAGE, "^4.0.0")])
            .installed(PROJECT_DIR, SDK_PACKAGE, "4.3.1");
        let pin = "npm install --save-dev @stacks/clarinet-sdk@4.2.0";
        let cases = [
            (
                "/opt/homebrew/Cellar/clarinet/4.2.0/bin/clarinet",
                "brew upgrade clarinet",
            ),
            (
                r"C:\Users\dev\AppData\Local\Microsoft\WinGet\Packages\StacksLabs.Clarinet_x\clarinet.exe",
                "winget upgrade StacksLabs.Clarinet",
            ),
            ("/home/dev/.cargo/bin/clarinet", INSTALL_DOCS_URL),
        ];
        for (executable, upgrade) in cases {
            let host = Host::Cli {
                version: version("4.2.0"),
                install: CliInstall::from(Path::new(executable)),
            };
            let rendered = project.report(host).to_string();
            assert!(
                rendered.contains(
                    "@stacks/clarinet-sdk 4.3.1 (node_modules) is ahead of clarinet 4.2.0"
                ),
                "{rendered}"
            );
            assert!(rendered.contains(upgrade), "{executable}: {rendered}");
            assert!(rendered.contains(pin), "{rendered}");
            assert!(rendered.contains(VERSION_CHECK_OPT_OUT_ENV));
        }

        let extension = Host::Extension {
            version: version("4.2.0"),
        };
        let inline = project.report(extension).inline();
        assert!(inline.contains("is ahead of the Clarity extension 4.2.0"));
        assert!(inline.contains("Update the Clarity - Stacks Labs extension"));
        assert!(inline.contains(pin));
        assert!(!inline.contains('\n'));
        assert!(!inline.contains(VERSION_CHECK_OPT_OUT_ENV));
    }

    #[test]
    fn unreadable_files_are_unknown_never_a_match() {
        let malformed = Project::default().file(PROJECT_DIR, "package.json", "{ not json");
        assert!(matches!(malformed.scan(), ToolingScan::Unreadable { .. }));

        let wrong_shape = Project::default().file(
            PROJECT_DIR,
            "package.json",
            r#"{ "devDependencies": { "@stacks/clarinet-sdk": 4 } }"#,
        );
        assert!(matches!(wrong_shape.scan(), ToolingScan::Unreadable { .. }));

        let padding = " ".repeat(PACKAGE_JSON_BYTES_MAX);
        let oversized = Project::default().file(
            PROJECT_DIR,
            "package.json",
            &format!(
                r#"{{ "devDependencies": {{ "@hirosystems/clarinet-sdk": "3.8.1" }} }}{padding}"#
            ),
        );
        assert!(matches!(oversized.scan(), ToolingScan::Unreadable { .. }));
        assert!(oversized.report(cli("4.2.0")).is_empty());

        let mut denied =
            Project::default().package_json(PROJECT_DIR, &[(DEPRECATED_SDK_PACKAGE, "3.8.1")]);
        denied
            .failing
            .insert(Project::path(PROJECT_DIR, "package.json"));
        assert!(matches!(denied.scan(), ToolingScan::Unreadable { .. }));

        assert_eq!(Project::default().scan(), ToolingScan::NoPackageJson);

        // A broken install is unknown, with no fallback to the declared range.
        let broken_install = Project::default()
            .package_json(PROJECT_DIR, &[(SDK_PACKAGE, "~4.0.0")])
            .file(
                PROJECT_DIR,
                "node_modules/@stacks/clarinet-sdk/package.json",
                r#"{ "name": "@stacks/clarinet-sdk" }"#,
            );
        let ToolingScan::Found(tooling) = broken_install.scan() else {
            panic!("package.json is readable");
        };
        assert!(matches!(tooling.sdk, PackageState::Unknown { .. }));
        assert!(broken_install.report(cli("4.2.0")).is_empty());
    }

    #[test]
    fn search_is_bounded_to_the_parent_dirs_max() {
        let nested = Path::new(PROJECT_DIR).join("clarity");
        let dirs: Vec<String> = nested
            .ancestors()
            .map(|dir| dir.to_string_lossy().into_owned())
            .collect();
        assert!(
            dirs.len() > PARENT_DIRS_MAX + 1,
            "the fixture must be deep enough"
        );
        let gather = |project: &Project| block_on(ToolingScan::gather(&nested, Some(project)));

        let highest_searched = Project::default()
            .package_json(&dirs[PARENT_DIRS_MAX], &[(DEPRECATED_SDK_PACKAGE, "3.8.1")]);
        assert!(matches!(gather(&highest_searched), ToolingScan::Found(_)));

        let beyond = Project::default().package_json(
            &dirs[PARENT_DIRS_MAX + 1],
            &[(DEPRECATED_SDK_PACKAGE, "3.8.1")],
        );
        assert_eq!(gather(&beyond), ToolingScan::NoPackageJson);

        // Hoisted `node_modules` at the root.
        let hoisted = Project::default()
            .package_json(PROJECT_DIR, &[(SDK_PACKAGE, "^4.0.0")])
            .installed("/repo", SDK_PACKAGE, "4.0.0");
        assert_eq!(hoisted.report(cli("4.2.0")).findings.len(), 1);
    }

    #[test]
    fn vitest_environment_before_the_rename_is_incompatible() {
        let report_for = |installed: &str| {
            Project::default()
                .package_json(PROJECT_DIR, &[(VITEST_ENVIRONMENT_PACKAGE, "^2.0.0")])
                .installed(PROJECT_DIR, VITEST_ENVIRONMENT_PACKAGE, installed)
                .report(cli("4.2.0"))
        };
        let report = report_for("2.6.0");
        assert_eq!(report.findings.len(), 1);
        assert_eq!(report.findings[0].severity, Severity::Incompatible);
        assert!(report
            .to_string()
            .contains("npm install --save-dev vitest-environment-clarinet@^4.0.0"));
        assert!(report_for("3.0.2").is_empty());
        assert!(report_for("4.0.0").is_empty());
    }

    #[test]
    fn the_sdk_compares_its_js_package_with_its_wasm_build() {
        let sdk = |installed: &str| {
            Project::default()
                .package_json(PROJECT_DIR, &[(SDK_PACKAGE, "^4.0.0")])
                .installed(PROJECT_DIR, SDK_PACKAGE, installed)
                .report(Host::Sdk {
                    version: version("4.2.0"),
                })
        };
        let report = sdk("4.1.0");
        assert_eq!(report.findings.len(), 1);
        assert!(matches!(
            report.findings[0].kind,
            FindingKind::SdkWasmMismatch { .. }
        ));
        assert!(report.to_string().contains(
            "@stacks/clarinet-sdk 4.1.0 (node_modules) runs @stacks/clarinet-sdk-wasm 4.2.0"
        ));
        // Built together, so equal down to the patch.
        assert_eq!(sdk("4.2.1").findings.len(), 1);
        assert!(sdk("4.2.0").is_empty());
    }

    #[test]
    fn incompatible_findings_come_first() {
        // Unsorted, the SDK finding would come first.
        let report = Project::default()
            .package_json(
                PROJECT_DIR,
                &[
                    (SDK_PACKAGE, "^4.0.0"),
                    (VITEST_ENVIRONMENT_PACKAGE, "^2.0.0"),
                ],
            )
            .installed(PROJECT_DIR, SDK_PACKAGE, "4.1.0")
            .installed(PROJECT_DIR, VITEST_ENVIRONMENT_PACKAGE, "2.6.0")
            .report(cli("4.2.0"));
        let severities: Vec<Severity> = report.findings.iter().map(|f| f.severity).collect();
        assert_eq!(severities, [Severity::Incompatible, Severity::OutOfStep]);
    }

    #[test]
    fn npm_ranges_keep_npm_semantics() {
        let cases = [
            ("4.2.0", "4.2.0", Some(true)),
            // Exact in npm, caret in Cargo.
            ("4.2.0", "4.2.1", Some(false)),
            ("4.2", "4.2.5", Some(true)),
            ("4.2", "4.3.0", Some(false)),
            ("4", "4.9.0", Some(true)),
            ("4.x", "4.2.0", Some(true)),
            ("^4.0.0", "4.2.0", Some(true)),
            ("^4.0.0", "5.0.0", Some(false)),
            ("~4.0.0", "4.2.0", Some(false)),
            ("~4.2.0", "4.2.7", Some(true)),
            (">=3.8.1 <5", "4.2.0", Some(true)),
            (">=3.8.1 <4", "4.2.0", Some(false)),
            ("^3.0.0 || ^4.0.0", "4.2.0", Some(true)),
            ("^3.0.0 || ^5.0.0", "4.2.0", Some(false)),
            ("*", "4.2.0", Some(true)),
            ("", "4.2.0", Some(true)),
            ("^4.0.0", "4.3.0-rc.1", Some(true)),
            ("latest", "4.2.0", None),
            ("workspace:*", "4.2.0", None),
            ("file:../sdk", "4.2.0", None),
            ("1.0.0 - 5.0.0", "4.2.0", None),
            (">= 4.0.0", "4.2.0", None),
            ("^3.0.0 || latest", "4.2.0", None),
        ];
        for (range, tool, expected) in cases {
            assert_eq!(
                npm_range_accepts(range, &version(tool)),
                expected,
                "{range:?} against {tool}"
            );
        }
        let many = vec!["^4.0.0"; NPM_RANGE_ALTERNATIVES_MAX + 1].join(" || ");
        assert_eq!(npm_range_accepts(&many, &version("4.2.0")), None);
    }

    #[test]
    fn local_reads_stop_at_the_size_cap() {
        let dir = tempfile::tempdir().unwrap();
        let project = dir.path().join("app");
        std::fs::create_dir(&project).unwrap();
        let declared = r#"{ "devDependencies": { "@hirosystems/clarinet-sdk": "3.8.1" } }"#;

        std::fs::write(project.join("package.json"), declared).unwrap();
        let report =
            ToolingReport::new(cli("4.2.0"), &block_on(ToolingScan::gather(&project, None)));
        assert_eq!(report.findings.len(), 1);

        let oversized = format!("{declared}{}", " ".repeat(PACKAGE_JSON_BYTES_MAX));
        std::fs::write(project.join("package.json"), oversized).unwrap();
        assert!(matches!(
            block_on(ToolingScan::gather(&project, None)),
            ToolingScan::Unreadable { .. }
        ));
    }
}
