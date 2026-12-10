use std::path::Path;

use clarinet_files::tooling::{
    CliInstall, Host, ToolingReport, ToolingScan, Version, VERSION_CHECK_OPT_OUT_ENV,
};

/// `None` when the check is disabled.
pub fn cli_host() -> Option<Host> {
    if std::env::var(VERSION_CHECK_OPT_OUT_ENV).as_deref() == Ok("1") {
        return None;
    }
    let version = Version::parse(env!("CARGO_PKG_VERSION")).expect("crate versions are semver");
    let install = std::env::current_exe()
        .map(|executable| CliInstall::from(executable.as_path()))
        .unwrap_or(CliInstall::Unknown);
    Some(Host::Cli { version, install })
}

pub fn warn_on_tooling_skew(manifest_location: &Path) {
    let Some(host) = cli_host() else {
        return;
    };
    // A relative path has no parents to search.
    let Ok(manifest_location) = std::path::absolute(manifest_location) else {
        return;
    };
    let Some(project_dir) = manifest_location.parent() else {
        return;
    };
    let scan =
        hiro_system_kit::create_basic_runtime().block_on(ToolingScan::gather(project_dir, None));
    let report = ToolingReport::new(host, &scan);
    if !report.is_empty() {
        eprintln!("{} {report}", yellow!("warning:"));
    }
}
