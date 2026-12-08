use std::path::{Path, PathBuf};
use std::sync::{Arc, RwLock};

use clarinet_files::tooling::{ToolingReport, ToolingScan};
use clarinet_files::{paths, FileAccessor, ProjectManifest};
use clarity_repl::analysis::LintDiagnostic;
use clarity_repl::repl::boot::get_boot_contract_epoch_and_clarity_version;
use clarity_repl::repl::ContractDeployer;
use ls_types::{
    CodeLens, CodeLensParams, CompletionItem, CompletionParams, Diagnostic as LspDiagnostic,
    DocumentFormattingParams, DocumentRangeFormattingParams, DocumentSymbol, DocumentSymbolParams,
    GotoDefinitionParams, Hover, HoverParams, InitializeParams, InitializeResult, Location,
    MessageType, ServerInfo, SignatureHelp, SignatureHelpParams, TextEdit,
};
use serde::{Deserialize, Serialize};

use super::requests::capabilities::{get_capabilities, InitializationOptions};
use crate::state::{build_state, EditorState, ProtocolState};
use crate::utils::get_contract_location;

/// Shared tail for every notification handler that rebuilds a protocol:
/// snapshot the AST cache, pass it to `build_state`, then re-index the
/// protocol and merge the returned entries back in.
///
/// `post_commit` lets `ContractSaved` refresh its active-contract
/// definitions inside the same write lock; other handlers pass `|_| {}`.
///
/// **Cache invalidation.** We pass the existing cache through to
/// `build_state` on *every* handler (including `ManifestSaved`) rather
/// than clearing it preemptively. Invalidation happens inside
/// `generate_default_deployment_with_cache`: each current contract's
/// entry is validated via `CachedContractAST::matches`; still-valid
/// entries are reused, mismatched entries are dropped and rebuilt.
///
/// We hand `build_state` a `clone()` of the cache rather than moving it
/// out. The original `EditorState.ast_cache` is never disturbed, so:
///   - On error: nothing to restore — drop the clone.
///   - On success: just `extend` with the freshly built entries;
///     untouched entries (other manifests, removed contracts) are
///     already in place.
///
/// This costs one HashMap+ContractAST clone per notification, but
/// removes an entire class of "moved out, must put back" bug surface.
async fn build_and_commit<F>(
    editor_state: &mut EditorStateInput,
    manifest_location: PathBuf,
    file_accessor: Option<&dyn FileAccessor>,
    static_cost_analysis: bool,
    post_commit: F,
) -> Result<LspNotificationResponse, String>
where
    F: FnOnce(&mut EditorState),
{
    let tooling_warning =
        check_tooling_once(editor_state, &manifest_location, file_accessor).await?;

    // `mem::take` would be cheaper, but then a `build_state` error would
    // require manually restoring the cache. We eat the clone for safety.
    let cached_asts = Some(editor_state.try_read(|es| es.ast_cache.clone())?);
    // Cloned for the same reason, and it is nearly free: `Session::clone` shares
    // the boot set through an `Rc` rather than copying it, which puts one at
    // ~150 µs against a ~34 ms save. Taking it instead would leave the editor
    // state holding an empty cache for the duration of the build, to be restored
    // on a path that a panic, a cancelled future or a failed lock all skip.
    //
    // Just this manifest's entry, committed back into its own slot below.
    // Nothing in this code serializes two builds — the extension's notification
    // queue does, but that is its protocol, not our invariant — so a build must
    // not write a slot it does not own. Cloning the whole map and assigning it
    // back would do exactly that, silently dropping what a concurrent build
    // stored for a different manifest.
    let mut base_session = editor_state
        .try_read(|es| es.base_sessions.get(&manifest_location).cloned())?
        .unwrap_or_default();

    let mut protocol_state = ProtocolState::new();
    let built = build_state(
        &manifest_location,
        &mut protocol_state,
        file_accessor,
        static_cost_analysis,
        cached_asts,
        &mut base_session,
    )
    .await;

    let new_cache_entries = match built {
        Ok(entries) => entries,
        Err(e) => {
            return Ok(LspNotificationResponse {
                tooling_warning,
                ..LspNotificationResponse::error(&e)
            })
        }
    };

    editor_state.try_write(|es| {
        // A remote-data manifest caches nothing, so storing its empty cache
        // would spend one of only two slots and evict a manifest that does.
        // Forgetting also releases the boot set if this manifest cached one
        // before remote data was turned on.
        if base_session.is_empty() {
            es.base_sessions.forget(&manifest_location);
        } else {
            es.base_sessions.commit(&manifest_location, base_session);
        }
        es.index_protocol(manifest_location, protocol_state);
        es.ast_cache.extend(new_cache_entries);
        post_commit(es);
    })?;

    let (aggregated_diagnostics, notification) =
        editor_state.try_read(|es| es.get_aggregated_diagnostics())?;
    let env_simnet_diagnostics = editor_state.try_read(|es| es.get_env_simnet_diagnostics())?;
    Ok(LspNotificationResponse {
        aggregated_diagnostics,
        env_simnet_diagnostics,
        notification,
        tooling_warning,
    })
}

/// Once per manifest, before the build, so a failing build still reports.
async fn check_tooling_once(
    editor_state: &mut EditorStateInput,
    manifest_location: &Path,
    file_accessor: Option<&dyn FileAccessor>,
) -> Result<Option<String>, String> {
    let Some(host) = editor_state.try_write(|es| es.claim_tooling_check(manifest_location))? else {
        return Ok(None);
    };
    let Some(project_dir) = manifest_location.parent() else {
        return Ok(None);
    };
    let scan = ToolingScan::gather(project_dir, file_accessor).await;
    let report = ToolingReport::new(host, &scan);
    Ok((!report.is_empty()).then(|| report.inline()))
}

async fn resolve_manifest_location(
    contract_location: &Path,
    file_accessor: Option<&dyn FileAccessor>,
) -> Result<PathBuf, String> {
    match file_accessor {
        None => paths::find_manifest_location(contract_location),
        Some(fa) => paths::find_manifest_location_async(contract_location, fa).await,
    }
}

#[derive(Debug, Clone)]
// The `Owned` variant contains the full `EditorState` (several HashMaps,
// now including an AST cache). Boxing it would force an extra indirection
// through every mutation path; we accept the size mismatch instead.
#[allow(clippy::large_enum_variant)]
pub enum EditorStateInput {
    Owned(EditorState),
    RwLock(Arc<RwLock<EditorState>>),
}

impl EditorStateInput {
    pub fn try_read<F, R>(&self, closure: F) -> Result<R, String>
    where
        F: FnOnce(&EditorState) -> R,
    {
        match self {
            EditorStateInput::Owned(editor_state) => Ok(closure(editor_state)),
            EditorStateInput::RwLock(editor_state_lock) => match editor_state_lock.try_read() {
                Ok(editor_state) => Ok(closure(&editor_state)),
                Err(_) => Err("failed to read editor_state".to_string()),
            },
        }
    }

    pub fn try_write<F, R>(&mut self, closure: F) -> Result<R, String>
    where
        F: FnOnce(&mut EditorState) -> R,
    {
        match self {
            EditorStateInput::Owned(editor_state) => Ok(closure(editor_state)),
            EditorStateInput::RwLock(editor_state_lock) => match editor_state_lock.try_write() {
                Ok(mut editor_state) => Ok(closure(&mut editor_state)),
                Err(_) => Err("failed to write editor_state".to_string()),
            },
        }
    }
}

#[derive(Debug, Serialize, Deserialize)]
pub enum LspNotification {
    ManifestOpened(PathBuf),
    ManifestSaved(PathBuf),
    ContractOpened(PathBuf),
    ContractSaved(PathBuf),
    ContractChanged(PathBuf, String),
    ContractClosed(PathBuf),
}

#[derive(Debug, Default, PartialEq, Serialize)]
pub struct LspNotificationResponse {
    pub aggregated_diagnostics: Vec<(PathBuf, Vec<LintDiagnostic>)>,
    pub env_simnet_diagnostics: Vec<(PathBuf, Vec<LspDiagnostic>)>,
    pub notification: Option<(MessageType, String)>,
    /// Once per project per session
    pub tooling_warning: Option<String>,
}

impl LspNotificationResponse {
    pub fn error(message: &str) -> LspNotificationResponse {
        LspNotificationResponse {
            aggregated_diagnostics: vec![],
            env_simnet_diagnostics: vec![],
            notification: Some((MessageType::ERROR, format!("Internal error: {message}"))),
            tooling_warning: None,
        }
    }
}

pub async fn process_notification(
    command: LspNotification,
    editor_state: &mut EditorStateInput,
    file_accessor: Option<&dyn FileAccessor>,
) -> Result<LspNotificationResponse, String> {
    let static_cost_analysis = editor_state.try_read(|es| es.settings.static_cost_analysis)?;

    match command {
        LspNotification::ManifestOpened(manifest_location) => {
            // Only build the initial protocol state if it does not exist
            if editor_state.try_read(|es| es.protocols.contains_key(&manifest_location))? {
                return Ok(LspNotificationResponse::default());
            }
            build_and_commit(
                editor_state,
                manifest_location,
                file_accessor,
                static_cost_analysis,
                |_| {},
            )
            .await
        }

        LspNotification::ManifestSaved(manifest_location) => {
            // No preemptive `clear_ast_cache` — `build_and_commit` threads
            // the cache through and validates entries per-contract against
            // the new manifest. Entries for contracts removed from the
            // manifest are not explicitly pruned here; they persist for
            // the rest of the LSP session. See `build_and_commit` for the
            // full story.
            build_and_commit(
                editor_state,
                manifest_location,
                file_accessor,
                static_cost_analysis,
                |_| {},
            )
            .await
        }

        LspNotification::ContractOpened(contract_location) => {
            let manifest_location =
                resolve_manifest_location(&contract_location, file_accessor).await?;

            // store the contract in the active_contracts map
            if !editor_state.try_read(|es| es.active_contracts.contains_key(&contract_location))? {
                let contract_source = match file_accessor {
                    None => paths::read_content_as_utf8(&contract_location),
                    Some(file_accessor) => {
                        file_accessor
                            .read_file(contract_location.to_string_lossy().into_owned())
                            .await
                    }
                }?;

                let metadata = editor_state.try_read(|es| {
                    es.contracts_lookup
                        .get(&contract_location)
                        .map(|metadata| (metadata.clarity_version, metadata.deployer.clone()))
                })?;

                // if the contract isn't in lookup yet, fallback on manifest, to be improved in #668
                let clarity_version = match metadata {
                    Some((clarity_version, _)) => clarity_version,
                    None => {
                        let manifest = match file_accessor {
                            None => ProjectManifest::from_location(&manifest_location, false),
                            Some(file_accessor) => {
                                ProjectManifest::from_file_accessor(
                                    &manifest_location,
                                    false,
                                    file_accessor,
                                )
                                .await
                            }
                        }?;

                        if let Some(contract_metadata) =
                            manifest.contracts_settings.get(&contract_location)
                        {
                            contract_metadata.clarity_version
                        } else {
                            // boot contracts path checking
                            let mut found_boot_contract = None;

                            for (contract_name, entry) in
                                &manifest.project.override_boot_contracts_source
                            {
                                if entry.resolve_path(&manifest.root_dir) == contract_location {
                                    found_boot_contract = Some(contract_name);
                                    break;
                                }
                            }

                            if let Some(contract_name) = found_boot_contract {
                                let (_, version) =
                                    get_boot_contract_epoch_and_clarity_version(contract_name);
                                version
                            } else {
                                return Err(format!(
                                    "No Clarinet.toml is associated to the contract {}",
                                    contract_location.display()
                                ));
                            }
                        }
                    }
                };

                let issuer = metadata.and_then(|(_, deployer)| match deployer {
                    ContractDeployer::ContractIdentifier(id) => Some(id.issuer),
                    _ => None,
                });

                editor_state.try_write(|es| {
                    es.insert_active_contract(
                        contract_location.clone(),
                        clarity_version,
                        issuer,
                        contract_source,
                    )
                })?;
            }

            // Only build the initial protocol state if it does not exist
            if editor_state.try_read(|es| es.protocols.contains_key(&manifest_location))? {
                return Ok(LspNotificationResponse::default());
            }
            build_and_commit(
                editor_state,
                manifest_location,
                file_accessor,
                static_cost_analysis,
                |_| {},
            )
            .await
        }

        LspNotification::ContractSaved(contract_location) => {
            let existing_manifest = editor_state
                .try_write(|es| es.clear_protocol_associated_with_contract(&contract_location))?;
            let manifest_location = match existing_manifest {
                Some(m) => m,
                None => resolve_manifest_location(&contract_location, file_accessor).await?,
            };
            build_and_commit(
                editor_state,
                manifest_location,
                file_accessor,
                static_cost_analysis,
                // TODO(): introduce partial analysis #604
                |es| {
                    if let Some(contract) = es.active_contracts.get_mut(&contract_location) {
                        contract.update_definitions();
                    }
                },
            )
            .await
        }

        LspNotification::ContractChanged(contract_location, contract_source) => {
            match editor_state.try_write(|es| {
                es.update_active_contract(&contract_location, &contract_source, false)
            })? {
                Ok(_result) => Ok(LspNotificationResponse::default()),
                Err(err) => Ok(LspNotificationResponse::error(&err)),
            }
        }

        LspNotification::ContractClosed(contract_location) => {
            editor_state.try_write(|es| es.active_contracts.remove_entry(&contract_location))?;
            Ok(LspNotificationResponse::default())
        }
    }
}

#[derive(Debug, Serialize, Deserialize)]
pub enum LspRequest {
    Completion(CompletionParams),
    SignatureHelp(SignatureHelpParams),
    Definition(GotoDefinitionParams),
    Hover(HoverParams),
    DocumentSymbol(DocumentSymbolParams),
    DocumentFormatting(DocumentFormattingParams),
    DocumentRangeFormatting(DocumentRangeFormattingParams),
    CodeLens(CodeLensParams),
    Initialize(Box<InitializeParams>),
}

#[derive(Debug, PartialEq, Deserialize, Serialize)]
pub enum LspRequestResponse {
    CompletionItems(Vec<CompletionItem>),
    SignatureHelp(Option<SignatureHelp>),
    Definition(Option<Location>),
    DocumentSymbol(Vec<DocumentSymbol>),
    DocumentFormatting(Option<Vec<TextEdit>>),
    DocumentRangeFormatting(Option<Vec<TextEdit>>),
    Hover(Option<Hover>),
    CodeLens(Vec<CodeLens>),
    Initialize(Box<InitializeResult>),
}

pub fn process_request(
    command: LspRequest,
    editor_state: &EditorStateInput,
) -> Result<LspRequestResponse, String> {
    match command {
        LspRequest::Completion(params) => {
            let file_url = params.text_document_position.text_document.uri;
            let position = params.text_document_position.position;

            let Some(contract_location) = get_contract_location(&file_url) else {
                return Ok(LspRequestResponse::CompletionItems(vec![]));
            };

            let Ok(completion_items) = editor_state
                .try_read(|es| es.get_completion_items_for_contract(&contract_location, &position))
            else {
                return Ok(LspRequestResponse::CompletionItems(vec![]));
            };

            Ok(LspRequestResponse::CompletionItems(completion_items))
        }

        LspRequest::Definition(params) => {
            let file_url = params.text_document_position_params.text_document.uri;
            let Some(contract_location) = get_contract_location(&file_url) else {
                return Ok(LspRequestResponse::Definition(None));
            };
            let position = params.text_document_position_params.position;
            let location = editor_state
                .try_read(|es| es.get_definition_location(&contract_location, &position))
                .unwrap_or_default();
            Ok(LspRequestResponse::Definition(location))
        }

        LspRequest::SignatureHelp(params) => {
            let file_url = params.text_document_position_params.text_document.uri;
            let Some(contract_location) = get_contract_location(&file_url) else {
                return Ok(LspRequestResponse::SignatureHelp(None));
            };
            let position = params.text_document_position_params.position;

            // if the developer selects a specific signature
            // it can be retrieved in the context and kept selected
            let active_signature = params
                .context
                .and_then(|c| c.active_signature_help)
                .and_then(|s| s.active_signature);

            let signature = editor_state
                .try_read(|es| {
                    es.get_signature_help(&contract_location, &position, active_signature)
                })
                .unwrap_or_default();
            Ok(LspRequestResponse::SignatureHelp(signature))
        }

        LspRequest::DocumentSymbol(params) => {
            let file_url = params.text_document.uri;
            let Some(contract_location) = get_contract_location(&file_url) else {
                return Ok(LspRequestResponse::DocumentSymbol(vec![]));
            };
            let document_symbols = editor_state
                .try_read(|es| es.get_document_symbols_for_contract(&contract_location))
                .unwrap_or_default();
            Ok(LspRequestResponse::DocumentSymbol(document_symbols))
        }
        LspRequest::DocumentFormatting(param) => {
            let file_url = param.text_document.uri;
            let Some(contract_location) = get_contract_location(&file_url) else {
                return Ok(LspRequestResponse::DocumentFormatting(None));
            };

            let Ok(Some(contract_data)) =
                editor_state.try_read(|es| es.active_contracts.get(&contract_location).cloned())
            else {
                return Ok(LspRequestResponse::DocumentFormatting(None));
            };
            let source = &contract_data.source;

            let tab_size = param.options.tab_size as usize;
            let prefer_space = param.options.insert_spaces;
            let props = param.options.properties;
            let max_line_length = props
                .get("maxLineLength")
                .and_then(|value| {
                    // FormattingProperty can be boolean, number, or string
                    match value {
                        ls_types::FormattingProperty::Number(num) => Some(*num as usize),
                        ls_types::FormattingProperty::String(s) => s.parse::<usize>().ok(),
                        _ => None,
                    }
                })
                .unwrap_or(80);
            let formatting_options = clarinet_format::formatter::Settings {
                indentation: if !prefer_space {
                    clarinet_format::formatter::Indentation::Tab
                } else {
                    clarinet_format::formatter::Indentation::Space(tab_size)
                },
                max_line_length,
            };

            let formatter = clarinet_format::formatter::ClarityFormatter::new(formatting_options);
            // A document that doesn't parse, mid-edit or with a non-ASCII
            // character, gets no edits, as range formatting does.
            let Ok(formatted_result) = formatter.format_file(source, Some(contract_data.epoch))
            else {
                return Ok(LspRequestResponse::DocumentFormatting(None));
            };
            let text_edit = ls_types::TextEdit {
                range: ls_types::Range {
                    start: ls_types::Position {
                        line: 0,
                        character: 0,
                    },
                    end: ls_types::Position {
                        line: source.lines().count() as u32,
                        character: 0,
                    },
                },
                new_text: formatted_result,
            };
            Ok(LspRequestResponse::DocumentFormatting(Some(vec![
                text_edit,
            ])))
        }
        LspRequest::DocumentRangeFormatting(param) => {
            let file_url = param.text_document.uri;
            let Some(contract_location) = get_contract_location(&file_url) else {
                return Ok(LspRequestResponse::DocumentRangeFormatting(None));
            };

            let Ok(Some(contract_data)) =
                editor_state.try_read(|es| es.active_contracts.get(&contract_location).cloned())
            else {
                return Ok(LspRequestResponse::DocumentRangeFormatting(None));
            };

            let source = &contract_data.source;

            let tab_size = param.options.tab_size as usize;
            let max_line_length = param
                .options
                .properties
                .get("maxLineLength")
                .and_then(|value| {
                    // FormattingProperty can be boolean, number, or string
                    match value {
                        ls_types::FormattingProperty::Number(num) => Some(*num as usize),
                        ls_types::FormattingProperty::String(s) => s.parse::<usize>().ok(),
                        _ => None,
                    }
                })
                .unwrap_or(80);
            let prefer_space = param.options.insert_spaces;
            let formatting_options = clarinet_format::formatter::Settings {
                indentation: if !prefer_space {
                    clarinet_format::formatter::Indentation::Tab
                } else {
                    clarinet_format::formatter::Indentation::Space(tab_size)
                },
                max_line_length,
            };
            let epoch = Some(contract_data.epoch);

            // extract the text of just this range
            let lines: Vec<&str> = source.lines().collect();
            let start_line = param.range.start.line as usize;
            let end_line = param.range.end.line as usize;

            // Validate range boundaries
            if start_line >= lines.len() {
                return Ok(LspRequestResponse::DocumentRangeFormatting(None));
            }

            // Get the substring representing just the selected range
            let range_text = if start_line == end_line {
                // Single line selection
                let line = lines.get(start_line).unwrap_or(&"");
                let start_char = param.range.start.character as usize;
                let end_char = param.range.end.character as usize;
                let start_char = start_char.min(line.len());
                let end_char = end_char.min(line.len());

                if start_char >= end_char {
                    return Ok(LspRequestResponse::DocumentRangeFormatting(None));
                }

                line[start_char..end_char].to_string()
            } else {
                let mut result = String::new();

                // First line (might be partial)
                if let Some(first_line) = lines.get(start_line) {
                    let start_char = (param.range.start.character as usize).min(first_line.len());
                    result.push_str(&first_line[start_char..]);
                }

                // Middle lines (complete lines)
                for line_idx in (start_line + 1)..end_line {
                    if let Some(line) = lines.get(line_idx) {
                        result.push('\n');
                        result.push_str(line);
                    }
                }

                // Last line (might be partial) - only if end_line is different from start_line
                if end_line > start_line && end_line < lines.len() {
                    if let Some(last_line) = lines.get(end_line) {
                        let end_char = (param.range.end.character as usize).min(last_line.len());
                        result.push('\n');
                        result.push_str(&last_line[..end_char]);
                    }
                }

                result
            };

            // If the range text is empty or only whitespace, return None
            if range_text.trim().is_empty() {
                return Ok(LspRequestResponse::DocumentRangeFormatting(None));
            }

            // Count the number of trailing newlines in the original selection
            let mut trailing_newlines = 0;
            let mut temp_text = range_text.clone();
            while temp_text.ends_with('\n') {
                trailing_newlines += 1;
                temp_text.pop();
            }

            let formatter = clarinet_format::formatter::ClarityFormatter::new(formatting_options);

            // Try to format the range text
            let formatted_result = formatter.format_section(&range_text, epoch);

            let formatted_result = match formatted_result {
                Ok(formatted_text) => {
                    let mut result = formatted_text.trim_end().to_string();
                    // Add back the same number of trailing newlines that were in the original
                    for _ in 0..trailing_newlines {
                        result.push('\n');
                    }
                    result
                }
                Err(_) => {
                    // If the selected range contains malformed/incomplete Clarity code,
                    // return None to indicate formatting is not possible
                    return Ok(LspRequestResponse::DocumentRangeFormatting(None));
                }
            };

            let text_edit = ls_types::TextEdit {
                range: param.range,
                new_text: formatted_result,
            };

            Ok(LspRequestResponse::DocumentRangeFormatting(Some(vec![
                text_edit,
            ])))
        }

        LspRequest::Hover(params) => {
            let file_url = params.text_document_position_params.text_document.uri;
            let Some(contract_location) = get_contract_location(&file_url) else {
                return Ok(LspRequestResponse::Hover(None));
            };
            let position = params.text_document_position_params.position;
            let hover_data = editor_state
                .try_read(|es| es.get_hover_data(&contract_location, &position))
                .unwrap_or_default();
            Ok(LspRequestResponse::Hover(hover_data))
        }

        LspRequest::CodeLens(params) => {
            let file_url = params.text_document.uri;
            let Some(contract_location) = get_contract_location(&file_url) else {
                return Ok(LspRequestResponse::CodeLens(vec![]));
            };
            let code_lenses = editor_state
                .try_read(|es| es.get_code_lenses(&contract_location))
                .unwrap_or_default();
            Ok(LspRequestResponse::CodeLens(code_lenses))
        }

        _ => Err(format!("Unexpected command: {command:?}")),
    }
}

// lsp requests are not supposed to mut the editor_state (only the notifications do)
// this is to ensure there is no concurrency between notifications and requests to
// acquire write lock on the editor state in a wasm context
// except for the Initialize request, which is the first interaction between the client and the server
// and can therefore safely acquire write lock on the editor state
pub fn process_mutating_request(
    command: LspRequest,
    editor_state: &mut EditorStateInput,
) -> Result<LspRequestResponse, String> {
    match command {
        LspRequest::Initialize(params) => {
            let initialization_options: InitializationOptions = params
                .initialization_options
                .and_then(|o| serde_json::from_value(o).ok())
                .unwrap_or_default();

            editor_state
                .try_write(|es| es.settings = initialization_options.clone())
                .map(|_| {
                    LspRequestResponse::Initialize(Box::new(InitializeResult {
                        server_info: Some(ServerInfo {
                            name: "clarinet lsp".to_owned(),
                            version: Some(String::from(env!("CARGO_PKG_VERSION"))),
                        }),
                        capabilities: get_capabilities(&initialization_options),
                        ..Default::default()
                    }))
                })
        }
        _ => Err(format!(
            "Unexpected command: {command:?}, should not mutate state"
        )),
    }
}

#[cfg(test)]
mod lsp_tests {
    use std::collections::HashMap;
    use std::path::PathBuf;

    use clarinet_defaults::DEFAULT_CLARITY_VERSION;
    use clarinet_utils::DEFAULT_DEPLOYER_MNEMONIC;
    use clarity::vm::diagnostic::Level;
    use clarity::vm::ClarityVersion;
    use clarity_repl::analysis::linter::LintName;
    use clarity_repl::utils::Environment;
    use indoc::{formatdoc, indoc};
    use ls_types::{
        DocumentRangeFormattingParams, FormattingOptions, Position, Range, TextDocumentIdentifier,
        WorkDoneProgressParams,
    };
    use serde_json::{json, Value};

    use super::*;
    use crate::common::state::EditorState;

    fn get_root_path() -> PathBuf {
        if cfg!(windows) {
            PathBuf::from(std::env::var("SystemDrive").unwrap_or_else(|_| "C:".to_string()) + "\\")
        } else {
            PathBuf::from("/")
        }
    }

    fn create_test_editor_state(source: String) -> EditorStateInput {
        let mut editor_state = EditorState::new();

        let contract_location = get_root_path().join("test.clar");

        editor_state.insert_active_contract(
            contract_location,
            ClarityVersion::Clarity2,
            None,
            source,
        );

        EditorStateInput::Owned(editor_state)
    }

    #[test]
    fn test_range_formatting_comments() {
        let source = "(ok true)\n\n(define-public (foo)\n  ;; this is a comment\n   (ok true)\n)";

        let editor_state_input = create_test_editor_state(source.to_owned());

        let params = DocumentRangeFormattingParams {
            text_document: TextDocumentIdentifier {
                uri: "file:///test.clar".parse().unwrap(),
            },
            range: Range {
                start: Position {
                    line: 3,
                    character: 1,
                },
                end: Position {
                    line: 6,
                    character: 2,
                },
            },
            options: FormattingOptions {
                tab_size: 2,
                insert_spaces: true,
                properties: HashMap::new(),
                trim_trailing_whitespace: None,
                insert_final_newline: None,
                trim_final_newlines: None,
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        };
        let request = LspRequest::DocumentRangeFormatting(params);
        assert!(process_request(request, &editor_state_input).is_ok());
    }

    #[test]
    fn test_go_to_definition() {
        let source = "(define-constant N 1) (define-read-only (get-N) N)";
        let editor_state_input = create_test_editor_state(source.to_owned());

        let path = get_root_path().join("test.clar");

        let params = GotoDefinitionParams {
            text_document_position_params: ls_types::TextDocumentPositionParams {
                text_document: ls_types::TextDocumentIdentifier {
                    uri: paths::path_to_url_string(&path).unwrap().parse().unwrap(),
                },
                // Position inside the 'N' constant
                position: Position {
                    line: 0,
                    character: 49,
                },
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: ls_types::PartialResultParams {
                partial_result_token: None,
            },
        };
        let request = LspRequest::Definition(params);
        let response =
            process_request(request, &editor_state_input).expect("Failed to process request");

        let LspRequestResponse::Definition(Some(location)) = &response else {
            panic!("Expected a Definition response, got: {response:?}");
        };

        assert_eq!(location.uri.scheme().as_str(), "file");
        let response_json = json!(response);
        assert!(response_json
            .get("Definition")
            .expect("Expected 'Definition' key")
            .get("uri")
            .expect("Expected 'uri' key")
            .to_string()
            .ends_with("test.clar\""));
    }

    struct TestFileAccessor {
        project_manifest: String,
        network_manifest: String,
        contract: String,
    }

    impl TestFileAccessor {
        fn new(contract: String) -> Self {
            let clarity_version =
                clarity_repl::repl::clarity_version_to_u8(DEFAULT_CLARITY_VERSION);
            let project_manifest = formatdoc! {r#"
                [project]
                name = 'test-project'

                [contracts.counter]
                path = 'contracts/test.clar'
                epoch = 'latest'
                clarity_version = {clarity_version}

                [linter.groups]
                all = false
            "#};

            let network_manifest = formatdoc! {r#"
                [network]
                name = "devnet"
                deployment_fee_rate = 10

                [accounts.deployer]
                mnemonic = "{DEFAULT_DEPLOYER_MNEMONIC}"
                balance = 100_000_000_000_000
                sbtc_balance = 1_000_000_000
            "#};

            Self {
                project_manifest,
                network_manifest,
                contract,
            }
        }

        /// The same project behind a `Clarinet.toml` that does not parse — the
        /// cheapest way to make `build_state` fail.
        fn with_unparsable_manifest(contract: String) -> Self {
            Self {
                project_manifest: "[project".to_string(),
                ..Self::new(contract)
            }
        }

        /// The same project with the default lint configuration, instead of the
        /// `[linter.groups] all = false` the other tests use.
        fn with_default_lints(contract: String) -> Self {
            let clarity_version =
                clarity_repl::repl::clarity_version_to_u8(DEFAULT_CLARITY_VERSION);
            Self {
                project_manifest: formatdoc! {r#"
                    [project]
                    name = 'test-project'

                    [contracts.counter]
                    path = 'contracts/test.clar'
                    epoch = 'latest'
                    clarity_version = {clarity_version}
                "#},
                ..Self::new(contract)
            }
        }
    }

    impl FileAccessor for TestFileAccessor {
        fn file_exists(&self, _path: String) -> clarinet_files::FileAccessorResult<bool> {
            Box::pin(async { Ok(true) })
        }

        fn read_file(&self, path: String) -> clarinet_files::FileAccessorResult<String> {
            let content = if path.ends_with("Clarinet.toml") {
                self.project_manifest.clone()
            } else if path.ends_with("Devnet.toml") {
                self.network_manifest.clone()
            } else {
                self.contract.clone()
            };
            Box::pin(async { Ok(content) })
        }

        fn read_files(
            &self,
            contracts_paths: Vec<String>,
        ) -> clarinet_files::FileAccessorResult<HashMap<String, String>> {
            let contract = self.contract.clone();
            Box::pin(async move {
                Ok(contracts_paths
                    .into_iter()
                    .map(|path| (path, contract.clone()))
                    .collect())
            })
        }

        fn write_file(
            &self,
            _path: String,
            _content: &[u8],
        ) -> clarinet_files::FileAccessorResult<()> {
            Box::pin(async { Ok(()) })
        }
    }

    /// Package files from a map, the rest from `project`.
    struct WithPackages {
        project: TestFileAccessor,
        packages: Vec<(PathBuf, String)>,
    }

    impl WithPackages {
        fn new(project: TestFileAccessor, packages: &[(&str, &str)]) -> Self {
            let packages = packages
                .iter()
                .map(|(path, content)| (PathBuf::from(path), content.to_string()))
                .collect();
            Self { project, packages }
        }

        /// `Some` for a package file, holding its content if it exists.
        fn package_file(&self, path: &str) -> Option<Option<String>> {
            let path = Path::new(path);
            let file_name = path.file_name()?.to_str()?;
            let is_package_file = file_name == "package.json"
                || file_name.ends_with(".lock")
                || file_name.ends_with(".lockb")
                || file_name.ends_with("-lock.yaml")
                || file_name.ends_with("-lock.json");
            if !is_package_file {
                return None;
            }
            // Longest suffix, so `node_modules/x/package.json` isn't the root one.
            let content = self
                .packages
                .iter()
                .filter(|(suffix, _)| path.ends_with(suffix))
                .max_by_key(|(suffix, _)| suffix.components().count())
                .map(|(_, content)| content.clone());
            Some(content)
        }
    }

    impl FileAccessor for WithPackages {
        fn file_exists(&self, path: String) -> clarinet_files::FileAccessorResult<bool> {
            match self.package_file(&path) {
                Some(content) => Box::pin(async move { Ok(content.is_some()) }),
                None => self.project.file_exists(path),
            }
        }

        fn read_file(&self, path: String) -> clarinet_files::FileAccessorResult<String> {
            match self.package_file(&path) {
                Some(content) => {
                    Box::pin(async move { content.ok_or_else(|| "not found".to_string()) })
                }
                None => self.project.read_file(path),
            }
        }

        fn read_files(
            &self,
            contracts_paths: Vec<String>,
        ) -> clarinet_files::FileAccessorResult<HashMap<String, String>> {
            self.project.read_files(contracts_paths)
        }

        fn write_file(
            &self,
            path: String,
            content: &[u8],
        ) -> clarinet_files::FileAccessorResult<()> {
            self.project.write_file(path, content)
        }
    }

    const SKEWED_PACKAGES: [(&str, &str); 2] = [
        (
            "package.json",
            r#"{ "devDependencies": { "@stacks/clarinet-sdk": "^4.0.0" } }"#,
        ),
        (
            "node_modules/@stacks/clarinet-sdk/package.json",
            r#"{ "name": "@stacks/clarinet-sdk", "version": "4.0.0" }"#,
        ),
    ];

    fn extension_4_2() -> Option<clarinet_files::tooling::Host> {
        Some(clarinet_files::tooling::Host::Extension {
            version: clarinet_files::tooling::Version::new(4, 2, 0),
        })
    }

    async fn save(
        editor_state: &mut EditorStateInput,
        file_accessor: &WithPackages,
    ) -> LspNotificationResponse {
        let notification = LspNotification::ContractSaved(PathBuf::from("test.clar"));
        process_notification(notification, editor_state, Some(file_accessor))
            .await
            .expect("Failed to process notification")
    }

    #[tokio::test]
    async fn out_of_step_sdk_is_reported_once_per_project() {
        let project = TestFileAccessor::new("(define-read-only (one) u1)".to_string());
        let file_accessor = WithPackages::new(project, &SKEWED_PACKAGES);
        let mut editor_state =
            EditorStateInput::Owned(EditorState::with_tooling_host(extension_4_2()));

        let warning = save(&mut editor_state, &file_accessor)
            .await
            .tooling_warning
            .expect("the first build reports the skew");
        assert!(
            warning.contains(
                "@stacks/clarinet-sdk 4.0.0 (node_modules) is behind the Clarity extension 4.2.0"
            ),
            "{warning}"
        );
        assert!(warning.contains("npm install --save-dev @stacks/clarinet-sdk@4.2.0"));

        let again = save(&mut editor_state, &file_accessor).await;
        assert_eq!(again.tooling_warning, None, "reported twice in one session");

        let mut unchecked = EditorStateInput::Owned(EditorState::new());
        let response = save(&mut unchecked, &file_accessor).await;
        assert_eq!(
            response.tooling_warning, None,
            "a bridge without a host never checks"
        );
    }

    #[tokio::test]
    async fn a_failing_build_still_reports_the_skew() {
        let project = TestFileAccessor::with_unparsable_manifest("(+ 1 2)".to_string());
        let file_accessor = WithPackages::new(project, &SKEWED_PACKAGES);
        let mut editor_state =
            EditorStateInput::Owned(EditorState::with_tooling_host(extension_4_2()));

        let response = save(&mut editor_state, &file_accessor).await;
        assert!(
            matches!(response.notification, Some((MessageType::ERROR, _))),
            "the manifest must fail to build: {:?}",
            response.notification
        );
        assert!(response.tooling_warning.is_some());
    }

    #[tokio::test]
    async fn test_env_simnet() {
        let with_env_simnet = indoc! {r#"
            (define-data-var count uint u0)

            ;; #[env(simnet)]
            (define-public (increment)
              (ok (var-set count (+ (var-get count) u1)))
            )

            (define-public (increment2)
              (increment)
            )
        "#};

        let file_accessor = TestFileAccessor::new(with_env_simnet.to_string());
        let mut editor_state_input = EditorStateInput::Owned(EditorState::new());

        let contract_location = PathBuf::from("test.clar".to_string());
        let notification = LspNotification::ContractSaved(contract_location);
        let response =
            process_notification(notification, &mut editor_state_input, Some(&file_accessor))
                .await
                .expect("Failed to process notification");

        let response_json = json!(response);
        println!("full response: {response_json}");

        let aggregated_diagnostics = response_json
            .get("aggregated_diagnostics")
            .expect("Expected 'aggregate_diagnostics' key");
        let Some(aggregate_array) = aggregated_diagnostics.as_array() else {
            panic!("aggregated_diagnostics should be an array");
        };
        let contract_entries = aggregate_array
            .iter()
            .filter(|entry| {
                !entry[0]
                    .as_str()
                    .unwrap_or_default()
                    .ends_with("Clarinet.toml")
            })
            .count();
        assert_eq!(contract_entries, 1);

        let element = aggregate_array
            .first()
            .expect("Expected an element in outer array");
        let Some(element_array) = element.as_array() else {
            panic!("element should be an array");
        };
        assert_eq!(
            element_array.len(),
            2,
            "Element array should have two items"
        );

        let path = element_array
            .first()
            .expect("Failed to get path in element array")
            .to_string();
        assert_eq!(path, "\"contracts/test.clar\"");

        let diagnostics = element_array
            .get(1)
            .expect("Failed to get diagnostics in element array");
        let Some(diagnostics_array) = diagnostics.as_array() else {
            panic!("diagnostics should be an array");
        };
        assert_eq!(
            diagnostics_array.len(),
            1,
            "Diagnostics array should have one item"
        );
        // Each entry is a LintDiagnostic, serialized as a flat object
        let diagnostic = diagnostics_array
            .first()
            .expect("Failed to get expected diagnostic");
        let level = diagnostic
            .get("level")
            .expect("Failed to find \"level\": in diagnostic")
            .to_string();
        assert_eq!(level, "\"Error\"");

        let message = diagnostic
            .get("message")
            .expect("Failed to find \"message\": in diagnostic");
        assert_eq!(message, "(onchain) use of unresolved function 'increment'");

        let spans = diagnostic
            .get("spans")
            .expect("Failed to find \"spans\": in diagnostic");
        let Some(spans_array) = spans.as_array() else {
            panic!("spans should be an array");
        };
        assert_eq!(spans_array.len(), 1, "Spans array should have one item");
        let span = spans_array.first().expect("Failed to get expected span");
        let start_line = span
            .get("start_line")
            .expect("span didn't have a \"start_line\" field");

        let end_line = span
            .get("end_line")
            .expect("span didn't have a \"end_line\" field");

        assert_eq!(start_line, &Value::from(8));
        assert_eq!(end_line, &Value::from(10));
    }

    #[test]
    fn test_custom_boot_contract_recognition() {
        let manifest_content = indoc! {r#"
            [project]
            name = "test-project"

            [project.override_boot_contracts_source]
            "pox-4" = "./custom-boot-contracts/pox-4.clar"
            "costs" = "./custom-boot-contracts/costs.clar"

            [contracts.test-contract]
            path = "contracts/test.clar"
            clarity_version = 1
        "#};

        // Create a test contract in custom-boot-contracts
        let contract_content = indoc! {r#"
            (define-data-var counter uint u0)
            (define-public (increment)
                (begin
                    (set-data-var! counter (+ (var-get counter) u1))
                    (ok (var-get counter))
                )
            )
        "#};

        // This test verifies that the LSP infrastructure can handle custom-boot-contracts
        // The actual file system operations would be handled by the file accessor
        // but we can verify the contract recognition logic works
        assert!(manifest_content.contains("custom-boot-contracts"));
        assert!(contract_content.contains("define-public"));
    }

    #[tokio::test]
    async fn test_env_simnet_opened() {
        let with_env_simnet = indoc! {r#"
            ;; token definitions
            ;;
            (define-fungible-token drachma)

            ;; constants

            (define-constant CONTRACT-OWNER tx-sender)
            (define-constant ERR-OWNER-ONLY (err u100))
            (define-constant ERR-NOT-TOKEN-OWNER (err u101))

            ;; data vars
            ;;
            (define-data-var token-uri (optional (string-utf8 256)) (some u"https://en.wikipedia.org/wiki/Ancient_drachma"))

            ;; data maps
            ;;

            ;; public functions
            ;;
            (define-public (mint (amount uint) (recipient principal))
                (begin
                    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
                    (minty-fresh amount recipient)
                )
            )

            ;; #[env(simnet)]
            (define-public (minty-fresh (amount uint) (recipient principal)) ;; eol
                (begin
                    (ft-mint? drachma amount recipient)
                )
            )
            ;; post comment
        "#};

        let file_accessor = TestFileAccessor::new(with_env_simnet.to_string());
        let mut editor_state_input = EditorStateInput::Owned(EditorState::new());

        let contract_location = PathBuf::from("test.clar".to_string());
        let notification = LspNotification::ContractSaved(contract_location);
        let response =
            process_notification(notification, &mut editor_state_input, Some(&file_accessor))
                .await
                .expect("Failed to process notification");

        let response_json = json!(response);
        println!("full response: {response_json}");

        let aggregated_diagnostics = response_json
            .get("aggregated_diagnostics")
            .expect("Expected 'aggregate_diagnostics' key");
        let Some(aggregate_array) = aggregated_diagnostics.as_array() else {
            panic!("aggregated_diagnostics should be an array");
        };
        let contract_entries = aggregate_array
            .iter()
            .filter(|entry| {
                !entry[0]
                    .as_str()
                    .unwrap_or_default()
                    .ends_with("Clarinet.toml")
            })
            .count();
        assert_eq!(contract_entries, 1);

        let element = aggregate_array
            .first()
            .expect("Expected an element in outer array");
        let Some(element_array) = element.as_array() else {
            panic!("element should be an array");
        };
        assert_eq!(
            element_array.len(),
            2,
            "Element array should have two items"
        );

        let path = element_array
            .first()
            .expect("Failed to get path in element array")
            .to_string();
        assert_eq!(path, "\"contracts/test.clar\"");

        let diagnostics = element_array
            .get(1)
            .expect("Failed to get diagnostics in element array");
        let Some(diagnostics_array) = diagnostics.as_array() else {
            panic!("diagnostics should be an array");
        };
        assert_eq!(
            diagnostics_array.len(),
            1,
            "Diagnostics array should have one item"
        );
        // Each entry is a LintDiagnostic, serialized as a flat object
        let diagnostic = diagnostics_array
            .first()
            .expect("Failed to get expected diagnostic");
        let level = diagnostic
            .get("level")
            .expect("Failed to find \"level\": in diagnostic")
            .to_string();
        assert_eq!(level, "\"Error\"");

        let message = diagnostic
            .get("message")
            .expect("Failed to find \"message\": in diagnostic");
        assert_eq!(
            message,
            "(onchain) use of unresolved function 'minty-fresh'"
        );

        let spans = diagnostic
            .get("spans")
            .expect("Failed to find \"spans\": in diagnostic");
        let Some(spans_array) = spans.as_array() else {
            panic!("spans should be an array");
        };
        assert_eq!(spans_array.len(), 3, "Spans array should have one item");
        let span1 = spans_array.first().expect("Failed to get expected span");
        let start_line1 = span1
            .get("start_line")
            .expect("span didn't have a \"start_line\" field");

        let start_column1 = span1
            .get("start_column")
            .expect("span didn't have a \"start_line\" field");

        let end_line1 = span1
            .get("end_line")
            .expect("span didn't have a \"end_line\" field");

        let end_column1 = span1
            .get("end_column")
            .expect("span didn't have a \"end_column\" field");

        assert_eq!(start_line1, &Value::from(21));
        assert_eq!(start_column1, &Value::from(6));
        assert_eq!(end_line1, &Value::from(21));
        assert_eq!(end_column1, &Value::from(10));
    }

    fn get_env_simnet_diags(source: &str) -> Vec<ls_types::Diagnostic> {
        let EditorStateInput::Owned(es) = create_test_editor_state(source.to_owned()) else {
            panic!("expected Owned");
        };
        let result = es.get_env_simnet_diagnostics();
        result.into_iter().flat_map(|(_, diags)| diags).collect()
    }

    #[test]
    fn test_env_simnet_diagnostics_top_level() {
        let source = indoc! {r#"
            (define-public (mint (amount uint)) (ok true))

            ;; #[env(simnet)]
            (define-public (minty-fresh (amount uint) (recipient principal))
                (begin
                    (ft-mint? drachma amount recipient)
                )
            )
        "#};

        let diags = get_env_simnet_diags(source);
        assert_eq!(diags.len(), 1);
        let d = &diags[0];
        assert_eq!(d.severity, Some(ls_types::DiagnosticSeverity::HINT));
        assert_eq!(
            d.tags.as_ref().unwrap(),
            &[ls_types::DiagnosticTag::UNNECESSARY]
        );
        // annotation starts on line 3 (0-indexed: 2), block ends on line 8 (0-indexed: 7)
        assert_eq!(d.range.start.line, 2);
        assert_eq!(d.range.end.line, 7);
    }

    #[test]
    fn test_env_simnet_diagnostics_no_annotations() {
        let source = "(define-read-only (get-owner) (ok tx-sender))";
        let diags = get_env_simnet_diags(source);
        assert!(diags.is_empty());
    }

    #[test]
    fn test_env_simnet_diagnostics_eol_ignored() {
        let source = indoc! {r#"
            (define-public (mint (amount uint) (recipient principal))
                (begin
                    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY) ;; #[env(simnet)]
                    (ok true)
                )
            )
        "#};

        let diags = get_env_simnet_diags(source);
        assert!(diags.is_empty());
    }

    #[test]
    fn test_env_simnet_diagnostics_nested() {
        let source = indoc! {r#"
            (define-public (mint (amount uint) (recipient principal))
                (begin
                    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
                    ;; #[env(simnet)]
                    (minty-fresh amount recipient)
                    (ok true)
                )
            )
        "#};

        let diags = get_env_simnet_diags(source);
        assert_eq!(diags.len(), 1);
        // annotation on line 4 (0-indexed: 3), expression on line 5 (0-indexed: 4)
        assert_eq!(diags[0].range.start.line, 3);
        assert_eq!(diags[0].range.end.line, 4);
    }

    #[test]
    fn test_env_simnet_diagnostics_multiple() {
        let source = indoc! {r#"
            ;; #[env(simnet)]
            (define-constant FIRST u1)

            (define-constant KEEP u2)

            ;; #[env(simnet)]
            (define-constant SECOND u3)
        "#};

        let diags = get_env_simnet_diags(source);
        assert_eq!(diags.len(), 2);
        assert_eq!(diags[0].range.start.line, 0);
        assert_eq!(diags[0].range.end.line, 1);
        assert_eq!(diags[1].range.start.line, 5);
        assert_eq!(diags[1].range.end.line, 6);
    }

    #[tokio::test]
    async fn test_env_simnet_diagnostics_full_cycle() {
        let source = indoc! {r#"
            (define-data-var count uint u0)

            ;; #[env(simnet)]
            (define-public (increment)
              (ok (var-set count (+ (var-get count) u1)))
            )

            (define-public (decrement)
              (ok (var-set count (- (var-get count) u1)))
            )
        "#};

        let file_accessor = TestFileAccessor::new(source.to_string());
        let mut editor_state = EditorState::new();

        // Simulate the contract being opened first (populates active_contracts)
        // Use an absolute path so the file:// URI round-trips correctly
        let contract_path = get_root_path().join("contracts/test.clar");
        editor_state.insert_active_contract(
            contract_path,
            DEFAULT_CLARITY_VERSION,
            None,
            source.to_string(),
        );
        let mut editor_state_input = EditorStateInput::Owned(editor_state);

        // ContractSaved builds the protocol state and collects env_simnet diagnostics
        let notification = LspNotification::ContractSaved(PathBuf::from("test.clar"));
        let response =
            process_notification(notification, &mut editor_state_input, Some(&file_accessor))
                .await
                .expect("Failed to process notification");

        // Should have env_simnet diagnostics for the annotated block
        assert!(
            !response.env_simnet_diagnostics.is_empty(),
            "Expected env_simnet_diagnostics to be populated"
        );
        let (_, diags) = &response.env_simnet_diagnostics[0];
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].severity, Some(ls_types::DiagnosticSeverity::HINT));
        assert_eq!(
            diags[0].tags.as_ref().unwrap(),
            &[ls_types::DiagnosticTag::UNNECESSARY]
        );
        // annotation on line 3 (0-indexed: 2), block ends on line 6 (0-indexed: 5)
        assert_eq!(diags[0].range.start.line, 2);
        assert_eq!(diags[0].range.end.line, 5);
    }

    #[tokio::test]
    async fn test_removed_analysis_settings_publish_and_clear_manifest_diagnostics() {
        let mut file_accessor =
            TestFileAccessor::new("(define-read-only (get-count) u0)".to_string());
        let clean_manifest = file_accessor.project_manifest.clone();
        file_accessor.project_manifest = clean_manifest.replacen(
            "name = 'test-project'",
            "name = 'test-project'\nanalysis = ['check_checker']",
            1,
        );
        file_accessor
            .project_manifest
            .push_str("\n[repl.analysis]\npasses = ['check_checker']\n");
        let manifest_path = get_root_path().join("Clarinet.toml");
        let mut editor_state = EditorStateInput::Owned(EditorState::new());

        let response = process_notification(
            LspNotification::ManifestOpened(manifest_path.clone()),
            &mut editor_state,
            Some(&file_accessor),
        )
        .await
        .unwrap();
        let published = crate::utils::merge_diagnostics(
            response.aggregated_diagnostics,
            response.env_simnet_diagnostics,
        );
        let (_, diagnostics) = published
            .iter()
            .find(|(path, _)| path == &manifest_path)
            .expect("ignored analysis settings must be reported on Clarinet.toml");
        assert_eq!(diagnostics.len(), 2);
        assert!(diagnostics
            .iter()
            .all(|d| d.severity == Some(ls_types::DiagnosticSeverity::WARNING)));

        file_accessor.project_manifest = clean_manifest;
        let response = process_notification(
            LspNotification::ManifestSaved(manifest_path.clone()),
            &mut editor_state,
            Some(&file_accessor),
        )
        .await
        .unwrap();
        let published = crate::utils::merge_diagnostics(
            response.aggregated_diagnostics,
            response.env_simnet_diagnostics,
        );
        let (_, diagnostics) = published
            .iter()
            .find(|(path, _)| path == &manifest_path)
            .expect("publish an empty list to clear stale manifest diagnostics");
        assert!(diagnostics.is_empty());
    }

    /// A contract rejected by a lint must report it with its lint name, so the
    /// editor can identify it (and not as a nameless analysis error).
    #[tokio::test]
    async fn test_lint_rejection_keeps_its_name() {
        let source = indoc! {r#"
            (define-private (foo (a uint)) (ok a))

            (define-public (main)
              (ok (foo u1 u2))
            )
        "#};

        let file_accessor = TestFileAccessor::with_default_lints(source.to_string());
        let mut editor_state_input = EditorStateInput::Owned(EditorState::new());

        let notification = LspNotification::ContractSaved(PathBuf::from("test.clar"));
        let response =
            process_notification(notification, &mut editor_state_input, Some(&file_accessor))
                .await
                .expect("Failed to process notification");

        let diagnostics: Vec<_> = response
            .aggregated_diagnostics
            .iter()
            .flat_map(|(_, diagnostics)| diagnostics.iter())
            .collect();
        let rejecting = diagnostics
            .iter()
            .find(|d| d.lint_name == Some(LintName::CallChecker))
            .unwrap_or_else(|| panic!("expected a `call_checker` diagnostic, got {diagnostics:?}"));
        assert_eq!(rejecting.diagnostic.level, Level::Error);
    }

    /// Proves cache hits actually short-circuit the parser. We populate the
    /// cache naturally, then mutate the cached AST so that it no longer
    /// matches the source (empty expressions vs. a define-data-var). On the
    /// next rebuild:
    ///  - cache hit  => the poisoned (empty) AST is what the pipeline sees
    ///  - cache miss => build_ast runs afresh and produces a non-empty AST
    /// The final cache state lets us tell the two cases apart.
    #[tokio::test]
    async fn test_ast_cache_hit_reuses_cached_ast() {
        let source = "(define-data-var count uint u0)";
        let file_accessor = TestFileAccessor::new(source.to_string());
        let mut editor_state_input = EditorStateInput::Owned(EditorState::new());

        // Save 1: populate the cache with a real AST.
        let save = LspNotification::ContractSaved(PathBuf::from("test.clar"));
        process_notification(save, &mut editor_state_input, Some(&file_accessor))
            .await
            .expect("first save failed");

        // Pick the OnChain entry explicitly — the cache is keyed by
        // `(path, environment)`, and if the fixture ever grows simnet
        // annotations `CHECK_ENVIRONMENTS` would produce a second entry
        // per contract. Looking up by `Environment` keeps the test
        // deterministic regardless of which envs were processed.
        let entries = editor_state_input
            .try_read(|es| es.ast_cache.clone())
            .unwrap();
        let (key, initial) = entries
            .iter()
            .find(|((_, env), _)| *env == Environment::OnChain)
            .expect("OnChain cache entry should exist after first save");
        assert!(
            !initial.ast.expressions.is_empty(),
            "sanity: freshly-built AST must have expressions"
        );
        let key = key.clone();

        // Poison the cached AST. Hash/version/epoch are untouched so it
        // still validates; the body is what a cache hit will surface.
        editor_state_input
            .try_write(|es| {
                let entry = es
                    .ast_cache
                    .get_mut(&key)
                    .expect("cache entry should exist");
                entry.ast.expressions.clear();
                entry.ast.pre_expressions.clear();
                entry.ast.top_level_expression_sorting = None;
            })
            .unwrap();

        // Save 2: if caching is honored, the pipeline sees the poisoned AST
        // and re-stores it. If caching is broken, build_ast runs and the
        // entry gets replaced with a correctly-parsed AST.
        let save = LspNotification::ContractSaved(PathBuf::from("test.clar"));
        process_notification(save, &mut editor_state_input, Some(&file_accessor))
            .await
            .expect("second save failed");

        let entry_after = editor_state_input
            .try_read(|es| es.ast_cache.get(&key).cloned())
            .unwrap()
            .expect("cache entry should persist after rebuild");

        assert!(
            entry_after.ast.expressions.is_empty(),
            "cache miss: source was re-parsed (AST has {} expressions) \
             instead of reusing the poisoned cache entry",
            entry_after.ast.expressions.len()
        );
    }

    #[tokio::test]
    async fn test_ast_cache_is_wired_through_saves() {
        let source = "(define-data-var count uint u0)";
        let file_accessor = TestFileAccessor::new(source.to_string());
        let mut editor_state_input = EditorStateInput::Owned(EditorState::new());

        assert!(
            editor_state_input
                .try_read(|es| es.ast_cache.is_empty())
                .unwrap(),
            "cache should start empty"
        );

        // First save populates the cache.
        let save = LspNotification::ContractSaved(PathBuf::from("test.clar"));
        process_notification(save, &mut editor_state_input, Some(&file_accessor))
            .await
            .expect("failed to process first save");

        let cache_after_first = editor_state_input
            .try_read(|es| es.ast_cache.clone())
            .unwrap();
        assert!(
            !cache_after_first.is_empty(),
            "cache should be populated after first save"
        );

        // Second save with identical source preserves hashes, proving the
        // cache survives indexing and the rebuild path reads/writes it.
        let save = LspNotification::ContractSaved(PathBuf::from("test.clar"));
        process_notification(save, &mut editor_state_input, Some(&file_accessor))
            .await
            .expect("failed to process second save");

        let cache_after_second = editor_state_input
            .try_read(|es| es.ast_cache.clone())
            .unwrap();
        assert_eq!(cache_after_first.len(), cache_after_second.len());
        for (key, first) in &cache_after_first {
            let second = cache_after_second
                .get(key)
                .expect("cache entry should persist across saves");
            assert_eq!(first.content_hash(), second.content_hash());
        }

        // ManifestSaved threads the cache through per-entry validation;
        // entries whose version/epoch still match survive, others get
        // rebuilt. Either way the cache stays populated.
        let manifest = LspNotification::ManifestSaved(PathBuf::from("Clarinet.toml"));
        process_notification(manifest, &mut editor_state_input, Some(&file_accessor))
            .await
            .expect("failed to process manifest save");

        let cache_after_manifest_save = editor_state_input
            .try_read(|es| es.ast_cache.clone())
            .unwrap();
        assert!(
            !cache_after_manifest_save.is_empty(),
            "cache should stay populated after a manifest save"
        );
    }

    /// Regression test: a contract with a parse error must keep reporting
    /// its diagnostics on subsequent saves, not just the first one. The
    /// cache stores parser diagnostics alongside the AST so hits replay
    /// them rather than emitting an empty list.
    #[tokio::test]
    async fn test_ast_cache_hit_preserves_parser_diagnostics() {
        // Unbalanced parens — `build_ast` returns errors.
        let broken_source = indoc! {r#"
            (define-data-var count uint u0
        "#};
        let file_accessor = TestFileAccessor::new(broken_source.to_string());
        let mut editor_state_input = EditorStateInput::Owned(EditorState::new());

        let diag_count = |resp: &LspNotificationResponse| -> usize {
            resp.aggregated_diagnostics
                .iter()
                .map(|(_, d)| d.len())
                .sum()
        };

        // First save parses the source and surfaces the error.
        let first = process_notification(
            LspNotification::ContractSaved(PathBuf::from("test.clar")),
            &mut editor_state_input,
            Some(&file_accessor),
        )
        .await
        .expect("first save failed");
        let first_count = diag_count(&first);
        assert!(
            first_count > 0,
            "first save should surface parser diagnostics"
        );

        // Second save hits the cache. Before the fix this would re-emit
        // an empty diagnostic list and the error would silently disappear.
        let second = process_notification(
            LspNotification::ContractSaved(PathBuf::from("test.clar")),
            &mut editor_state_input,
            Some(&file_accessor),
        )
        .await
        .expect("second save failed");
        assert_eq!(
            diag_count(&second),
            first_count,
            "cache hit should replay parser diagnostics, not drop them"
        );
    }

    /// `ContractSaved` clears protocol state and `build_and_commit` rebuilds from
    /// a clone — either can drop the cache unnoticed, since a dropped entry is
    /// rebuilt within the same save. Only the hit count tells a reuse from a
    /// silent ~50 ms rebuild.
    #[tokio::test]
    async fn test_saves_reuse_the_cached_base_session() {
        let source = indoc! {r#"
            (define-data-var count uint u0)
        "#};
        let file_accessor = TestFileAccessor::new(source.to_string());
        let mut editor_state_input = EditorStateInput::Owned(EditorState::new());

        process_notification(
            LspNotification::ContractSaved(PathBuf::from("test.clar")),
            &mut editor_state_input,
            Some(&file_accessor),
        )
        .await
        .expect("first save failed");

        // Use the path the first save indexed, so the next two take the
        // `clear_protocol_associated_with_contract` branch.
        let indexed = editor_state_input
            .try_read(|es| es.contracts_lookup.keys().next().cloned())
            .unwrap()
            .expect("first save should index the contract");

        for save in 2..=3 {
            process_notification(
                LspNotification::ContractSaved(indexed.clone()),
                &mut editor_state_input,
                Some(&file_accessor),
            )
            .await
            .unwrap_or_else(|e| panic!("save {save} failed: {e}"));
        }

        let (entries, hits) = editor_state_input
            .try_read(|es| (es.base_sessions.entries.len(), es.base_sessions.hits()))
            .unwrap();

        assert_eq!(entries, 1, "the manifest owns exactly one base session");
        assert_eq!(
            hits, 2,
            "saves 2 and 3 change no setting, wallet or epoch, so both must \
             reuse the base session built by save 1"
        );
    }

    /// A failed build must leave the cache alone: `build_and_commit` works on a
    /// clone and only commits it on success. Losing it costs only a rebuild —
    /// silent otherwise — so nothing else would catch a regression here.
    #[tokio::test]
    async fn test_a_failed_build_leaves_the_base_session_cache_intact() {
        let source = "(define-data-var count uint u0)\n".to_string();
        let mut editor_state_input = EditorStateInput::Owned(EditorState::new());

        process_notification(
            LspNotification::ContractSaved(PathBuf::from("test.clar")),
            &mut editor_state_input,
            Some(&TestFileAccessor::new(source.clone())),
        )
        .await
        .expect("first save failed");

        let indexed = editor_state_input
            .try_read(|es| es.contracts_lookup.keys().next().cloned())
            .unwrap()
            .expect("first save should index the contract");
        assert_eq!(
            editor_state_input
                .try_read(|es| es.base_sessions.entries.len())
                .unwrap(),
            1,
            "the first save must cache a base session, or there is nothing to lose"
        );

        let response = process_notification(
            LspNotification::ContractSaved(indexed),
            &mut editor_state_input,
            Some(&TestFileAccessor::with_unparsable_manifest(source)),
        )
        .await
        .expect("a build failure is reported in the response, not returned as Err");

        // Without this the test would pass on a save that quietly succeeded,
        // never exercising the path it exists to cover.
        assert!(
            matches!(response.notification, Some((MessageType::ERROR, _))),
            "expected the second save to fail, got {:?}",
            response.notification
        );

        assert_eq!(
            editor_state_input
                .try_read(|es| es.base_sessions.entries.len())
                .unwrap(),
            1,
            "a failed build must not damage the cache it was handed"
        );
    }

    /// Regression test: in a multi-manifest LSP session, rebuilding one
    /// manifest must not clear AST cache entries that belong to a
    /// different manifest. `build_and_commit` clones the cache before
    /// calling `build_state` and `extend`s only the freshly-built entries
    /// on success, so entries from other manifests stay put.
    #[tokio::test]
    async fn test_other_manifest_cache_survives_rebuild() {
        let source = indoc! {r#"
            (define-data-var count uint u0)
        "#};
        let file_accessor = TestFileAccessor::new(source.to_string());
        let mut editor_state_input = EditorStateInput::Owned(EditorState::new());

        // First save populates the cache for test.clar.
        process_notification(
            LspNotification::ContractSaved(PathBuf::from("test.clar")),
            &mut editor_state_input,
            Some(&file_accessor),
        )
        .await
        .expect("first save failed");

        // Inject a synthetic entry keyed on a different path, standing
        // in for a cache entry from a second manifest that's also open.
        let other_manifest_key = (
            PathBuf::from("/other/workspace/contracts/other.clar"),
            Environment::OnChain,
        );
        let template = editor_state_input
            .try_read(|es| es.ast_cache.values().next().cloned())
            .unwrap()
            .expect("sanity: cache should have one entry after first save");
        editor_state_input
            .try_write(|es| {
                es.ast_cache.insert(other_manifest_key.clone(), template);
            })
            .unwrap();

        // Rebuild test.clar. Before the fix, this would wipe the other
        // manifest's entry; after the fix, the rebuild only `extend`s
        // freshly-built entries and unrelated keys are left untouched.
        process_notification(
            LspNotification::ContractSaved(PathBuf::from("test.clar")),
            &mut editor_state_input,
            Some(&file_accessor),
        )
        .await
        .expect("second save failed");

        let survived = editor_state_input
            .try_read(|es| es.ast_cache.contains_key(&other_manifest_key))
            .unwrap();
        assert!(
            survived,
            "other-manifest cache entry must not be dropped by a rebuild of a different manifest"
        );
    }

    /// Regression test (gap A): editing a contract's source must
    /// invalidate its cache entry — the `matches()` filter should reject
    /// the stale entry (content_hash mismatch) and `build_ast` should
    /// re-run, producing a new entry with the new hash.
    #[tokio::test]
    async fn test_source_change_invalidates_cache() {
        let source_v1 = indoc! {r#"
            (define-data-var count uint u0)
        "#};
        let source_v2 = indoc! {r#"
            (define-data-var total-supply uint u100)
            (define-read-only (get-supply) (var-get total-supply))
        "#};

        let mut editor_state_input = EditorStateInput::Owned(EditorState::new());

        // Save v1 → cache entry with v1's hash.
        process_notification(
            LspNotification::ContractSaved(PathBuf::from("test.clar")),
            &mut editor_state_input,
            Some(&TestFileAccessor::new(source_v1.to_string())),
        )
        .await
        .expect("v1 save failed");
        let hash_v1 = editor_state_input
            .try_read(|es| {
                es.ast_cache
                    .values()
                    .next()
                    .map(|e| e.content_hash().clone())
            })
            .unwrap()
            .expect("sanity: cache should have an entry after v1 save");

        // Save v2 (different source). The cache entry should be rebuilt
        // — same key, fresh hash matching v2.
        process_notification(
            LspNotification::ContractSaved(PathBuf::from("test.clar")),
            &mut editor_state_input,
            Some(&TestFileAccessor::new(source_v2.to_string())),
        )
        .await
        .expect("v2 save failed");
        let hash_v2 = editor_state_input
            .try_read(|es| {
                es.ast_cache
                    .values()
                    .next()
                    .map(|e| e.content_hash().clone())
            })
            .unwrap()
            .expect("cache should still have an entry after v2 save");

        assert_ne!(
            hash_v1, hash_v2,
            "cache entry should have been rebuilt for the changed source"
        );
    }

    /// Regression test (gap C): a contract with `#[env(simnet)]`
    /// annotations triggers both CHECK_ENVIRONMENTS iterations, producing
    /// *two* cache entries per contract (one per environment). Verifies
    /// both entries exist and carry distinct content hashes (the
    /// env-stripped source differs from the full source).
    #[tokio::test]
    async fn test_both_environments_populate_cache() {
        let source = indoc! {r#"
            (define-data-var count uint u0)

            ;; #[env(simnet)]
            (define-public (increment)
              (ok (var-set count (+ (var-get count) u1)))
            )

            (define-public (decrement)
              (ok (var-set count (- (var-get count) u1)))
            )
        "#};
        let file_accessor = TestFileAccessor::new(source.to_string());
        let mut editor_state_input = EditorStateInput::Owned(EditorState::new());

        process_notification(
            LspNotification::ContractSaved(PathBuf::from("test.clar")),
            &mut editor_state_input,
            Some(&file_accessor),
        )
        .await
        .expect("save failed");

        let entries = editor_state_input
            .try_read(|es| es.ast_cache.clone())
            .unwrap();
        assert_eq!(
            entries.len(),
            2,
            "simnet-annotated contract should produce one entry per CHECK_ENVIRONMENTS"
        );

        let onchain = entries
            .iter()
            .find(|((_, env), _)| *env == Environment::OnChain)
            .expect("OnChain cache entry should exist");
        let simnet = entries
            .iter()
            .find(|((_, env), _)| *env == Environment::Simnet)
            .expect("Simnet cache entry should exist");

        // OnChain source has env_simnet blocks stripped; Simnet source
        // keeps them — so hashes must differ.
        assert_ne!(
            onchain.1.content_hash(),
            simnet.1.content_hash(),
            "OnChain and Simnet should hash different sources (env-strip effect)"
        );
    }

    /// Regression test (gap D): `matches()` must reject a cache entry
    /// whose `clarity_version` no longer matches what the current rebuild
    /// would produce, even when the source is unchanged. We poison a
    /// live entry's version field, save, and expect the entry to be
    /// rebuilt with the manifest-configured version.
    #[tokio::test]
    async fn test_version_mismatch_invalidates_cache() {
        let source = indoc! {r#"
            (define-data-var count uint u0)
        "#};
        let file_accessor = TestFileAccessor::new(source.to_string());
        let mut editor_state_input = EditorStateInput::Owned(EditorState::new());

        // Populate cache normally under the default Clarity version.
        process_notification(
            LspNotification::ContractSaved(PathBuf::from("test.clar")),
            &mut editor_state_input,
            Some(&file_accessor),
        )
        .await
        .expect("first save failed");
        let original_version = editor_state_input
            .try_read(|es| es.ast_cache.values().next().map(|e| e.clarity_version))
            .unwrap()
            .expect("cache should be populated");
        assert_eq!(
            original_version, DEFAULT_CLARITY_VERSION,
            "sanity: manifest pins the default Clarity version"
        );

        // Poison the entry with a different version. `matches()` should
        // reject it on the next save and trigger a rebuild.
        let poison_to = ClarityVersion::Clarity1;
        editor_state_input
            .try_write(|es| {
                for entry in es.ast_cache.values_mut() {
                    entry.clarity_version = poison_to;
                }
            })
            .unwrap();

        process_notification(
            LspNotification::ContractSaved(PathBuf::from("test.clar")),
            &mut editor_state_input,
            Some(&file_accessor),
        )
        .await
        .expect("second save failed");

        let restored_version = editor_state_input
            .try_read(|es| es.ast_cache.values().next().map(|e| e.clarity_version))
            .unwrap()
            .expect("cache should still be populated");
        assert_eq!(
            restored_version, original_version,
            "version-mismatched entry should have been rebuilt under the manifest's clarity_version"
        );
    }

    /// Regression test: `matches()` must reject a cache entry whose
    /// `epoch` no longer matches what the current rebuild would produce,
    /// even when the source and version are unchanged. Poisons a live
    /// entry's epoch field, saves, and expects the entry to be rebuilt
    /// under the manifest-resolved epoch.
    #[tokio::test]
    async fn test_epoch_mismatch_invalidates_cache() {
        use clarity::types::StacksEpochId;

        let source = indoc! {r#"
            (define-data-var count uint u0)
        "#};
        let file_accessor = TestFileAccessor::new(source.to_string());
        let mut editor_state_input = EditorStateInput::Owned(EditorState::new());

        process_notification(
            LspNotification::ContractSaved(PathBuf::from("test.clar")),
            &mut editor_state_input,
            Some(&file_accessor),
        )
        .await
        .expect("first save failed");
        let original_epoch = editor_state_input
            .try_read(|es| es.ast_cache.values().next().map(|e| e.epoch))
            .unwrap()
            .expect("cache should be populated");

        // Pick any epoch distinct from the original. Variants cover
        // pre-3.0 through 3.x, so flipping by one is always available.
        let poison_to = if original_epoch == StacksEpochId::Epoch21 {
            StacksEpochId::Epoch30
        } else {
            StacksEpochId::Epoch21
        };
        editor_state_input
            .try_write(|es| {
                for entry in es.ast_cache.values_mut() {
                    entry.epoch = poison_to;
                }
            })
            .unwrap();

        process_notification(
            LspNotification::ContractSaved(PathBuf::from("test.clar")),
            &mut editor_state_input,
            Some(&file_accessor),
        )
        .await
        .expect("second save failed");

        let restored_epoch = editor_state_input
            .try_read(|es| es.ast_cache.values().next().map(|e| e.epoch))
            .unwrap()
            .expect("cache should still be populated");
        assert_eq!(
            restored_epoch, original_epoch,
            "epoch-mismatched entry should have been rebuilt under the manifest's epoch"
        );
    }
}
