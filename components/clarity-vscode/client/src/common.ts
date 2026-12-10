import * as vscode from "vscode";
import { ExtensionContext } from "vscode";
import { LanguageClientOptions } from "vscode-languageclient";

import { initVFS } from "./customVFS";
import type { LanguageClient } from "./types";

const { window, workspace } = vscode;

const SUPPRESSED_WARNINGS_KEY = "clarityLsp.suppressedWarnings";

function isWarningSuppressed(context: ExtensionContext, id: string): boolean {
  const suppressed = context.globalState.get<string[]>(
    SUPPRESSED_WARNINGS_KEY,
    [],
  );
  return suppressed.includes(id);
}

async function suppressWarning(
  context: ExtensionContext,
  id: string,
): Promise<void> {
  const suppressed = context.globalState.get<string[]>(
    SUPPRESSED_WARNINGS_KEY,
    [],
  );
  if (!suppressed.includes(id)) {
    await context.globalState.update(SUPPRESSED_WARNINGS_KEY, [
      ...suppressed,
      id,
    ]);
  }
}

type WarningAction = { title: string; run: () => Thenable<unknown> };

const DONT_SHOW_AGAIN = "Don't show again";

async function showWarningOnce(
  context: ExtensionContext,
  id: string,
  message: string,
  action?: WarningAction,
): Promise<void> {
  if (isWarningSuppressed(context, id)) {
    return;
  }

  const buttons = action ? [action.title, DONT_SHOW_AGAIN] : [DONT_SHOW_AGAIN];
  const result = await vscode.window.showWarningMessage(message, ...buttons);

  if (result === DONT_SHOW_AGAIN) {
    await suppressWarning(context, id);
  } else if (action && result === action.title) {
    await action.run();
  }
}

// Frozen at 3.8.1, so it rejects Clarity 4 code.
const DEPRECATED_EXTENSION_ID = "hirosystems.clarity-lsp";

function warnIfDeprecatedExtensionInstalled(context: ExtensionContext) {
  if (!vscode.extensions.getExtension(DEPRECATED_EXTENSION_ID)) {
    return;
  }
  const message =
    `The deprecated Clarity extension by Hiro (${DEPRECATED_EXTENSION_ID}) is installed. ` +
    "It stopped at 3.8.1, before Clarity 4, and reports errors on code that Clarinet accepts. " +
    "Uninstall it and keep Clarity - Stacks Labs.";
  // Not awaited, it resolves only when dismissed.
  showWarningOnce(context, "clarity-lsp.deprecated-hiro-extension", message, {
    title: "Show extension",
    run: () =>
      vscode.commands.executeCommand(
        "workbench.extensions.search",
        DEPRECATED_EXTENSION_ID,
      ),
  }).catch((err: unknown) => {
    console.error(`Clarity: failed to show the deprecated extension warning: ${err}`);
  });
}

declare const __DEV_MODE__: boolean | undefined;

function getConfig() {
  const config = workspace.getConfiguration("clarity-lsp");
  if (__DEV_MODE__) {
    config.update("debug.logRequestsTimings", true);
  }
  return config;
}

export const clientOpts: LanguageClientOptions = {
  documentSelector: [{ language: "clarity" }, { language: "toml" }],
  diagnosticCollectionName: "Clarity LSP",
  progressOnInitialization: false,
  traceOutputChannel: vscode.window.createOutputChannel(
    "Clarity Language Server Trace",
    { log: true },
  ),
  initializationOptions: JSON.stringify(getConfig()),
};

export async function initClient(
  context: ExtensionContext,
  client: LanguageClient,
) {
  if (__DEV_MODE__) {
    // update vscode default config in dev
    if (workspace.getConfiguration("files").autoSave !== "off") {
      vscode.commands.executeCommand("workbench.action.toggleAutoSave");
    }
    if (window.activeColorTheme.kind !== 2) {
      vscode.commands.executeCommand("workbench.action.toggleLightDarkThemes");
    }
  }

  workspace.onDidChangeConfiguration(async () => {
    let requireReload = false;
    const newConfig = getConfig();
    [
      "completion",
      "completionSmartParenthesisWrap",
      "completionIncludeNativePlaceholders",
      "formatting",
      "hover",
      "documentSymbols",
      "goToDefinition",
      "staticCostAnalysis",
      "staticCostDisplayFormat",
      "staticCostThresholdPercentage",
    ].forEach((k) => {
      if (newConfig[k] !== config[k]) requireReload = true;
    });

    config = newConfig;

    if (requireReload) {
      const userResponse = await vscode.window.showInformationMessage(
        "Changing Clarity configuration requires to reload VSCode",
        "Reload VSCode",
      );

      if (userResponse) {
        const command = "workbench.action.reloadWindow";
        await vscode.commands.executeCommand(command);
      }
    }
  });

  let config = getConfig();

  // Register no-op command for static cost code lens (display-only, no action on click)
  context.subscriptions.push(
    vscode.commands.registerCommand("clarity.staticCostLens", () => {}),
  );
  client.onNotification(
    "clarity/noManifestWarning",
    async (message: string) => {
      await showWarningOnce(
        context,
        "clarity-lsp.no-clarinet-toml-associated",
        message,
      );
    },
  );
  client.onNotification(
    "clarity/toolingWarning",
    async (message: string) => {
      await showWarningOnce(context, "clarity-lsp.tooling-warning", message);
    },
  );
  warnIfDeprecatedExtensionInstalled(context);

  initVFS(client);
  try {
    await client.start();
  } catch (err) {
    if (err instanceof Error && err.message === "worker timeout") {
      vscode.window.showWarningMessage(
        "Clarity Language Server failed to start",
      );
    }
  }
}
