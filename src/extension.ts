import * as vscode from "vscode";
import { SSLCodeLensProvider } from "./sslCodeLensProvider";
import { SSLCodeActionProvider } from "./sslCodeActionProvider";
import { SSLCallHierarchyProvider } from "./sslCallHierarchyProvider";
import { Logger } from "./utils/logger";
import { SSL_DOCUMENT_SELECTORS } from "./utils/documentSelectors";
import { registerCommentController } from "./sslCommentController";
import { registerFormatSqlCommand } from "./commands/formatSql";
import { startClient, stopClient, restartClient, isClientRunning } from "./lspClient";
import { registerStatusBar, refreshStatusBar } from "./sslStatusBar";
import { registerBlockCloser } from "./sslBlockCloser";
import { migrateRetiredSettings } from "./utils/settingsMigration";

/**
 * Activates the SSL extension.
 *
 * The bundled starlims-lsp server provides the language features: completion,
 * hover, definition, references, symbols, folding, signature help, rename,
 * inlay hints, formatting, diagnostics, semantic tokens, document highlights,
 * selection ranges and most quick fixes. There is no native fallback for
 * them (#106): a second implementation drifted from the server, and the server
 * ships for every platform the extension is packaged for. If it fails to
 * start, the user is told why and can retry. The extension adds editor
 * features the server does not offer: quick fixes for more rules, CodeLens,
 * call hierarchy, the block closer, comment toggling and the Format SQL
 * commands.
 * @param context The extension context provided by VS Code.
 */
export async function activate(context: vscode.ExtensionContext) {
    Logger.initialize(context);
    Logger.info("SSL extension is now active!");

    await migrateRetiredSettings();

    const documentSelector = SSL_DOCUMENT_SELECTORS;
    registerCommentController(context);
    registerFormatSqlCommand(context);
    registerStatusBar(context);

    context.subscriptions.push(
        vscode.commands.registerCommand("ssl.restartLanguageServer", async () => {
            try {
                const wasRunning = isClientRunning();
                await restartClient(context);
                vscode.window.showInformationMessage(
                    wasRunning ? "SSL Language Server restarted" : "SSL Language Server started"
                );
            } catch (error) {
                reportStartFailure(error);
            } finally {
                refreshStatusBar();
            }
        })
    );

    try {
        await startClient(context);
        Logger.info("SSL Language Server started successfully");
    } catch (error) {
        reportStartFailure(error);
    }
    refreshStatusBar();

    // Format on save (ssl.format.formatOnSave) runs the server's formatter via
    // executeFormatDocumentProvider so Save All and background editors are
    // formatted cleanly and workspace-folder settings are respected.
    context.subscriptions.push(
        vscode.workspace.onWillSaveTextDocument(event => {
            if (event.document.languageId !== "ssl") {
                return;
            }
            const formatConfig = vscode.workspace.getConfiguration("ssl", event.document);
            const formatOnSave = formatConfig.get<boolean>("format.formatOnSave", false);
            if (!formatOnSave) {
                return;
            }
            const indentStyle = formatConfig.get<string>("format.indentStyle", "tab");
            const editorConfig = vscode.workspace.getConfiguration("editor", event.document);
            const tabSizeValue = editorConfig.get<number | string>("tabSize", 4);
            const tabSize = typeof tabSizeValue === "number" ? tabSizeValue : 4;
            const indentWidth = formatConfig.get<number>("format.indentWidth", 1);
            const options: vscode.FormattingOptions = {
                insertSpaces: indentStyle === "space",
                tabSize: indentStyle === "space" ? indentWidth : tabSize
            };
            event.waitUntil(
                Promise.resolve(
                    vscode.commands.executeCommand<vscode.TextEdit[]>(
                        "vscode.executeFormatDocumentProvider",
                        event.document.uri,
                        options
                    )
                ).then(edits => edits ?? [], () => [])
            );
        })
    );

    context.subscriptions.push(
        vscode.commands.registerCommand("ssl.toggleInlayHints", async () => {
            const activeDoc = vscode.window.activeTextEditor?.document;
            const scope: vscode.ConfigurationScope = activeDoc?.languageId === "ssl"
                ? activeDoc
                : { uri: activeDoc?.uri, languageId: "ssl" };
            const config = vscode.workspace.getConfiguration("ssl", scope);
            const currentValue = config.get<boolean>("intellisense.inlayHints.enabled", true);
            const inspected = config.inspect<boolean>("intellisense.inlayHints.enabled");
            let target = vscode.ConfigurationTarget.Global;
            let overrideInLanguage = false;
            if (inspected?.workspaceFolderLanguageValue !== undefined) {
                target = vscode.ConfigurationTarget.WorkspaceFolder;
                overrideInLanguage = true;
            } else if (inspected?.workspaceFolderValue !== undefined) {
                target = vscode.ConfigurationTarget.WorkspaceFolder;
            } else if (inspected?.workspaceLanguageValue !== undefined) {
                target = vscode.ConfigurationTarget.Workspace;
                overrideInLanguage = true;
            } else if (inspected?.workspaceValue !== undefined) {
                target = vscode.ConfigurationTarget.Workspace;
            } else if (inspected?.globalLanguageValue !== undefined) {
                target = vscode.ConfigurationTarget.Global;
                overrideInLanguage = true;
            }
            await config.update("intellisense.inlayHints.enabled", !currentValue, target, overrideInLanguage);
            const status = !currentValue ? "enabled" : "disabled";
            vscode.window.showInformationMessage(`SSL Inlay Hints ${status}`);
        })
    );

    // Quick fixes and universal actions for the rules the server has no fix
    // for; VS Code shows them together with the server's own code actions.
    context.subscriptions.push(
        vscode.languages.registerCodeActionsProvider("ssl", new SSLCodeActionProvider(), {
            providedCodeActionKinds: SSLCodeActionProvider.providedCodeActionKinds
        })
    );

    // CodeLens reference counts (not provided by the server)
    const codeLensProvider = new SSLCodeLensProvider();
    context.subscriptions.push(
        codeLensProvider,
        vscode.languages.registerCodeLensProvider(documentSelector, codeLensProvider),
        vscode.workspace.onDidChangeTextDocument(event => {
            if (event.document.languageId === "ssl") {
                codeLensProvider.refresh();
            }
        }),
        vscode.workspace.onDidChangeConfiguration(event => {
            if (event.affectsConfiguration("ssl.intellisense.codeLens.enabled")) {
                codeLensProvider.refresh();
            }
        })
    );

    // Procedure call hierarchy (not provided by the server)
    context.subscriptions.push(
        vscode.languages.registerCallHierarchyProvider(documentSelector, new SSLCallHierarchyProvider())
    );

    // Auto-insert the matching closer (:ENDIF, :ENDWHILE, :NEXT, ...) when the
    // user presses Enter on an opener line. It works on text events only.
    registerBlockCloser(context);

    Logger.info("SSL extension fully activated");
}

/**
 * Tells the user the language server could not start, with ways to see why
 * and to try again. Without the server there are no language features, so
 * this is an error rather than a quiet log line.
 */
function reportStartFailure(error: unknown): void {
    const message = error instanceof Error ? error.message : String(error);
    Logger.error(`Failed to start SSL Language Server: ${message}`);
    vscode.window.showErrorMessage(
        `SSL Language Server failed to start: ${message}. SSL language features are unavailable until it runs.`,
        "Show Output",
        "Retry"
    ).then(selection => {
        if (selection === "Show Output") {
            Logger.show();
        } else if (selection === "Retry") {
            void vscode.commands.executeCommand("ssl.restartLanguageServer");
        }
    });
}

/**
 * Deactivates the SSL extension.
 * This function is called when the extension is deactivated.
 * Use this to clean up your extension resources.
 */
export async function deactivate() {
    Logger.info("SSL extension is being deactivated");

    // Stop the LSP client
    try {
        await stopClient();
        Logger.info("SSL Language Server stopped");
    } catch (error) {
        Logger.error(`Error stopping SSL Language Server: ${error}`);
    }

    Logger.dispose();
}
