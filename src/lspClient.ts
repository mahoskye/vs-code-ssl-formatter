import * as path from 'path';
import * as os from 'os';
import * as fs from 'fs';
import * as vscode from 'vscode';
import {
    LanguageClient,
    type LanguageClientOptions,
    type ServerOptions,
    Trace,
    TransportKind
} from 'vscode-languageclient/node';
import { replaceRetiredValue } from './utils/settingsMigration';

let client: LanguageClient | undefined;
let clientStateListener: vscode.Disposable | undefined;
let configListener: vscode.Disposable | undefined;
let serverOutputChannel: vscode.LogOutputChannel | undefined;
let startInFlight: Promise<LanguageClient> | undefined;
let restartInFlight: Promise<void> | undefined;
let onStateChangeCallback: (() => void) | undefined;

/**
 * Registers a callback invoked whenever the language client changes state
 * (e.g. unexpected crash or restart) so UI surfaces like the status bar stay current.
 */
export function setClientStateChangeHandler(handler: (() => void) | undefined): void {
    onStateChangeCallback = handler;
}

/**
 * Gets the platform-specific binary name for the starlims-lsp server.
 */
function getServerBinaryName(): string {
    const platform = os.platform();
    const arch = os.arch();

    let platformStr: string;
    switch (platform) {
        case 'win32':
            platformStr = 'windows';
            break;
        case 'darwin':
            platformStr = 'darwin';
            break;
        case 'linux':
            platformStr = 'linux';
            break;
        default:
            throw new Error(`Unsupported platform: ${platform}`);
    }

    let archStr: string;
    switch (arch) {
        case 'x64':
            archStr = 'amd64';
            break;
        case 'arm64':
            archStr = 'arm64';
            break;
        default:
            throw new Error(`Unsupported architecture: ${arch}`);
    }

    // No windows-arm64 binary is shipped; Windows on ARM runs the
    // amd64 build through x64 emulation.
    if (platform === 'win32') {
        archStr = 'amd64';
    }

    const ext = platform === 'win32' ? '.exe' : '';
    return `starlims-lsp-${platformStr}-${archStr}${ext}`;
}

/**
 * Gets the full path to the server binary.
 */
function getServerPath(context: vscode.ExtensionContext): string {
    const binaryName = getServerBinaryName();
    return context.asAbsolutePath(path.join('server', binaryName));
}

/**
 * Creates server options for the language client.
 */
function createServerOptions(serverPath: string): ServerOptions {
    return {
        run: {
            command: serverPath,
            args: ['--stdio'],
            transport: TransportKind.stdio
        },
        debug: {
            command: serverPath,
            args: ['--stdio'],
            transport: TransportKind.stdio
        }
    };
}

/**
 * Gets the current SSL configuration formatted for the LSP server.
 */
function getSSLConfiguration(): object {
    const config = vscode.workspace.getConfiguration('ssl');
    const editorConfig = vscode.workspace.getConfiguration('editor', { languageId: 'ssl' });
    const indentStyle = config.get<string>('format.indentStyle', 'tab');
    const tabSizeValue = editorConfig.get<number | string>('tabSize', 4);
    const tabSize = typeof tabSizeValue === 'number' ? tabSizeValue : 4;
    const indentWidth = config.get<number>('format.indentWidth', 1);
    const indentSize = indentStyle === 'tab' ? tabSize : indentWidth;
    const hungarianPrefixes = config.get<string[]>('naming.hungarianNotation.prefixes', ['s', 'n', 'b', 'd', 'a', 'o', 'fn', 'v']);
    const rules = config.get<Record<string, string>>('diagnostics.rules', {});
    const endpointPatterns = config.get<string[]>('diagnostics.endpointPatterns', []);
    const unusedVariables = config.get<boolean>('diagnostics.unusedVariables', false);

    return {
        ssl: {
            format: {
                indentStyle,
                indentSize,
                maxLineLength: config.get<number>('format.wrapLength', 90),
                operatorSpacing: config.get<boolean>('format.operatorSpacing', true),
                commaSpacing: config.get<boolean>('format.commaSpacing', true),
                semicolonEnforcement: config.get<boolean>('format.semicolonEnforcement', true),
                blankLinesBetweenProcs: config.get<number>('format.blankLinesBetweenProcs', 1),
                trimTrailingWhitespace: config.get<boolean>('format.trimTrailingWhitespace', true),
                builtinFunctionCase: config.get<string>('format.builtinFunctionCase', 'PascalCase'),
                maxConsecutiveBlankLines: config.get<number>('format.maxConsecutiveBlankLines', 2),
                sql: {
                    enabled: config.get<boolean>('format.sql.enabled', true),
                    style: replaceRetiredValue('format.sql.style', config.get<string>('format.sql.style', 'canonicalCompact')),
                    keywordCase: config.get<string>('format.sql.keywordCase', 'upper'),
                    identifierCase: config.get<string>('format.sql.identifierCase', 'preserve'),
                    indentSize: config.get<number>('format.sql.indentSpaces', 4),
                    maxLineLength: config.get<number>('format.wrapLength', 90)
                }
            },
            diagnostics: {
                hungarianNotation: config.get<boolean>('naming.hungarianNotation.enabled', true),
                // Separately gated since starlims-lsp v0.21.0: the prefix
                // audit and the prefix-vs-expression type check are
                // different findings, and only the latter is useful on a
                // codebase that does not follow the convention.
                hungarianTypes: config.get<boolean>('naming.hungarianNotation.checkTypes', true),
                hungarianPrefixes,
                globals: config.get<string[]>('globals', []),
                maxBlockDepth: config.get<number>('styleGuide.limitBlockDepth', 4),
                rules,
                endpointPatterns,
                unusedVariables,
                infoDiagnostics: config.get<boolean>('diagnostics.infoDiagnostics', false),
                maxProcedureCodeLines: config.get<number>('diagnostics.maxProcedureCodeLines', 80),
                maxScriptCodeLines: config.get<number>('diagnostics.maxScriptCodeLines', 400),
                maxScriptProcedures: config.get<number>('diagnostics.maxScriptProcedures', 12),
                maxScriptBytes: config.get<number>('diagnostics.maxScriptBytes', 51200)
            },
            inlayHints: {
                enabled: config.get<boolean>('intellisense.inlayHints.enabled', true),
                minParameterCount: config.get<number>('intellisense.inlayHints.minParameterCount', 2)
            },
            intellisense: {
                signatureHelp: {
                    autoTrigger: config.get<boolean>('intellisense.signatureHelp.autoTrigger', false)
                }
            }
        }
    };
}

/**
 * Creates client options for the language client.
 */
function createClientOptions(context: vscode.ExtensionContext): LanguageClientOptions {
    // One output channel for the session, shared by every client: a client
    // disposes a channel it created when it stops, and the server process can
    // still write to it while exiting (seen on Windows), which throws
    // "Channel has been closed". Restarts also no longer add channels.
    if (!serverOutputChannel) {
        serverOutputChannel = vscode.window.createOutputChannel('SSL Language Server', { log: true });
        context.subscriptions.push(serverOutputChannel);
    }
    return {
        outputChannel: serverOutputChannel,
        traceOutputChannel: serverOutputChannel,
        documentSelector: [
            { scheme: 'file', language: 'ssl' },
            { scheme: 'untitled', language: 'ssl' }
        ],
        // Settings reach the server only as the tree getSSLConfiguration()
        // builds: in initializationOptions and in the didChangeConfiguration
        // notifications sent by the listener in startClient. The raw `ssl`
        // section is not synchronized, because its key names are the
        // extension's, not the server's.
        //
        // File watchers are not statically registered here: starlims-lsp
        // dynamically registers workspace/didChangeWatchedFiles for all five
        // SSL extensions (*.srvscr, *.ssl, *.ssl.txt, *.ds, *.ds.txt).
        initializationOptions: getSSLConfiguration()
    };
}

/**
 * Starts the SSL Language Server client.
 * @param context The extension context.
 * @returns The started language client.
 */
export async function startClient(context: vscode.ExtensionContext): Promise<LanguageClient> {
    if (startInFlight) {
        return startInFlight;
    }
    if (client) {
        return client;
    }

    startInFlight = startClientInternal(context);
    try {
        return await startInFlight;
    } finally {
        startInFlight = undefined;
    }
}

async function startClientInternal(context: vscode.ExtensionContext): Promise<LanguageClient> {
    const serverPath = getServerPath(context);

    // Check if server binary exists
    try {
        await vscode.workspace.fs.stat(vscode.Uri.file(serverPath));
    } catch {
        throw new Error(
            `SSL language server binary not found at ${serverPath}. ` +
            `Reinstall the extension or verify the server/ binaries are present.`
        );
    }

    if (os.platform() !== 'win32') {
        try {
            await fs.promises.access(serverPath, fs.constants.X_OK);
        } catch {
            throw new Error(
                `SSL language server binary is not executable at ${serverPath}. ` +
                `Run: chmod +x "${serverPath}"`
            );
        }
    }

    const serverOptions = createServerOptions(serverPath);
    const clientOptions = createClientOptions(context);

    const nextClient = new LanguageClient(
        'sslLanguageServer',
        'SSL Language Server',
        serverOptions,
        clientOptions
    );
    client = nextClient;

    clientStateListener?.dispose();
    clientStateListener = nextClient.onDidChangeState(() => {
        onStateChangeCallback?.();
    });

    // One listener for the session, however often the client restarts.
    // Any `ssl` change, or a tab-size change (it sets the server's indent size
    // in tab mode), resends the whole settings tree; ssl.trace.server also
    // sets the client's message tracing.
    if (!configListener) {
        configListener = vscode.workspace.onDidChangeConfiguration(e => {
            if (e.affectsConfiguration('ssl.trace.server')) {
                applyTrace();
            }
            if (
                e.affectsConfiguration('ssl') ||
                e.affectsConfiguration('editor.tabSize') ||
                e.affectsConfiguration('editor.tabSize', { languageId: 'ssl' })
            ) {
                sendConfigurationUpdate();
            }
        });
        context.subscriptions.push(configListener);
    }

    // Start the client. A client that failed to start is dropped, so a later
    // start (the Retry action or the restart command) creates a fresh one.
    try {
        await nextClient.start();
    } catch (error) {
        if (client === nextClient) {
            client = undefined;
            clientStateListener?.dispose();
            clientStateListener = undefined;
        }
        try {
            await nextClient.dispose();
        } catch {
            // Already stopped; nothing to clean up.
        }
        onStateChangeCallback?.();
        throw error;
    }
    applyTrace();
    onStateChangeCallback?.();

    return nextClient;
}

/**
 * Sets the client's LSP message tracing from ssl.trace.server. The trace goes
 * to the "SSL Language Server" output channel.
 */
function applyTrace(): void {
    if (client && client.isRunning()) {
        const value = vscode.workspace.getConfiguration('ssl').get<string>('trace.server', 'off');
        void client.setTrace(Trace.fromString(value));
    }
}

/**
 * Sends a configuration update to the server.
 */
function sendConfigurationUpdate(): void {
    if (client && client.isRunning()) {
        client.sendNotification('workspace/didChangeConfiguration', {
            settings: getSSLConfiguration()
        });
    }
}

/**
 * Stops the SSL Language Server client.
 */
export async function stopClient(): Promise<void> {
    if (startInFlight) {
        await startInFlight.catch(() => undefined);
    }
    clientStateListener?.dispose();
    clientStateListener = undefined;
    if (client) {
        const stopping = client;
        client = undefined;
        if (stopping.isRunning()) {
            await stopping.stop();
        } else {
            await stopping.dispose().catch(() => undefined);
        }
        onStateChangeCallback?.();
    }
}

/**
 * Restarts the SSL Language Server client. Concurrent restarts coalesce onto
 * the in-flight promise so duplicate server processes are never spawned.
 * @param context The extension context.
 */
export async function restartClient(context: vscode.ExtensionContext): Promise<void> {
    if (restartInFlight) {
        return restartInFlight;
    }
    restartInFlight = (async () => {
        await stopClient();
        await startClient(context);
    })();
    try {
        await restartInFlight;
    } finally {
        restartInFlight = undefined;
    }
}

/**
 * The running server's version, as it reports it in its initialize result.
 */
export function getServerVersion(): string | undefined {
    return client?.initializeResult?.serverInfo?.version;
}

/**
 * Checks if the language client is running.
 */
export function isClientRunning(): boolean {
    return client !== undefined && client.isRunning();
}
