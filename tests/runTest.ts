import * as fs from 'fs';
import * as os from 'os';
import * as path from 'path';
import { runTests } from '@vscode/test-electron';

/**
 * Writes the workspace of tests/multiroot: two folders with different
 * settings. It is generated because `.vscode/` folders are not committed.
 */
function createTwoFolderWorkspace(root: string): string {
    const folders: Record<string, object> = {
        alpha: {
            'ssl.format.indentStyle': 'space',
            'ssl.format.indentWidth': 2,
            'ssl.format.wrapLength': 60,
            'ssl.naming.hungarianNotation.enabled': false,
            'ssl.diagnostics.undeclaredVariables': true,
            'ssl.diagnostics.sqlParams': true,
            'ssl.diagnostics.unknownScripts': true
        },
        beta: { 'ssl.format.wrapLength': 120 }
    };
    for (const [name, settings] of Object.entries(folders)) {
        fs.mkdirSync(path.join(root, name, '.vscode'), { recursive: true });
        fs.writeFileSync(path.join(root, name, '.vscode', 'settings.json'), JSON.stringify(settings, null, 4));
    }
    const workspaceFile = path.join(root, 'two-folders.code-workspace');
    fs.writeFileSync(workspaceFile, JSON.stringify({
        folders: Object.keys(folders).map(name => ({ path: name }))
    }));
    return workspaceFile;
}

async function main() {
    // The folder containing the Extension Manifest package.json
    // Passed to `--extensionDevelopmentPath`
    const extensionDevelopmentPath = path.resolve(__dirname, '../../');

    // The path to test runner
    // Passed to --extensionTestsPath
    const extensionTestsPath = path.resolve(__dirname, './index.js');

    const workspaceRoot = fs.mkdtempSync(path.join(os.tmpdir(), 'ssl-two-folders-'));
    let failed = false;
    try {
        const runs = [
            { suite: 'integration', open: [] },
            { suite: 'multiroot', open: [createTwoFolderWorkspace(workspaceRoot)] }
        ];
        for (const { suite, open } of runs) {
            try {
                // Download VS Code, unzip it and run the suite
                await runTests({
                    extensionDevelopmentPath,
                    extensionTestsPath,
                    extensionTestsEnv: { SSL_TEST_SUITE: suite },
                    launchArgs: [...open, '--disable-workspace-trust'] // Helper to avoid trust dialogs
                });
            } catch (err) {
                console.error(`Failed to run the ${suite} tests: ${String(err)}`);
                failed = true;
            }
        }
    } finally {
        // Windows can keep a folder locked for a moment; leave it to the
        // system rather than fail a passing run.
        try {
            fs.rmSync(workspaceRoot, { recursive: true, force: true, maxRetries: 10, retryDelay: 100 });
        } catch (err) {
            console.warn(`Could not remove ${workspaceRoot}: ${String(err)}`);
        }
    }
    process.exit(failed ? 1 : 0);
}

main();
