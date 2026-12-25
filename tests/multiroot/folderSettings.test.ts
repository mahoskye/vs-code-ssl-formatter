import * as assert from 'assert';
import * as vscode from 'vscode';

/**
 * Settings that differ by workspace folder, against the real server. It asks
 * for the settings of each folder (`workspace/configuration`, starlims-lsp
 * v0.37.0), and the answer has to be the tree getSSLConfiguration() builds:
 * the setting names the extension has and the server does not, such as
 * ssl.format.wrapLength, cannot differ by folder otherwise.
 *
 * tests/runTest.ts opens these folders, with the settings written there.
 */
suite('Settings by workspace folder', () => {

    // Line 5 is 71 characters long: over alpha's wrap length, under beta's.
    const script = [
        ':PROCEDURE Demo;',
        ':DECLARE total;',
        ':IF .T.;',
        'total := sMissing;',
        'total := BuildSQLStringValue("aaaaaaaaaa", "bbbbbbbbbb", "cccccccccc");',
        'SQLExecute("SELECT ID FROM ITEMS WHERE ID = ?sAbsent?");',
        'ExecFunction("NoSuchCategory.NoSuchScript.Run");',
        ':ENDIF;',
        ':RETURN total;',
        ':ENDPROC;',
        '',
    ].join('\n');

    function folder(name: string): vscode.WorkspaceFolder {
        const found = vscode.workspace.workspaceFolders?.find(f => f.name === name);
        assert.ok(found, `the workspace should have a folder '${name}'`);
        return found;
    }

    async function openIn(name: string): Promise<vscode.TextDocument> {
        const uri = vscode.Uri.joinPath(folder(name).uri, 'Demo.ssl');
        await vscode.workspace.fs.writeFile(uri, Buffer.from(script));
        const doc = await vscode.workspace.openTextDocument(uri);
        await vscode.window.showTextDocument(doc, { preview: false });
        return doc;
    }

    function codes(doc: vscode.TextDocument): Set<string> {
        return new Set(vscode.languages.getDiagnostics(doc.uri).map(d =>
            String(typeof d.code === 'object' ? d.code.value : d.code)));
    }

    async function formatted(doc: vscode.TextDocument): Promise<string> {
        const edits = await vscode.commands.executeCommand<vscode.TextEdit[]>(
            'vscode.executeFormatDocumentProvider', doc.uri, { insertSpaces: false, tabSize: 4 }) ?? [];
        let text = doc.getText();
        for (const edit of [...edits].sort((a, b) => b.range.start.compareTo(a.range.start))) {
            text = text.slice(0, doc.offsetAt(edit.range.start)) + edit.newText + text.slice(doc.offsetAt(edit.range.end));
        }
        return text.replace(/\r\n/g, '\n');
    }

    /** Waits for `probe`: the server asks for a folder's settings on its own time. */
    async function waitFor(what: string, probe: () => boolean | Promise<boolean>, seen: () => unknown): Promise<void> {
        const deadline = Date.now() + 15000;
        while (Date.now() < deadline) {
            if (await probe()) {
                return;
            }
            await new Promise(r => setTimeout(r, 100));
        }
        assert.fail(`timed out waiting for ${what}; got ${JSON.stringify(await seen())}`);
    }

    // The checks that are off by default, and the codes they report.
    const optIn = ['undeclared_variable', 'invalid_sql_param', 'unknown_script'];
    const hasAll = (doc: vscode.TextDocument) => optIn.every(code => codes(doc).has(code));
    const hasNone = (doc: vscode.TextDocument) => !optIn.some(code => codes(doc).has(code));

    let alpha: vscode.TextDocument;
    let beta: vscode.TextDocument;

    suiteSetup(async () => {
        alpha = await openIn('alpha');
        beta = await openIn('beta');
    });

    test('diagnostics go by the settings of the document\'s own folder', async () => {
        await waitFor('the opt-in checks in alpha', () => hasAll(alpha), () => [...codes(alpha)]);
        // ssl.naming.hungarianNotation.enabled, a name the server does not know.
        await waitFor('the prefix check in beta only',
            () => codes(beta).has('hungarian_notation') && !codes(alpha).has('hungarian_notation'),
            () => ({ alpha: [...codes(alpha)], beta: [...codes(beta)] }));
        assert.ok(hasNone(beta), `beta leaves them off, got: ${[...codes(beta)].join(', ')}`);
    });

    test('formatting goes by the settings of the document\'s own folder', async () => {
        // ssl.format.wrapLength and indentWidth are the extension's names.
        await waitFor('two-space indents and a wrapped call in alpha', async () => {
            const text = await formatted(alpha);
            return text.includes('\n  :DECLARE total;') && !/"aaaaaaaaaa".*"cccccccccc"/.test(text);
        }, () => formatted(alpha));
        await waitFor('tab indents and an unwrapped call in beta', async () => {
            const text = await formatted(beta);
            return text.includes('\n\t:DECLARE total;') && /"aaaaaaaaaa".*"cccccccccc"/.test(text);
        }, () => formatted(beta));
    });

    test('a document outside every folder goes by the workspace\'s settings', async () => {
        const doc = await vscode.workspace.openTextDocument({ language: 'ssl', content: script });
        await vscode.window.showTextDocument(doc, { preview: false });
        await waitFor('the prefix check', () => codes(doc).has('hungarian_notation'), () => [...codes(doc)]);
        assert.ok(hasNone(doc), `the opt-in checks are off, got: ${[...codes(doc)].join(', ')}`);
    });

    test('a change to one folder\'s settings reaches that folder alone', async () => {
        const config = vscode.workspace.getConfiguration('ssl', beta.uri);
        const target = vscode.ConfigurationTarget.WorkspaceFolder;
        try {
            await config.update('diagnostics.undeclaredVariables', true, target);
            await config.update('diagnostics.rules', { hungarian_notation: 'off' }, target);
            await waitFor('beta to follow its new settings',
                () => codes(beta).has('undeclared_variable') && !codes(beta).has('hungarian_notation'),
                () => [...codes(beta)]);
            assert.ok(hasAll(alpha) && !codes(alpha).has('hungarian_notation'),
                `alpha should be as it was, got: ${[...codes(alpha)].join(', ')}`);
        } finally {
            await config.update('diagnostics.undeclaredVariables', undefined, target);
            await config.update('diagnostics.rules', undefined, target);
        }
        await waitFor('beta to go back', () => hasNone(beta) && codes(beta).has('hungarian_notation'),
            () => [...codes(beta)]);
    });
});
