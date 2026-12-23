import * as assert from 'assert';
import * as vscode from 'vscode';

suite('LSP Integration Test', () => {
    test('Restart command keeps language features working', async () => {
        const content = `
:PROCEDURE TestRestart;
Len("test");
:ENDPROC;
`;
        const doc = await vscode.workspace.openTextDocument({ language: 'ssl', content });
        await vscode.window.showTextDocument(doc);

        await vscode.commands.executeCommand('ssl.restartLanguageServer');
        await new Promise(resolve => setTimeout(resolve, 1000));

        const position = new vscode.Position(2, 1);
        const hovers = await vscode.commands.executeCommand<vscode.Hover[]>(
            'vscode.executeHoverProvider',
            doc.uri,
            position
        );

        assert.ok(hovers && hovers.length > 0, 'Hover should work after restart');
        const hoverContent = hovers[0].contents[0] as vscode.MarkdownString;
        assert.ok(hoverContent.value.includes('Len'), 'Hover should mention Len');
    });

    test('LSP formatting works with blankLinesBetweenProcs configured', async () => {
        const config = vscode.workspace.getConfiguration('ssl');
        const previousValue = config.get<number>('format.blankLinesBetweenProcs', 1);

        try {
            await config.update('format.blankLinesBetweenProcs', 2, vscode.ConfigurationTarget.Global);
            await new Promise(resolve => setTimeout(resolve, 500));

            const initialContent = `
:PROCEDURE FirstProc;
:ENDPROC;
:PROCEDURE SecondProc;
:ENDPROC;
`;

            const doc = await vscode.workspace.openTextDocument({ language: 'ssl', content: initialContent });
            await vscode.window.showTextDocument(doc);

            await vscode.commands.executeCommand('editor.action.formatDocument');

            const text = doc.getText().replace(/\r\n/g, '\n');
            assert.ok(
                /:ENDPROC;\n\n\n:PROCEDURE SecondProc;/.test(text),
                `Should insert exactly 2 blank lines between procedures after formatting, got:\n${text}`
            );
        } finally {
            await config.update('format.blankLinesBetweenProcs', previousValue, vscode.ConfigurationTarget.Global);
        }
    });

    test('Provides document symbols and folding ranges', async () => {
        const content = `
:PROCEDURE TestSymbols;
    :IF .T.;
        :DECLARE x;
    :ENDIF;
:ENDPROC;
/* region Utilities;
:PROCEDURE Helper;
:ENDPROC;
/* endregion;
`;
        const doc = await vscode.workspace.openTextDocument({ language: 'ssl', content });
        await vscode.window.showTextDocument(doc);

        const symbols = await vscode.commands.executeCommand<vscode.DocumentSymbol[]>(
            'vscode.executeDocumentSymbolProvider',
            doc.uri
        );

        assert.ok(symbols && symbols.length > 0, 'Should return document symbols');

        const foldingRanges = await vscode.commands.executeCommand<vscode.FoldingRange[]>(
            'vscode.executeFoldingRangeProvider',
            doc.uri
        );

        assert.ok(foldingRanges && foldingRanges.length > 0, 'Should return folding ranges');
    });

    test('Provides definition and signature help', async () => {
        const content = `
:PROCEDURE DefinitionTarget;
    :DECLARE nValue;
    nValue := 1;
:ENDPROC;

:PROCEDURE CallSite;
    DefinitionTarget(1);
    Len("test");
:ENDPROC;
`;
        const doc = await vscode.workspace.openTextDocument({ language: 'ssl', content });
        await vscode.window.showTextDocument(doc);

        const position = new vscode.Position(7, 5);
        const definitions = await vscode.commands.executeCommand<vscode.Location[]>(
            'vscode.executeDefinitionProvider',
            doc.uri,
            position
        );

        assert.ok(definitions && definitions.length > 0, 'Should provide definition locations');

        const signaturePosition = new vscode.Position(8, 8);
        const signatureHelp = await vscode.commands.executeCommand<vscode.SignatureHelp>(
            'vscode.executeSignatureHelpProvider',
            doc.uri,
            signaturePosition,
            '('
        );

        assert.ok(signatureHelp && signatureHelp.signatures.length > 0, 'Should provide signature help');
    });

    test('Provides rename support for variables and procedures', async () => {
        const content = `
:PROCEDURE RenameTest;
    :DECLARE sName;
    sName := "hello";
    Len(sName);
:ENDPROC;
`;
        const doc = await vscode.workspace.openTextDocument({ language: 'ssl', content });
        await vscode.window.showTextDocument(doc);

        // Position on sName declaration
        const position = new vscode.Position(2, 16);
        const edit = await vscode.commands.executeCommand<vscode.WorkspaceEdit>(
            'vscode.executeDocumentRenameProvider',
            doc.uri,
            position,
            'sNewName'
        );

        assert.ok(edit, 'Should return a workspace edit for rename');
        const edits = edit.get(doc.uri);
        assert.ok(edits && edits.length >= 2, 'Should rename at least declaration and usage');
    });

    test('Provides inlay hints for function parameters', async () => {
        const config = vscode.workspace.getConfiguration('ssl');
        await config.update('intellisense.inlayHints.enabled', true, vscode.ConfigurationTarget.Global);
        await config.update('intellisense.inlayHints.minParameterCount', 2, vscode.ConfigurationTarget.Global);
        await new Promise(resolve => setTimeout(resolve, 300));

        const content = `
:PROCEDURE InlayTest;
    :DECLARE sVal;
    sVal := SubStr("hello", 1, 3);
:ENDPROC;
`;
        const doc = await vscode.workspace.openTextDocument({ language: 'ssl', content });
        await vscode.window.showTextDocument(doc);

        const range = new vscode.Range(0, 0, 5, 0);
        const hints = await vscode.commands.executeCommand<vscode.InlayHint[]>(
            'vscode.executeInlayHintProvider',
            doc.uri,
            range
        );

        assert.ok(hints && hints.length >= 2, `Should return parameter inlay hints for 3-arg SubStr, got ${hints?.length}`);
    });

    test('Provides workspace symbol search', async () => {
        const content = `
:PROCEDURE WorkspaceSymTest;
    :DECLARE nCount;
:ENDPROC;
`;
        const doc = await vscode.workspace.openTextDocument({ language: 'ssl', content });
        await vscode.window.showTextDocument(doc);

        const symbols = await vscode.commands.executeCommand<vscode.SymbolInformation[]>(
            'vscode.executeWorkspaceSymbolProvider',
            'WorkspaceSymTest'
        );

        assert.ok(Array.isArray(symbols), 'Should return workspace symbols array');
        assert.ok(
            symbols.some(s => s.name === 'WorkspaceSymTest'),
            `Should find WorkspaceSymTest in workspace symbols, got: ${symbols.map(s => s.name).join(', ')}`
        );
    });

    test('Applies updated formatting settings via configuration change', async () => {
        const config = vscode.workspace.getConfiguration('ssl');
        const previousIndentStyle = config.get<string>('format.indentStyle', 'tab');
        const previousIndentWidth = config.get<number>('format.indentWidth', 1);

        try {
            await config.update('format.indentStyle', 'space', vscode.ConfigurationTarget.Global);
            await config.update('format.indentWidth', 4, vscode.ConfigurationTarget.Global);
            await new Promise(resolve => setTimeout(resolve, 500));

            const content = `
:PROCEDURE TestIndentChange;
:IF .T.;
:DECLARE x;
:ENDIF;
:ENDPROC;
`;
            const doc = await vscode.workspace.openTextDocument({ language: 'ssl', content });
            await vscode.window.showTextDocument(doc);

            await vscode.commands.executeCommand('editor.action.formatDocument');
            const text = doc.getText().replace(/\r\n/g, '\n');

            assert.ok(text.includes('    :IF'), 'Should format with spaces after config change');
        } finally {
            await config.update('format.indentStyle', previousIndentStyle, vscode.ConfigurationTarget.Global);
            await config.update('format.indentWidth', previousIndentWidth, vscode.ConfigurationTarget.Global);
        }
    });

    test('ssl.formatSql command honors style, keywordCase, identifierCase, and indentSpaces settings', async () => {
        const config = vscode.workspace.getConfiguration('ssl');
        try {
            await config.update('format.sql.style', 'expanded', vscode.ConfigurationTarget.Global);
            await config.update('format.sql.keywordCase', 'lower', vscode.ConfigurationTarget.Global);
            await config.update('format.sql.identifierCase', 'preserve', vscode.ConfigurationTarget.Global);
            await config.update('format.sql.indentSpaces', 2, vscode.ConfigurationTarget.Global);

            const content = 'sSql := "SELECT Id, UserName FROM SampleItems WHERE Active = 1 AND Deleted = 0";\n';
            const doc = await vscode.workspace.openTextDocument({ language: 'ssl', content });
            const editor = await vscode.window.showTextDocument(doc);
            editor.selection = new vscode.Selection(0, 8, 0, content.length - 2);

            await vscode.commands.executeCommand('ssl.formatSql');
            const out = doc.getText().replace(/\r\n/g, '\n');
            assert.ok(out.includes('select\n  Id,\n  UserName\nfrom SampleItems'), `expected expanded lower-keyword preserved-ident 2-space SQL, got:\n${out}`);
            assert.ok(out.includes('\n  and Deleted = 0'), `expected 2-space indented lower 'and', got:\n${out}`);

            // Blank-line-leading indented raw SQL selection preserves both the blank line and \t\t indent
            const rawDoc = await vscode.workspace.openTextDocument({
                language: 'ssl',
                content: '/* query ;\n\n\t\tSELECT Id, UserName FROM SampleItems WHERE Active = 1\n'
            });
            const rawEditor = await vscode.window.showTextDocument(rawDoc);
            rawEditor.selection = new vscode.Selection(1, 0, 2, '\t\tSELECT Id, UserName FROM SampleItems WHERE Active = 1'.length);
            await vscode.commands.executeCommand('ssl.formatSql');
            const rawOut = rawDoc.getText().replace(/\r\n/g, '\n');
            assert.ok(
                rawOut.includes('\n\n\t\tselect\n\t\t  Id,\n\t\t  UserName\n\t\tfrom SampleItems\n\t\twhere Active = 1'),
                `expected blank-line-prefixed raw SQL selection to preserve \\t\\t indent on all lines, got:\n${rawOut}`
            );
        } finally {
            await config.update('format.sql.style', undefined, vscode.ConfigurationTarget.Global);
            await config.update('format.sql.keywordCase', undefined, vscode.ConfigurationTarget.Global);
            await config.update('format.sql.identifierCase', undefined, vscode.ConfigurationTarget.Global);
            await config.update('format.sql.indentSpaces', undefined, vscode.ConfigurationTarget.Global);
        }
    });

    test('ssl.toggleInlayHints toggles inlay hints setting off and back on', async () => {
        const config = vscode.workspace.getConfiguration('ssl');
        try {
            await config.update('intellisense.inlayHints.enabled', true, vscode.ConfigurationTarget.Global);
            const doc = await vscode.workspace.openTextDocument({ language: 'ssl', content: ':PROCEDURE T;\n:ENDPROC;\n' });
            await vscode.window.showTextDocument(doc);

            await vscode.commands.executeCommand('ssl.toggleInlayHints');
            assert.strictEqual(
                vscode.workspace.getConfiguration('ssl', doc).get<boolean>('intellisense.inlayHints.enabled'),
                false,
                'ssl.toggleInlayHints should flip enabled from true to false'
            );

            await vscode.commands.executeCommand('ssl.toggleInlayHints');
            assert.strictEqual(
                vscode.workspace.getConfiguration('ssl', doc).get<boolean>('intellisense.inlayHints.enabled'),
                true,
                'ssl.toggleInlayHints should flip enabled back from false to true'
            );
        } finally {
            await config.update('intellisense.inlayHints.enabled', undefined, vscode.ConfigurationTarget.Global);
        }
    });

    test('forwards [ssl] language-scoped editor.tabSize override to the language server', async () => {
        const sslConfig = vscode.workspace.getConfiguration('ssl');
        const globalEditorConfig = vscode.workspace.getConfiguration('editor');
        const langEditorConfig = vscode.workspace.getConfiguration('editor', { languageId: 'ssl' });
        try {
            await sslConfig.update('format.indentStyle', 'tab', vscode.ConfigurationTarget.Global);
            await sslConfig.update('format.wrapLength', 60, vscode.ConfigurationTarget.Global);
            await globalEditorConfig.update('tabSize', 4, vscode.ConfigurationTarget.Global);
            await langEditorConfig.update('tabSize', 8, vscode.ConfigurationTarget.Global, true);
            await new Promise(resolve => setTimeout(resolve, 400));

            // 3 tabs + 40 chars: 64 cols at tabSize=8 (wraps >60), 52 cols at global tabSize=4 (fits), 46 cols at tabSize=2 (fits)
            const sample = ':PROCEDURE TabTest;\n\t:IF .T.;\n\t\t:IF .T.;\n\t\t\tsOut := SubStr("abcdefghijklmno", 1, 5);\n\t\t:ENDIF;\n\t:ENDIF;\n:ENDPROC;\n';
            const doc8 = await vscode.workspace.openTextDocument({ language: 'ssl', content: sample });
            await vscode.window.showTextDocument(doc8);
            await vscode.commands.executeCommand('editor.action.formatDocument');
            const out8 = doc8.getText().replace(/\r\n/g, '\n');

            await langEditorConfig.update('tabSize', 2, vscode.ConfigurationTarget.Global, true);
            await new Promise(resolve => setTimeout(resolve, 400));

            const doc2 = await vscode.workspace.openTextDocument({ language: 'ssl', content: sample });
            await vscode.window.showTextDocument(doc2);
            await vscode.commands.executeCommand('editor.action.formatDocument');
            const out2 = doc2.getText().replace(/\r\n/g, '\n');

            assert.ok(out8.split('\n').length > out2.split('\n').length,
                `expected [ssl] editor.tabSize=8 to wrap more than tabSize=2:\n--- tabSize=8 ---\n${out8}\n--- tabSize=2 ---\n${out2}`);
        } finally {
            await langEditorConfig.update('tabSize', undefined, vscode.ConfigurationTarget.Global, true);
            await globalEditorConfig.update('tabSize', undefined, vscode.ConfigurationTarget.Global);
            await sslConfig.update('format.indentStyle', undefined, vscode.ConfigurationTarget.Global);
            await sslConfig.update('format.wrapLength', undefined, vscode.ConfigurationTarget.Global);
        }
    });

    test('ssl.format.wrapLength=0 disables line wrapping in the language server', async () => {
        const sslConfig = vscode.workspace.getConfiguration('ssl');
        const longLine = '\tsOut := SubStr("abcdefghijklmnopqrstuvwxyz0123456789abcdefghijklmnopqrstuvwxyz", 1, 10);';
        const sample = `:PROCEDURE WrapZeroTest;\n${longLine}\n:ENDPROC;\n`;
        try {
            await sslConfig.update('format.wrapLength', 60, vscode.ConfigurationTarget.Global);
            await new Promise(resolve => setTimeout(resolve, 400));
            const doc60 = await vscode.workspace.openTextDocument({ language: 'ssl', content: sample });
            await vscode.window.showTextDocument(doc60);
            await vscode.commands.executeCommand('editor.action.formatDocument');
            const out60 = doc60.getText().replace(/\r\n/g, '\n');

            await sslConfig.update('format.wrapLength', 0, vscode.ConfigurationTarget.Global);
            await new Promise(resolve => setTimeout(resolve, 400));
            const doc0 = await vscode.workspace.openTextDocument({ language: 'ssl', content: sample });
            await vscode.window.showTextDocument(doc0);
            await vscode.commands.executeCommand('editor.action.formatDocument');
            const out0 = doc0.getText().replace(/\r\n/g, '\n');

            assert.ok(out60.split('\n').length > out0.split('\n').length,
                `expected wrapLength=60 to wrap while wrapLength=0 stays single-line:\n--- 60 ---\n${out60}\n--- 0 ---\n${out0}`);
            assert.ok(out0.includes(longLine), `expected wrapLength=0 to keep the long call on one line, got:\n${out0}`);
        } finally {
            await sslConfig.update('format.wrapLength', undefined, vscode.ConfigurationTarget.Global);
        }
    });
});
