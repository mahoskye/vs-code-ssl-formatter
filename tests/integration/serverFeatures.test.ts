import * as assert from 'assert';
import * as fs from 'fs';
import * as os from 'os';
import * as path from 'path';
import * as vscode from 'vscode';

/**
 * Windows can keep a folder locked for a moment after its editor closes, so
 * retry, and leave the folder to the system rather than fail a passing test.
 */
async function removeTempFolder(folder: string): Promise<void> {
    try {
        await fs.promises.rm(folder, { recursive: true, force: true, maxRetries: 10, retryDelay: 100 });
    } catch (error) {
        console.warn(`Could not remove ${folder}: ${String(error)}`);
    }
}

/**
 * Features the server answers through standard requests (starlims-lsp v0.30.0
 * to v0.35.0), checked through the commands and settings a user reaches them
 * by. The extension adds quick fixes of its own, so these also check that no
 * action shows up twice (#134).
 */
suite('Server-provided editor features', () => {

    // These two are info tier, which is hidden by default.
    suiteSetup(async () => {
        await vscode.workspace.getConfiguration('ssl').update('diagnostics.rules',
            { not_preferred_operator: 'warn', equals_vs_strict_equals: 'warn' }, vscode.ConfigurationTarget.Global);
    });
    suiteTeardown(async () => {
        await vscode.workspace.getConfiguration('ssl').update('diagnostics.rules',
            undefined, vscode.ConfigurationTarget.Global);
    });

    async function open(content: string): Promise<vscode.TextDocument> {
        const doc = await vscode.workspace.openTextDocument({ language: 'ssl', content });
        await vscode.window.showTextDocument(doc);
        return doc;
    }

    /** The range of the nth occurrence (from 0) of `text`. */
    function rangeOf(doc: vscode.TextDocument, text: string, nth = 0): vscode.Range {
        const all = doc.getText();
        let offset = all.indexOf(text);
        for (let i = 0; i < nth; i++) {
            offset = all.indexOf(text, offset + 1);
        }
        assert.ok(offset >= 0, `'${text}' (${nth}) should be in the document`);
        return new vscode.Range(doc.positionAt(offset), doc.positionAt(offset + text.length));
    }

    function codeOf(diagnostic: vscode.Diagnostic): string {
        const code = diagnostic.code;
        return String(typeof code === 'object' ? code.value : code);
    }

    async function waitFor<T>(what: string, probe: () => T | undefined | Promise<T | undefined>): Promise<T> {
        const deadline = Date.now() + 10000;
        while (Date.now() < deadline) {
            const value = await probe();
            if (value) {
                return value;
            }
            await new Promise(r => setTimeout(r, 100));
        }
        throw new Error(`timed out waiting for ${what}`);
    }

    function waitForDiagnostic(doc: vscode.TextDocument, code: string): Promise<vscode.Diagnostic> {
        return waitFor(`a ${code} diagnostic`, () =>
            vscode.languages.getDiagnostics(doc.uri).find(d => codeOf(d) === code));
    }

    async function codeActions(doc: vscode.TextDocument, range: vscode.Range, kind?: string): Promise<vscode.CodeAction[]> {
        return await vscode.commands.executeCommand<vscode.CodeAction[]>(
            'vscode.executeCodeActionProvider', doc.uri, range, kind) ?? [];
    }

    // One sample per rule that had a fix in the extension before the server
    // offered one, the rules the server has had a fix for since v0.37.0, and
    // a rule with a fix only here.
    const samples: [code: string, content: string][] = [
        ['keyword_uppercase', ':PROCEDURE Demo;\n:if .T.;\n:ENDIF;\n:ENDPROC;\n'],
        ['not_preferred_operator', ':PROCEDURE Demo;\n:PARAMETERS nA;\n:RETURN nA <> 1;\n:ENDPROC;\n'],
        ['prefer_exitcase', ':PROCEDURE Demo;\n:PARAMETERS nA;\n:BEGINCASE;\n:CASE nA == 1;\n\tnA := 2;\n:OTHERWISE;\n\tnA := 3;\n\t:EXITCASE;\n:ENDCASE;\n:ENDPROC;\n'],
        ['class_instantiation_curly', ':PROCEDURE Demo;\n:DECLARE oMail;\noMail := Email();\n:RETURN oMail;\n:ENDPROC;\n'],
        ['dot_property_access', ':PROCEDURE Demo;\n:PARAMETERS oRow;\n:RETURN oRow.Total;\n:ENDPROC;\n'],
        ['equals_vs_strict_equals', ':PROCEDURE Demo;\n:PARAMETERS sA;\n:RETURN sA = "x";\n:ENDPROC;\n'],
        ['direct_procedure_call', ':PROCEDURE Tally;\n:RETURN 1;\n:ENDPROC;\n\n:PROCEDURE Demo;\n:RETURN Tally();\n:ENDPROC;\n'],
        ['execfunction_missing_quotes', ':PROCEDURE Demo;\n:RETURN RunDS(Orders.GetPending);\n:ENDPROC;\n'],
        ['scientific_notation', ':PROCEDURE Demo;\n:DECLARE nVal;\nnVal := 7e2;\n:RETURN nVal;\n:ENDPROC;\n'],
        ['bare_keyword_statement', ':PROCEDURE Demo;\n:WHILE .T.;\n\tEXITWHILE;\n:ENDWHILE;\n:ENDPROC;\n'],
        ['bare_logical_operator', ':PROCEDURE Demo;\n:PARAMETERS bA, bB;\n:RETURN bA :AND. bB;\n:ENDPROC;\n'],
        ['comment_swallows_code', ':PROCEDURE Demo;\n:DECLARE nA;\n/* note */ nA := 1;\n:RETURN nA;\n:ENDPROC;\n'],
        ['comment_text_after_terminator', ':PROCEDURE Demo;\n:DECLARE nA;\n/* text; */\nnA := 1;\n:RETURN nA;\n:ENDPROC;\n'],
        ['redeclare_is_noop', ':PROCEDURE Demo;\n:DECLARE nA;\n:DECLARE nA;\nnA := 1;\n:RETURN nA;\n:ENDPROC;\n'],
    ];
    for (const [code, content] of samples) {
        test(`${code}: one fix and one suppression per scope, none twice`, async () => {
            const doc = await open(content);
            const diagnostic = await waitForDiagnostic(doc, code);
            const actions = await codeActions(doc, diagnostic.range, vscode.CodeActionKind.QuickFix.value);
            const titles = actions.map(a => a.title);

            assert.strictEqual(new Set(titles).size, titles.length, `titles should be unique: ${titles.join(' | ')}`);
            assert.ok(titles.includes(`Suppress '${code}' on this line`), titles.join(' | '));
            assert.ok(titles.includes(`Suppress '${code}' for this file`), titles.join(' | '));
            const fixes = actions.filter(a => a.edit && !a.title.startsWith('Suppress '));
            assert.strictEqual(fixes.length, 1, `expected one fix, got: ${titles.join(' | ')}`);
        });
    }

    test('prefer_exitcase is never the preferred fix: it can change what a script does', async () => {
        const doc = await open(samples.find(([code]) => code === 'prefer_exitcase')![1]);
        const diagnostic = await waitForDiagnostic(doc, 'prefer_exitcase');
        const actions = await codeActions(doc, diagnostic.range);
        const fix = actions.find(a => a.title.includes(':EXITCASE;'));
        assert.ok(fix, 'the fix should be offered');
        assert.ok(!fix.isPreferred, 'and not preferred');
    });

    test('a quoted :INHERIT parent is fixed into a name that validates', async () => {
        const doc = await open(':CLASS Child;\n:INHERIT "Samples.Parent";\n:DECLARE nCount;\n');
        const diagnostic = await waitForDiagnostic(doc, 'inherit_qualified_name');
        const fix = (await codeActions(doc, diagnostic.range)).find(a => a.title === 'Remove the quotes: Samples.Parent');
        assert.ok(fix, 'the fix should be offered');
        await vscode.workspace.applyEdit(fix.edit!);
        assert.strictEqual(doc.lineAt(1).text, ':INHERIT Samples.Parent;');
        await waitFor('the diagnostic to clear', () =>
            !vscode.languages.getDiagnostics(doc.uri).some(d => codeOf(d) === 'inherit_qualified_name'));
    });

    test('a quoted :INCLUDE target is fixed into a name', async () => {
        const doc = await open(':INCLUDE [Samples.Helpers];\n');
        const diagnostic = await waitForDiagnostic(doc, 'include_quoted_target');
        const fix = (await codeActions(doc, diagnostic.range)).find(a => a.title === 'Remove the quotes: Samples.Helpers');
        assert.ok(fix, 'the fix should be offered');
        await vscode.workspace.applyEdit(fix.edit!);
        assert.strictEqual(doc.lineAt(0).text, ':INCLUDE Samples.Helpers;');
    });

    test('source.fixAll runs on save and leaves prefer_exitcase alone', async () => {
        const folder = fs.mkdtempSync(path.join(os.tmpdir(), 'ssl-fixall-'));
        const editorConfig = vscode.workspace.getConfiguration('editor');
        try {
            const file = path.join(folder, 'demo.ssl');
            fs.writeFileSync(file, ':PROCEDURE Demo;\n:PARAMETERS nA;\n:BEGINCASE;\n:CASE nA <> 1;\n\tnA := 2;\n:OTHERWISE;\n\tnA := 3;\n:ENDCASE;\n:ENDPROC;\n');
            await editorConfig.update('codeActionsOnSave', { 'source.fixAll': 'explicit' }, vscode.ConfigurationTarget.Global);

            const doc = await vscode.workspace.openTextDocument(file);
            const editor = await vscode.window.showTextDocument(doc);
            await waitForDiagnostic(doc, 'not_preferred_operator');
            // Soon after startup VS Code can save without running its on-save
            // actions (it never asks the server for them), so save again
            // until they run.
            await waitFor('Fix All to run on save', async () => {
                await editor.edit(e => e.insert(new vscode.Position(0, 0), '\n'));
                await vscode.commands.executeCommand('workbench.action.files.save');
                return !doc.isDirty && doc.getText().includes(':CASE nA != 1;');
            });
            assert.ok(!doc.getText().includes(':EXITCASE'), doc.getText());
        } finally {
            await editorConfig.update('codeActionsOnSave', undefined, vscode.ConfigurationTarget.Global);
            await vscode.commands.executeCommand('workbench.action.closeActiveEditor');
            await removeTempFolder(folder);
        }
    });

    test('Expand Selection grows by SSL structure', async () => {
        const doc = await open(':PROCEDURE Demo;\n:PARAMETERS nA;\n:IF nA > 1;\n\tnA := Max(nA, 2);\n:ENDIF;\n:ENDPROC;\n');
        const position = rangeOf(doc, '2)').start;
        const chains = await vscode.commands.executeCommand<vscode.SelectionRange[]>(
            'vscode.executeSelectionRangeProvider', doc.uri, [position]);
        const texts: string[] = [];
        for (let r: vscode.SelectionRange | undefined = chains[0]; r; r = r.parent) {
            texts.push(doc.getText(r.range));
        }
        assert.ok(texts.some(t => t === 'nA := Max(nA, 2);'), `the statement should be a step: ${JSON.stringify(texts)}`);
        assert.ok(texts.some(t => t.startsWith(':IF') && /:ENDIF;?$/.test(t)), `the :IF block should be a step: ${JSON.stringify(texts)}`);

        const editor = vscode.window.activeTextEditor!;
        editor.selection = new vscode.Selection(position, position);
        const before = editor.selection;
        await vscode.commands.executeCommand('editor.action.smartSelect.expand');
        await waitFor('the selection to grow', () => !editor.selection.isEqual(before) && editor.selection.contains(before));
    });

    test('rename to a name in use fails with a message that names it', async () => {
        const doc = await open(':PROCEDURE Demo;\n:DECLARE sId, sName;\nsId := "1";\nsName := sId;\n:ENDPROC;\n');
        const position = rangeOf(doc, 'sId').start;
        await assert.rejects(
            async () => vscode.commands.executeCommand('vscode.executeDocumentRenameProvider', doc.uri, position, 'sName'),
            (error: Error) => /sName/.test(error.message)
        );
    });

    test('rename covers SQL placeholders', async () => {
        const doc = await open(':PROCEDURE Demo;\n:PARAMETERS sId;\n:RETURN SQLExecute("SELECT nA FROM items WHERE code = ?sId?");\n:ENDPROC;\n');
        const edit = await vscode.commands.executeCommand<vscode.WorkspaceEdit>(
            'vscode.executeDocumentRenameProvider', doc.uri, rangeOf(doc, 'sId').start, 'sCode');
        await vscode.workspace.applyEdit(edit);
        assert.ok(doc.getText().includes('?sCode?'), doc.getText());
    });

    test('document highlights follow scope and tell writes from reads', async () => {
        const doc = await open(':PROCEDURE First;\n:DECLARE nA;\nnA := 1;\n:RETURN nA;\n:ENDPROC;\n\n:PROCEDURE Second;\n:DECLARE nA;\n:RETURN nA;\n:ENDPROC;\n');
        const highlights = await vscode.commands.executeCommand<vscode.DocumentHighlight[]>(
            'vscode.executeDocumentHighlights', doc.uri, rangeOf(doc, 'nA').start);
        const { Read, Write } = vscode.DocumentHighlightKind;
        assert.deepStrictEqual(
            highlights.map(h => [h.range.start.line, h.kind]).sort((a, b) => a[0]! - b[0]!),
            [[1, Write], [2, Write], [3, Read]]
        );
    });

    test('semantic tokens arrive, and the extension describes every custom modifier', async () => {
        const doc = await open(':PROCEDURE Demo;\n:PUBLIC gRate;\ngRate := nMissing;\n:ENDPROC;\n');
        const legend = await vscode.commands.executeCommand<vscode.SemanticTokensLegend>(
            'vscode.provideDocumentSemanticTokensLegend', doc.uri);
        const tokens = await vscode.commands.executeCommand<vscode.SemanticTokens>(
            'vscode.provideDocumentSemanticTokens', doc.uri);
        assert.ok(legend && tokens && tokens.data.length > 0, 'the server should send tokens');

        const seen = new Set<string>();
        for (let i = 0; i < tokens.data.length; i += 5) {
            legend.tokenModifiers.forEach((modifier, bit) => {
                if (tokens.data[i + 4] & (1 << bit)) {
                    seen.add(`${legend.tokenTypes[tokens.data[i + 3]]}.${modifier}`);
                }
            });
        }
        assert.ok(seen.has('variable.public'), [...seen].join(', '));
        assert.ok(seen.has('variable.unknown'), [...seen].join(', '));

        const standard = ['declaration', 'definition', 'readonly', 'static', 'deprecated', 'abstract',
            'async', 'modification', 'documentation', 'defaultLibrary'];
        const contributed = vscode.extensions.getExtension('mahoskye.vs-code-ssl-formatter')!
            .packageJSON.contributes.semanticTokenModifiers.map((m: { id: string }) => m.id);
        assert.deepStrictEqual(
            legend.tokenModifiers.filter(m => !standard.includes(m)).sort(),
            [...contributed].sort()
        );
    });

    test('a plain SQL data source gets no file suppression', async () => {
        const folder = fs.mkdtempSync(path.join(os.tmpdir(), 'ssl-ds-'));
        try {
            const file = path.join(folder, 'query.ds');
            fs.writeFileSync(file, 'SELECT nA FROM items;\n');
            const doc = await vscode.workspace.openTextDocument(file);
            await vscode.window.showTextDocument(doc);
            const diagnostic = await waitForDiagnostic(doc, 'datasource_sql_semicolon');
            const titles = (await codeActions(doc, diagnostic.range)).map(a => a.title);
            assert.ok(!titles.some(t => t.startsWith('Suppress ')), titles.join(' | '));
        } finally {
            await vscode.commands.executeCommand('workbench.action.closeActiveEditor');
            await removeTempFolder(folder);
        }
    });

    test('datasource_sql_colon_placeholder: one preferred fix in the SQL, no suppression', async () => {
        const folder = fs.mkdtempSync(path.join(os.tmpdir(), 'ssl-ds-'));
        try {
            const file = path.join(folder, 'items.ds');
            fs.writeFileSync(file, ':PARAMETERS sName := "";\nSELECT ID FROM ITEMS WHERE NAME LIKE:sName\n');
            const doc = await vscode.workspace.openTextDocument(file);
            await vscode.window.showTextDocument(doc);
            const diagnostic = await waitForDiagnostic(doc, 'datasource_sql_colon_placeholder');
            const actions = await codeActions(doc, diagnostic.range, vscode.CodeActionKind.QuickFix.value);
            const edits = actions.filter(a => a.edit);
            assert.strictEqual(edits.length, 1, `expected one fix, got: ${actions.map(a => a.title).join(' | ')}`);
            assert.ok(edits[0].isPreferred, 'and it should be preferred');
            await vscode.workspace.applyEdit(edits[0].edit!);
            assert.ok(doc.getText().includes('LIKE @sName'), doc.getText());
            await vscode.commands.executeCommand('workbench.action.files.save');
        } finally {
            await vscode.commands.executeCommand('workbench.action.closeActiveEditor');
            await removeTempFolder(folder);
        }
    });

    test('new findings without a fix get one suppression per scope', async () => {
        const doc = await open(':PROCEDURE Demo;\n:PARAMETERS nA;\nRunSQL("DELETE FROM ITEMS WHERE ID = ?", {nA});\n:ENDPROC;\n');
        const diagnostic = await waitForDiagnostic(doc, 'sql_values_misplaced');
        assert.strictEqual(diagnostic.severity, vscode.DiagnosticSeverity.Error);
        const titles = (await codeActions(doc, diagnostic.range, vscode.CodeActionKind.QuickFix.value))
            .map(a => a.title).filter(t => t.includes('sql_values_misplaced'));
        assert.deepStrictEqual(titles.sort(), [
            "Suppress 'sql_values_misplaced' for this file",
            "Suppress 'sql_values_misplaced' on this line"
        ]);

        // In inline code the server's own suppression is the file form.
        const inline = await open(':PROCEDURE Demo;\n:BEGININLINECODE Q;\n:WHILE .T.;\nLOOP;\n:ENDWHILE;\n:ENDINLINECODE;\n:ENDPROC;\n');
        const bare = await waitForDiagnostic(inline, 'bare_keyword_statement');
        const edits = (await codeActions(inline, bare.range, vscode.CodeActionKind.QuickFix.value)).filter(a => a.edit);
        assert.deepStrictEqual(edits.map(a => a.title), ["Suppress 'bare_keyword_statement' in this file"]);
    });

    test('multi-line SQL string and code block get one file suppression, not two', async () => {
        const sqlDoc = await open(
            ':PROCEDURE Demo;\n:PARAMETERS oRow;\n:DECLARE aRows;\naRows := SQLExecute("\nSELECT a FROM t\nWHERE b IN (?oRow:Items?)\n");\n:RETURN aRows;\n:ENDPROC;\n'
        );
        const sqlDiag = await waitForDiagnostic(sqlDoc, 'udobject_array_in_clause');
        const sqlSuppress = (await codeActions(sqlDoc, sqlDiag.range, vscode.CodeActionKind.QuickFix.value))
            .filter(a => a.title.startsWith('Suppress '));
        assert.strictEqual(sqlSuppress.length, 1, `expected 1 suppression, got: ${sqlSuppress.map(a => a.title).join(' | ')}`);

        const blockDoc = await open(
            ':PROCEDURE Demo;\n:DECLARE fn;\nfn := {|sX|\n\tsX = "a"\n};\n:RETURN fn;\n:ENDPROC;\n'
        );
        const blockDiag = await waitForDiagnostic(blockDoc, 'equals_vs_strict_equals');
        const blockSuppress = (await codeActions(blockDoc, blockDiag.range, vscode.CodeActionKind.QuickFix.value))
            .filter(a => a.title.startsWith('Suppress '));
        assert.strictEqual(blockSuppress.length, 1, `expected 1 suppression, got: ${blockSuppress.map(a => a.title).join(' | ')}`);

        const inlineDoc = await open(':BEGININLINECODE Q; body :ENDINLINECODE; :if .T.;\n:ENDIF;\n');
        const inlineDiag = await waitForDiagnostic(inlineDoc, 'keyword_uppercase');
        const inlineSuppress = (await codeActions(inlineDoc, inlineDiag.range, vscode.CodeActionKind.QuickFix.value))
            .filter(a => a.title.startsWith('Suppress '));
        assert.strictEqual(inlineSuppress.length, 1, `expected 1 suppression on single-line :BEGININLINECODE, got: ${inlineSuppress.map(a => a.title).join(' | ')}`);
    });

    test('ssl.format.formatOnSave formats background SSL files during Save All', async () => {
        const folder = fs.mkdtempSync(path.join(os.tmpdir(), 'ssl-saveall-'));
        const config = vscode.workspace.getConfiguration('ssl');
        try {
            const sslFile = path.join(folder, 'bg.ssl');
            const txtFile = path.join(folder, 'other.txt');
            fs.writeFileSync(sslFile, ':PROCEDURE Bg;\n:if .T.;\n:DECLARE nA;\nnA:=1;\n:ENDIF;\n:ENDPROC;\n');
            fs.writeFileSync(txtFile, 'plain text\n');

            await config.update('format.formatOnSave', true, vscode.ConfigurationTarget.Global);

            const sslDoc = await vscode.workspace.openTextDocument(sslFile);
            const sslEditor = await vscode.window.showTextDocument(sslDoc);
            await sslEditor.edit(e => e.insert(new vscode.Position(3, 0), ''));
            // Make dirty with unformatted statement
            await sslEditor.edit(e => e.replace(new vscode.Range(3, 0, 3, 6), 'nA:=2;'));

            // Switch active editor away to a non-SSL file before Save All (includeUntitled=false)
            const txtDoc = await vscode.workspace.openTextDocument(txtFile);
            await vscode.window.showTextDocument(txtDoc);

            await vscode.workspace.saveAll(false);
            await waitFor('background SSL document to format and save', () =>
                !sslDoc.isDirty && sslDoc.getText().includes('\t\tnA := 2;') && sslDoc.getText().includes('\t:IF .T.;')
            );
        } finally {
            await config.update('format.formatOnSave', undefined, vscode.ConfigurationTarget.Global);
            await vscode.commands.executeCommand('workbench.action.closeAllEditors');
            await removeTempFolder(folder);
        }
    });

    test('v0.36.0 diagnostics fire: missing_semicolon, glued_logical_operator, duplicate_procedure, unknown_method', async () => {
        const missingSemiDoc = await open(':PROCEDURE Demo;\n:RETURN 1\n');
        await waitForDiagnostic(missingSemiDoc, 'missing_semicolon');

        const gluedDoc = await open(':PROCEDURE Demo;\n:PARAMETERS bA, bB;\n:RETURN bA.AND.bB;\n:ENDPROC;\n');
        await waitForDiagnostic(gluedDoc, 'glued_logical_operator');

        const dupDoc = await open(':PROCEDURE Same;\n:RETURN 1;\n:ENDPROC;\n\n:PROCEDURE same;\n:RETURN 2;\n:ENDPROC;\n');
        await waitForDiagnostic(dupDoc, 'duplicate_procedure');

        const methodDoc = await open(':CLASS SampleRule;\n:PROCEDURE Run;\n:RETURN Me:MissingHelper();\n:ENDPROC;\n');
        await waitForDiagnostic(methodDoc, 'unknown_method');
    });

    test('v0.36.0 class navigation: Me:Method() goes to definition and hovers', async () => {
        const doc = await open(
            ':CLASS CalcRule;\n:DECLARE nFactor;\n\n:PROCEDURE Compute;\n:PARAMETERS nVal;\n:RETURN nVal * Me:nFactor;\n:ENDPROC;\n\n:PROCEDURE Run;\n:RETURN Me:Compute(4);\n:ENDPROC;\n'
        );
        const callPos = rangeOf(doc, 'Compute(4)').start;
        const defs = await vscode.commands.executeCommand<vscode.Location[]>(
            'vscode.executeDefinitionProvider', doc.uri, callPos);
        assert.ok(defs && defs.length > 0, 'Me:Compute should resolve to definition');
        assert.strictEqual(defs[0].range.start.line, 3, 'definition should land on :PROCEDURE Compute');

        const hovers = await vscode.commands.executeCommand<vscode.Hover[]>(
            'vscode.executeHoverProvider', doc.uri, callPos);
        assert.ok(hovers && hovers.length > 0, 'Me:Compute should provide hover');
    });

    test('v0.36.0 formatting leaves prose untouched while formatting single-use SQL variable', async () => {
        const content = [
            ':PROCEDURE Demo;',
            ':DECLARE sMsg, sSql;',
            'sMsg := "Select Sample, Test, Result from the grid and click Export to send them to the customer today";',
            'sSql := "select column_one, column_two, column_three, column_four from sample_items where id = 1 and status = \'OPEN\'";',
            'SQLExecute(sSql);',
            ':RETURN sMsg;',
            ':ENDPROC;',
            '',
        ].join('\n');
        const doc = await open(content);
        await vscode.commands.executeCommand('editor.action.formatDocument');
        const formatted = doc.getText();
        assert.ok(
            formatted.includes('"Select Sample, Test, Result from the grid and click Export to send them to the customer today"'),
            `prose string should remain untouched, got:\n${formatted}`
        );
        assert.ok(
            formatted.includes('SELECT') && formatted.includes('FROM'),
            `single-use SQL variable passed to SQLExecute should be formatted, got:\n${formatted}`
        );
    });
});
