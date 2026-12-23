
import * as assert from 'assert';
import * as vscode from 'vscode';
import { describe, it } from 'mocha';
import { SSLCodeActionProvider } from '../src/sslCodeActionProvider';

describe('Code Actions: LSP-emitted slug codes', () => {

    function diagnostic(range: vscode.Range, message: string, code: string): vscode.Diagnostic {
        const d = new vscode.Diagnostic(range, message, vscode.DiagnosticSeverity.Warning);
        d.code = code;
        return d;
    }

    function context(diag: vscode.Diagnostic): vscode.CodeActionContext {
        return {
            diagnostics: [diag],
            only: undefined,
            triggerKind: vscode.CodeActionTriggerKind.Invoke
        };
    }

    it('udobject_array_in_clause: extracts UDObject property to a local var', async function () {
        const content = `:PROCEDURE Test;
SqlExecute("SELECT * FROM t WHERE id IN (?o:Items?)");
:ENDPROC;
`;
        const doc = await vscode.workspace.openTextDocument({ language: 'ssl', content, fileName: `/test-${Math.random()}.ssl` } as any);

        // Range covers '?o:Items?' on line 1.
        const lineText = doc.lineAt(1).text;
        const startCol = lineText.indexOf('?o:Items?');
        const endCol = startCol + '?o:Items?'.length;
        const range = new vscode.Range(1, startCol, 1, endCol);
        const diag = diagnostic(range, "UDObject array property '?o:Items?' in IN clause", 'udobject_array_in_clause');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);

        const fix = actions.find(a => a.title.startsWith('Extract'));
        assert.ok(fix, 'expected an extract-to-local code action');

        await vscode.workspace.applyEdit(fix.edit!);
        const newContent = doc.getText();
        assert.ok(newContent.includes(':DECLARE aItems;'), 'should declare the new local');
        assert.ok(newContent.includes('aItems := o:Items;'), 'should assign the property to it');
        assert.ok(newContent.includes('?aItems?'), 'should rewrite the placeholder');
        assert.ok(!newContent.includes('?o:Items?'), 'old placeholder should be gone');
    });
});

describe('Code Actions: v1.7.0 additions', () => {

    function diagnostic(range: vscode.Range, message: string, code: string): vscode.Diagnostic {
        const d = new vscode.Diagnostic(range, message, vscode.DiagnosticSeverity.Warning);
        d.code = code;
        return d;
    }

    function context(diag: vscode.Diagnostic): vscode.CodeActionContext {
        return {
            diagnostics: [diag],
            only: undefined,
            triggerKind: vscode.CodeActionTriggerKind.Invoke
        };
    }

    async function openDoc(content: string): Promise<vscode.TextDocument> {
        return vscode.workspace.openTextDocument({
            language: 'ssl',
            content,
            fileName: `/test-${Math.random()}.ssl`
        } as any);
    }

    it('step_spacing: inserts a single space before :STEP', async function () {
        const doc = await openDoc(`:FOR i := 1 :TO 10:STEP 2;\n:NEXT;\n`);
        const lineText = doc.lineAt(0).text;
        const start = lineText.indexOf(':STEP');
        const range = new vscode.Range(0, start, 0, start + ':STEP'.length);
        const diag = diagnostic(range, "step needs space", 'step_spacing');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title.includes("space before"));
        assert.ok(fix, 'expected step-spacing fix');
        await vscode.workspace.applyEdit(fix.edit!);
        assert.ok(doc.getText().includes(' :STEP'));
    });

    it('comment_termination: appends semicolon when missing', async function () {
        const doc = await openDoc(`/* note text\n:PROCEDURE T;\n:ENDPROC;\n`);
        // Span the comment text on line 0.
        const range = new vscode.Range(0, 0, 0, doc.lineAt(0).text.length);
        const diag = diagnostic(range, "missing terminator", 'comment_termination');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title.includes("Terminate"));
        assert.ok(fix, 'expected terminator fix');
        await vscode.workspace.applyEdit(fix.edit!);
        assert.ok(doc.getText().startsWith('/* note text;'));
    });

    it('redeclare_is_noop: deletes the duplicate :DECLARE line', async function () {
        const doc = await openDoc(`:DECLARE x;\n:DECLARE x;\nx := 1;\n`);
        // The server's range covers the repeated name.
        const range = new vscode.Range(1, 9, 1, 10);
        const diag = diagnostic(range, "redundant", 'redeclare_is_noop');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title.includes('Remove'));
        assert.ok(fix, 'expected remove fix');
        await vscode.workspace.applyEdit(fix.edit!);
        const text = doc.getText();
        // Only one :DECLARE x; remains.
        const declareCount = (text.match(/:DECLARE x;/g) || []).length;
        assert.strictEqual(declareCount, 1);
    });

    it('parameters_first: moves :PARAMETERS up after :PROCEDURE', async function () {
        const doc = await openDoc(`:PROCEDURE T;\nnLocal := 1;\n:PARAMETERS sFoo;\n:ENDPROC;\n`);
        const range = new vscode.Range(2, 0, 2, doc.lineAt(2).text.length);
        const diag = diagnostic(range, "must be first", 'parameters_first');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title.includes("PARAMETERS"));
        assert.ok(fix, 'expected parameters-first fix');
        await vscode.workspace.applyEdit(fix.edit!);
        const lines = doc.getText().split('\n');
        const procIdx = lines.findIndex(l => /^:PROCEDURE/.test(l));
        const paramsIdx = lines.findIndex(l => /^:PARAMETERS/.test(l));
        assert.strictEqual(paramsIdx, procIdx + 1, ':PARAMETERS should be on the line after :PROCEDURE');
    });

    it('default_after_parameters: moves :DEFAULT up after :PARAMETERS', async function () {
        const doc = await openDoc(`:PROCEDURE T;\n:PARAMETERS sFoo;\nnLocal := 1;\n:DEFAULT sFoo := "hello";\n:ENDPROC;\n`);
        const range = new vscode.Range(3, 0, 3, doc.lineAt(3).text.length);
        const diag = diagnostic(range, "after :PARAMETERS", 'default_after_parameters');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title.includes("DEFAULT"));
        assert.ok(fix, 'expected default-after-parameters fix');
        await vscode.workspace.applyEdit(fix.edit!);
        const lines = doc.getText().split('\n');
        const paramsIdx = lines.findIndex(l => /^:PARAMETERS/.test(l));
        const defaultIdx = lines.findIndex(l => /^:DEFAULT/.test(l));
        assert.strictEqual(defaultIdx, paramsIdx + 1, ':DEFAULT should be directly after :PARAMETERS');
    });

    it('universal: suppress for this file inserts @ssl-disable at top', async function () {
        const doc = await openDoc(`:PROCEDURE T;\n\tnLocal := 1;\n:ENDPROC;\n`);
        const range = new vscode.Range(1, 1, 1, 7);
        const diag = diagnostic(range, "synthetic", 'keyword_uppercase');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title.startsWith("Suppress 'keyword_uppercase' for this file"));
        assert.ok(fix, 'expected file-suppress action');
        await vscode.workspace.applyEdit(fix.edit!);
        assert.ok(doc.getText().startsWith('/* @ssl-disable keyword_uppercase;\n:PROCEDURE T;'),
            `expected directive at top, got:\n${doc.getText()}`);
    });

    it('universal: suppress actions only appear for known LSP slugs', async function () {
        const doc = await openDoc(`:PROCEDURE T;\n\tnLocal := 1;\n:ENDPROC;\n`);
        const range = new vscode.Range(1, 1, 1, 7);
        // A code the server does not emit should NOT get the universal suppress actions.
        const diag = diagnostic(range, "synthetic", 'not-a-server-rule');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        assert.strictEqual(
            actions.find(a => a.title.includes('Suppress')),
            undefined,
            'universal suppress should not be offered for codes the server does not emit',
        );
    });

    it('universal: open docs action targets ssl-docs URL when message names a reference element', async function () {
        const doc = await openDoc(`:PROCEDURE T;\n\tRunSQL("SELECT ?nId? FROM t");\n:ENDPROC;\n`);
        const range = new vscode.Range(1, 1, 1, 7);
        const diag = diagnostic(range, "Function 'RunSQL' does not support ?name? SQL placeholders", 'named_sql_param_unsupported');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title.startsWith("Show docs for 'RunSQL'"));
        assert.ok(fix, `expected docs link action; got titles: ${actions.map(a => a.title).join(', ')}`);
        assert.strictEqual(fix.command?.command, 'vscode.open');
        const target = (fix.command?.arguments?.[0] as vscode.Uri).toString();
        assert.ok(target.includes('content/reference/functions/RunSQL.md'),
            `expected docs URL, got: ${target}`);
    });

    it('universal: open docs normalizes operators, special-forms, and built-in class casing to valid reference paths', async function () {
        const doc = await openDoc('nA := 1;\n');
        const range = new vscode.Range(0, 0, 0, 2);
        const provider = new SSLCodeActionProvider();

        const cases: Array<[string, string, string]> = [
            ['bare_logical_operator', "Bare logical operator 'AND' must be written '.AND.'", 'content/reference/operators/and.md'],
            ['constructor_outside_class', "'Constructor' is only valid inside a :CLASS file", 'content/reference/special-forms/constructor.md'],
            ['me_outside_class', "'Me' is only valid inside a :CLASS file", 'content/reference/special-forms/me.md'],
            ['class_instantiation_curly', "Built-in class 'email' must be instantiated with curly braces", 'content/reference/classes/Email.md'],
            ['named_sql_param_unsupported', "Function 'runsql' does not support ?name? SQL placeholders", 'content/reference/functions/RunSQL.md'],
            ['named_sql_param_unsupported', "Function 'lsearch' does not support ?name? SQL placeholders", 'content/reference/functions/LSearch.md'],
            ['named_sql_param_unsupported', "Function 'getssldataset' does not support ?name? SQL placeholders", 'content/reference/functions/GetSSLDataset.md'],
        ];
        for (const [slug, message, expectedSuffix] of cases) {
            const diag = diagnostic(range, message, slug);
            const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
            const fix = actions.find(a => a.title.startsWith('Show docs for '));
            assert.ok(fix, `expected Show docs for ${slug}`);
            const target = (fix.command?.arguments?.[0] as vscode.Uri).toString();
            assert.ok(target.endsWith(expectedSuffix), `${slug}: expected ${expectedSuffix}, got ${target}`);
        }
    });

    it('universal: execfunction_class_target docs action targets the functions category', async function () {
        const doc = await openDoc(`:PROCEDURE T;\n\tExecFunction("Lib.Helper", {});\n:ENDPROC;\n`);
        const range = new vscode.Range(1, 1, 1, 13);
        // The slug contains 'class' (the invalid target) but the quoted
        // element is ExecFunction itself — the link must not land in classes/.
        const diag = diagnostic(range,
            "'ExecFunction' cannot run 'Lib.Helper' - the target is a class file, which has no script entry point (and class methods are not invokable this way). Instantiate with CreateUdObject and call the method on the instance.",
            'execfunction_class_target');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title.startsWith("Show docs for 'ExecFunction'"));
        assert.ok(fix, `expected docs link action; got titles: ${actions.map(a => a.title).join(', ')}`);
        const target = (fix.command?.arguments?.[0] as vscode.Uri).toString();
        assert.ok(target.includes('content/reference/functions/ExecFunction.md'),
            `expected functions-category docs URL, got: ${target}`);
    });

    it('universal: raiseerror_in_catch docs action targets the RaiseError functions page', async function () {
        const doc = await openDoc(`:PROCEDURE T;\n:TRY;\n:CATCH;\n\tRaiseError("boom");\n:ENDTRY;\n:ENDPROC;\n`);
        const range = new vscode.Range(3, 1, 3, 11);
        const diag = diagnostic(range,
            "'RaiseError' inside ':CATCH' - the error handler should not raise; move the raise into the ':TRY' block it belongs to",
            'raiseerror_in_catch');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title.startsWith("Show docs for 'RaiseError'"));
        assert.ok(fix, `expected docs link action; got titles: ${actions.map(a => a.title).join(', ')}`);
        const target = (fix.command?.arguments?.[0] as vscode.Uri).toString();
        assert.ok(target.includes('content/reference/functions/RaiseError.md'),
            `expected RaiseError docs URL, got: ${target}`);
    });

    it('nested_iif: rewrites assignment-form IIF into :IF/:ELSE block', async function () {
        const doc = await openDoc(`:PROCEDURE T;\n\tx := IIF(c, a, b);\n:ENDPROC;\n`);
        const lineText = doc.lineAt(1).text;
        const iifStart = lineText.indexOf('IIF(');
        const iifEnd = lineText.lastIndexOf(')') + 1;
        const range = new vscode.Range(1, iifStart, 1, iifEnd);
        const diag = diagnostic(range, "nested IIF", 'nested_iif');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title.includes('IIF'));
        assert.ok(fix, 'expected nested-iif refactor');
        assert.ok(fix.kind?.contains(vscode.CodeActionKind.RefactorRewrite),
            'should be a refactor.rewrite kind');
        await vscode.workspace.applyEdit(fix.edit!);
        const text = doc.getText();
        assert.ok(text.includes(':IF c;'));
        assert.ok(text.includes('x := a;'));
        assert.ok(text.includes(':ELSE;'));
        assert.ok(text.includes('x := b;'));
        assert.ok(text.includes(':ENDIF;'));
        assert.ok(!text.includes('IIF('));
    });

    it('nested_iif: refuses trailing expressions, malformed trailing comma, and handles bracket strings', async function () {
        const provider = new SSLCodeActionProvider();
        for (const line of [
            '\tsRes := IIF(bA, IIF(bB, 1, 2), 3) + Upper(sX);',
            '\tsRes := IIF(bA, IIF(bB, 1, 2), 3) + (nOff);',
            '\tsRes := IIF(bA, 1, 2,);',
        ]) {
            const doc = await openDoc(`:PROCEDURE T;\n${line}\n:ENDPROC;\n`);
            const range = new vscode.Range(1, line.indexOf('IIF('), 1, line.length - 1);
            const actions = provider.provideCodeActions(doc, range, context(diagnostic(range, 'nested IIF', 'nested_iif')), {} as vscode.CancellationToken);
            assert.strictEqual(actions.find(a => a.title.includes('IIF')), undefined, `must refuse: ${line}`);
        }

        const bracketLine = "\tsRes := IIF(bA, [don't], [can't]);";
        const doc = await openDoc(`:PROCEDURE T;\n${bracketLine}\n:ENDPROC;\n`);
        const range = new vscode.Range(1, bracketLine.indexOf('IIF('), 1, bracketLine.length - 1);
        const actions = provider.provideCodeActions(doc, range, context(diagnostic(range, 'nested IIF', 'nested_iif')), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title.includes('IIF'));
        assert.ok(fix, 'should handle bracket strings containing apostrophes');
        await vscode.workspace.applyEdit(fix.edit!);
        assert.ok(doc.getText().includes("sRes := [don't];"));
        assert.ok(doc.getText().includes("sRes := [can't];"));
    });
});

describe('Code Actions: v1.19.0 additions (LSP v0.18.0 rules)', () => {

    function diagnostic(range: vscode.Range, message: string, code: string): vscode.Diagnostic {
        const d = new vscode.Diagnostic(range, message, vscode.DiagnosticSeverity.Warning);
        d.code = code;
        return d;
    }

    function context(diag: vscode.Diagnostic): vscode.CodeActionContext {
        return {
            diagnostics: [diag],
            only: undefined,
            triggerKind: vscode.CodeActionTriggerKind.Invoke
        };
    }

    async function openDoc(content: string): Promise<vscode.TextDocument> {
        return vscode.workspace.openTextDocument({
            language: 'ssl',
            content,
            fileName: `/test-${Math.random()}.ssl`
        } as any);
    }

    it('exitcase_after_return: removes a whole-line :EXITCASE;', async function () {
        const doc = await openDoc(`:BEGINCASE;\n:CASE x = 1;\n\t:RETURN 1;\n\t:EXITCASE;\n:ENDCASE;\n`);
        const lineText = doc.lineAt(3).text;
        const start = lineText.indexOf(':EXITCASE');
        const range = new vscode.Range(3, start, 3, start + ':EXITCASE'.length);
        const diag = diagnostic(range, 'unreachable exitcase', 'exitcase_after_return');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title === "Remove unreachable ':EXITCASE'");
        assert.ok(fix, 'expected exitcase fix');
        await vscode.workspace.applyEdit(fix.edit!);
        const text = doc.getText();
        assert.ok(!text.includes(':EXITCASE'), `got: ${text}`);
        assert.ok(text.includes(':RETURN 1;\n:ENDCASE;') || text.includes(':RETURN 1;'), 'return survives');
        assert.strictEqual(doc.lineCount, 5, 'line removed entirely');
    });

    it('exitcase_after_return: removes keyword and semicolon on a shared line', async function () {
        const doc = await openDoc(`:BEGINCASE;\n:CASE x = 1;\n\t:RETURN 1; :EXITCASE;\n:ENDCASE;\n`);
        const lineText = doc.lineAt(2).text;
        const start = lineText.indexOf(':EXITCASE');
        const range = new vscode.Range(2, start, 2, start + ':EXITCASE'.length);
        const diag = diagnostic(range, 'unreachable exitcase', 'exitcase_after_return');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title === "Remove unreachable ':EXITCASE'");
        assert.ok(fix, 'expected exitcase fix');
        await vscode.workspace.applyEdit(fix.edit!);
        const text = doc.getText();
        assert.ok(!text.includes(':EXITCASE'), `got: ${text}`);
        assert.ok(text.includes(':RETURN 1;'), 'return survives');
    });

    it('exitcase_after_return: removes whole-line :EXITCASE on the last line of a file without trailing newline', async function () {
        const doc = await openDoc(`:BEGINCASE;\n:CASE x = 1;\n\t:RETURN 1;\n\t:EXITCASE;`);
        const lineText = doc.lineAt(3).text;
        const start = lineText.indexOf(':EXITCASE');
        const range = new vscode.Range(3, start, 3, start + ':EXITCASE'.length);
        const diag = diagnostic(range, 'unreachable exitcase', 'exitcase_after_return');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title === "Remove unreachable ':EXITCASE'");
        assert.ok(fix, 'expected exitcase fix on last line');
        await vscode.workspace.applyEdit(fix.edit!);
        assert.strictEqual(doc.getText(), `:BEGINCASE;\n:CASE x = 1;\n\t:RETURN 1;`);
    });

    it('invalid_limstypeex_comparison: suggests the nearest valid result string', async function () {
        const doc = await openDoc(`:IF LimsTypeEx(x) == "NUMBER";\n:ENDIF;\n`);
        const lineText = doc.lineAt(0).text;
        const start = lineText.indexOf('"NUMBER"');
        const range = new vscode.Range(0, start, 0, start + '"NUMBER"'.length);
        const diag = diagnostic(range, 'LimsTypeEx never returns "NUMBER"', 'invalid_limstypeex_comparison');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title === 'Replace with "NUMERIC"');
        assert.ok(fix, `expected NUMERIC suggestion; got titles: ${actions.map(a => a.title).join(', ')}`);
        await vscode.workspace.applyEdit(fix.edit!);
        assert.ok(doc.getText().includes('== "NUMERIC"'), `got: ${doc.getText()}`);
    });

    it('invalid_limstypeex_comparison: preserves single-quote style', async function () {
        const doc = await openDoc(`:IF LimsTypeEx(x) == 'CODE BLOCK';\n:ENDIF;\n`);
        const lineText = doc.lineAt(0).text;
        const start = lineText.indexOf("'CODE BLOCK'");
        const range = new vscode.Range(0, start, 0, start + "'CODE BLOCK'".length);
        const diag = diagnostic(range, 'LimsTypeEx never returns "CODE BLOCK"', 'invalid_limstypeex_comparison');

        const provider = new SSLCodeActionProvider();
        const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
        const fix = actions.find(a => a.title === "Replace with 'CODEBLOCK'");
        assert.ok(fix, `expected CODEBLOCK suggestion; got titles: ${actions.map(a => a.title).join(', ')}`);
        await vscode.workspace.applyEdit(fix.edit!);
        assert.ok(doc.getText().includes("== 'CODEBLOCK'"), `got: ${doc.getText()}`);
    });

    it('invalid_limstypeex_comparison: no rewrite for empty, unrelated, or short ambiguous literals (never maps to NIL)', async function () {
        const provider = new SSLCodeActionProvider();
        for (const lit of ['"WIDGET_HANDLE"', '""', '"FOO"', '"INT"', '"BOOL"', '"NUM"']) {
            const doc = await openDoc(`:IF LimsTypeEx(x) == ${lit};\n:ENDIF;\n`);
            const lineText = doc.lineAt(0).text;
            const start = lineText.indexOf(lit);
            const range = new vscode.Range(0, start, 0, start + lit.length);
            const diag = diagnostic(range, `LimsTypeEx never returns ${lit}`, 'invalid_limstypeex_comparison');

            const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
            const fix = actions.find(a => a.title.startsWith('Replace with'));
            assert.ok(!fix, `expected no rewrite for ${lit}; got: ${fix?.title}`);
        }
        // Short prefixes "STR" / "OBJ" must never suggest "NIL"
        for (const [lit, expected] of [['"STR"', '"STRING"'], ['"OBJ"', '"OBJECT"'], ['"NILL"', '"NIL"']]) {
            const doc = await openDoc(`:IF LimsTypeEx(x) == ${lit};\n:ENDIF;\n`);
            const lineText = doc.lineAt(0).text;
            const start = lineText.indexOf(lit);
            const range = new vscode.Range(0, start, 0, start + lit.length);
            const diag = diagnostic(range, `LimsTypeEx never returns ${lit}`, 'invalid_limstypeex_comparison');

            const actions = provider.provideCodeActions(doc, range, context(diag), {} as vscode.CancellationToken);
            const fix = actions.find(a => a.title.startsWith('Replace with'));
            assert.strictEqual(fix?.title, `Replace with ${expected}`, `unexpected rewrite for ${lit}`);
        }
    });
});

describe('Code Actions: left to the server (LSP v0.35.0, #134)', () => {

    function diagnostic(range: vscode.Range, message: string, code: string): vscode.Diagnostic {
        const d = new vscode.Diagnostic(range, message, vscode.DiagnosticSeverity.Error);
        d.code = code;
        return d;
    }

    async function actionsFor(
        content: string, target: string, code: string, fileName = `/test-${Math.random()}.ssl`
    ): Promise<{ doc: vscode.TextDocument, actions: vscode.CodeAction[] }> {
        const doc = await vscode.workspace.openTextDocument({ language: 'ssl', content, fileName } as any);
        const offset = content.indexOf(target);
        assert.ok(offset >= 0, `'${target}' should be in the sample`);
        const line = content.slice(0, offset).split('\n').length - 1;
        const column = offset - (content.lastIndexOf('\n', offset - 1) + 1);
        const range = new vscode.Range(line, column, line, column + target.length);
        const context: vscode.CodeActionContext = {
            diagnostics: [diagnostic(range, 'synthetic', code)],
            only: undefined,
            triggerKind: vscode.CodeActionTriggerKind.Invoke
        };
        const actions = new SSLCodeActionProvider()
            .provideCodeActions(doc, range, context, {} as vscode.CancellationToken);
        return { doc, actions };
    }

    // Each of these has a fix in the server, so one here would show twice.
    const serverFixes: [code: string, content: string, target: string][] = [
        ['keyword_uppercase', ':if .T.;\n:ENDIF;\n', ':if'],
        ['not_preferred_operator', 'bDone := nA <> nB;\n', '<>'],
        ['prefer_exitcase', ':BEGINCASE;\n:CASE nA == 1;\n\tnB := 1;\n:ENDCASE;\n', ':CASE'],
        ['class_instantiation_curly', 'oMail := Email("a");\n', 'Email("a")'],
        ['dot_property_access', 'nA := oRow.Total;\n', '.'],
        ['equals_vs_strict_equals', 'bSame := sA = sB;\n', '= sB'],
        ['trailing_skip_commas', 'Tally(nA,,);\n', ',,'],
        ['direct_procedure_call', 'Tally(nA);\n', 'Tally'],
        ['execfunction_missing_quotes', 'RunDS(Orders.GetPending);\n', 'Orders.GetPending'],
        ['scientific_notation', 'nVal := 7e2;\n', '7e2'],
    ];
    for (const [code, content, target] of serverFixes) {
        it(`${code}: offers only the file suppression`, async function () {
            const { actions } = await actionsFor(content, target, code);
            assert.deepStrictEqual(
                actions.filter(a => a.edit).map(a => a.title),
                [`Suppress '${code}' for this file`]
            );
        });
    }

    for (const code of ['script_size_ceiling', 'script_size_review', 'internal_error']) {
        it(`${code}: gets no file suppression`, async function () {
            const { actions } = await actionsFor('nA := 1;\n', 'nA', code);
            assert.deepStrictEqual(actions.map(a => a.title), []);
        });
    }

    for (const name of ['/query.ds', '/query.DS', '/query.ds.txt']) {
        it(`no file suppression in a data source (${name})`, async function () {
            // An SSL comment on top would make the query read as SSL.
            const { actions } = await actionsFor('SELECT nA FROM items;\n', ';', 'datasource_sql_semicolon', name);
            assert.deepStrictEqual(actions.map(a => a.title), []);
        });
    }

    describe('no duplicate file suppression where starlims-lsp v0.36.0 emits file form', () => {
        const serverFileSuppressedCases: Array<[string, string, string, string]> = [
            ['interior line of multi-line double-quoted string',
                'aRows := SQLExecute("\nSELECT a FROM t\nWHERE b IN (?o:Items?)\n");\n', '?o:Items?', 'udobject_array_in_clause'],
            ['interior line of multi-line bracket string',
                'aRows := SQLExecute([\nSELECT a FROM t\nWHERE b IN (?o:Items?)\n]);\n', '?o:Items?', 'udobject_array_in_clause'],
            ['interior line of multi-line comment',
                '/* first line\nsecond line;\n', 'second', 'comment_runs_into_code'],
            ['interior line of multi-line code block',
                'fn := {|x|\n\t:RETURN x = "a";\n};\n', '= "a"', 'equals_vs_strict_equals'],
            ['interior line of :REGION body',
                ':REGION Raw;\nline inside\n:ENDREGION;\n', 'line inside', 'unexpected_token'],
            ['code on :ENDINLINECODE line',
                ':BEGININLINECODE Q;\nSELECT \'unclosed\n:ENDINLINECODE; :if .T.;\n', ':if', 'keyword_uppercase'],
            ['single-line :BEGININLINECODE followed by code',
                ':BEGININLINECODE Q; body :ENDINLINECODE; :if .T.;\n', ':if', 'keyword_uppercase'],
            ['quoted :BEGININLINECODE name containing semicolon',
                ':BEGININLINECODE "a;b";\nbody line\n:ENDINLINECODE; :if .T.;\n', ':if', 'keyword_uppercase'],
            [':PROCEDURE preceded by inline visibility annotation sharing its line with code',
                'nA := 1; /*@private;\n:PROCEDURE Demo;\n:ENDPROC;\n', ':PROCEDURE', 'procedure_length_review'],
        ];

        for (const [what, content, target, code] of serverFileSuppressedCases) {
            it(`omits file suppression for ${what}`, async function () {
                const { actions } = await actionsFor(content, target, code);
                assert.strictEqual(
                    actions.find(a => a.title.startsWith('Suppress ')),
                    undefined,
                    `unexpected suppression action: ${actions.map(a => a.title).join(', ')}`
                );
            });
        }

        it('still offers file suppression on a single-line code block, after :ENDINLINECODE;, and after comment containing /*@private;', async function () {
            const singleBlock = await actionsFor('fn := {|x| x = "a"};\n', '= "a"', 'equals_vs_strict_equals');
            assert.ok(singleBlock.actions.some(a => a.title === "Suppress 'equals_vs_strict_equals' for this file"));

            const afterInline = await actionsFor(
                ":BEGININLINECODE Q;\nSELECT 'unclosed\n:ENDINLINECODE;\n:if .T.;\n:ENDIF;\n",
                ':if', 'keyword_uppercase'
            );
            assert.ok(afterInline.actions.some(a => a.title === "Suppress 'keyword_uppercase' for this file"));

            const standaloneAnnot = await actionsFor(
                '/*@private;\n:PROCEDURE Demo;\n:ENDPROC;\n',
                ':PROCEDURE', 'procedure_length_review'
            );
            assert.ok(standaloneAnnot.actions.some(a => a.title === "Suppress 'procedure_length_review' for this file"));

            const commentMentioningAnnot = await actionsFor(
                '/* note /*@private;\n:PROCEDURE Demo;\n:ENDPROC;\n',
                ':PROCEDURE', 'procedure_length_review'
            );
            assert.ok(commentMentioningAnnot.actions.some(a => a.title === "Suppress 'procedure_length_review' for this file"));

            const codeBlockWithArraySubscript = await actionsFor(
                'b := {|x|\n\ta := {1, 2}["]"];\n\tnBad := 1;\n};\nnAfter := 2;\n',
                'nAfter', 'undeclared_variable'
            );
            assert.ok(codeBlockWithArraySubscript.actions.some(a => a.title === "Suppress 'undeclared_variable' for this file"));

            const newlineCloserInline = await actionsFor(
                ':BEGININLINECODE Q;\nSELECT 1\n:ENDINLINECODE\n;\nnAfter := 2;\n',
                'nAfter', 'undeclared_variable'
            );
            assert.ok(newlineCloserInline.actions.some(a => a.title === "Suppress 'undeclared_variable' for this file"));
        });
    });

    describe('no broken Show docs links for user identifiers or invalid tokens', () => {
        const noDocsCases: Array<[string, string]> = [
            ['direct_procedure_call', "Custom procedure 'Tally' must be invoked via DoProc"],
            ['invalid_sql_param', "SQL parameter 'sFoo' is not declared"],
            ['duplicate_procedure', "Procedure 'MyProc' is already defined on line 1"],
            ['unknown_procedure', "Procedure 'AddUpp' is not defined"],
            ['glued_logical_operator', "SSL reads no '.AND.' here: its dot joins 'nA' before it"],
            ['procedure_length_review', "Procedure 'LongProc' has 90 code lines"],
            ['class_name_collision', "Class 'MyClass' collides with another class"],
            ['one_class_per_file', "Class 'SecondClass' declared in a file that already has a class"],
            ['unknown_keyword', "Unknown keyword ':BOGUS'"],
            ['endclass_invalid', "':ENDCLASS' is not a valid SSL keyword"],
            ['doproc_in_class', "Use Me:Helper() instead of DoProc('Helper') inside a class"],
        ];

        for (const [code, message] of noDocsCases) {
            it(`${code}: does not offer Show docs`, async function () {
                const doc = await vscode.workspace.openTextDocument({
                    language: 'ssl', content: 'nA := 1;\n', fileName: `/test-${Math.random()}.ssl`
                } as any);
                const range = new vscode.Range(0, 0, 0, 2);
                const diag = diagnostic(range, message, code);
                const actions = new SSLCodeActionProvider().provideCodeActions(
                    doc, range,
                    { diagnostics: [diag], only: undefined, triggerKind: vscode.CodeActionTriggerKind.Invoke },
                    {} as vscode.CancellationToken
                );
                assert.strictEqual(
                    actions.find(a => a.title.startsWith('Show docs')),
                    undefined,
                    `unexpected docs action for ${code}: ${actions.map(a => a.title).join(', ')}`
                );
            });
        }
    });
});

describe('Code Actions: quoted :INHERIT and :INCLUDE names (#133)', () => {

    async function unquote(content: string, target: string, code: string) {
        const doc = await vscode.workspace.openTextDocument({
            language: 'ssl', content, fileName: `/test-${Math.random()}.ssl`
        } as any);
        const start = content.indexOf(target);
        const range = new vscode.Range(0, start, 0, start + target.length);
        const diag = new vscode.Diagnostic(range, 'synthetic', vscode.DiagnosticSeverity.Error);
        diag.code = code;
        const actions = new SSLCodeActionProvider().provideCodeActions(
            doc, range,
            { diagnostics: [diag], only: undefined, triggerKind: vscode.CodeActionTriggerKind.Invoke },
            {} as vscode.CancellationToken
        );
        const fix = actions.find(a => a.title.startsWith('Remove the quotes'));
        if (fix) {
            assert.strictEqual(fix.isPreferred, true);
            await vscode.workspace.applyEdit(fix.edit!);
        }
        return fix ? doc.getText() : undefined;
    }

    for (const quoted of ['"Samples.Parent"', "'Samples.Parent'", '[Samples.Parent]', '" Samples.Parent "']) {
        it(`:INHERIT ${quoted} becomes a name`, async function () {
            assert.strictEqual(
                await unquote(`:INHERIT ${quoted};\n`, quoted, 'inherit_qualified_name'),
                ':INHERIT Samples.Parent;\n'
            );
        });
    }

    it(':INCLUDE takes a name with or without a category', async function () {
        assert.strictEqual(
            await unquote(':INCLUDE "Samples.Helpers";\n', '"Samples.Helpers"', 'include_quoted_target'),
            ':INCLUDE Samples.Helpers;\n'
        );
        assert.strictEqual(
            await unquote(':INCLUDE "Helpers";\n', '"Helpers"', 'include_quoted_target'),
            ':INCLUDE Helpers;\n'
        );
    });

    for (const target of ['Parent', '"Parent"', '"Samples:Parent"', '"Samples."', '""']) {
        it(`:INHERIT ${target} gets no fix, since the result would not compile`, async function () {
            assert.strictEqual(
                await unquote(`:INHERIT ${target};\n`, target, 'inherit_qualified_name'),
                undefined
            );
        });
    }
});

describe('Code Actions: fixes edit whole statements, not lines', () => {

    /**
     * Runs the fix for `code` with the diagnostic on the last occurrence of
     * `target`, the range the server reports. Returns the edited text, or
     * undefined when no fix is offered.
     */
    async function applyFix(code: string, content: string, target: string): Promise<string | undefined> {
        const doc = await vscode.workspace.openTextDocument({
            language: 'ssl', content, fileName: `/test-${Math.random()}.ssl`
        } as any);
        const offset = content.lastIndexOf(target);
        assert.ok(offset >= 0, `'${target}' should be in the sample`);
        const range = new vscode.Range(doc.positionAt(offset), doc.positionAt(offset + target.length));
        const diag = new vscode.Diagnostic(range, 'test', vscode.DiagnosticSeverity.Warning);
        diag.code = code;
        const actions = new SSLCodeActionProvider().provideCodeActions(
            doc, range, { diagnostics: [diag], only: undefined, triggerKind: vscode.CodeActionTriggerKind.Invoke },
            {} as vscode.CancellationToken);
        const fix = actions.find(a => a.isPreferred);
        if (!fix) {
            return undefined;
        }
        await vscode.workspace.applyEdit(fix.edit!);
        return doc.getText();
    }

    /** `after` is the expected text; undefined means no fix may be offered. */
    type Case = [what: string, before: string, target: string, after: string | undefined];

    const cases: Record<string, Case[]> = {
        redeclare_is_noop: [
            ['keeps the other names when the last repeats',
                ':PARAMETERS nA;\n:DECLARE nTotal, nA;\nnTotal := nA;\n', 'nA;\nnT',
                ':PARAMETERS nA;\n:DECLARE nTotal;\nnTotal := nA;\n'],
            ['keeps the other names when the first repeats',
                ':PARAMETERS nA;\n:DECLARE nA, nTotal;\n', 'nA, ',
                ':PARAMETERS nA;\n:DECLARE nTotal;\n'],
            ['keeps the other names when a middle one repeats',
                ':PARAMETERS nA;\n:DECLARE nB, nA, nC;\n', 'nA, ',
                ':PARAMETERS nA;\n:DECLARE nB, nC;\n'],
            ['handles a list that spans lines',
                ':PARAMETERS nA;\n:DECLARE nB,\n\tnA,\n\tnC;\n', 'nA,',
                ':PARAMETERS nA;\n:DECLARE nB,\n\tnC;\n'],
            ['removes a one-name statement that spans lines',
                ':DECLARE nA;\n:DECLARE\n\tnA;\nnA := 1;\n', 'nA;\nnA',
                ':DECLARE nA;\nnA := 1;\n'],
            ['keeps code and comments on the same line',
                ':DECLARE nA;\nnA := 1; :DECLARE nA; /* a note;\n', 'nA; /*',
                ':DECLARE nA;\nnA := 1; /* a note;\n'],
            ['removes the last line of a file without a final line break',
                ':DECLARE nA;\n:DECLARE nA;', 'nA;',
                ':DECLARE nA;'],
            ['leaves a :PARAMETERS list alone',
                ':DECLARE nA;\n:PARAMETERS nA, nB;\n', 'nA, nB', undefined],
            ['leaves a list with comments in it alone',
                ':PARAMETERS nA;\n:DECLARE nB, /* running total;\n\tnA;\n', 'nA;', undefined],
            ['leaves an inline-code block alone, which is opaque template text (D23)',
                ':DECLARE nA;\n:BEGININLINECODE Calc;\n:DECLARE nA;\n:ENDINLINECODE;\n', 'nA;', undefined],
            ['still works below a :BEGININLINECODE body containing an unclosed quote',
                ":BEGININLINECODE Q;\nSELECT 'unclosed\n:ENDINLINECODE;\n:PROCEDURE Demo;\n:DECLARE nA;\n:DECLARE nA;\n:ENDPROC;\n", 'nA;\n:ENDPROC',
                ":BEGININLINECODE Q;\nSELECT 'unclosed\n:ENDINLINECODE;\n:PROCEDURE Demo;\n:DECLARE nA;\n:ENDPROC;\n"],
            ['handles array literal subscripting {1, 2}[1] without entering bracket-string mode',
                ':PROCEDURE Demo;\n:DECLARE nA;\nnA := {1, 2}[1];\n:DECLARE nA;\n:ENDPROC;\n', 'nA;\n:ENDPROC',
                ':PROCEDURE Demo;\n:DECLARE nA;\nnA := {1, 2}[1];\n:ENDPROC;\n'],
            ['leaves a statement without its semicolon alone',
                ':DECLARE nA;\n:DECLARE nA\nnB := 1;\n', 'nA\n', undefined],
        ],
        udobject_array_in_clause: [
            ['inserts above a statement whose string spans lines',
                '\taRows := SQLExecute("\n\t\tSELECT a FROM t\n\t\tWHERE b IN (?o:Items?)\n\t");\n', '?o:Items?',
                '\t:DECLARE aItems;\n\taItems := o:Items;\n\taRows := SQLExecute("\n\t\tSELECT a FROM t\n\t\tWHERE b IN (?aItems?)\n\t");\n'],
            ['does so for a bracket string, which may hold quotes',
                'aRows := SQLExecute([\nSELECT a AS "it\'s" FROM t\nWHERE b IN (?o:Items?)\n]);\n', '?o:Items?',
                ':DECLARE aItems;\naItems := o:Items;\naRows := SQLExecute([\nSELECT a AS "it\'s" FROM t\nWHERE b IN (?aItems?)\n]);\n'],
            ['inserts above a statement whose arguments span lines',
                ':RETURN SQLExecute(\n\t"SELECT a FROM t WHERE b IN (?o:Items?)"\n);\n', '?o:Items?',
                ':DECLARE aItems;\naItems := o:Items;\n:RETURN SQLExecute(\n\t"SELECT a FROM t WHERE b IN (?aItems?)"\n);\n'],
            ['offers nothing when other code starts the line',
                ':IF bX; aRows := SQLExecute("\nSELECT a FROM t WHERE b IN (?o:Items?)"); :ENDIF;\n', '?o:Items?', undefined],
            ['offers nothing for a :CASE, which statements cannot precede',
                ':BEGINCASE;\n:CASE Empty(SQLExecute("SELECT a FROM t WHERE b IN (?o:Items?)"));\n:ENDCASE;\n', '?o:Items?', undefined],
            ['offers nothing when the local would overwrite a variable of that name',
                ':PROCEDURE T;\n:DECLARE AITEMS;\nAITEMS := {1};\nx := SQLExecute("SELECT a FROM t WHERE b IN (?o:Items?)");\n:ENDPROC;\n', '?o:Items?', undefined],
            ['offers nothing when the name is used only later, or only in a SQL string',
                ':PROCEDURE T;\nx := SQLExecute("SELECT a FROM t WHERE b IN (?o:Items?)");\ny := SQLExecute("SELECT a FROM t WHERE b IN (?aItems?)");\n:ENDPROC;\n', '?o:Items?', undefined],
            ['offers nothing at script level when a procedure uses the name',
                ':PROCEDURE T;\naItems := {1};\n:ENDPROC;\nx := SQLExecute("SELECT a FROM t WHERE b IN (?o:Items?)");\n', '?o:Items?', undefined],
            ['ignores the name in other procedures, as a property and inside longer names',
                ':PROCEDURE A;\naItems := {1};\n:ENDPROC;\n:PROCEDURE T;\naItemsOld := o:aItems;\nx := SQLExecute("SELECT a FROM t WHERE b IN (?o:Items?)");\n:ENDPROC;\n:PROCEDURE B;\naItems := {1};\n:ENDPROC;\n', '?o:Items?',
                ':PROCEDURE A;\naItems := {1};\n:ENDPROC;\n:PROCEDURE T;\naItemsOld := o:aItems;\n:DECLARE aItems;\naItems := o:Items;\nx := SQLExecute("SELECT a FROM t WHERE b IN (?aItems?)");\n:ENDPROC;\n:PROCEDURE B;\naItems := {1};\n:ENDPROC;\n'],
            ['offers nothing for a :WHILE, whose condition runs again',
                ':WHILE !Empty(SQLExecute("SELECT a FROM t WHERE b IN (?o:Items?)"));\n:ENDWHILE;\n', '?o:Items?', undefined],
        ],
        parameters_first: [
            ['moves a list that spans lines, with its comments',
                ':PROCEDURE T;\n:DECLARE nX;\n:PARAMETERS sA, /* first;\n\tsB; /* second;\nnX := 1;\n:ENDPROC;\n', ':PARAMETERS',
                ':PROCEDURE T;\n:PARAMETERS sA, /* first;\n\tsB; /* second;\n:DECLARE nX;\nnX := 1;\n:ENDPROC;\n'],
            ['moves a script-level list to the top, not into a finished procedure',
                ':PROCEDURE T;\n:RETURN 1;\n:ENDPROC;\nnX := 1;\n:PARAMETERS sA;\n', ':PARAMETERS',
                ':PARAMETERS sA;\n:PROCEDURE T;\n:RETURN 1;\n:ENDPROC;\nnX := 1;\n'],
            ['leaves an inline-code block alone (D23 opaque body)',
                ':PROCEDURE T;\n:BEGININLINECODE Calc;\nnX := 1;\n:PARAMETERS sA;\n:ENDINLINECODE;\n:ENDPROC;\n', ':PARAMETERS',
                undefined],
            ['works below a :BEGININLINECODE body with unmatched quotes',
                ":BEGININLINECODE Q;\nSELECT 'unclosed\n:ENDINLINECODE;\n:PROCEDURE T;\nnX := 1;\n:PARAMETERS sA;\n:ENDPROC;\n", ':PARAMETERS',
                ":BEGININLINECODE Q;\nSELECT 'unclosed\n:ENDINLINECODE;\n:PROCEDURE T;\n:PARAMETERS sA;\nnX := 1;\n:ENDPROC;\n"],
            ['ignores a :PROCEDURE in a string or a region',
                'sX := "\n:PROCEDURE No;\n";\n:REGION Text;\nit\'s\n:PROCEDURE No;\n:ENDREGION;\n:PARAMETERS sA;\n', ':PARAMETERS',
                ':PARAMETERS sA;\nsX := "\n:PROCEDURE No;\n";\n:REGION Text;\nit\'s\n:PROCEDURE No;\n:ENDREGION;\n'],
            ['moves the last line of a file without a final line break',
                'nX := 1;\n:PARAMETERS sA,\n\tsB;', ':PARAMETERS',
                ':PARAMETERS sA,\n\tsB;\nnX := 1;'],
            ['offers nothing when code follows on the last line',
                ':PROCEDURE T;\nnX := 1;\n:PARAMETERS sA,\n\tsB; nX := 2;\n:ENDPROC;\n', ':PARAMETERS', undefined],
            ['offers nothing when a trailing comment runs on',
                ':PROCEDURE T;\nnX := 1;\n:PARAMETERS sA; /* more\nbelow;\n:ENDPROC;\n', ':PARAMETERS', undefined],
            ['offers nothing when a comment after :PROCEDURE runs on',
                ':PROCEDURE T; /* more\nbelow;\nnX := 1;\n:PARAMETERS sA;\n:ENDPROC;\n', ':PARAMETERS', undefined],
            ['offers nothing for a second list, which would only swap the two',
                ':PROCEDURE T;\n:PARAMETERS sA;\n:PARAMETERS sB;\n:ENDPROC;\n', ':PARAMETERS', undefined],
            ['offers nothing when the list lost its semicolon',
                ':PROCEDURE T;\nnX := 1;\n:PARAMETERS sA\nnX := 2;\n:ENDPROC;\n', ':PARAMETERS', undefined],
        ],
        default_after_parameters: [
            ['inserts after a :PARAMETERS list that spans lines',
                ':PROCEDURE T;\n:PARAMETERS sA,\n\tsB;\n:DECLARE nX;\n:DEFAULT sB, "x";\n:ENDPROC;\n', ':DEFAULT',
                ':PROCEDURE T;\n:PARAMETERS sA,\n\tsB;\n:DEFAULT sB, "x";\n:DECLARE nX;\n:ENDPROC;\n'],
            ['moves a :DEFAULT that spans lines, after the ones already there',
                ':PARAMETERS sA, sB;\n:DEFAULT sA,\n\t"a";\nnX := 1;\n:DEFAULT sB, "b\n;c";\n', ':DEFAULT',
                ':PARAMETERS sA, sB;\n:DEFAULT sA,\n\t"a";\n:DEFAULT sB, "b\n;c";\nnX := 1;\n'],
            ['offers nothing when only another procedure has :PARAMETERS',
                ':PROCEDURE A;\n:PARAMETERS sA;\n:ENDPROC;\n:PROCEDURE B;\n:DEFAULT sA, "x";\n:ENDPROC;\n', ':DEFAULT', undefined],
            ['offers nothing when code follows on the same line',
                ':PARAMETERS sA;\nnX := 1;\n:DEFAULT sA, "x"; nX := 2;\n', ':DEFAULT', undefined],
        ],
    };

    for (const [code, samples] of Object.entries(cases)) {
        for (const [what, before, target, after] of samples) {
            it(`${code}: ${what}`, async () => {
                assert.strictEqual(await applyFix(code, before, target), after);
            });
        }
    }
});
