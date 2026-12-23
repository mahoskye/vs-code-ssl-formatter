import * as assert from 'assert';
import * as vscode from 'vscode';
import { SSLCodeLensProvider } from '../src/sslCodeLensProvider';

describe('CodeLens Provider Tests', () => {
    it('Detects DoProc references strings even with SSL comments', async () => {
        const text = `
/* This is an SSL comment;
:PROCEDURE TallyWidgets;
:ENDPROC;

/* Another SSL comment;
:PROCEDURE Main;
    DoProc("TallyWidgets");
:ENDPROC;
`;
        const document = await vscode.workspace.openTextDocument({ content: text, language: 'ssl' });
        const provider = new SSLCodeLensProvider();
        const codeLenses = provider.provideCodeLenses(document, new vscode.CancellationTokenSource().token);

        assert.strictEqual(codeLenses.length, 2, 'Should find 2 procedures');

        // Find TallyWidgets lens at line 2
        const tallyLens = codeLenses.find(l => l.range.start.line === 2);

        if (tallyLens) {
            assert.strictEqual(tallyLens.command?.title, '1 reference', 'Should count DoProc string as reference');
        } else {
            assert.fail('Could not find CodeLens for TallyWidgets');
        }
    });

    it('handles substring procedure names, ignores non-target args, SSL comments, :REGION and :BEGININLINECODE', async () => {
        const text = [
            ':PROCEDURE PRO;',
            ':ENDPROC;',
            '',
            ':PROCEDURE Target;',
            ':ENDPROC;',
            '',
            ':PROCEDURE Main;',
            '\tDoProc("PRO", {"Target"});',
            '\tDoProc([PRO]);',
            '\t/* banner */ DoProc("Target");',
            '\t:REGION Raw;',
            '\t:PROCEDURE FakeRegion;',
            '\tDoProc("Target");',
            '\t:ENDREGION;',
            '\t:BEGININLINECODE Q;',
            '\t:PROCEDURE FakeInline;',
            '\tSELECT \'unclosed',
            '\tDoProc("Target");',
            '\t:ENDINLINECODE;',
            '\tsNote := ":PROCEDURE FakeString;";',
            ':ENDPROC;',
            ''
        ].join('\n');
        const document = await vscode.workspace.openTextDocument({ content: text, language: 'ssl', fileName: `/lens-${Math.random()}.ssl` } as any);
        const provider = new SSLCodeLensProvider();
        try {
            const lenses = provider.provideCodeLenses(document, new vscode.CancellationTokenSource().token);
            assert.strictEqual(lenses.length, 3, `expected 3 real procedures, got ${lenses.length}`);

            const proLens = lenses.find(l => l.range.start.line === 0)!;
            assert.strictEqual(proLens.command?.title, '2 references', 'PRO should count DoProc("PRO") and DoProc([PRO]) only, not its own header');

            const targetLens = lenses.find(l => l.range.start.line === 3)!;
            assert.strictEqual(targetLens.command?.title, '0 references', 'Target in 2nd DoProc arg, SSL comment, :REGION, and :BEGININLINECODE must not count');
        } finally {
            provider.dispose();
        }
    });

    it('follows SSL compiler :ENDREGION;/:ENDINLINECODE; closer rules and rejects concatenated DoProc targets', async () => {
        const text = [
            ':REGION Notes;',
            ':ENDREGION without semicolon',
            ':PROCEDURE FakeInRegion;',
            ':ENDPROC;',
            ':ENDREGION;',
            ':BEGININLINECODE Q;',
            'SELECT 1',
            ':ENDINLINECODE',
            ';',
            ':PROCEDURE RealProc;',
            ':ENDPROC;',
            ':PROCEDURE Caller;',
            '\tDoProc("RealProc" + sSuffix);',
            '\tDoProc("RealProc");',
            ':ENDPROC;',
            ''
        ].join('\n');
        const document = await vscode.workspace.openTextDocument({ content: text, language: 'ssl', fileName: `/lens-closers-${Math.random()}.ssl` } as any);
        const provider = new SSLCodeLensProvider();
        try {
            const lenses = provider.provideCodeLenses(document, new vscode.CancellationTokenSource().token);
            assert.strictEqual(lenses.length, 2, `expected only RealProc and Caller, got ${lenses.length}`);
            const realLens = lenses.find(l => l.range.start.line === 9)!;
            assert.strictEqual(realLens.command?.title, '1 reference', 'concatenated DoProc("RealProc" + sSuffix) must not count');
        } finally {
            provider.dispose();
        }
    });
});
