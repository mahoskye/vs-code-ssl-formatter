import { describe, it } from 'mocha';
import { expect } from 'chai';
import * as vscode from 'vscode';
import { toggleCommentLines } from '../src/utils/commentToggle';
import { buildCommentOperations } from '../src/sslCommentController';

describe('SSL Comment Toggle', () => {
	it('comments and uncomments a single line without duplicating semicolons', () => {
		const original = ':IF nValue > 0;';
		const commented = toggleCommentLines([original]);
		expect(commented.lines).to.deep.equal(['/* :IF nValue > 0;']);
		const uncommented = toggleCommentLines(commented.lines);
		expect(uncommented.lines).to.deep.equal([original]);
	});

	it('wraps multi-line selections with SSL comment markers', () => {
		const lines = ['\t:IF nValue > 0;', '\t\tnValue := 1;', '\t:ENDIF;'];
		const commented = toggleCommentLines(lines);
		expect(commented.lines).to.deep.equal(['\t/* :IF nValue > 0;', '\t\t/* nValue := 1;', '\t/* :ENDIF;']);
		const uncommented = toggleCommentLines(commented.lines);
		expect(uncommented.lines).to.deep.equal(lines);
	});

	it('preserves inline comments inside selections', () => {
		const lines = ['\tnValue := 1; /* keep me;', '\t:RETURN nValue;'];
		const commented = toggleCommentLines(lines);
		const uncommented = toggleCommentLines(commented.lines);
		expect(uncommented.lines).to.deep.equal(lines);
	});

	it('adds terminator when commenting whitespace-only lines', () => {
		const commented = toggleCommentLines(['\t   ']);
		expect(commented.lines).to.deep.equal(['\t   /* ;']);
	});

	it('round-trips a single blank line', () => {
		const original = [''];
		const commented = toggleCommentLines(original);
		expect(commented.lines).to.deep.equal(['/* ;']);
		const uncommented = toggleCommentLines(commented.lines);
		expect(uncommented.lines).to.deep.equal(original);
	});

	it('round-trips an indented blank line preserving indent', () => {
		const original = ['\t   '];
		const commented = toggleCommentLines(original);
		const uncommented = toggleCommentLines(commented.lines);
		expect(uncommented.lines).to.deep.equal(['\t   ']);
	});

	it('round-trips a mixed selection containing a leading blank line', () => {
		const original = ['', ':IF Empty(a);', '  :RETURN b;', ':ENDIF;'];
		const commented = toggleCommentLines(original);
		const uncommented = toggleCommentLines(commented.lines);
		expect(uncommented.lines).to.deep.equal(original);
	});

	it('uncomments multiple inline-commented lines when selected together', () => {
		const commented = ['\t/* :IF nValue > 0;', '\t/* nValue := 1;', '\t/* :ENDIF;'];
		const uncommented = toggleCommentLines(commented);
		expect(uncommented.lines).to.deep.equal(['\t:IF nValue > 0;', '\tnValue := 1;', '\t:ENDIF;']);
	});

	it('uncomments a 2-line and 3-line SSL comment without deleting text on the first or last line', () => {
		const threeLine = toggleCommentLines(['/* Purpose: calc', '   Author: Dev', '   Updated: 2026;']);
		expect(threeLine.action).to.equal('uncommented');
		expect(threeLine.lines).to.deep.equal(['Purpose: calc', '   Author: Dev', '   Updated: 2026']);

		const twoLine = toggleCommentLines(['/* Line 1', '   Line 2;']);
		expect(twoLine.action).to.equal('uncommented');
		expect(twoLine.lines).to.deep.equal(['Line 1', '   Line 2']);
	});

	it('does not strip trailing semicolon from live code sharing the closing line of a multi-line comment', () => {
		const mixed = ['/* note', '   end ; x := 1;'];
		const result = toggleCommentLines(mixed);
		expect(result.action).to.equal('commented');
		expect(result.lines.join('\n')).to.include('x := 1;');
	});

	it('unwraps a bare wrapper block comment (/* ... ;) cleanly', () => {
		const unwrapped = toggleCommentLines(['\t/*', '\tline one', '\tline two', '\t;']);
		expect(unwrapped.action).to.equal('uncommented');
		expect(unwrapped.lines).to.deep.equal(['\tline one', '\tline two']);
	});

	it('buildCommentOperations merges overlapping multi-cursor selections into non-overlapping ranges', async () => {
		const doc = await vscode.workspace.openTextDocument({
			language: 'ssl',
			content: [
				'line0',
				'line1',
				'line2',
				'line3',
				'line4',
				'/* block start',
				'   block mid',
				'   block end;'
			].join('\n'),
			fileName: `/comment-ctrl-${Math.random()}.ssl`
		} as any);
		const selections = [
			new vscode.Selection(5, 0, 7, 5),
			new vscode.Selection(3, 0, 6, 3)
		];
		const ops = buildCommentOperations(doc, selections);
		expect(ops.length).to.equal(1);
		expect(ops[0].range.start.line).to.equal(3);
		expect(ops[0].range.end.line).to.equal(7);
	});
});
