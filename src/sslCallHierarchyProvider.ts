import * as vscode from "vscode";

interface ProcedureDefinition {
	name: string;
	startLine: number;
	startChar: number;
	endLine: number;
	nameRange: vscode.Range;
}

/**
 * SSL Call Hierarchy Provider
 * Shows incoming and outgoing calls for procedures in the current document.
 */
export class SSLCallHierarchyProvider implements vscode.CallHierarchyProvider {

	public prepareCallHierarchy(
		document: vscode.TextDocument,
		position: vscode.Position,
		_token: vscode.CancellationToken
	): vscode.CallHierarchyItem | undefined {
		const procedures = this.parseProcedures(document);
		const procedure = procedures.find(p =>
			position.line >= p.startLine && position.line <= p.endLine
		);
		if (!procedure) {
			return undefined;
		}
		if (position.line === procedure.startLine) {
			return this.createCallHierarchyItem(document, procedure);
		}
		return undefined;
	}

	public provideCallHierarchyIncomingCalls(
		item: vscode.CallHierarchyItem,
		_token: vscode.CancellationToken
	): vscode.CallHierarchyIncomingCall[] {
		const document = this.findDocument(item.uri);
		if (!document) {
			return [];
		}

		const text = document.getText();
		const procedures = this.parseProcedures(document);
		const targetNameLower = item.name.toLowerCase();
		const incomingCalls: vscode.CallHierarchyIncomingCall[] = [];

		for (const proc of procedures) {
			if (proc.name.toLowerCase() === targetNameLower) {
				continue;
			}
			const procStartOffset = document.offsetAt(new vscode.Position(proc.startLine, proc.startChar));
			const procEndOffset = document.offsetAt(
				new vscode.Position(proc.endLine, document.lineAt(proc.endLine).text.length)
			);
			const procText = text.substring(procStartOffset, procEndOffset);
			const calls = this.findAllFunctionCalls(procText)
				.filter(c => c.name.toLowerCase() === targetNameLower);

			if (calls.length > 0) {
				const fromRanges = calls.map(call => new vscode.Range(
					document.positionAt(procStartOffset + call.index),
					document.positionAt(procStartOffset + call.index + call.name.length)
				));
				incomingCalls.push(
					new vscode.CallHierarchyIncomingCall(this.createCallHierarchyItem(document, proc), fromRanges)
				);
			}
		}

		return incomingCalls;
	}

	public provideCallHierarchyOutgoingCalls(
		item: vscode.CallHierarchyItem,
		_token: vscode.CancellationToken
	): vscode.CallHierarchyOutgoingCall[] {
		const document = this.findDocument(item.uri);
		if (!document) {
			return [];
		}

		const procedures = this.parseProcedures(document);
		const proceduresMap = new Map<string, ProcedureDefinition>();
		for (const proc of procedures) {
			proceduresMap.set(proc.name.toLowerCase(), proc);
		}

		const text = document.getText();
		const startOffset = document.offsetAt(item.range.start);
		const endOffset = document.offsetAt(item.range.end);
		const bodyText = text.substring(startOffset, endOffset);
		const allCalls = this.findAllFunctionCalls(bodyText);

		const groupedCalls = new Map<string, vscode.Range[]>();
		for (const call of allCalls) {
			const calledNameLower = call.name.toLowerCase();
			if (!proceduresMap.has(calledNameLower)) {
				continue;
			}
			const callStartOffset = startOffset + call.index;
			const callEndOffset = callStartOffset + call.name.length;
			const range = new vscode.Range(
				document.positionAt(callStartOffset),
				document.positionAt(callEndOffset)
			);
			const bucket = groupedCalls.get(calledNameLower) ?? [];
			bucket.push(range);
			groupedCalls.set(calledNameLower, bucket);
		}

		const outgoingCalls: vscode.CallHierarchyOutgoingCall[] = [];
		for (const [nameLower, ranges] of groupedCalls) {
			const targetProc = proceduresMap.get(nameLower)!;
			outgoingCalls.push(
				new vscode.CallHierarchyOutgoingCall(this.createCallHierarchyItem(document, targetProc), ranges)
			);
		}

		return outgoingCalls;
	}

	private findDocument(uri: vscode.Uri): vscode.TextDocument | undefined {
		const target = uri.toString();
		return vscode.workspace.textDocuments.find(doc => doc.uri.toString() === target);
	}

	private createCallHierarchyItem(document: vscode.TextDocument, proc: ProcedureDefinition): vscode.CallHierarchyItem {
		const fullRange = new vscode.Range(
			proc.startLine,
			proc.startChar,
			proc.endLine,
			document.lineAt(proc.endLine).text.length
		);
		return new vscode.CallHierarchyItem(
			vscode.SymbolKind.Function,
			proc.name,
			"",
			document.uri,
			fullRange,
			proc.nameRange
		);
	}

	/**
	 * Lexer-aware procedure finder. Ignores `:PROCEDURE` / `:ENDPROC` inside
	 * SSL comments (`/* ... ;`), strings, `:REGION`, and `:BEGININLINECODE`.
	 * Always terminates even on unclosed or adjacent `:PROCEDURE` headers.
	 */
	private parseProcedures(document: vscode.TextDocument): ProcedureDefinition[] {
		const text = document.getText();
		const codeTokens = lexCodeTokens(text);
		const procedures: ProcedureDefinition[] = [];

		let open: { name: string; startLine: number; startChar: number; nameRange: vscode.Range } | null = null;
		const lastLine = Math.max(0, document.lineCount - 1);

		for (let i = 0; i < codeTokens.length; i++) {
			const tok = codeTokens[i];
			if (tok.kind !== 'keyword') {
				continue;
			}
			const kw = tok.text.toUpperCase();
			if (kw === ':PROCEDURE') {
				const headerPos = document.positionAt(tok.start);
				if (open) {
					procedures.push({
						...open,
						endLine: Math.max(open.startLine, headerPos.line - 1)
					});
					open = null;
				}
				const next = codeTokens[i + 1];
				if (next && next.kind === 'ident') {
					const nameStart = document.positionAt(next.start);
					const nameEnd = document.positionAt(next.end);
					open = {
						name: next.text,
						startLine: headerPos.line,
						startChar: headerPos.character,
						nameRange: new vscode.Range(nameStart, nameEnd)
					};
				}
			} else if (kw === ':ENDPROC' && open) {
				const endLine = document.positionAt(tok.start).line;
				procedures.push({
					...open,
					endLine: Math.max(open.startLine, endLine)
				});
				open = null;
			}
		}

		if (open) {
			procedures.push({
				...open,
				endLine: Math.max(open.startLine, lastLine)
			});
		}

		return procedures;
	}

	/**
	 * Finds procedure/method calls in SSL code, including:
	 * - Direct and nested calls (`Helper()`, `Upper(Helper())`)
	 * - Method calls (`Me:Helper()`, `Base:Helper()`, `oObj:Helper()`)
	 * - Dispatch calls (`DoProc("Helper", ...)`, `DoProc([Helper])`, `ExecFunction("Helper", ...)`)
	 * Ignores SSL comments, strings (except the first dispatch target string),
	 * `:REGION` bodies, and `:BEGININLINECODE` bodies.
	 */
	private findAllFunctionCalls(text: string): Array<{ name: string; index: number }> {
		const tokens = lexCodeTokens(text);
		const results: Array<{ name: string; index: number }> = [];

		for (let i = 0; i < tokens.length; i++) {
			const tok = tokens[i];
			if (tok.kind !== 'ident') {
				continue;
			}
			const next = tokens[i + 1];
			if (!next || next.kind !== 'punct' || next.text !== '(') {
				continue;
			}

			// Dispatch call: DoProc("Target", ...) / ExecFunction("Target", ...)
			// Only inspect the first argument when it is a complete standalone string
			// literal followed by `,` or `)` (not `"Target" + sSuffix`).
			if (/^(?:DoProc|ExecFunction)$/i.test(tok.text)) {
				const arg = tokens[i + 2];
				const afterArg = tokens[i + 3];
				if (
					arg &&
					arg.kind === 'string' &&
					isTerminatedString(arg.text) &&
					afterArg &&
					afterArg.kind === 'punct' &&
					(afterArg.text === ',' || afterArg.text === ')')
				) {
					const inner = arg.text.slice(1, -1);
					if (/^[A-Za-z_][A-Za-z0-9_]*$/.test(inner)) {
						results.push({ name: inner, index: arg.start + 1 });
					}
				}
				continue;
			}

			results.push({ name: tok.text, index: tok.start });
		}

		return results;
	}
}

interface CodeToken {
	kind: 'keyword' | 'ident' | 'string' | 'punct';
	text: string;
	start: number;
	end: number;
}

/**
 * Minimal SSL code tokenizer skipping `/* ... ;` comments, `:REGION` raw
 * bodies, and `:BEGININLINECODE` raw bodies.
 */
function lexCodeTokens(text: string): CodeToken[] {
	const tokens: CodeToken[] = [];
	let pos = 0;

	while (pos < text.length) {
		const ch = text[pos];
		if (/\s/.test(ch)) {
			pos++;
			continue;
		}
		// SSL block comment: `/* ... ;`
		if (ch === '/' && text[pos + 1] === '*') {
			const close = text.indexOf(';', pos + 2);
			pos = close < 0 ? text.length : close + 1;
			continue;
		}

		const prev = tokens[tokens.length - 1];
		const endsValue = prev !== undefined && (
			prev.kind === 'ident' || prev.kind === 'string' ||
			prev.text === ')' || prev.text === ']' || prev.text === '}'
		);

		// Strings: `"..."`, `'...'`, or `[...]` when not a subscript
		if (ch === '"' || ch === "'" || (ch === '[' && !endsValue)) {
			const start = pos;
			pos = scanStringEnd(text, pos);
			tokens.push({ kind: 'string', text: text.slice(start, pos), start, end: pos });
			continue;
		}

		// Colon keyword vs member access (`o:Member` / `Me:Helper`)
		const isMember = prev !== undefined && prev.end === pos && (
			prev.kind === 'ident' || prev.text === ')' || prev.text === ']'
		);
		if (ch === ':' && /[A-Za-z_]/.test(text[pos + 1] ?? '') && !isMember) {
			const start = pos;
			pos += 2;
			while (pos < text.length && /\w/.test(text[pos])) {
				pos++;
			}
			const kwText = text.slice(start, pos);
			const kwUpper = kwText.toUpperCase();
			tokens.push({ kind: 'keyword', text: kwText, start, end: pos });

			if (kwUpper === ':REGION') {
				const semi = findHeaderSemicolon(text, pos);
				if (semi >= 0) {
					const endReg = /:ENDREGION\s*;/gi;
					endReg.lastIndex = semi + 1;
					const m = endReg.exec(text);
					pos = m ? m.index + m[0].length : text.length;
				}
			} else if (kwUpper === ':BEGININLINECODE') {
				const semi = findHeaderSemicolon(text, pos);
				if (semi >= 0) {
					const endInline = /:ENDINLINECODE\s*;/gi;
					endInline.lastIndex = semi + 1;
					const m = endInline.exec(text);
					pos = m ? m.index + m[0].length : text.length;
				}
			}
			continue;
		}

		if (/[A-Za-z_]/.test(ch)) {
			const start = pos;
			pos++;
			while (pos < text.length && /\w/.test(text[pos])) {
				pos++;
			}
			tokens.push({ kind: 'ident', text: text.slice(start, pos), start, end: pos });
			continue;
		}

		tokens.push({ kind: 'punct', text: ch, start: pos, end: pos + 1 });
		pos++;
	}

	return tokens;
}

function isTerminatedString(text: string): boolean {
	if (text.length < 2) {
		return false;
	}
	const close = text[0] === '[' ? ']' : text[0];
	return text[text.length - 1] === close;
}

function scanStringEnd(text: string, start: number): number {
	const close = text[start] === '[' ? ']' : text[start];
	let nested = false;
	for (let i = start + 1; i < text.length; i++) {
		if (close === ']' && text[i] === '[') {
			nested = true;
		} else if (text[i] === close) {
			if (!nested) {
				return i + 1;
			}
			nested = false;
		}
	}
	return text.length;
}

function findHeaderSemicolon(text: string, start: number): number {
	let i = start;
	while (i < text.length) {
		const ch = text[i];
		if (ch === ';') {
			return i;
		}
		if (ch === '"' || ch === "'" || ch === '[') {
			i = scanStringEnd(text, i);
			continue;
		}
		if (ch === '/' && text[i + 1] === '*') {
			const close = text.indexOf(';', i + 2);
			i = close < 0 ? text.length : close + 1;
			continue;
		}
		i++;
	}
	return -1;
}
