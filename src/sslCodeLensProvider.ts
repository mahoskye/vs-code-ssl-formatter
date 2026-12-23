import * as vscode from "vscode";

/**
 * SSL CodeLens Provider
 * Shows reference counts above procedures in the open document, including
 * `DoProc` and `ExecFunction` string targets.
 */
export class SSLCodeLensProvider implements vscode.CodeLensProvider, vscode.Disposable {

	private onDidChangeCodeLensesEmitter = new vscode.EventEmitter<void>();
	public readonly onDidChangeCodeLenses = this.onDidChangeCodeLensesEmitter.event;

	public provideCodeLenses(
		document: vscode.TextDocument,
		_token: vscode.CancellationToken
	): vscode.CodeLens[] {
		const config = vscode.workspace.getConfiguration("ssl", document);
		const codeLensEnabled = config.get<boolean>("intellisense.codeLens.enabled", true);

		if (!codeLensEnabled) {
			return [];
		}

		const { procedures, references } = this.parseDocument(document);
		const codeLenses: vscode.CodeLens[] = [];

		for (const proc of procedures) {
			const procNameLower = proc.name.toLowerCase();
			const refs = references.get(procNameLower) || [];
			const actualRefs = refs.filter(r => !r.range.intersection(proc.nameRange));
			const refCount = actualRefs.length;

			const codeLens = new vscode.CodeLens(proc.range);
			codeLens.command = {
				title: refCount === 1 ? "1 reference" : `${refCount} references`,
				command: "editor.action.showReferences",
				arguments: [
					document.uri,
					proc.nameRange.start,
					actualRefs
				]
			};

			codeLenses.push(codeLens);
		}

		return codeLenses;
	}

	public resolveCodeLens(
		codeLens: vscode.CodeLens,
		_token: vscode.CancellationToken
	): vscode.CodeLens {
		return codeLens;
	}

	public refresh(): void {
		this.onDidChangeCodeLensesEmitter.fire();
	}

	public dispose(): void {
		this.onDidChangeCodeLensesEmitter.dispose();
	}

	/**
	 * Single-pass SSL lexical scan collecting `:PROCEDURE` declarations and
	 * identifier / first-argument `DoProc`/`ExecFunction` string references.
	 * Skips SSL `/* ... ;` comments, `:REGION` bodies, and `:BEGININLINECODE`
	 * bodies.
	 */
	private parseDocument(document: vscode.TextDocument): {
		procedures: Array<{ name: string; range: vscode.Range; nameRange: vscode.Range }>;
		references: Map<string, vscode.Location[]>;
	} {
		const text = document.getText();
		const procedures: Array<{ name: string; range: vscode.Range; nameRange: vscode.Range }> = [];
		const references = new Map<string, vscode.Location[]>();

		let pos = 0;
		let prevKind: 'ident' | 'string' | 'punct' | 'keyword' | 'none' = 'none';
		let prevText = '';
		let prevEnd = -1;
		// Tracks whether the next token is the first argument right after `DoProc(` or `ExecFunction(`.
		let expectingDispatchTarget = false;
		// Tracks whether the next identifier is the name right after `:PROCEDURE`.
		let expectingProcedureName = false;
		let pendingDispatchOpen = false;

		while (pos < text.length) {
			const ch = text[pos];

			if (/\s/.test(ch)) {
				pos++;
				continue;
			}

			// SSL comments run from `/*` to the first `;` (never closed by `*/`, and SSL has no `//`).
			if (ch === '/' && text[pos + 1] === '*') {
				const close = text.indexOf(';', pos + 2);
				pos = close < 0 ? text.length : close + 1;
				continue;
			}

			const endsValue = prevKind === 'ident' || prevKind === 'string' ||
				prevText === ')' || prevText === ']' || prevText === '}';

			// String literal: `"..."`, `'...'`, or `[...]` when not a subscript
			if (ch === '"' || ch === "'" || (ch === '[' && !endsValue)) {
				const start = pos;
				const close = ch === '[' ? ']' : ch;
				pos = scanStringEnd(text, pos);
				const terminated = pos > start + 1 && text[pos - 1] === close;
				if (expectingDispatchTarget && terminated) {
					// Only count as a dispatch target when the string stands alone as the
					// first argument (followed by `,` or `)`, skipping whitespace/comments),
					// not a concatenated expression like `DoProc("Target" + sSuffix)`.
					const afterArg = skipWsAndComments(text, pos);
					if (text[afterArg] === ',' || text[afterArg] === ')') {
						const inner = text.slice(start + 1, pos - 1);
						this.addReference(document, references, inner, start + 1);
					}
				}
				expectingDispatchTarget = false;
				expectingProcedureName = false;
				pendingDispatchOpen = false;
				prevKind = 'string';
				prevText = '';
				prevEnd = pos;
				continue;
			}

			// Colon keyword vs member access (`o:Prop`)
			const isMember = prevEnd === pos && (prevKind === 'ident' || prevText === ')' || prevText === ']');
			if (ch === ':' && /[A-Za-z_]/.test(text[pos + 1] ?? '') && !isMember) {
				const start = pos;
				pos += 2;
				while (pos < text.length && /\w/.test(text[pos])) {
					pos++;
				}
				const kw = text.slice(start + 1, pos).toUpperCase();
				expectingDispatchTarget = false;
				pendingDispatchOpen = false;
				expectingProcedureName = kw === 'PROCEDURE';
				prevKind = 'keyword';
				prevText = `:${kw}`;
				prevEnd = pos;

				if (kw === 'REGION') {
					const semi = findHeaderSemicolon(text, pos);
					if (semi >= 0) {
						const endReg = /:ENDREGION\s*;/gi;
						endReg.lastIndex = semi + 1;
						const m = endReg.exec(text);
						pos = m ? m.index + m[0].length : text.length;
					}
					expectingProcedureName = false;
				} else if (kw === 'BEGININLINECODE') {
					const semi = findHeaderSemicolon(text, pos);
					if (semi >= 0) {
						const endInline = /:ENDINLINECODE\s*;/gi;
						endInline.lastIndex = semi + 1;
						const m = endInline.exec(text);
						pos = m ? m.index + m[0].length : text.length;
					}
					expectingProcedureName = false;
				}
				continue;
			}

			// Identifier
			if (/[A-Za-z_]/.test(ch)) {
				const start = pos;
				pos++;
				while (pos < text.length && /\w/.test(text[pos])) {
					pos++;
				}
				const ident = text.slice(start, pos);

				if (expectingProcedureName) {
					const startPos = document.positionAt(start);
					const endPos = document.positionAt(pos);
					const nameRange = new vscode.Range(startPos, endPos);
					const fullRange = document.lineAt(startPos.line).range;
					procedures.push({ name: ident, range: fullRange, nameRange });
					expectingProcedureName = false;
					pendingDispatchOpen = false;
				} else {
					this.addReference(document, references, ident, start);
					pendingDispatchOpen = /^(?:DoProc|ExecFunction)$/i.test(ident);
				}

				expectingDispatchTarget = false;
				prevKind = 'ident';
				prevText = ident;
				prevEnd = pos;
				continue;
			}

			// Punctuation / operators
			if (ch === '(' && pendingDispatchOpen) {
				expectingDispatchTarget = true;
			} else {
				expectingDispatchTarget = false;
			}
			pendingDispatchOpen = false;
			expectingProcedureName = false;
			prevKind = 'punct';
			prevText = ch;
			prevEnd = pos + 1;
			pos++;
		}

		return { procedures, references };
	}

	private addReference(
		document: vscode.TextDocument,
		references: Map<string, vscode.Location[]>,
		token: string,
		offset: number
	): void {
		if (!/^[A-Za-z_][A-Za-z0-9_]*$/.test(token)) {
			return;
		}

		const key = token.toLowerCase();
		let bucket = references.get(key);
		if (!bucket) {
			bucket = [];
			references.set(key, bucket);
		}

		const startPos = document.positionAt(offset);
		const endPos = document.positionAt(offset + token.length);
		bucket.push(new vscode.Location(document.uri, new vscode.Range(startPos, endPos)));
	}
}

function skipWsAndComments(text: string, start: number): number {
	let i = start;
	while (i < text.length) {
		if (/\s/.test(text[i])) {
			i++;
			continue;
		}
		if (text[i] === '/' && text[i + 1] === '*') {
			const close = text.indexOf(';', i + 2);
			i = close < 0 ? text.length : close + 1;
			continue;
		}
		break;
	}
	return i;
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
