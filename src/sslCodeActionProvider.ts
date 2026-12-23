import * as vscode from 'vscode';
import { SSL_DIAGNOSTIC_SLUGS } from './constants/diagnosticSlugs';
import { enclosingScope, scanStatements, statementIndexAt, type Scope, type Statement, type Token } from './parsing/statements';

/**
 * Lowercase slug set for O(1) "is this an LSP rule slug?" checks. Used to
 * gate the universal suppression / docs actions so they don't show up on
 * non-LSP diagnostics (legacy native codes use a `ssl-` kebab prefix).
 */
const LSP_SLUG_SET = new Set<string>(SSL_DIAGNOSTIC_SLUGS as readonly string[]);

/**
 * Quick-fix code actions the language server does not offer.
 *
 * The server answers textDocument/codeAction itself since starlims-lsp
 * v0.34.0, with quick fixes, `source.fixAll` and line suppression. A fix
 * belongs here only while the server has none for that rule: VS Code shows
 * the actions of both, so a rule handled in both places appears twice
 * (#134). The server's list is in its catalog/features/code_actions.md.
 *
 * Fixes are keyed on the stable rule slugs the language server emits
 * (`udobject_array_in_clause`, `nested_iif`, …), introduced in
 * starlims-lsp v0.4.0.
 *
 * Codes from `diagnostic.code` arrive as `string | number | { value }` from
 * vscode-languageclient. We normalize via `getDiagnosticCode`.
 */
export class SSLCodeActionProvider implements vscode.CodeActionProvider {

	public static readonly providedCodeActionKinds = [
		vscode.CodeActionKind.QuickFix,
		vscode.CodeActionKind.RefactorRewrite
	];

	public provideCodeActions(
		document: vscode.TextDocument,
		_range: vscode.Range | vscode.Selection,
		context: vscode.CodeActionContext,
		_token: vscode.CancellationToken
	): vscode.CodeAction[] {
		const actions: vscode.CodeAction[] = [];

		for (const diagnostic of context.diagnostics) {
			const code = getDiagnosticCode(diagnostic);
			if (!code) {
				continue;
			}

			let action: vscode.CodeAction | undefined;
			switch (code) {
				case 'udobject_array_in_clause':
					action = createUDObjectInClauseFix(document, diagnostic);
					break;
				case 'step_spacing':
					action = createStepSpacingFix(document, diagnostic);
					break;
				case 'comment_termination':
					action = createCommentTerminationFix(document, diagnostic);
					break;
				case 'redeclare_is_noop':
					action = createRedeclareIsNoopFix(document, diagnostic);
					break;
				case 'parameters_first':
					action = createParametersFirstFix(document, diagnostic);
					break;
				case 'default_after_parameters':
					action = createDefaultAfterParametersFix(document, diagnostic);
					break;
				case 'inherit_qualified_name':
				case 'include_quoted_target':
					action = createUnquoteTargetFix(document, diagnostic, code);
					break;
				case 'nested_iif':
					action = createNestedIifRefactor(document, diagnostic);
					break;
				case 'exitcase_after_return':
					action = createExitCaseAfterReturnFix(document, diagnostic);
					break;
				case 'invalid_limstypeex_comparison':
					action = createInvalidLimsTypeExComparisonFix(document, diagnostic);
					break;
			}
			if (action) {
				actions.push(action);
			}

			// Universal helpers offered alongside any specific fix above:
			// - Suppress this rule for the file (the server offers it per line)
			// - Open the rule's docs page
			// Only for diagnostics whose code is a known server rule slug.
			if (LSP_SLUG_SET.has(code)) {
				if (canSuppressForFile(document, diagnostic, code)) {
					actions.push(createSuppressFileAction(document, diagnostic, code));
				}
				const docsAction = createOpenDocsAction(document, diagnostic, code);
				if (docsAction) {
					actions.push(docsAction);
				}
			}
		}

		return actions;
	}
}

function getDiagnosticCode(diagnostic: vscode.Diagnostic): string | undefined {
	const code = diagnostic.code;
	if (typeof code === 'string') {
		return code;
	}
	if (typeof code === 'number') {
		return String(code);
	}
	if (code && typeof code === 'object' && 'value' in code) {
		const v = (code as { value: string | number }).value;
		return typeof v === 'string' ? v : String(v);
	}
	return undefined;
}

// ---- whole-statement edits -------------------------------------------------

/** The statement a diagnostic starts in, with the scope around it. */
function statementAt(
	document: vscode.TextDocument,
	diagnostic: vscode.Diagnostic
): { statement: Statement; scope: Scope } | undefined {
	const statements = scanStatements(document.getText());
	const index = statementIndexAt(statements, document.offsetAt(diagnostic.range.start));
	return index < 0
		? undefined
		: { statement: statements[index], scope: enclosingScope(statements, index) };
}

/**
 * The names in a `:DECLARE` or `:PARAMETERS` statement, or undefined when it
 * holds anything but `name, name, …`: a statement that lost its `;` runs on
 * into the next one, and must not be edited as a list.
 */
function listedNames(statement: Statement): Token[] | undefined {
	const list = statement.tokens.slice(1);
	const isList = list.length % 2 === 1 &&
		list.every((t, i) => i % 2 ? t.text === ',' : t.kind === 'word');
	return isList ? list.filter(t => t.kind === 'word') : undefined;
}

/** Whether only whitespace precedes the statement on its first line. */
function startsItsLine(document: vscode.TextDocument, statement: Statement): boolean {
	const start = document.positionAt(statement.start);
	return document.lineAt(start.line).text.slice(0, start.character).trim() === '';
}

/**
 * The line after a statement, when the statement ends its last line; trailing
 * comments that close on that line may follow it. Undefined when more code
 * follows or a comment runs on, since text inserted at the start of the next
 * line would then land in the wrong place.
 */
function lineAfter(document: vscode.TextDocument, statement: Statement): number | undefined {
	const end = document.positionAt(statement.end);
	const rest = document.lineAt(end.line).text.slice(end.character);
	return /^(?:\s*\/\*[^;]*;)*\s*$/.test(rest) ? end.line + 1 : undefined;
}

/** The range of whole lines from `first` up to but not including `next`. */
function wholeLines(document: vscode.TextDocument, first: number, next: number): vscode.Range {
	if (next < document.lineCount) {
		return new vscode.Range(new vscode.Position(first, 0), new vscode.Position(next, 0));
	}
	// The last line has no line break of its own: take the one before it.
	const start = first > 0
		? new vscode.Position(first - 1, document.lineAt(first - 1).text.length)
		: new vscode.Position(0, 0);
	return new vscode.Range(start, new vscode.Position(next - 1, document.lineAt(next - 1).text.length));
}

/**
 * Moves a whole statement, through its `;` and any trailing comment, up to
 * the start of `insertLine`. Undefined when the statement shares a line with
 * other code or is already there.
 */
function moveStatementEdit(
	document: vscode.TextDocument,
	statement: Statement,
	insertLine: number
): vscode.WorkspaceEdit | undefined {
	const first = document.positionAt(statement.start).line;
	const next = lineAfter(document, statement);
	if (next === undefined || !startsItsLine(document, statement) || insertLine >= first) {
		return undefined;
	}
	const text = document.getText(new vscode.Range(
		new vscode.Position(first, 0),
		new vscode.Position(next - 1, document.lineAt(next - 1).text.length)
	));
	const edit = new vscode.WorkspaceEdit();
	edit.insert(document.uri, new vscode.Position(insertLine, 0), text + '\n');
	edit.delete(document.uri, wholeLines(document, first, next));
	return edit;
}

// ---- udobject_array_in_clause ----------------------------------------------

/**
 * The LSP flags `?obj:Prop?` placeholders inside a SQL `IN (...)` clause —
 * SSL's array expansion can't traverse a UDObject property reference and
 * raises "The current array has more than 1 dimmension." at runtime.
 *
 * Fix: extract the property to a local variable above the statement that
 * holds the string and rewrite the placeholder. The string may span lines, so
 * the placeholder's own line can be inside it. The diagnostic's range covers
 * the placeholder including the surrounding `?`s.
 *
 * Only statements that can have others inserted before them without changing
 * what the code does get the fix: not `:CASE`, which must follow
 * `:BEGINCASE` or another branch, nor `:WHILE`, whose condition is evaluated
 * again on every pass.
 *
 * No fix either when the local's name is already used in the same scope: the
 * assignment would overwrite that variable.
 */
function createUDObjectInClauseFix(
	document: vscode.TextDocument,
	diagnostic: vscode.Diagnostic
): vscode.CodeAction | undefined {
	const inner = /^\?([^?]+)\?$/.exec(document.getText(diagnostic.range))?.[1];
	if (!inner?.includes(':')) {
		return undefined;
	}
	const found = statementAt(document, diagnostic);
	if (!found || !startsItsLine(document, found.statement)) {
		return undefined;
	}
	const { statement, scope } = found;
	if (statement.keyword && !['RETURN', 'IF'].includes(statement.keyword)) {
		return undefined;
	}

	// Derive a local name from the property segment after the last `:`.
	const propName = inner.split(':').pop() ?? 'aLocal';
	const localName = `a${propName.replace(/[^A-Za-z0-9]/g, '')}`;
	// Search the raw text: a SQL string can use a variable too, as `?aItems?`.
	// Names ignore case, and `oRow:aItems` is a property, not the variable.
	const scopeText = document.getText().slice(scope.opener?.start ?? 0, scope.end);
	if (new RegExp(`(?<![\\w:])${localName}(?!\\w)`, 'i').test(scopeText)) {
		return undefined;
	}

	const start = document.positionAt(statement.start);
	const indent = document.lineAt(start.line).text.slice(0, start.character);

	const declaration = `${indent}:DECLARE ${localName};\n${indent}${localName} := ${inner};\n`;

	const fix = new vscode.CodeAction(
		`Extract '${inner}' to local '${localName}' before SQL call`,
		vscode.CodeActionKind.QuickFix
	);
	fix.edit = new vscode.WorkspaceEdit();
	fix.edit.insert(
		document.uri,
		new vscode.Position(start.line, 0),
		declaration
	);
	fix.edit.replace(document.uri, diagnostic.range, `?${localName}?`);
	fix.diagnostics = [diagnostic];
	fix.isPreferred = true;
	return fix;
}

// ---- step_spacing ----------------------------------------------------------

/**
 * `:FOR i := 1 :TO 10 :STEP 2;` requires whitespace before `:STEP`. The LSP
 * flags the `:STEP` token range. Insert a single space immediately before
 * the diagnostic range when there isn't already whitespace there.
 */
function createStepSpacingFix(
	document: vscode.TextDocument,
	diagnostic: vscode.Diagnostic
): vscode.CodeAction | undefined {
	const start = diagnostic.range.start;
	if (start.character === 0) {
		return undefined;
	}
	const lineText = document.lineAt(start.line).text;
	const before = lineText[start.character - 1];
	if (before === ' ' || before === '\t') {
		return undefined;
	}
	const fix = new vscode.CodeAction(
		"Insert space before ':STEP'",
		vscode.CodeActionKind.QuickFix
	);
	fix.edit = new vscode.WorkspaceEdit();
	fix.edit.insert(document.uri, start, ' ');
	fix.diagnostics = [diagnostic];
	fix.isPreferred = true;
	return fix;
}

// ---- comment_termination ---------------------------------------------------

/**
 * SSL comments are terminated with `;`, not the C-style close. The LSP
 * flags the comment range. If the text ends in the C-style close we
 * replace those two characters with `;`; otherwise we append `;` to the
 * end of the diagnostic range.
 */
function createCommentTerminationFix(
	document: vscode.TextDocument,
	diagnostic: vscode.Diagnostic
): vscode.CodeAction | undefined {
	const original = document.getText(diagnostic.range);
	let replacement: string;
	if (original.endsWith('*/')) {
		replacement = original.slice(0, -2) + ';';
	} else if (original.endsWith(';')) {
		return undefined;
	} else {
		replacement = original + ';';
	}
	const fix = new vscode.CodeAction(
		"Terminate comment with ';'",
		vscode.CodeActionKind.QuickFix
	);
	fix.edit = new vscode.WorkspaceEdit();
	fix.edit.replace(document.uri, diagnostic.range, replacement);
	fix.diagnostics = [diagnostic];
	fix.isPreferred = true;
	return fix;
}

// ---- redeclare_is_noop -----------------------------------------------------

/**
 * Re-declaring an already-declared variable with `:DECLARE` is a runtime
 * no-op. The server's range covers the repeated name. Remove that name and
 * its comma, or the whole statement when it declares nothing else.
 *
 * No fix for:
 * - a name in a `:PARAMETERS` list: removing it changes the call signature
 * - a list with comments in it, which describe names we cannot match them to
 * - a `:BEGININLINECODE` block: the server compares its names with those of
 *   the script around it, so the "repeat" can be the block's only declaration
 */
function createRedeclareIsNoopFix(
	document: vscode.TextDocument,
	diagnostic: vscode.Diagnostic
): vscode.CodeAction | undefined {
	const found = statementAt(document, diagnostic);
	if (!found || found.scope.opener?.keyword === 'BEGININLINECODE') {
		return undefined;
	}
	const { statement } = found;
	if (statement.keyword !== 'DECLARE' || statement.hasComment) {
		return undefined;
	}
	const names = listedNames(statement);
	const offset = document.offsetAt(diagnostic.range.start);
	const index = names?.findIndex(t => t.start === offset) ?? -1;
	if (!names || index < 0) {
		return undefined;
	}

	let range: vscode.Range;
	if (names.length === 1) {
		range = statementRemovalRange(document, statement);
	} else if (index === 0) {
		range = new vscode.Range(document.positionAt(names[0].start), document.positionAt(names[1].start));
	} else {
		range = new vscode.Range(document.positionAt(names[index - 1].end), document.positionAt(names[index].end));
	}

	const fix = new vscode.CodeAction(
		names.length === 1
			? 'Remove redundant :DECLARE'
			: `Remove '${names[index].text}' from :DECLARE`,
		vscode.CodeActionKind.QuickFix
	);
	fix.edit = new vscode.WorkspaceEdit();
	fix.edit.delete(document.uri, range);
	fix.diagnostics = [diagnostic];
	fix.isPreferred = true;
	return fix;
}

/**
 * What to delete to remove a statement: its whole lines when it is alone on
 * them, otherwise only its own text, so neighbouring code and comments stay.
 */
function statementRemovalRange(document: vscode.TextDocument, statement: Statement): vscode.Range {
	const start = document.positionAt(statement.start);
	const end = document.positionAt(statement.end);
	const rest = document.lineAt(end.line).text.slice(end.character);
	if (rest.trim() === '' && startsItsLine(document, statement)) {
		return wholeLines(document, start.line, end.line + 1);
	}
	const spaces = rest.length - rest.trimStart().length;
	return new vscode.Range(start, new vscode.Position(end.line, end.character + spaces));
}

// ---- parameters_first ------------------------------------------------------

/**
 * SSL requires `:PARAMETERS` to appear before any other statement in a
 * procedure or inline-code body, or at the top of a script. The server's
 * range covers the out-of-place keyword. Move the whole statement, which may
 * span lines, to just after the line that opens the enclosing block, or to
 * line 0 in a script.
 *
 * No fix when the scope already has a `:PARAMETERS`: the two lists would only
 * swap places, which reorders the arguments and leaves the error.
 */
function createParametersFirstFix(
	document: vscode.TextDocument,
	diagnostic: vscode.Diagnostic
): vscode.CodeAction | undefined {
	const found = statementAt(document, diagnostic);
	if (found?.statement.keyword !== 'PARAMETERS' || !listedNames(found.statement)) {
		return undefined;
	}
	const { opener, preceding } = found.scope;
	if (preceding.some(s => s.keyword === 'PARAMETERS')) {
		return undefined;
	}
	const insertLine = opener ? lineAfter(document, opener) : 0;
	if (insertLine === undefined) {
		return undefined;
	}
	const edit = moveStatementEdit(document, found.statement, insertLine);
	if (!edit) {
		return undefined;
	}

	const fix = new vscode.CodeAction(
		opener
			? `Move ':PARAMETERS' immediately after ':${opener.keyword}'`
			: "Move ':PARAMETERS' to top of script",
		vscode.CodeActionKind.QuickFix
	);
	fix.edit = edit;
	fix.diagnostics = [diagnostic];
	fix.isPreferred = true;
	return fix;
}

// ---- default_after_parameters ----------------------------------------------

/**
 * `:DEFAULT` must immediately follow `:PARAMETERS`. The server's range covers
 * the out-of-place keyword. Move the whole statement to directly after the
 * `:PARAMETERS` of the same scope, or after the run of `:DEFAULT` statements
 * already there. Either statement may span lines.
 */
function createDefaultAfterParametersFix(
	document: vscode.TextDocument,
	diagnostic: vscode.Diagnostic
): vscode.CodeAction | undefined {
	const found = statementAt(document, diagnostic);
	if (found?.statement.keyword !== 'DEFAULT') {
		return undefined;
	}
	// A second keyword means this one lost its `;` and runs on into the next.
	if (found.statement.tokens.slice(1).some(t => t.kind === 'keyword')) {
		return undefined;
	}
	const { preceding } = found.scope;
	let last = preceding.map(s => s.keyword).lastIndexOf('PARAMETERS');
	if (last < 0) {
		return undefined;
	}
	while (preceding[last + 1]?.keyword === 'DEFAULT') {
		last++;
	}
	const insertLine = lineAfter(document, preceding[last]);
	if (insertLine === undefined) {
		return undefined;
	}
	const edit = moveStatementEdit(document, found.statement, insertLine);
	if (!edit) {
		return undefined;
	}

	const fix = new vscode.CodeAction(
		"Move ':DEFAULT' immediately after ':PARAMETERS'",
		vscode.CodeActionKind.QuickFix
	);
	fix.edit = edit;
	fix.diagnostics = [diagnostic];
	fix.isPreferred = true;
	return fix;
}

// ---- inherit_qualified_name, include_quoted_target -------------------------

/**
 * `:INHERIT "Category.Parent";` and `:INCLUDE "Category.Script";` do not
 * compile: both take a name, not a string. The server's range covers the
 * whole string, so the fix replaces it with the text between the delimiters.
 *
 * `inherit_qualified_name` also reports an unquoted parent with no category,
 * and a quoted one without it would still be an error after the rewrite. Only
 * the author knows the category, so neither gets a fix.
 */
function createUnquoteTargetFix(
	document: vscode.TextDocument,
	diagnostic: vscode.Diagnostic,
	slug: 'inherit_qualified_name' | 'include_quoted_target'
): vscode.CodeAction | undefined {
	const literal = document.getText(diagnostic.range);
	const match = /^(?:"([^"]*)"|'([^']*)'|\[([^\]]*)\])$/.exec(literal);
	if (!match) {
		return undefined;
	}
	const name = (match[1] ?? match[2] ?? match[3]).trim();
	const namePattern = slug === 'inherit_qualified_name'
		? /^[A-Za-z_]\w*(?:\.[A-Za-z_]\w*)+$/
		: /^[A-Za-z_]\w*(?:\.[A-Za-z_]\w*)*$/;
	if (!namePattern.test(name)) {
		return undefined;
	}

	const fix = new vscode.CodeAction(
		`Remove the quotes: ${name}`,
		vscode.CodeActionKind.QuickFix
	);
	fix.edit = new vscode.WorkspaceEdit();
	fix.edit.replace(document.uri, diagnostic.range, name);
	fix.diagnostics = [diagnostic];
	fix.isPreferred = true;
	return fix;
}

// ---- nested_iif (refactor) -------------------------------------------------

/**
 * Convert `lhs := IIF(cond, a, b);` into a block:
 *
 *     :IF cond;
 *         lhs := a;
 *     :ELSE;
 *         lhs := b;
 *     :ENDIF;
 *
 * We only handle the common assignment-RHS case here. For arbitrary
 * expression contexts (a non-trivial transform requiring a temp variable
 * with hand-tuned naming), the action is not offered and the user is left
 * to refactor manually. The diagnostic range is expected to cover the
 * `IIF(...)` expression.
 */
function createNestedIifRefactor(
	document: vscode.TextDocument,
	diagnostic: vscode.Diagnostic
): vscode.CodeAction | undefined {
	const lineNum = diagnostic.range.start.line;
	if (lineNum >= document.lineCount) {
		return undefined;
	}
	const fullLine = document.lineAt(lineNum).text;

	// Match the simple assignment prefix: optional indent, identifier/member, `:=`, `IIF(`.
	const assignMatch = fullLine.match(
		/^(\s*)([\w:]+(?:\s*:\s*[\w]+)*)\s*:=\s*IIF\s*\(/i
	);
	if (!assignMatch) {
		return undefined;
	}
	const indent = assignMatch[1];
	const lhs = assignMatch[2];
	const openParenIdx = assignMatch[0].length - 1;
	const closeParenIdx = findMatchingCloseParen(fullLine, openParenIdx);
	if (closeParenIdx < 0) {
		return undefined;
	}
	// Only refactor when the entire RHS is this single IIF(...) call followed by `;`.
	if (!/^\s*;\s*$/.test(fullLine.slice(closeParenIdx + 1))) {
		return undefined;
	}
	const argsText = fullLine.slice(openParenIdx + 1, closeParenIdx);

	// Split the IIF arguments at top-level commas.
	const parts = splitTopLevelCommas(argsText);
	if (parts.length !== 3) {
		return undefined;
	}
	const [cond, thenExpr, elseExpr] = parts.map(s => s.trim());
	if (!cond || !thenExpr || !elseExpr) {
		return undefined;
	}
	const inner = indent + '\t';
	const replacement =
		`${indent}:IF ${cond};\n` +
		`${inner}${lhs} := ${thenExpr};\n` +
		`${indent}:ELSE;\n` +
		`${inner}${lhs} := ${elseExpr};\n` +
		`${indent}:ENDIF;`;

	const lineRange = new vscode.Range(
		new vscode.Position(lineNum, 0),
		new vscode.Position(lineNum, fullLine.length)
	);

	const fix = new vscode.CodeAction(
		'Convert IIF to :IF / :ELSE block',
		vscode.CodeActionKind.RefactorRewrite
	);
	fix.edit = new vscode.WorkspaceEdit();
	fix.edit.replace(document.uri, lineRange, replacement);
	fix.diagnostics = [diagnostic];
	fix.isPreferred = false;
	return fix;
}

function findMatchingCloseParen(text: string, openIdx: number): number {
	let depth = 0;
	let prevNonSpace = '';
	for (let i = openIdx; i < text.length; i++) {
		const ch = text[i];
		if (ch === '/' && text[i + 1] === '*') {
			const close = text.indexOf(';', i + 2);
			if (close < 0) {
				return -1;
			}
			i = close;
			continue;
		}
		if (ch === '"' || ch === "'" || (ch === '[' && !/[\w)\]}"']/.test(prevNonSpace))) {
			const end = scanStringEnd(text, i);
			if (end >= text.length && text[text.length - 1] !== (ch === '[' ? ']' : ch)) {
				return -1;
			}
			i = end - 1;
			prevNonSpace = '"';
			continue;
		}
		if (ch === '(') {
			depth++;
		} else if (ch === ')') {
			depth--;
			if (depth === 0) {
				return i;
			}
			if (depth < 0) {
				return -1;
			}
		}
		if (!/\s/.test(ch)) {
			prevNonSpace = ch;
		}
	}
	return -1;
}

function splitTopLevelCommas(text: string): string[] {
	const result: string[] = [];
	let depth = 0;
	let prevNonSpace = '';
	let buf = '';
	for (let i = 0; i < text.length; i++) {
		const ch = text[i];
		if (ch === '/' && text[i + 1] === '*') {
			const close = text.indexOf(';', i + 2);
			const end = close < 0 ? text.length : close + 1;
			buf += text.slice(i, end);
			i = end - 1;
			continue;
		}
		if (ch === '"' || ch === "'" || (ch === '[' && !/[\w)\]}"']/.test(prevNonSpace))) {
			const end = scanStringEnd(text, i);
			buf += text.slice(i, end);
			i = end - 1;
			prevNonSpace = '"';
			continue;
		}
		if (ch === '(' || ch === '[' || ch === '{') {
			depth++;
			buf += ch;
			prevNonSpace = ch;
			continue;
		}
		if (ch === ')' || ch === ']' || ch === '}') {
			depth--;
			if (depth < 0) {
				return [];
			}
			buf += ch;
			prevNonSpace = ch;
			continue;
		}
		if (ch === ',' && depth === 0) {
			result.push(buf);
			buf = '';
			prevNonSpace = ch;
			continue;
		}
		buf += ch;
		if (!/\s/.test(ch)) {
			prevNonSpace = ch;
		}
	}
	if (depth !== 0) {
		return [];
	}
	if (result.length > 0 || buf.length > 0) {
		result.push(buf);
	}
	return result;
}

// ---- exitcase_after_return -------------------------------------------------

/**
 * The LSP flags an `:EXITCASE` that directly follows a branch-level
 * `:RETURN` — the `:RETURN` already leaves the procedure, so the
 * `:EXITCASE` is unreachable. The diagnostic range covers the `:EXITCASE`
 * keyword; its terminating `;` is separate. If the statement is alone on
 * its line, drop the whole line; otherwise delete the keyword plus its
 * immediately-following semicolon.
 */
function createExitCaseAfterReturnFix(
	document: vscode.TextDocument,
	diagnostic: vscode.Diagnostic
): vscode.CodeAction | undefined {
	const startLine = diagnostic.range.start.line;
	const endLine = diagnostic.range.end.line;
	if (endLine >= document.lineCount || startLine !== endLine) {
		return undefined;
	}
	const lineText = document.lineAt(startLine).text;
	if (!/^:EXITCASE$/i.test(document.getText(diagnostic.range))) {
		return undefined;
	}

	const fix = new vscode.CodeAction(
		"Remove unreachable ':EXITCASE'",
		vscode.CodeActionKind.QuickFix
	);
	fix.edit = new vscode.WorkspaceEdit();

	if (/^\s*:EXITCASE\s*;?\s*$/i.test(lineText)) {
		// Statement alone on its line — remove the whole line including
		// its newline so the file doesn't grow stray blank lines.
		fix.edit.delete(document.uri, wholeLines(document, startLine, startLine + 1));
	} else {
		// Extend through an immediately-following `;` (plus surrounding
		// whitespace) on the same line.
		let endChar = diagnostic.range.end.character;
		let i = endChar;
		while (i < lineText.length && /\s/.test(lineText[i])) { i++; }
		if (lineText[i] === ';') {
			endChar = i + 1;
		}
		fix.edit.delete(document.uri, new vscode.Range(
			new vscode.Position(startLine, diagnostic.range.start.character),
			new vscode.Position(startLine, endChar)
		));
	}

	fix.diagnostics = [diagnostic];
	fix.isPreferred = true;
	return fix;
}

// ---- invalid_limstypeex_comparison -----------------------------------------

/**
 * LimsTypeEx returns exactly one of a fixed result set; the LSP errors on a
 * comparison against any other string literal (the chronic bug is "NUMBER"
 * for "NUMERIC"). The diagnostic range covers the string literal. Offer the
 * nearest valid result string when one is plausibly what was meant.
 */
const LIMS_TYPE_EX_RESULTS = [
	'NIL', 'STRING', 'NUMERIC', 'LOGIC', 'DATE',
	'ARRAY', 'CODEBLOCK', 'OBJECT', 'SSLVALUE'
] as const;

function levenshtein(a: string, b: string): number {
	const prev = new Array<number>(b.length + 1);
	for (let j = 0; j <= b.length; j++) { prev[j] = j; }
	for (let i = 1; i <= a.length; i++) {
		let diag = prev[0];
		prev[0] = i;
		for (let j = 1; j <= b.length; j++) {
			const tmp = prev[j];
			prev[j] = Math.min(
				prev[j] + 1,
				prev[j - 1] + 1,
				diag + (a[i - 1] === b[j - 1] ? 0 : 1)
			);
			diag = tmp;
		}
	}
	return prev[b.length];
}

function createInvalidLimsTypeExComparisonFix(
	document: vscode.TextDocument,
	diagnostic: vscode.Diagnostic
): vscode.CodeAction | undefined {
	const literal = document.getText(diagnostic.range);
	const quote = literal[0];
	if ((quote !== '"' && quote !== "'") || literal[literal.length - 1] !== quote) {
		return undefined;
	}
	const inner = literal.slice(1, -1).trim().toUpperCase();
	if (inner.length < 2) {
		return undefined;
	}

	let best: string | undefined;
	let bestDistance = Number.MAX_SAFE_INTEGER;
	let tied = false;
	for (const candidate of LIMS_TYPE_EX_RESULTS) {
		const maxDist = Math.min(3, Math.floor(candidate.length / 2));
		const d = levenshtein(inner, candidate);
		if (d > maxDist) {
			continue;
		}
		if (d < bestDistance) {
			bestDistance = d;
			best = candidate;
			tied = false;
		} else if (d === bestDistance) {
			tied = true;
		}
	}
	// Only suggest when there is a single plausible near-miss ("NUMBER" →
	// "NUMERIC" is distance 3 on a 7-char candidate, whereas short strings like
	// "FOO", "NUM", or "BOOL" must never falsely map to "NIL").
	if (!best || tied) {
		return undefined;
	}

	const fix = new vscode.CodeAction(
		`Replace with ${quote}${best}${quote}`,
		vscode.CodeActionKind.QuickFix
	);
	fix.edit = new vscode.WorkspaceEdit();
	fix.edit.replace(document.uri, diagnostic.range, `${quote}${best}${quote}`);
	fix.diagnostics = [diagnostic];
	fix.isPreferred = true;
	return fix;
}

// ---- universal: suppression comments ---------------------------------------

/** Rules whose suppression the server already offers for the whole file. */
const SERVER_FILE_SUPPRESSED = new Set(['script_size_ceiling', 'script_size_review']);

/**
 * Whether "Suppress for this file" can be offered.
 *
 * Not in a data source: one that holds SQL stops reading as SQL once an SSL
 * comment leads it, so the directive would break the query and draw a run of
 * false errors. Only the server can tell SQL data sources from SSL ones; it
 * still offers line suppression where that is safe.
 *
 * Not for the size rules, where the server's own suppression is this same
 * edit, nor for `internal_error`, a server failure rather than a rule.
 *
 * Also omitted where starlims-lsp v0.36.0 already falls back to file-level
 * suppression ("Suppress '<code>' in this file") because a line comment cannot
 * stand above the diagnostic line: interior lines of multi-line strings,
 * comments, `:REGION` bodies or `{|...| ...}` code blocks, lines inside or
 * closing `:BEGININLINECODE`, and `:PROCEDURE` lines preceded by an inline
 * visibility annotation that shares its line with code.
 */
function canSuppressForFile(
	document: vscode.TextDocument,
	diagnostic: vscode.Diagnostic,
	slug: string
): boolean {
	if (slug === 'internal_error' || SERVER_FILE_SUPPRESSED.has(slug)) {
		return false;
	}
	if (/\.ds(?:\.txt)?$/i.test(document.fileName)) {
		return false;
	}
	return !serverOffersFileSuppression(document, diagnostic.range.start.line);
}

/**
 * Returns true when starlims-lsp v0.36.0's own suppression quick fix already
 * emits the file-level form (`/* @ssl-disable <slug>;`) for `targetLine`, so
 * the extension does not offer a duplicate file-suppression action alongside it.
 */
function serverOffersFileSuppression(document: vscode.TextDocument, targetLine: number): boolean {
	if (targetLine < 0 || targetLine >= document.lineCount) {
		return false;
	}

	// Check inline visibility annotation (`/*@private;` / `/*@protected;`) sharing
	// its line with preceding code directly above a `:PROCEDURE` line.
	if (targetLine > 0 && /^\s*:PROCEDURE\b/i.test(document.lineAt(targetLine).text)) {
		if (lineHasInlineVisibilityAnnotation(document.lineAt(targetLine - 1).text)) {
			return true;
		}
	}

	const text = document.getText();
	let pos = 0;
	let line = 0;
	let prevKind: 'word' | 'string' | 'punct' | 'other' = 'other';
	let prevText = '';
	let prevEnd = -1;

	const countNewlines = (from: number, to: number): number => {
		let count = 0;
		for (let i = from; i < to; i++) {
			if (text[i] === '\n') {
				count++;
			} else if (text[i] === '\r' && text[i + 1] !== '\n') {
				count++;
			}
		}
		return count;
	};

	while (pos < text.length && line <= targetLine) {
		const ch = text[pos];

		if (ch === '\r') {
			line++;
			pos += text[pos + 1] === '\n' ? 2 : 1;
			continue;
		}
		if (ch === '\n') {
			line++;
			pos++;
			continue;
		}
		if (ch === ' ' || ch === '\t') {
			pos++;
			continue;
		}

		// Block comment `/* ... ;`
		if (ch === '/' && text[pos + 1] === '*') {
			const startLine = line;
			const close = text.indexOf(';', pos + 2);
			const endPos = close < 0 ? text.length : close + 1;
			const endLine = startLine + countNewlines(pos, endPos);
			if (startLine < targetLine && targetLine <= endLine) {
				return true;
			}
			line = endLine;
			pos = endPos;
			continue;
		}

		// String literal: `"..."`, `'...'`, or `[...]` when not a subscript
		const endsValue = prevKind === 'word' || prevKind === 'string' ||
			prevText === ')' || prevText === ']' || prevText === '}';
		if (ch === '"' || ch === "'" || (ch === '[' && !endsValue)) {
			const startLine = line;
			const endPos = scanStringEnd(text, pos);
			const endLine = startLine + countNewlines(pos, endPos);
			if (startLine < targetLine && targetLine <= endLine) {
				return true;
			}
			line = endLine;
			pos = endPos;
			prevKind = 'string';
			prevText = '';
			prevEnd = endPos;
			continue;
		}

		// Code block `{|...| ...}`
		if (ch === '{' && startsCodeBlock(text, pos)) {
			const startLine = line;
			const endPos = scanCodeBlockEnd(text, pos);
			const endLine = startLine + countNewlines(pos, endPos);
			if (startLine < targetLine && targetLine <= endLine) {
				return true;
			}
			line = endLine;
			pos = endPos;
			prevKind = 'punct';
			prevText = '}';
			prevEnd = endPos;
			continue;
		}

		// Colon keyword (not member access like `o:Prop`)
		const isMember = prevEnd === pos && (prevKind === 'word' || prevText === ')' || prevText === ']');
		if (ch === ':' && /[A-Za-z_]/.test(text[pos + 1] ?? '') && !isMember) {
			let end = pos + 2;
			while (end < text.length && /\w/.test(text[end])) {
				end++;
			}
			const kw = text.slice(pos + 1, end).toUpperCase();
			if (kw === 'REGION') {
				// Skip to the header's `;`, then skip the raw body to `:ENDREGION`
				const semi = findHeaderSemicolon(text, end);
				if (semi >= 0) {
					line += countNewlines(pos, semi + 1);
					const bodyStartLine = line;
					const bodyStart = semi + 1;
					const endReg = /:ENDREGION\s*;/gi;
					endReg.lastIndex = bodyStart;
					const m = endReg.exec(text);
					const bodyEnd = m ? m.index : text.length;
					const bodyEndLine = bodyStartLine + countNewlines(bodyStart, bodyEnd);
					if (bodyStartLine < targetLine && targetLine <= bodyEndLine) {
						return true;
					}
					line = bodyEndLine;
					pos = bodyEnd;
					prevKind = 'other';
					prevText = '';
					prevEnd = -1;
					continue;
				}
			} else if (kw === 'BEGININLINECODE') {
				// Skip to the header's `;`, then treat the body as raw text up to `:ENDINLINECODE;`
				const semi = findHeaderSemicolon(text, end);
				if (semi >= 0) {
					line += countNewlines(pos, semi + 1);
					const bodyStartLine = line;
					const bodyStart = semi + 1;
					const endInline = /:ENDINLINECODE\s*;/gi;
					endInline.lastIndex = bodyStart;
					const m = endInline.exec(text);
					const closerStart = m ? m.index : text.length;
					const closerEnd = m ? m.index + m[0].length : text.length;
					const endLine = bodyStartLine + countNewlines(bodyStart, closerStart);
					// Any interior body line OR any line containing `:ENDINLINECODE`
					// (including single-line `:BEGININLINECODE Q; body :ENDINLINECODE; ...`).
					if ((bodyStartLine < targetLine && targetLine <= endLine) || (m && endLine === targetLine)) {
						return true;
					}
					line = endLine + countNewlines(closerStart, closerEnd);
					pos = closerEnd;
					prevKind = 'other';
					prevText = '';
					prevEnd = -1;
					continue;
				}
			} else if (kw === 'ENDINLINECODE') {
				if (line === targetLine) {
					return true;
				}
			}
			prevKind = 'other';
			prevText = `:${kw}`;
			prevEnd = end;
			pos = end;
			continue;
		}

		if (/\w/.test(ch)) {
			let end = pos + 1;
			while (end < text.length && /\w/.test(text[end])) {
				end++;
			}
			prevKind = 'word';
			prevText = text.slice(pos, end);
			prevEnd = end;
			pos = end;
			continue;
		}

		prevKind = 'punct';
		prevText = ch;
		prevEnd = pos + 1;
		pos++;
	}

	return false;
}

function lineHasInlineVisibilityAnnotation(lineText: string): boolean {
	let i = 0;
	let sawCode = false;
	while (i < lineText.length) {
		const ch = lineText[i];
		if (/\s/.test(ch)) {
			i++;
			continue;
		}
		if (ch === '/' && lineText[i + 1] === '*') {
			const close = lineText.indexOf(';', i + 2);
			if (close < 0) {
				return false;
			}
			const comment = lineText.slice(i, close + 1);
			const rest = lineText.slice(close + 1).trim();
			if (sawCode && rest === '' && /^\/\*\s*@(?:private|protected)\s*;$/i.test(comment)) {
				return true;
			}
			i = close + 1;
			continue;
		}
		if (ch === '"' || ch === "'") {
			sawCode = true;
			i = scanStringEnd(lineText, i);
			continue;
		}
		sawCode = true;
		i++;
	}
	return false;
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

function startsCodeBlock(text: string, bracePos: number): boolean {
	let i = bracePos + 1;
	while (i < text.length) {
		const ch = text[i];
		if (/\s/.test(ch)) {
			i++;
			continue;
		}
		if (ch === '/' && text[i + 1] === '*') {
			const close = text.indexOf(';', i + 2);
			if (close < 0) {
				return false;
			}
			i = close + 1;
			continue;
		}
		return ch === '|';
	}
	return false;
}

function scanCodeBlockEnd(text: string, bracePos: number): number {
	let depth = 0;
	let i = bracePos;
	let prevNonSpace = '';
	while (i < text.length) {
		const ch = text[i];
		if (ch === '/' && text[i + 1] === '*') {
			const close = text.indexOf(';', i + 2);
			i = close < 0 ? text.length : close + 1;
			continue;
		}
		if (ch === '"' || ch === "'" || (ch === '[' && !/[\w)\]}"']/.test(prevNonSpace))) {
			i = scanStringEnd(text, i);
			prevNonSpace = '"';
			continue;
		}
		if (ch === '{') {
			depth++;
		} else if (ch === '}') {
			depth--;
			if (depth === 0) {
				return i + 1;
			}
		}
		if (!/\s/.test(ch)) {
			prevNonSpace = ch;
		}
		i++;
	}
	return text.length;
}

/**
 * Builds a file-scope SSL `@ssl-disable <slug>` directive comment at the top
 * of the document. We always insert at line 0 column 0 — placing it before
 * any existing content keeps the directive's "applies to entire file"
 * semantics unambiguous.
 */
function createSuppressFileAction(
	document: vscode.TextDocument,
	diagnostic: vscode.Diagnostic,
	slug: string,
): vscode.CodeAction {
	const fix = new vscode.CodeAction(
		`Suppress '${slug}' for this file`,
		vscode.CodeActionKind.QuickFix,
	);
	fix.edit = new vscode.WorkspaceEdit();
	fix.edit.insert(
		document.uri,
		new vscode.Position(0, 0),
		`/* @ssl-disable ${slug};\n`,
	);
	fix.diagnostics = [diagnostic];
	fix.isPreferred = false;
	return fix;
}

// ---- universal: open docs page ---------------------------------------------

/**
 * Some diagnostics name a specific element (e.g. "function 'X' has no
 * documented support for named SQL parameters"). When we can pull a
 * canonical SSL identifier out of the diagnostic message, offer to jump
 * to the corresponding ssl-docs page.
 *
 * We don't try to infer element type from the message — the URL form
 * /reference/<unknown>/<X> wouldn't work. Instead we use the rule slug
 * as a hint about which category (functions, keywords, classes,
 * operators) is most likely. If the heuristic doesn't match, we omit the
 * action rather than offer a broken link.
 */
function createOpenDocsAction(
	_document: vscode.TextDocument,
	diagnostic: vscode.Diagnostic,
	slug: string,
): vscode.CodeAction | undefined {
	const elementName = extractElementName(diagnostic.message);
	if (!elementName) {
		return undefined;
	}
	const target = resolveDocsTarget(slug, elementName);
	if (!target) {
		return undefined;
	}

	// ssl-docs URLs follow content/reference/<category>/<page>.md.
	const url = `https://github.com/mahoskye/starlims-ssl-reference/blob/main/content/reference/${target.category}/${encodeURIComponent(target.page)}.md`;

	const fix = new vscode.CodeAction(
		`Show docs for '${elementName}'`,
		vscode.CodeActionKind.QuickFix,
	);
	fix.command = {
		title: fix.title,
		command: 'vscode.open',
		arguments: [vscode.Uri.parse(url)],
	};
	fix.diagnostics = [diagnostic];
	// Suppress the empty-edit warning; this action only opens a URL.
	fix.edit = undefined;
	return fix;
}

const _MESSAGE_NAME_RE = /['"`]([A-Za-z_][A-Za-z0-9_]*)['"`]/;

function extractElementName(message: string): string | undefined {
	const m = message.match(_MESSAGE_NAME_RE);
	return m ? m[1] : undefined;
}

const SPECIAL_FORM_SLUGS = new Set([
	'base_outside_class',
	'base_requires_inherit',
	'base_standalone',
	'constructor_outside_class',
	'me_outside_class',
]);

const SPECIAL_FORM_PAGES = new Set(['base', 'constructor', 'me']);
const LOGICAL_OPERATOR_PAGES = new Set(['and', 'or', 'not']);

const BUILTIN_CLASS_CANONICAL = new Map<string, string>([
	'AzureStorage', 'BatchSupport', 'CDataColumn', 'CDataColumns', 'CDataField',
	'CDataRow', 'CDataTable', 'Email', 'EnterpriseExporter', 'FtpsClient',
	'HtmlConverter', 'PatcherSupport', 'PdfSupport', 'RegSetup', 'SDMS',
	'SDMSDocUploader', 'SQLConnection', 'SSLBaseDictionary', 'SSLCodeProvider',
	'SSLDataset', 'SSLError', 'SSLExpando', 'SSLIntDictionary', 'SSLRegex',
	'SSLSQLError', 'SSLStringDictionary', 'Sequence', 'TablesImport', 'WebServices'
].map(name => [name.toLowerCase(), name]));

/**
 * Slugs whose diagnostic messages quote user identifiers or invalid/non-existent
 * tokens rather than documented SSL reference elements. Skipping them avoids
 * offering guaranteed-404 "Show docs" links.
 */
const DOCS_SLUGS_WITHOUT_ELEMENT = new Set([
	'class_member_order',
	'class_name_collision',
	'class_or_script',
	'direct_procedure_call',
	'doproc_in_class',
	'duplicate_procedure',
	'endclass_invalid',
	'glued_logical_operator',
	'include_in_procedure',
	'invalid_operator_sequence',
	'invalid_sql_param',
	'mixed_type_operator',
	'not_preferred_operator',
	'one_class_per_file',
	'procedure_declaration_syntax',
	'procedure_length_review',
	'unknown_keyword',
	'unknown_procedure',
]);

const CANONICAL_DOC_FUNCTIONS = new Map<string, string>([
	'CreateUdObject', 'DoProc', 'ExecFunction', 'GetDataSet', 'GetDataSetEx',
	'GetDataSetWithSchemaFromSelect', 'GetDataSetXMLFromSelect', 'GetNETDataSet',
	'GetSSLDataset', 'GetTables', 'IIf', 'LSearch', 'LSelect', 'LSelect1',
	'LSelectC', 'LimsTypeEx', 'RaiseError', 'RunDS', 'RunSQL', 'SQLExecute',
	'XmlExportSql'
].map(name => [name.toLowerCase(), name]));

function canonicalDocFunction(name: string): string {
	return CANONICAL_DOC_FUNCTIONS.get(name.toLowerCase()) ?? name;
}

function resolveDocsTarget(slug: string, elementName: string): { category: string; page: string } | undefined {
	if (DOCS_SLUGS_WITHOUT_ELEMENT.has(slug)) {
		return undefined;
	}
	if (SPECIAL_FORM_SLUGS.has(slug)) {
		const lower = elementName.toLowerCase();
		return SPECIAL_FORM_PAGES.has(lower) ? { category: 'special-forms', page: lower } : undefined;
	}
	if (slug === 'bare_logical_operator') {
		const lower = elementName.toLowerCase();
		return LOGICAL_OPERATOR_PAGES.has(lower) ? { category: 'operators', page: lower } : undefined;
	}
	// Slug name fragments map to ssl-docs categories. Order matters — check
	// the more specific fragments first ('execfunction_class_target' names
	// the ExecFunction function even though the slug mentions class files).
	if (slug.includes('execfunction')) { return { category: 'functions', page: canonicalDocFunction(elementName) }; }
	if (slug.includes('class')) {
		const canonical = BUILTIN_CLASS_CANONICAL.get(elementName.toLowerCase());
		return canonical ? { category: 'classes', page: canonical } : undefined;
	}
	if (slug.includes('keyword')) { return { category: 'keywords', page: elementName.toUpperCase() }; }
	if (
		slug.includes('function') ||
		slug.includes('raiseerror') ||
		slug.includes('sql_param') ||
		slug.includes('udobject_array_in_clause')
	) {
		return { category: 'functions', page: canonicalDocFunction(elementName) };
	}
	return undefined;
}
