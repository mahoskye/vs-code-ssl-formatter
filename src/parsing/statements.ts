/**
 * Splits SSL source into statements, for quick fixes that move or remove
 * code. A line is not a safe unit for that: statements and strings span
 * lines, and several statements can share one.
 *
 * This is not a parser. It knows only what decides where a statement ends:
 *
 *   - `/* … ;` comments, which can sit inside a statement without ending it
 *   - `"…"`, `'…'` and `[…]` strings, which have no escapes and may span lines
 *   - `:REGION` bodies, which are raw text up to `:ENDREGION`
 *
 * The rules follow the server's lexer. All positions are string offsets.
 */

export interface Token {
	kind: 'keyword' | 'word' | 'string' | 'punctuation';
	text: string;
	start: number;
	end: number;
}

export interface Statement {
	/** Upper-case leading keyword without its colon; undefined for expressions. */
	keyword: string | undefined;
	/** Tokens without comments and without the closing `;`. */
	tokens: Token[];
	/** Whether a comment sits between the first token and the `;`. */
	hasComment: boolean;
	start: number;
	/** Just past the `;`. */
	end: number;
}

const WORD = /\w+/y;
const END_REGION = /:ENDREGION\s*;/gi;
const END_INLINE_CODE = /:ENDINLINECODE\s*;/gi;

/**
 * The statements of `text` in order. An unfinished one at the end of the
 * text (no `;`) is left out, so a caller never edits it.
 */
export function scanStatements(text: string): Statement[] {
	const statements: Statement[] = [];
	let tokens: Token[] = [];
	let hasComment = false;
	let pos = 0;

	while (pos < text.length) {
		const ch = text[pos];
		const previous = tokens[tokens.length - 1] as Token | undefined;

		if (/\s/.test(ch)) {
			pos++;
			continue;
		}
		if (ch === '/' && text[pos + 1] === '*') {
			hasComment ||= tokens.length > 0;
			const close = text.indexOf(';', pos + 2);
			pos = close < 0 ? text.length : close + 1;
			continue;
		}
		if (ch === ';') {
			pos++;
			if (previous) {
				const first = tokens[0];
				const keyword = first.kind === 'keyword' ? first.text.slice(1).toUpperCase() : undefined;
				statements.push({ keyword, tokens, hasComment, start: first.start, end: pos });
				if (keyword === 'REGION') {
					pos = endOfRegionBody(text, pos);
				} else if (keyword === 'BEGININLINECODE') {
					pos = endOfInlineCodeBody(text, pos);
				}
			}
			tokens = [];
			hasComment = false;
			continue;
		}

		const start = pos;
		let kind: Token['kind'] = 'punctuation';
		if (ch === '"' || ch === "'" || (ch === '[' && !endsValue(previous))) {
			kind = 'string';
			pos = endOfString(text, pos);
		} else if (ch === ':' && /[A-Za-z_]/.test(text[pos + 1] ?? '') && !isMemberAccess(previous, pos)) {
			kind = 'keyword';
			pos = endOfWord(text, pos + 1);
		} else if (/\w/.test(ch)) {
			kind = 'word';
			pos = endOfWord(text, pos);
		} else {
			pos++;
		}
		tokens.push({ kind, text: text.slice(start, pos), start, end: pos });
	}
	return statements;
}

/** Index of the statement that `offset` falls in, or -1. */
export function statementIndexAt(statements: readonly Statement[], offset: number): number {
	return statements.findIndex(s => offset >= s.start && offset < s.end);
}

export interface Scope {
	/** The `:PROCEDURE` or `:BEGININLINECODE`; undefined at script level. */
	opener: Statement | undefined;
	/** Earlier statements of the same scope, in order, without nested blocks. */
	preceding: Statement[];
	/** Where the scope ends: the start of its closing keyword, or Infinity. */
	end: number;
}

/** The scope around the statement at `index`. */
export function enclosingScope(statements: readonly Statement[], index: number): Scope {
	const preceding: Statement[] = [];
	let closed = 0;
	for (let i = index - 1; i >= 0; i--) {
		const statement = statements[i];
		if (closesScope(statement)) {
			closed++;
		} else if (opensScope(statement)) {
			if (closed === 0) {
				return { opener: statement, preceding, end: endOfScope(statements, index) };
			}
			closed--;
		} else if (closed === 0) {
			preceding.unshift(statement);
		}
	}
	return { opener: undefined, preceding, end: Infinity };
}

function opensScope(statement: Statement): boolean {
	return statement.keyword === 'PROCEDURE' || statement.keyword === 'BEGININLINECODE';
}

function closesScope(statement: Statement): boolean {
	return statement.keyword === 'ENDPROC' || statement.keyword === 'ENDINLINECODE';
}

/** Start of the keyword that closes the block around the statement at `index`. */
function endOfScope(statements: readonly Statement[], index: number): number {
	let open = 0;
	for (const statement of statements.slice(index + 1)) {
		if (opensScope(statement)) {
			open++;
		} else if (closesScope(statement) && open-- === 0) {
			return statement.start;
		}
	}
	return Infinity;
}

/** After a value `[` is a subscript; anywhere else it opens a string. */
function endsValue(token: Token | undefined): boolean {
	return token !== undefined && (
		token.kind === 'word' || token.kind === 'string' ||
		token.text === ')' || token.text === ']' || token.text === '}'
	);
}

/** `oRow:Total` is a member; `nA :TO nB` is a keyword. */
function isMemberAccess(previous: Token | undefined, colon: number): boolean {
	return previous !== undefined && previous.end === colon && (
		previous.kind === 'word' || previous.text === ')' || previous.text === ']'
	);
}

function endOfWord(text: string, start: number): number {
	WORD.lastIndex = start;
	return WORD.test(text) ? WORD.lastIndex : start;
}

function endOfString(text: string, start: number): number {
	const close = text[start] === '[' ? ']' : text[start];
	// A bracket string may hold one nested pair: `[a[1]]`.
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

function endOfRegionBody(text: string, start: number): number {
	END_REGION.lastIndex = start;
	const match = END_REGION.exec(text);
	return match ? match.index : text.length;
}

function endOfInlineCodeBody(text: string, start: number): number {
	END_INLINE_CODE.lastIndex = start;
	const match = END_INLINE_CODE.exec(text);
	return match ? match.index : text.length;
}
