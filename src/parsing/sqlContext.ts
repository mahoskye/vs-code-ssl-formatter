import * as vscode from "vscode";
import { SQL_CONTEXT_FUNCTIONS } from "../constants/language";
import { SqlLexer, SqlTokenType } from "./sqlLexer";

/**
 * Context of the SQL to be formatted
 */
export interface SqlContext {
    content: string;
    quoteChar: string; // " or ' or [ or empty
    prefix: string;    // Text to preserve before content (e.g. 'SqlExecute("')
    suffix: string;    // Text to preserve after content (e.g. '")')
    type: 'raw' | 'quoted' | 'function';
}

// Matches the opening of a SQL function call whose first argument is a string literal.
const SQL_FUNC_NAMES = SQL_CONTEXT_FUNCTIONS.join('|');
const SQL_FUNC_HEAD_REGEX = new RegExp(`^(${SQL_FUNC_NAMES})\\s*\\(\\s*(["'\\[])`, 'i');
const SQL_INDICATOR_KEYWORDS = new Set(['SELECT', 'INSERT', 'UPDATE', 'DELETE', 'FROM', 'WHERE']);

/**
 * Detect the context of the SQL selection
 */
export function detectSqlContext(text: string): SqlContext {
    const leadingWs = text.length - text.trimStart().length;
    const trimmed = text.trim();

    // 1. Check for function call wrapper: Function("..." | '...' | [...], ...optional args)
    // Uses scanBalancedStringEnd + scanCallClose so multi-argument calls like
    // SQLExecute("SELECT ...", "DATA"); extract only the first SQL argument and keep
    // `, "DATA");` verbatim in `suffix`, without spanning across multiple statements.
    const funcHead = SQL_FUNC_HEAD_REGEX.exec(trimmed);
    if (funcHead) {
        const quote = funcHead[2];
        const openIdx = funcHead[0].length - 1;
        const stringEnd = scanBalancedStringEnd(trimmed, openIdx);
        if (stringEnd > openIdx + 1) {
            const callClose = scanCallClose(trimmed, stringEnd);
            if (callClose >= 0 && /^;?$/.test(trimmed.slice(callClose + 1).trim())) {
                const contentStart = leadingWs + openIdx + 1;
                const contentEnd = leadingWs + stringEnd - 1;
                return {
                    content: text.slice(contentStart, contentEnd),
                    quoteChar: quote,
                    prefix: text.slice(0, contentStart),
                    suffix: text.slice(contentEnd),
                    type: 'function'
                };
            }
        }
    }

    // 2. Check for a single quoted string: "..." or '...' or [...]
    // Only match when the balanced string spans the entire trimmed selection, so
    // concatenated expressions like `"SELECT ..." + " WHERE ..."` are not misparsed.
    if (trimmed.length >= 2 && (trimmed[0] === '"' || trimmed[0] === "'" || trimmed[0] === '[')) {
        const stringEnd = scanBalancedStringEnd(trimmed, 0);
        if (stringEnd === trimmed.length) {
            const contentStart = leadingWs + 1;
            const contentEnd = leadingWs + stringEnd - 1;
            return {
                content: text.slice(contentStart, contentEnd),
                quoteChar: trimmed[0],
                prefix: text.slice(0, contentStart),
                suffix: text.slice(contentEnd),
                type: 'quoted'
            };
        }
    }

    // 3. Raw SQL — preserve leading indentation so full-line selections keep line 1 indented
    const rawPrefix = text.match(/^(?:[ \t]*\r?\n)*[ \t]*/)?.[0] ?? '';
    return {
        content: text.slice(rawPrefix.length),
        quoteChar: '',
        prefix: rawPrefix,
        suffix: '',
        type: 'raw'
    };
}

/**
 * Masks string literals (`"..."`, `'...'`), SQL comments (`-- ...`, `/* ... *\/`),
 * and balanced `[...]` groups (so SSL nested-bracket strings like
 * `[SELECT [Id] FROM [Items]]` do not leak inner SQL keywords into raw-SQL detection).
 */
function stripQuotedAndBracketedSpans(text: string): string {
    let out = '';
    let i = 0;
    while (i < text.length) {
        const ch = text[i];
        if (ch === '-' && text[i + 1] === '-') {
            while (i < text.length && text[i] !== '\n' && text[i] !== '\r') {
                i++;
            }
            out += ' ';
            continue;
        }
        if (ch === '/' && text[i + 1] === '*') {
            i += 2;
            while (i < text.length) {
                if (text[i] === '*' && text[i + 1] === '/') {
                    i += 2;
                    break;
                }
                i++;
            }
            out += ' ';
            continue;
        }
        if (ch === '"' || ch === "'") {
            const quote = ch;
            i++;
            while (i < text.length) {
                if (text[i] === quote) {
                    if (text[i + 1] === quote) {
                        i += 2;
                        continue;
                    }
                    i++;
                    break;
                }
                i++;
            }
            out += ' ';
            continue;
        }
        if (ch === '[') {
            const end = scanBalancedStringEnd(text, i);
            if (end > i) {
                i = end;
                out += ' ';
                continue;
            }
        }
        out += ch;
        i++;
    }
    return out;
}

/**
 * Check if text looks like SQL (requiring a SQL clause keyword outside quotes,
 * comments, and balanced SSL bracket strings)
 */
export function looksLikeSql(text: string): boolean {
    const tokens = new SqlLexer(stripQuotedAndBracketedSpans(text)).tokenize();
    return tokens.some(
        t => t.type === SqlTokenType.Keyword && SQL_INDICATOR_KEYWORDS.has(t.text.toUpperCase())
    );
}

/**
 * Find a SQL string literal in a line
 */
export function findSqlStringInLine(
    document: vscode.TextDocument,
    lineNumber: number
): { range: vscode.Range; content: string } | null {
    const line = document.lineAt(lineNumber);
    const text = line.text;

    // Look for SQL function calls with string literals ("...", '...', or [...] with optional 1-level nested brackets)
    const sqlFunctionPattern = new RegExp(`\\b(${SQL_FUNC_NAMES})\\s*\\(\\s*(["'\\[])`, 'gi');

    let match: RegExpExecArray | null;

    while ((match = sqlFunctionPattern.exec(text)) !== null) {
        const openQuote = match[2];
        const quoteIndex = match[0].lastIndexOf(openQuote);
        const stringStart = match.index + quoteIndex;
        const stringEnd = scanBalancedStringEnd(text, stringStart);
        if (stringEnd < 0) {
            continue;
        }
        return {
            range: new vscode.Range(
                new vscode.Position(lineNumber, stringStart),
                new vscode.Position(lineNumber, stringEnd)
            ),
            content: text.slice(stringStart, stringEnd)
        };
    }

    // Look for any string ("...", '...', or standalone [...]) that contains SQL keywords
    let pos = 0;
    let prevNonSpace = '';
    while (pos < text.length) {
        const ch = text[pos];
        if (ch === '"' || ch === "'" || (ch === '[' && !/[:\w)\]}"']/.test(prevNonSpace))) {
            const end = scanBalancedStringEnd(text, pos);
            if (end > pos + 1) {
                const full = text.slice(pos, end);
                const inner = full.slice(1, -1);
                if (looksLikeSql(inner)) {
                    return {
                        range: new vscode.Range(
                            new vscode.Position(lineNumber, pos),
                            new vscode.Position(lineNumber, end)
                        ),
                        content: full
                    };
                }
                pos = end;
                prevNonSpace = '"';
                continue;
            }
        }
        if (!/\s/.test(ch)) {
            prevNonSpace = ch;
        }
        pos++;
    }

    return null;
}

/**
 * Finds the offset just past the closing delimiter of `"..."`, `'...'`, or
 * `[...]` (supporting nested `[Identifier]` pairs inside SSL bracket strings),
 * or -1 if unterminated on the line.
 */
function scanBalancedStringEnd(text: string, start: number): number {
    const open = text[start];
    if (open === '"' || open === "'") {
        const close = text.indexOf(open, start + 1);
        return close < 0 ? -1 : close + 1;
    }
    if (open === '[') {
        let depth = 1;
        for (let i = start + 1; i < text.length; i++) {
            if (text[i] === '[') {
                depth++;
            } else if (text[i] === ']') {
                depth--;
                if (depth === 0) {
                    return i + 1;
                }
            }
        }
        return -1;
    }
    return -1;
}

/**
 * Given the offset immediately after the first argument of a function call,
 * verifies that only `)` or `, ...)` follows and returns the index of the
 * matching closing `)` for that call (or -1 if malformed/unclosed).
 */
function scanCallClose(text: string, afterFirstArg: number): number {
    let i = afterFirstArg;
    while (i < text.length && /\s/.test(text[i])) {
        i++;
    }
    if (i >= text.length) {
        return -1;
    }
    if (text[i] === ')') {
        return i;
    }
    if (text[i] !== ',') {
        return -1;
    }
    let depth = 1;
    i++;
    while (i < text.length && depth > 0) {
        const ch = text[i];
        if (ch === '"' || ch === "'" || ch === '[') {
            const end = scanBalancedStringEnd(text, i);
            if (end < 0) {
                return -1;
            }
            i = end;
            continue;
        }
        if (ch === '(') {
            depth++;
        } else if (ch === ')') {
            depth--;
            if (depth === 0) {
                return i;
            }
        }
        i++;
    }
    return -1;
}
