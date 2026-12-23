import { SQL } from "../constants/sql";
import { type SqlToken, SqlTokenType } from '../parsing/sqlLexer';

export type SqlFormattingStyle = 'standard' | 'canonicalCompact' | 'expanded';

export function normalizeSqlStyle(raw: string | undefined): SqlFormattingStyle {
    if (raw === 'standard' || raw === 'canonicalCompact' || raw === 'expanded') {
        return raw;
    }
    return 'canonicalCompact';
}

function clampPositiveInt(value: number | undefined, fallback: number): number {
    if (typeof value !== 'number' || !Number.isFinite(value) || value < 1) {
        return fallback;
    }
    return Math.floor(value);
}

export interface SqlFormattingOptions {
    wrapLength: number;
    insertSpaces: boolean;
    tabSize: number;
    keywordCase?: 'upper' | 'lower' | 'title' | 'preserve';
    identifierCase?: 'preserve' | 'lower' | 'upper';
    indentSpaces?: number;
    style?: SqlFormattingStyle;
}

export class SqlFormatter {
    private options: SqlFormattingOptions;
    private indentString: string;
    private tabWidth: number;

    constructor(options: SqlFormattingOptions) {
        this.options = options;
        this.tabWidth = clampPositiveInt(options.tabSize, 4);
        if (options.indentSpaces !== undefined) {
            this.indentString = ' '.repeat(clampPositiveInt(options.indentSpaces, 4));
        } else if (options.insertSpaces) {
            this.indentString = ' '.repeat(this.tabWidth);
        } else {
            this.indentString = '\t';
        }
    }

    // --- Casing Helpers ---

    private applyKeywordCasing(text: string): string {
        if (this.options.keywordCase === 'lower') {
            return text.toLowerCase();
        } else if (this.options.keywordCase === 'title') {
            return text.charAt(0).toUpperCase() + text.slice(1).toLowerCase();
        } else if (this.options.keywordCase === 'preserve') {
            return text;
        }
        return text.toUpperCase();
    }

    private applyIdentifierCasing(text: string): string {
        const mode = this.options.identifierCase ?? 'preserve';
        if (mode === 'lower') {
            return text.toLowerCase();
        }
        if (mode === 'upper') {
            return text.toUpperCase();
        }
        return text;
    }

    private applyTokenCasing(token: SqlToken, prev: SqlToken | null): string {
        if (token.type === SqlTokenType.Keyword) {
            return this.applyKeywordCasing(token.text);
        }
        if (token.type === SqlTokenType.Identifier) {
            // Preserve `@Param` names intact (never fold parameter names).
            if (prev && prev.text === '@') {
                return token.text;
            }
            return this.applyIdentifierCasing(token.text);
        }
        return token.text;
    }

    // --- Main Formatting ---

    public formatSqlTokens(sqlTokens: SqlToken[], startChar: string, baseIndentColumn: number, baseIndentStr?: string): string {
        const closeQuote = startChar === '[' ? ']' : startChar;
        if (sqlTokens.length === 0) {
            return startChar + closeQuote;
        }

        const baseIndent = baseIndentStr ?? ' '.repeat(baseIndentColumn);
        const tokens = sqlTokens.filter((t: SqlToken) => t.type !== SqlTokenType.Whitespace);
        if (tokens.length === 0) {
            return startChar + closeQuote;
        }

        if (!startChar) {
            return this.formatSqlContent(tokens, baseIndent);
        }

        const formatted = this.formatSqlContent(tokens, baseIndent + this.indentString);
        if (formatted.includes('\n')) {
            return `${startChar}\n${baseIndent}${this.indentString}${formatted}\n${baseIndent}${closeQuote}`;
        }

        return `${startChar}${formatted}${closeQuote}`;
    }

    private visualWidth(text: string): number {
        let width = 0;
        for (let i = 0; i < text.length; i++) {
            width += text[i] === '\t' ? this.tabWidth : 1;
        }
        return width;
    }

    private formatSqlContent(tokens: SqlToken[], baseIndent: string): string {
        const maxLineLength = this.options.wrapLength ?? 90;
        const style: SqlFormattingStyle =
            this.options.style === undefined ? 'standard' : normalizeSqlStyle(this.options.style);
        const isComplex = tokens.some(t => {
            if (t.type !== SqlTokenType.Keyword) {
                return false;
            }
            const upper = t.text.toUpperCase();
            return upper === SQL.KEYWORDS.FROM || upper === SQL.KEYWORDS.WHERE || upper === SQL.KEYWORDS.JOIN ||
                upper === SQL.KEYWORDS.GROUP || upper === SQL.KEYWORDS.ORDER || upper === SQL.KEYWORDS.UNION ||
                upper === SQL.KEYWORDS.VALUES || upper === SQL.KEYWORDS.SET ||
                (upper === SQL.KEYWORDS.SELECT && tokens.length > 5);
        });

        let result = '';
        let currentLineLen = this.visualWidth(baseIndent);
        let isFirstToken = true;
        let currentClause = '';
        let parenDepth = 0;
        let inSelectColumns = false;

        for (let i = 0; i < tokens.length; i++) {
            const token = tokens[i];
            const upperText = token.text.toUpperCase();
            const prev = i > 0 ? tokens[i - 1] : null;
            const prevPrev = i > 1 ? tokens[i - 2] : null;
            const next = i + 1 < tokens.length ? tokens[i + 1] : null;

            if (token.type === SqlTokenType.Keyword) {
                switch (upperText) {
                    case SQL.KEYWORDS.SELECT:
                        currentClause = SQL.KEYWORDS.SELECT;
                        inSelectColumns = true;
                        break;
                    case SQL.KEYWORDS.UPDATE:
                        currentClause = SQL.KEYWORDS.UPDATE;
                        break;
                    case SQL.KEYWORDS.INSERT:
                        currentClause = SQL.KEYWORDS.INSERT;
                        break;
                    case SQL.KEYWORDS.FROM:
                        inSelectColumns = false;
                        currentClause = SQL.KEYWORDS.FROM;
                        break;
                    case SQL.KEYWORDS.WHERE:
                        currentClause = SQL.KEYWORDS.WHERE;
                        break;
                    case SQL.KEYWORDS.SET:
                        currentClause = SQL.KEYWORDS.SET;
                        break;
                    case SQL.KEYWORDS.VALUES:
                        currentClause = SQL.KEYWORDS.VALUES;
                        break;
                    case SQL.KEYWORDS.ORDER:
                    case SQL.KEYWORDS.GROUP:
                        currentClause = upperText;
                        break;
                }
            }

            if (token.text === '(') {
                parenDepth++;
            } else if (token.text === ')') {
                parenDepth--;
                if (parenDepth < 0) {
                    parenDepth = 0;
                }
            }

            const tokenText = this.applyTokenCasing(token, prev);
            let needsBreak = false;
            let extraIndent = '';

            // Anything following a `-- ...` line comment MUST start on a new line,
            // otherwise the rest of the query would become commented out.
            if (prev && prev.type === SqlTokenType.LineComment) {
                needsBreak = true;
            }

            if (!isFirstToken && isComplex) {
                const prevUpper = prev ? prev.text.toUpperCase() : '';
                // `LEFT(...)` / `RIGHT(...)` followed by `(` are SQL string functions, not JOIN clauses.
                const isFuncCallKeyword = (upperText === SQL.KEYWORDS.LEFT || upperText === SQL.KEYWORDS.RIGHT) &&
                    next !== null && next.text === '(';

                if (token.type === SqlTokenType.Keyword && !isFuncCallKeyword && SQL.FORMATTING.BREAK_BEFORE.has(upperText)) {
                    if (upperText === SQL.KEYWORDS.JOIN && prev && SQL.FORMATTING.JOIN_MODIFIERS.has(prevUpper)) {
                        needsBreak = false;
                    } else if (upperText === SQL.KEYWORDS.INTO && prevUpper === SQL.KEYWORDS.INSERT) {
                        needsBreak = false;
                    } else {
                        needsBreak = true;
                        if (upperText === SQL.KEYWORDS.ON && style === 'canonicalCompact') {
                            extraIndent = this.indentString;
                        }
                    }
                }

                if ((style === 'canonicalCompact' || style === 'expanded') &&
                    token.type === SqlTokenType.Keyword &&
                    SQL.FORMATTING.INDENTED.has(upperText)) {
                    needsBreak = true;
                    extraIndent = this.indentString;
                }

                if (style === 'expanded' && inSelectColumns && parenDepth === 0 &&
                    prev && (prevUpper === SQL.KEYWORDS.SELECT || prev.text === ',')) {
                    needsBreak = true;
                    extraIndent = this.indentString;
                }

                if (prev && prevUpper === SQL.KEYWORDS.SET && parenDepth === 0) {
                    needsBreak = true;
                    if (style === 'canonicalCompact' || style === 'expanded') {
                        extraIndent = this.indentString;
                    }
                }

                if (prev && prev.text === ',' && currentClause === SQL.KEYWORDS.SET && parenDepth === 0) {
                    needsBreak = true;
                    if (style === 'canonicalCompact' || style === 'expanded') {
                        extraIndent = this.indentString;
                    }
                }

                if (token.text === '(' && prevUpper === SQL.KEYWORDS.VALUES) {
                    needsBreak = true;
                    if (style === 'canonicalCompact' || style === 'expanded') {
                        extraIndent = this.indentString;
                    }
                }

                if (upperText === SQL.KEYWORDS.SELECT && prev && prev.text === '(') {
                    needsBreak = true;
                    extraIndent = this.indentString;
                }

                if (!needsBreak && prev && maxLineLength > 0 && (style === 'canonicalCompact' || style === 'expanded')) {
                    const spaceLen = this.shouldAddSqlSpace(prevPrev, prev, token) ? 1 : 0;
                    const projectedLen = currentLineLen + spaceLen + tokenText.length;

                    const canBreak = prev.text === ',' ||
                        ((token.type === SqlTokenType.Keyword ||
                            token.type === SqlTokenType.Identifier ||
                            token.type === SqlTokenType.DelimitedIdentifier) && prev.text !== '.');

                    if (projectedLen > maxLineLength && canBreak && prev.text !== '(') {
                        needsBreak = true;
                        extraIndent = inSelectColumns ? '       ' : this.indentString;
                    }
                }
            }

            if (needsBreak) {
                const parenIndent = this.indentString.repeat(parenDepth);
                const lineIndent = `${baseIndent}${parenIndent}${extraIndent}`;
                result += `\n${lineIndent}`;
                currentLineLen = this.visualWidth(lineIndent);
            } else if (prev && this.shouldAddSqlSpace(prevPrev, prev, token)) {
                result += ' ';
                currentLineLen += 1;
            }

            result += tokenText;
            currentLineLen += tokenText.length;
            isFirstToken = false;
        }

        return result;
    }


    // --- Spacing ---

    private shouldAddSqlSpace(prevPrev: SqlToken | null, prev: SqlToken, curr: SqlToken): boolean {
        if (curr.type === SqlTokenType.LineComment || curr.type === SqlTokenType.BlockComment) {
            return true;
        }
        if (prev.type === SqlTokenType.BlockComment) {
            return curr.text !== ')' && curr.text !== ',';
        }
        if (prev.text === '@') { return false; }
        // Function-like keywords (`LEFT(`, `RIGHT(`) stay attached to `(`.
        if (prev.type === SqlTokenType.Keyword && curr.text === '(') {
            const upper = prev.text.toUpperCase();
            if (upper === SQL.KEYWORDS.LEFT || upper === SQL.KEYWORDS.RIGHT) {
                return false;
            }
            return true;
        }
        if (prev.text === '(') { return false; }
        if (curr.text === ')') { return false; }
        if (curr.text === ',') { return false; }
        if (prev.text === ',') { return true; }
        if (prev.text === '.' || curr.text === '.') { return false; }

        if (prev.type === SqlTokenType.Operator || curr.type === SqlTokenType.Operator) {
            // Only attach `+`/`-` directly to a number when unary (not after a value like `Total - 1`).
            if ((prev.text === '-' || prev.text === '+') && curr.type === SqlTokenType.Number) {
                const prevPrevIsValue = prevPrev !== null && (
                    prevPrev.type === SqlTokenType.Identifier ||
                    prevPrev.type === SqlTokenType.DelimitedIdentifier ||
                    prevPrev.type === SqlTokenType.OdbcEscape ||
                    prevPrev.type === SqlTokenType.String ||
                    prevPrev.type === SqlTokenType.Number ||
                    prevPrev.type === SqlTokenType.Placeholder ||
                    prevPrev.text === ')'
                );
                return prevPrevIsValue;
            }
            return true;
        }

        const isAtom = (t: SqlToken) =>
            t.type === SqlTokenType.Keyword ||
            t.type === SqlTokenType.Identifier ||
            t.type === SqlTokenType.DelimitedIdentifier ||
            t.type === SqlTokenType.OdbcEscape ||
            t.type === SqlTokenType.Number ||
            t.type === SqlTokenType.Placeholder ||
            t.type === SqlTokenType.String ||
            t.text === '@';

        if (isAtom(prev) && isAtom(curr)) { return true; }
        if (prev.text === ')' && isAtom(curr)) { return true; }
        return false;
    }
}

