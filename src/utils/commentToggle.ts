import { PATTERNS } from "../constants/patterns";

interface ToggleResult {
	lines: string[];
	action: "commented" | "uncommented";
}

function getIndent(line: string): string {
	const match = line.match(/^(\s*)/);
	return match ? match[0] : "";
}

function isWrapperBlockComment(lines: string[]): boolean {
	if (lines.length < 2) {
		return false;
	}
	const first = lines[0].trim();
	const last = lines[lines.length - 1].trim();

	// Only treat as a removable wrapper block comment when the first line is
	// solely `/*` and the last line is solely `;` (the shape commentBlock emits).
	// Hand-written multi-line comments with text on the first/last lines must
	// never have those lines deleted.
	if (first !== "/*" || last !== ";") {
		return false;
	}

	// No intermediate line should contain `;` (which would have terminated the
	// SSL comment before the closing line).
	for (let i = 1; i < lines.length - 1; i++) {
		if (lines[i].includes(";")) {
			return false;
		}
	}

	return true;
}

function isMultiLineSslComment(lines: string[]): boolean {
	if (lines.length < 2) {
		return false;
	}
	const first = lines[0].trim();
	const last = lines[lines.length - 1].trim();
	if (!PATTERNS.COMMENT.MULTILINE_START.test(first) || !PATTERNS.COMMENT.MULTILINE_END.test(last)) {
		return false;
	}
	for (let i = 0; i < lines.length - 1; i++) {
		if (lines[i].includes(";")) {
			return false;
		}
	}
	// If the last line contains an earlier `;` before the trailing `;`, live
	// code follows the comment on that line (e.g. `   end ; x := 1;`), so it is
	// not a pure multi-line comment.
	if (last.indexOf(";") !== last.length - 1) {
		return false;
	}
	return true;
}

function uncommentMultiLineSslComment(lines: string[]): string[] {
	const result = [...lines];
	// Strip leading `/*` (and one optional space) from the first line without dropping text.
	const firstIndent = getIndent(result[0]);
	let firstRest = result[0].trimStart().replace(PATTERNS.COMMENT.MULTILINE_START, "");
	if (firstRest.startsWith(" ")) {
		firstRest = firstRest.slice(1);
	}
	result[0] = firstIndent + firstRest;

	// Strip trailing ` ;` or `;` from the last line without dropping text.
	const lastIdx = result.length - 1;
	const lastTrimmedEnd = result[lastIdx].trimEnd();
	if (lastTrimmedEnd.endsWith(" ;")) {
		result[lastIdx] = lastTrimmedEnd.slice(0, -2);
	} else if (lastTrimmedEnd.endsWith(";")) {
		result[lastIdx] = lastTrimmedEnd.slice(0, -1);
	}
	return result;
}

function isInlineComment(line: string): boolean {
	return PATTERNS.COMMENT.MULTILINE_START.test(line.trimStart());
}

function removeInlineComment(line: string): string {
	const indent = getIndent(line);
	const trimmed = line.trimStart();

	if (!isInlineComment(line)) {
		return line;
	}

	let remainder = trimmed.replace(PATTERNS.COMMENT.MULTILINE_START, "");

	// Remove optional space after /*
	if (remainder.startsWith(" ")) {
		remainder = remainder.slice(1);
	}

	// Round-trip the blank-line shape "/* ;" emitted by addInlineComment
	// back to a blank line — every non-blank path leaves a separating space
	// before the trailing ";", so a bare ";" here unambiguously came from a blank.
	if (remainder === ";") {
		return indent;
	}

	// Remove trailing semicolon if present (inline comments often end with ;)
	// But be careful not to remove needed semicolons for code.
	// However, the toggle logic usually adds ' ;' at the end.
	// Let's strip the specific ' ;' or just rely on user intent?
	// The previous implementation stripped checks for end semicolon.
	// "commented += " ;" in addInlineComment.
	// So distinct from " /* text ;" -> "text"

	// Reverse of addInlineComment:
	// It adds /* at start and ; at end.

	// Only remove trailing " ;" (space + semicolon) which is what addInlineComment adds
	// This preserves original semicolons that didn't have the space
	if (remainder.endsWith(" ;")) {
		remainder = remainder.slice(0, -2);
	}

	return indent + remainder;
}

function addInlineComment(line: string): string {
	const indent = getIndent(line);
	const content = line.slice(indent.length);
	const trimmed = content.trimEnd();

	if (!trimmed) {
		// Empty line case
		return `${indent}/* ;`;
	}

	let commented = `${indent}/* ${trimmed}`;
	if (!trimmed.endsWith(";")) {
		commented += " ;";
	}
	return commented;
}

function commentBlock(lines: string[]): ToggleResult {
	const indent = getIndent(lines[0] ?? "");
	const result = [indent + "/*", ...lines, indent + ";"];
	return { lines: result, action: "commented" };
}

export function toggleCommentLines(lines: string[]): ToggleResult {
	if (lines.length === 0) {
		return { lines, action: "commented" };
	}

	if (isWrapperBlockComment(lines)) {
		return { lines: lines.slice(1, -1), action: "uncommented" };
	}

	if (isMultiLineSslComment(lines)) {
		return { lines: uncommentMultiLineSslComment(lines), action: "uncommented" };
	}

	// Check if all non-empty lines are inline comments
	const nonEmptyLines = lines.filter(l => l.trim().length > 0);
	const allInline = nonEmptyLines.length > 0 && nonEmptyLines.every(isInlineComment);

	if (allInline) {
		return { lines: lines.map(line => isInlineComment(line) ? removeInlineComment(line) : line), action: "uncommented" };
	}

	// Check for semicolons to avoid broken block comments
	if (lines.some(l => l.includes(';'))) {
		const action = "commented"; // Assume we are commenting unless we detect line comments to remove?
		// Wait, if we are here, we passed "allInline" check (which handles uncommenting)
		// So we are likely commenting.
		// But what if mixed?
		// Simplify: just apply line comments to all lines.
		return {
			lines: lines.map(line => addInlineComment(line)),
			action: action
		};
	}

	if (lines.length === 1) {
		const line = lines[0];
		if (isInlineComment(line)) {
			return { lines: [removeInlineComment(line)], action: "uncommented" };
		}
		return { lines: [addInlineComment(line)], action: "commented" };
	}

	return commentBlock(lines);
}
