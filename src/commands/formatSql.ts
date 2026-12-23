import * as vscode from "vscode";
import { CONFIG_KEYS, CONFIG_DEFAULTS } from "../constants/config";
import {
	SqlFormatter,
	normalizeSqlStyle,
	type SqlFormattingOptions,
	type SqlFormattingStyle
} from "../formatting/sqlFormatter";
import { SqlLexer } from "../parsing/sqlLexer";
import { detectSqlContext, findSqlStringInLine, looksLikeSql } from "../parsing/sqlContext";
import { replaceRetiredValue } from "../utils/settingsMigration";

/**
 * Style display names for the picker and status toast
 */
const STYLE_DISPLAY_NAMES: Record<SqlFormattingStyle, string> = {
	"standard": "Standard - Simple clause breaks",
	"canonicalCompact": "Canonical Compact - Hanging operators + JOIN breaks",
	"expanded": "Expanded - Vertical columns"
};

function resolveSqlStyle(raw: string): SqlFormattingStyle {
	return normalizeSqlStyle(replaceRetiredValue("format.sql.style", raw));
}

/**
 * Register the Format SQL commands
 */
export function registerFormatSqlCommand(context: vscode.ExtensionContext): void {
	// Main command - uses default style from config
	const formatSqlCommand = vscode.commands.registerCommand("ssl.formatSql", async () => {
		const activeDoc = vscode.window.activeTextEditor?.document;
		const scope: vscode.ConfigurationScope = activeDoc?.languageId === "ssl"
			? activeDoc
			: { uri: activeDoc?.uri, languageId: "ssl" };
		const config = vscode.workspace.getConfiguration(undefined, scope);
		const rawStyle = config.get<string>(
			CONFIG_KEYS.FORMAT_SQL_STYLE,
			CONFIG_DEFAULTS[CONFIG_KEYS.FORMAT_SQL_STYLE]
		);
		await formatSqlWithStyle(resolveSqlStyle(rawStyle));
	});

	// Command to pick style from menu
	const formatSqlPickStyleCommand = vscode.commands.registerCommand("ssl.formatSqlPickStyle", async () => {
		const styles: { label: string; style: SqlFormattingStyle; description: string }[] = [
			{ label: "$(check) Standard", style: "standard", description: "Simple clause breaks per style guide" },
			{ label: "$(pulse) Canonical Compact", style: "canonicalCompact", description: "Balanced formatting with indented AND/OR" },
			{ label: "$(list-tree) Expanded", style: "expanded", description: "Multi-line SELECT with vertical columns" }
		];

		const selected = await vscode.window.showQuickPick(styles, {
			placeHolder: "Select SQL formatting style"
		});

		if (selected) {
			await formatSqlWithStyle(selected.style);
		}
	});

	context.subscriptions.push(formatSqlCommand, formatSqlPickStyleCommand);
}

/**
 * Format SQL with a specific style
 */
async function formatSqlWithStyle(style: SqlFormattingStyle): Promise<void> {
	const editor = vscode.window.activeTextEditor;
	if (!editor) {
		vscode.window.showErrorMessage("No active editor found.");
		return;
	}

	if (editor.document.languageId !== "ssl") {
		vscode.window.showErrorMessage("Format SQL is only available for SSL files.");
		return;
	}

	// Read with full `CONFIG_KEYS.*` (which already carry the `ssl.` prefix) on the
	// root configuration scoped to the active TextDocument so `[ssl]` language
	// overrides and workspace-folder settings both resolve accurately.
	const config = vscode.workspace.getConfiguration(undefined, editor.document);
	const keywordCase = config.get<string>(
		CONFIG_KEYS.FORMAT_SQL_KEYWORD_CASE,
		CONFIG_DEFAULTS[CONFIG_KEYS.FORMAT_SQL_KEYWORD_CASE]
	) || "upper";
	const identifierCase = config.get<"preserve" | "lower" | "upper">(
		CONFIG_KEYS.FORMAT_SQL_IDENTIFIER_CASE,
		CONFIG_DEFAULTS[CONFIG_KEYS.FORMAT_SQL_IDENTIFIER_CASE]
	) || "preserve";

	// Resolve indentation settings
	let indentSpaces = 4;

	// Check if user explicitly set indentation settings in config
	const inspectIndent = config.inspect<number>(CONFIG_KEYS.FORMAT_SQL_INDENT_SPACES);
	const explicitIndent = inspectIndent && (
		inspectIndent.globalValue !== undefined ||
		inspectIndent.workspaceValue !== undefined ||
		inspectIndent.workspaceFolderValue !== undefined ||
		inspectIndent.globalLanguageValue !== undefined ||
		inspectIndent.workspaceLanguageValue !== undefined ||
		inspectIndent.workspaceFolderLanguageValue !== undefined
	);

	if (explicitIndent) {
		const rawIndent = config.get<number>(CONFIG_KEYS.FORMAT_SQL_INDENT_SPACES);
		indentSpaces = typeof rawIndent === "number" && Number.isFinite(rawIndent) && rawIndent >= 1
			? Math.floor(rawIndent)
			: 4;
	}

	const wrapLength = config.get<number>(
		CONFIG_KEYS.FORMAT_WRAP_LENGTH,
		CONFIG_DEFAULTS[CONFIG_KEYS.FORMAT_WRAP_LENGTH]
	);

	// Get selection or current line
	const selection = editor.selection;
	let text: string;
	let targetRange: vscode.Range;
	let baseIndentStr = "";

	if (selection.isEmpty) {
		// No selection - try to find SQL string on current line
		const line = editor.document.lineAt(selection.active.line);
		const sqlRange = findSqlStringInLine(editor.document, line.lineNumber);

		if (!sqlRange) {
			vscode.window.showInformationMessage("No SQL string found on the current line. Select the SQL string to format.");
			return;
		}

		targetRange = sqlRange.range;
		text = sqlRange.content;
		baseIndentStr = line.text.slice(0, line.firstNonWhitespaceCharacterIndex);
	} else {
		// Use selection
		targetRange = selection;
		text = editor.document.getText(selection);

		// Preserve the leading indentation (tabs or spaces) of the selection's first line
		const startLine = editor.document.lineAt(selection.start.line);
		baseIndentStr = startLine.text.slice(0, startLine.firstNonWhitespaceCharacterIndex);
	}

	// Detect Context
	const contextStr = detectSqlContext(text);
	const sqlContent = contextStr.content;

	// Check if content looks like SQL
	if (!looksLikeSql(sqlContent)) {
		vscode.window.showInformationMessage("Selected text doesn't appear to be SQL. Select a SQL string to format.");
		return;
	}

	// If a selection starts with blank lines before an indented line, match that line's indent
	const leadingBeforeText = text.slice(0, text.length - text.trimStart().length);
	if (leadingBeforeText.includes("\n")) {
		baseIndentStr = leadingBeforeText.slice(leadingBeforeText.lastIndexOf("\n") + 1);
	}

	const rawTabSize = Number(editor.options.tabSize);
	const options: SqlFormattingOptions = {
		wrapLength,
		insertSpaces: Boolean(editor.options.insertSpaces),
		tabSize: Number.isFinite(rawTabSize) && rawTabSize >= 1 ? Math.floor(rawTabSize) : 4,
		keywordCase: keywordCase as SqlFormattingOptions["keywordCase"],
		identifierCase,
		indentSpaces: explicitIndent ? indentSpaces : undefined,
		style
	};

	const formatter = new SqlFormatter(options);
	const lexer = new SqlLexer(sqlContent);
	const tokens = lexer.tokenize();

	// quoteChar="" so we get raw formatted SQL back, then we wrap it ourselves based on context
	let formattedSql = formatter.formatSqlTokens(tokens, "", baseIndentStr.length, baseIndentStr);

	// Reconstruction (preserves quotes/function wrappers and line-1 indentation on raw selections)
	formattedSql = contextStr.prefix + formattedSql + contextStr.suffix;

	// Preserve trailing newline (check CRLF before LF)
	if (text.endsWith('\r\n') && !formattedSql.endsWith('\r\n')) {
		formattedSql += '\r\n';
	} else if (text.endsWith('\n') && !formattedSql.endsWith('\n')) {
		formattedSql += '\n';
	}

	// Apply the edit
	await editor.edit(editBuilder => {
		editBuilder.replace(targetRange, formattedSql);
	});

	const styleLabel = STYLE_DISPLAY_NAMES[style] ?? style;
	vscode.window.showInformationMessage(`SQL formatted with ${styleLabel} style.`);
}
