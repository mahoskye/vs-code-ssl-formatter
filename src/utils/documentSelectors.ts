import type { DocumentSelector } from "vscode";

/**
 * Canonical document selectors for SSL language features.
 * Targets SSL documents on `file` and `untitled` schemes (matching the
 * language client's documentSelector in `src/lspClient.ts`).
 */
export const SSL_DOCUMENT_SELECTORS: DocumentSelector = [
	{ language: "ssl", scheme: "file" },
	{ language: "ssl", scheme: "untitled" }
];
