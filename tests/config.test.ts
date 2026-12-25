import { describe, it } from "mocha";
import { expect } from "chai";
import { readFileSync, readdirSync, statSync } from "fs";
import { join } from "path";
import { CONFIG_KEYS, CONFIG_DEFAULTS } from "../src/constants/config";

/**
 * Keeps the contributed settings, the CONFIG_KEYS constants and the settings
 * the code reads in step (#107): a setting nobody reads, or a read of a
 * setting nobody contributes, fails here.
 */

const ROOT = process.cwd();
const pkg = JSON.parse(readFileSync(join(ROOT, "package.json"), "utf-8"));
const contributed: Record<string, { default?: unknown; scope?: string }> = pkg.contributes.configuration.properties;

function sourceFiles(dir: string): string[] {
    return readdirSync(dir).flatMap(name => {
        const path = join(dir, name);
        return statSync(path).isDirectory() ? sourceFiles(path) : path.endsWith(".ts") ? [path] : [];
    });
}

// The code that reads settings: everything but the constants file itself.
const source = sourceFiles(join(ROOT, "src"))
    .filter(f => !f.endsWith(join("constants", "config.ts")))
    .map(f => readFileSync(f, "utf-8"))
    .join("\n");

/** Keys read as `config.get("x")` / `.get<T>('x', …)` / `.update("x", …)` on the `ssl` section. */
function keysReadInSource(): Set<string> {
    const keys = new Set<string>();
    for (const m of source.matchAll(/\.(?:get|update|inspect)(?:<[^(]*>)?\(\s*["']([A-Za-z][\w.]*)["']/g)) {
        keys.add(m[1].startsWith("ssl.") ? m[1] : `ssl.${m[1]}`);
    }
    // editor.tabSize is read from the `editor` section, not `ssl`.
    keys.delete("ssl.tabSize");
    return keys;
}

describe("Contributed settings", () => {
    it("CONFIG_KEYS lists exactly the contributed settings", () => {
        expect(Object.values(CONFIG_KEYS).sort()).to.deep.equal(Object.keys(contributed).sort());
    });

    it("CONFIG_DEFAULTS match the contributed defaults", () => {
        for (const [key, def] of Object.entries(contributed)) {
            expect((CONFIG_DEFAULTS as Record<string, unknown>)[key], key).to.deep.equal(def.default);
        }
    });

    it("settings can differ by workspace folder, but for the ones read once per window", () => {
        // VS Code ignores a setting in a folder's settings.json unless its
        // scope is `resource`; the default is `window`.
        const windowOnly = Object.keys(contributed).filter(key => contributed[key].scope !== "resource");
        expect(windowOnly.sort()).to.deep.equal([
            CONFIG_KEYS.EDITOR_AUTO_INSERT_BLOCK_CLOSERS,
            CONFIG_KEYS.INTELLISENSE_SIGNATURE_HELP_AUTO_TRIGGER,
            CONFIG_KEYS.TRACE_SERVER
        ].sort());
    });

    it("every setting the code reads is contributed", () => {
        const notContributed = [...keysReadInSource()].filter(k => !(k in contributed));
        expect(notContributed).to.deep.equal([]);
    });

    it("every contributed setting is read somewhere", () => {
        const read = keysReadInSource();
        const unread = Object.entries(CONFIG_KEYS)
            .filter(([name, key]) => !read.has(key) && !source.includes(`CONFIG_KEYS.${name}`))
            .map(([, key]) => key);
        expect(unread).to.deep.equal([]);
    });

    it("never double-prefixes ssl.* keys on a getConfiguration('ssl') handle", () => {
        // Reading CONFIG_KEYS.* (which start with 'ssl.') or literal 'ssl.*' off
        // a variable created by getConfiguration('ssl') queries 'ssl.ssl.*' in
        // VS Code and silently falls back to defaults.
        for (const file of sourceFiles(join(ROOT, "src"))) {
            const text = readFileSync(file, "utf-8");
            const sslVars = [...text.matchAll(/\b(?:const|let)\s+(\w+)\s*=\s*vscode\.workspace\.getConfiguration\(\s*["']ssl["']/g)]
                .map(m => m[1]);
            for (const varName of sslVars) {
                const doublePrefix = new RegExp(`\\b${varName}\\.(?:get|update|inspect)(?:<[^(]*>)?\\(\\s*(?:CONFIG_KEYS\\.|["']ssl\\.)`, "g");
                expect(text.match(doublePrefix) ?? [], `${file} double-prefixes via ${varName}`).to.deep.equal([]);
            }
        }
    });

    it("numeric setting bounds stay within starlims-lsp accepted ranges and use integer type", () => {
        const props = contributed as Record<string, { type?: string; minimum?: number; maximum?: number }>;
        expect(props["ssl.format.blankLinesBetweenProcs"].minimum).to.equal(0);
        expect(props["ssl.format.blankLinesBetweenProcs"].maximum).to.equal(3);
        expect(props["ssl.format.sql.indentSpaces"].minimum).to.equal(1);
        expect(props["ssl.format.sql.indentSpaces"].maximum).to.equal(8);
        expect(props["ssl.format.indentWidth"].minimum).to.equal(1);
        expect(props["ssl.format.indentWidth"].maximum).to.equal(8);
        expect(props["ssl.format.wrapLength"].minimum).to.equal(0);
        expect(props["ssl.format.wrapLength"].maximum).to.equal(200);
        expect(props["ssl.intellisense.inlayHints.minParameterCount"].minimum).to.be.at.least(1);
        expect(props["ssl.intellisense.inlayHints.minParameterCount"].maximum).to.be.at.most(20);

        for (const key of [
            "ssl.format.indentWidth",
            "ssl.format.wrapLength",
            "ssl.format.blankLinesBetweenProcs",
            "ssl.format.maxConsecutiveBlankLines",
            "ssl.format.sql.indentSpaces",
            "ssl.diagnostics.maxProcedureCodeLines",
            "ssl.diagnostics.maxScriptCodeLines",
            "ssl.diagnostics.maxScriptProcedures",
            "ssl.diagnostics.maxScriptBytes",
            "ssl.styleGuide.limitBlockDepth",
            "ssl.intellisense.inlayHints.minParameterCount"
        ]) {
            expect(props[key].type, key).to.equal("integer");
        }
    });
});
