# Change Log

All notable changes to the "STARLIMS Scripting Language" extension will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [1.29.0] - 2026-12-24

Bundles **starlims-lsp v0.39.0** (from v0.36.0).

**Three new errors are on by default**, so a file that was clean can show an
error now:

- `sql_values_misplaced`: a values array in the wrong argument of a SQL
  function, such as `RunSQL(sSQL, {sId})`, which passes the values as the
  connection name and fails when it runs. Write `RunSQL(sSQL,, {sId})`.
- `bare_keyword_statement`: `EXITFOR;`, `EXITWHILE;`, `EXITCASE;`, `LOOP;` or
  `RETURN;` without its colon, also in a `:BEGININLINECODE` block. It compiles
  as a variable and fails when the line runs.
- `datasource_sql_colon_placeholder`: `:name` in the SQL of a data source whose
  header has a parameter of that name. The marker gets no value; write `@name`.

To lower or turn off one of them, list it in `ssl.diagnostics.rules`.

### Formatting changes
- **A `*/` left after a comment's `;` stays where it is.** `/* text; */` was
  split into `* /` on a line of its own. No other file of the corpus formats
  differently.

### Added
- **Settings by workspace folder.** In a workspace with several folders, each
  folder's `.vscode/settings.json` can now set its own `ssl.*` values:
  diagnostics, formatting, inlay hints, CodeLens, Format SQL and format on save
  follow the document's folder. Before, VS Code ignored these settings there.
  `ssl.editor.autoInsertBlockClosers`,
  `ssl.intellisense.signatureHelp.autoTrigger` and `ssl.trace.server` still hold
  for the whole window.
- **Three settings, all off by default:**
  - `ssl.diagnostics.undeclaredVariables` reports the use of a variable the
    script does not declare (`undeclared_variable`).
  - `ssl.diagnostics.sqlParams` reports a `?name?` SQL placeholder whose name no
    declared variable has (`invalid_sql_param`).
  - `ssl.diagnostics.unknownScripts` reports an `ExecFunction` or `DoProc` target
    whose category or script is not in the workspace (`unknown_script`, new).
    Turn it on where the workspace holds the whole system.
- **New quick fixes from the server**, applied by Fix All as well:
  `bare_keyword_statement` (writes the colon), `datasource_sql_colon_placeholder`
  (writes `@name`), `comment_text_after_terminator` for `/* text; */` (removes the
  `*/`), and `bare_logical_operator` for `:AND.` and `:OR.`. A fix for
  `comment_swallows_code` ends the comment at its `*/`; Fix All leaves that one
  alone, because the code behind the comment runs from then on.
- **Four new rule slugs** in `ssl.diagnostics.rules` autocomplete (166 total):
  the three errors above and `unknown_script`.

### Changed
- **Renaming a method edits its calls** (`Me:Name()`, `Base:Name()` and
  `oVar:Name()`) where the class of the receiver is settled. Calls it leaves are
  named in a message.
- **A one-part `DoProc("Name")` is followed through `:INCLUDE`** by Go to
  Definition, Find All References, hover and semantic highlighting.

### Fixed
- **`/* text; */` gets the right advice:** the `*/` has to go, not the `;`. Each
  such comment is reported, and false errors that only the `*/` caused, such as
  `parameters_first`, are gone.
- **Code actions are fast in files with many findings.** Moving the cursor in a
  file with 400 of them could take seconds.
- **Format Selection keeps a `:LABEL` that goes on to the next line whole.**

### Maintenance
- The corpus baseline (`tests/corpus-baseline.json`) is re-stamped for
  starlims-lsp v0.39.0: errors go from 352 to 357 over 10,170 files, and
  warnings and hints are unchanged.
- Integration tests run a second time on a workspace of two folders
  (`tests/multiroot/`).

## [1.28.0] - 2026-12-22

Bundles **starlims-lsp v0.36.0** and syncs the TextMate grammar from
**ssl-style-guide** (`schema-v1.12.0`).

**Formatted output changes.** Standalone string literals that are not passed to
a SQL function (and not assigned to a single-use local passed only to a SQL
function) are no longer rewritten as SQL, `:BEGININLINECODE` bodies are left
verbatim, everyday column/table names spelled like SQL words keep their casing,
and multi-line comment line breaks normalize to LF. To adopt the change,
reformat once in a commit that contains nothing else, list that commit in
`.git-blame-ignore-revs`, and only then format on save.

### Formatting changes
- **Only SQL strings taken by a SQL function are formatted as SQL** (matching
  `starlims-lsp` v0.36.0's new default `detectSQLStrings: false`). Direct SQL
  function arguments (`SQLExecute("...")`, `RunSQL("...")`, `LSearch("...")`,
  `GetSSLDataset("...")`, etc.) and queries held in a single-use local variable
  passed only to a SQL function are formatted as before; prose messages that
  happen to start with a SQL verb are left untouched.
- **Columns, tables and aliases spelled like SQL words keep their casing** under
  the default `identifierCase: preserve` (`Count`, `Year`, `Level`, `Key`,
  `Date`, `First`, ...).
- **`:BEGININLINECODE` bodies are preserved verbatim**, like `:REGION` bodies;
  formatting no longer indents their lines, appends `;`, or alters `GetInlineCode`
  payloads.
- **Preserves numeric exponents (`1e-6`), `:LABEL` internal spacing, glued
  logical operators, comments inside code blocks, and member chains broken
  across lines**, and indents flush-left pasted blocks in **Format Selection**.
- **Normalizes multi-line comment line endings to LF** and leaves a leading
  UTF-8 BOM untouched.

### Added
- **Eight new diagnostic slugs** in `ssl.diagnostics.rules` autocomplete (162
  total):
  - Errors: `missing_semicolon`, `datasource_repeated_parameters`,
    `unknown_method`, `glued_logical_operator`, `duplicate_procedure`,
    `builder_directive_left_in_sql`.
  - Warnings: `comment_runs_into_code`, `unknown_procedure` (workspace-aware
    in the editor).
- **Two new server quick fixes** (included in `source.fixAll`):
  `execfunction_missing_quotes` (now covering `ExecFunction`, `DoProc`,
  `RunDS` and `CreateUdObject`) and `scientific_notation`.
- **Full class navigation, hover, references, document highlights and member
  completion** for `:CLASS`, `:INHERIT`, `CreateUdObject(...)`, `Me:`, `Base:`
  and typed object variables, plus bracket-delimited dispatch targets
  (`DoProc([Name])`, `ExecFunction([Cat.Script.Proc])`, `RunDS([Cat.Query])`).
- **`@ssl-disable-next-line` directly above `/*@private;` or `/*@protected;`**
  now suppresses findings on the `:PROCEDURE` line below without detaching the
  visibility annotation.
- **TextMate grammar synced from `ssl-style-guide` (`schema-v1.12.0`):**
  avoids highlighting bracket indexing on string literals (`"abc"[1]`) as a
  bracket string, highlights leading-dot decimal literals (`.5`), and supports
  single- and double-quoted `:BEGININLINECODE` names.
- **`:BEGININLINECODE` block closer & folding markers:** pressing Enter after
  `:BEGININLINECODE <name>;` now inserts `:ENDINLINECODE;` (matching
  `ssl.editor.autoInsertBlockClosers`), and `language-configuration.json`
  includes `:BEGININLINECODE`/`:ENDINLINECODE` folding markers alongside the
  server's folding provider.

### Changed
- **Settings ranges aligned with server v0.36.0 validation:**
  `ssl.format.blankLinesBetweenProcs` is now `0`–`3` (was `0`–`5`),
  `ssl.format.sql.indentSpaces` is now `1`–`8` (was `0`–`12`), and
  `ssl.format.wrapLength` now allows `0` (disables line wrapping, matching
  `starlims-lsp`; was `60`–`200`).
- **Format SQL commands** now recognize `GetSSLDataset`, `XmlExportSql` and
  `GetTables` alongside the existing SQL functions, remove the unused legacy
  regex SQL formatter fallback (`legacySqlFormatter.ts`) so unknown/retired
  styles fall back cleanly to `canonicalCompact`, and preserve tab/space base
  indentation on continuation lines.
- **Large-file scalability and `:BEGININLINECODE` isolation** from
  `starlims-lsp` v0.36.0 (linear-time formatting, outline, semantic tokens,
  code actions and rename on 20k-line scripts).

### Fixed
- **Call hierarchy infinite loop & SSL call support:** `SSLCallHierarchyProvider`
  no longer hangs on unclosed or adjacent `:PROCEDURE` headers, recognizes
  `DoProc`/`ExecFunction` string targets (quoted or bracketed) and nested/method
  calls, and skips comments, strings, `:REGION`, and `:BEGININLINECODE` bodies.
- **`SSL: Format SQL` settings and formatter fidelity:** fixed double-prefixed
  config lookups (`ssl.ssl.*`) that kept `style`, `keywordCase`, `indentSpaces`,
  and `wrapLength` stuck at defaults; preserved `--` and `/* ... */` comments
  and optimizer hints, T-SQL `[Bracketed Identifiers]`, `N'...'` Unicode string
  literals, ODBC `{ ... }` escapes, and `@Param` names matching SQL keywords;
  honored `ssl.format.sql.identifierCase` (`preserve` by default) and tab/space
  indentation; stopped breaking before `LEFT(...)`/`RIGHT(...)` functions and
  collapsing binary `-`/`+` spacing.
- **Multi-line SSL comment toggling:** `SSL: Toggle Comment` no longer deletes
  text on the first or last line of hand-written multi-line `/* ... ;` comments,
  and merges overlapping multi-cursor selections into non-overlapping edits.
- **Quick fixes & code actions:**
  - `nested_iif` no longer corrupts lines with trailing expressions after
    `IIF(...)` and handles bracket strings containing apostrophes.
  - `invalid_limstypeex_comparison` no longer falsely suggests `"NIL"` for
    empty, unrelated, or short ambiguous literals (`""`, `"FOO"`, `"NUM"`,
    `"STR"`, `"BOOL"`).
  - `exitcase_after_return` cleanly handles `:EXITCASE;` on the last line of a
    file without a trailing newline.
  - `scanStatements` skips opaque `:BEGININLINECODE` bodies (D23) and recognizes
    `}` before `[` subscripts so quick fixes below inline code with unmatched
    quotes continue working.
  - No duplicate file-suppression quick fix on lines where `starlims-lsp`
    v0.36.0 already falls back to file-level suppression (multi-line strings,
    comments, `:REGION`, `{|...| ...}` code blocks, `:BEGININLINECODE`/
    `:ENDINLINECODE`, and inline visibility annotations).
  - No broken "Show docs" links: user procedures/variables/invalid keywords are
    skipped, while `bare_logical_operator`, `me_outside_class`,
    `constructor_outside_class`, `base_*`, and built-in classes route to valid
    canonical SSL reference URLs.
- **CodeLens & block closer accuracy:** `SSLCodeLensProvider` uses SSL `/* ... ;`
  comment rules, only counts the first argument of `DoProc`/`ExecFunction`
  (including bracket targets), ignores `:REGION`/`:BEGININLINECODE`/strings,
  fixes substring procedure names (`:PROCEDURE PRO;`), refreshes immediately on
  setting changes, and disposes its event emitter cleanly. `SSLBlockCloser`
  skips `:REGION`/`:BEGININLINECODE` bodies, single-line already-closed blocks,
  and mid-line Enter splits.
- **LSP lifecycle, logging & commands:** removed redundant leaked static
  `FileSystemWatcher` (the server dynamically watches all five SSL extensions),
  coalesced concurrent server start/restart calls, always log warnings/errors to
  the **SSL Extension** output channel even when `ssl.trace.server` is `"off"`,
  keep the status bar updated on server state changes and language-mode switches,
  made `ssl.format.formatOnSave` format background files on Save All via
  `executeFormatDocumentProvider`, made `ssl.toggleInlayHints` update the active
  workspace/folder/language scope, forwarded `[ssl]` language-scoped
  `editor.tabSize` overrides to the language server, and extended
  retired-setting migration to `[ssl]` language-scoped overrides.
- **Packaging scripts:** `package-platforms.mjs` handles cross-device `EXDEV`
  moves, `fetch-lsp-release.mjs` sets executable permissions on Unix binaries,
  and `smoke-vsix.mjs` uses `fileURLToPath`.

### Maintenance
- The corpus baseline (`tests/corpus-baseline.json`) is re-stamped for
  `starlims-lsp` v0.36.0 across 10,170 files: errors `328 → 352`, warnings
  `5,098 → 5,112`, hints `1,721 → 1,719`. Formatting stays 100% idempotent and
  introduces zero errors.

## [1.27.1] - 2026-12-16

Repairs quick fixes that could damage code. 1.27.0 did not reach the
Marketplace, so an update from there brings both versions: read
**Formatting changes** under 1.27.0 first, because SQL inside strings is laid
out differently.

### Fixed
- **Four quick fixes could damage code**, and Auto Fix applied them without
  asking. They now edit whole statements instead of lines, and are not
  offered where the edit is not safe.
  - `redeclare_is_noop` removed the whole line, along with any other name it
    declared. It now removes only the repeated name, and the statement when
    nothing else is left. It is not offered on a `:PARAMETERS` list, where
    removing a name changes the call signature, in a list with comments in
    it, or in a `:BEGININLINECODE` block.
  - `udobject_array_in_clause` put its `:DECLARE` inside a SQL string that
    spans lines. It now goes above the statement that holds the string. It is
    not offered where a statement cannot go there, as before a `:CASE`, or
    when the procedure already uses the new variable's name, whose value it
    overwrote.
  - `parameters_first` split a `:PARAMETERS` list that spans lines, and could
    move a script's list into a procedure above it. It is no longer offered
    for a second list, which it only swapped with the first.
  - `default_after_parameters` had the same faults with lists that span lines
    and with a `:PARAMETERS` in another procedure.

### Maintenance
- Releases publish through the Marketplace's Trusted Publishing instead of a
  stored token, which had expired when 1.27.0 was released. `vsce` goes to
  4.1.1 for this.

## [1.27.0] - 2026-12-15

Released on GitHub only. The Marketplace got these changes with 1.27.1.

Bundles **starlims-lsp v0.35.0**, with everything released since v0.29.0.

**Formatted output changes: SQL inside strings is laid out differently.**
Only its whitespace, line breaks and the casing of names change. SSL outside
strings formats as before, except in the two cases at the end of the next
list. To adopt the change, reformat once in a commit that contains nothing
else, list that commit in `.git-blame-ignore-revs`, and only then format on
save.

### Formatting changes
- **A SQL string continued with `+` keeps its closing quote on the last line
  of its text.** This is most of the change. `"... FROM log_" + sYear` used
  to get a line break before the quote, which put it in the middle of the
  table name.
- **SQL tokens stay whole.** `$`, `#` and `@` stay with the token they were
  written against (`JOIN #tmp` no longer becomes `JOIN#tmp`), and bracketed
  names, `=>`, `->>`, `0x1F` and the like are not split.
- **Names keep the author's casing** after a `.` or `AS`, and in
  `$name(...)`: the column in `t.Key` is not cased as a keyword.
- **Queries on a temporary table** (`FROM #Work`) are formatted.
- **Text that only looks like SQL is left alone**, such as
  `"Delete from cart?"`.
- **Formatting a selection** keeps the indentation of lines that close a
  block opened above it.
- **An unclosed bracket no longer indents the rest of the file.** A `;` now
  closes the brackets its statement left open. Output changes only where
  `unclosed_delimiter` is already reported.
- **With `ssl.format.operatorSpacing` off**, `a - -b` in a code block stays
  apart. It became `a-- b`, a decrement.

### Added
- **Fix All** (`source.fixAll`): applies every repair that keeps what the
  script does. Run it from **Source Action...**, or on save with
  `"editor.codeActionsOnSave": { "source.fixAll": "explicit" }`. Fixes that
  can change behavior, such as adding `:EXITCASE;`, are never part of it.
- **Quick fixes for more rules**: `bare_logical_operator`, `endfor_invalid`,
  `c_style_comment_closer`, `spaced_skip_commas`,
  `createudobject_builtin_misuse`, `doproc_in_class`,
  `unqualified_field_read` and `unqualified_field_assignment`.
- **Quick fix for a quoted name** in `:INHERIT "Category.Parent";`
  (`inherit_qualified_name`) and `:INCLUDE "Category.Script";`
  (`include_quoted_target`): removes the quotes.
- **Expand and Shrink Selection** follow the structure of the code: an
  expression, its statement, its block, its procedure.
- **Semantic highlighting** for names: procedures, methods, parameters,
  variables, properties, classes and labels. In VS Code's default themes the
  one visible change is that a `DoProc` or `ExecFunction` target that
  resolves takes the function color inside its string. Other themes may also
  color parameters and methods. `variable.public` and `variable.unknown` (a
  name nothing in the file declares) can be styled in
  `editor.semanticTokenColorCustomizations`; the second has no color of its
  own, because a calling script may declare the name.
- **`doproc_args_not_array_literal` (error)**: a `DoProc` with a one-part
  literal name whose arguments are not written as `{...}`, such as
  `DoProc("Name", aArgs)` or `DoProc("Name",)`. It does not compile (verified
  on STARLIMS 12). It also reports `DoProc(sName,)`, which fails when it runs.
- **`iif_guard_ineffective` (warning)**: an `IIf` whose condition guards
  nothing, such as `IIf(Empty(aRows), 0, aRows[1, 1])`. `IIf` evaluates both
  values, so the read fails when the array is empty (verified on STARLIMS 12).
- **Completion after `Me:` and `Base:`** lists the members of a class written
  in the workspace, including what it inherits.

### Changed
- **Quick fixes and document highlights come from the server where it
  provides them**, so no fix is listed twice. Some titles differ. What you
  may notice:
  - `equals_vs_strict_equals` is no longer the preferred fix: a prefix match
    can be intended.
  - Highlights follow scope, so a variable of the same name in another
    procedure is no longer highlighted, and they include `?name?`
    placeholders in SQL.
  - *Suppress on this line* adds to a suppression comment already there, and
    is not offered inside a multi-line string, where it would damage the text.
- **`unexpected_token` reports more**: junk after a block keyword
  (`:ENDIF 1;`), a malformed `:PROCEDURE` header, and a malformed declaration
  list (`:DECLARE nA nB;`). None of these compile.
- **`inherit_qualified_name` reports a quoted parent**, which does not
  compile.
- **Rename** reports an error when the new name is already in use, and
  refuses labels, class names, module paths and region names, which other
  code refers to by text.

### Fixed
- ***Suppress for this file* is no longer offered in data sources.** In one
  that holds SQL, the comment made the query read as SSL and drew a run of
  false errors. Turn a rule off with `ssl.diagnostics.rules` instead.
- **Rename updates `?name?` placeholders in SQL**, which it left behind, and
  no longer rewrites `.T.`, `.F.`, `.AND.`, `.OR.` or `.NOT.`.
- **Editor features work inside a code block** (`{|x| ...}`): go to
  definition, rename, highlights, hover and inlay hints.
- **Hover and member completion use the variable in scope**, not one of the
  same name in another procedure.
- **Inlay hints name the right parameter** after a skipped argument.
- **`comment_swallows_code` no longer reports lines commented out with
  `/*/`**, and `unused_variable` counts a read inside a code block.
- **Fewer false findings**: a method that shares a built-in's name is not
  checked as the built-in, `trailing_skip_commas` leaves a `DoProc` with an
  empty argument slot to `doproc_args_not_array_literal`, and
  `visibility_annotation_usage` leaves a helper that only raises errors alone.
- **Non-ASCII text in a string** (`°`, `µ`, `é`) no longer misplaces
  signature help, hover or completion.
- **One setting with a bad value no longer discards the others.**
- **Closing a file clears its diagnostics**, and a workspace opened through a
  symbolic link is indexed.

### Maintenance
- The extension's own document highlight provider is removed, as are its
  quick fixes for the eight rules the server now fixes and its line
  suppression (#134).
- No server setting is new, so the `ssl.*` settings are unchanged apart from
  the two new slugs in `ssl.diagnostics.rules`.
- The corpus baseline is re-stamped for v0.35.0: 309 false
  `comment_swallows_code` warnings are gone, 22 `iif_guard_ineffective`
  warnings and 3 `unexpected_token` errors are new, and no file moves between
  valid and invalid. Formatting stays idempotent and adds no errors.

## [1.26.0] - 2026-11-03

Bundles **starlims-lsp v0.29.0**, which adds a file size limit. One new
diagnostic and one new setting; formatting is unchanged.

### Added
- **`script_size_ceiling` (warning)**: a file over 50 KB is past the limit
  ssl-style-guide sets. Unlike `script_size_review`, every file is measured:
  server scripts, class files and data sources (SSL or SQL), test scripts
  included. The size is the file's bytes as the server receives it, line
  endings included, so a CRLF file counts one byte more per line than the
  same file with LF. It reports once, on line 1 (starlims-lsp#358, #131).
- **`ssl.diagnostics.maxScriptBytes`** (default `51200`): the limit in bytes
  for `script_size_ceiling`; `0` disables it. Turn the rule off as a whole
  with `"script_size_ceiling": "off"` in `ssl.diagnostics.rules`, where its
  slug now completes.

### Changed
- **`script_size_review` gives the style guide's new advice**: check the
  script's responsibilities and move each one that stands alone into its
  own script, in place of putting regions first. Thresholds and severity
  are unchanged.
- **Hover** carries the SSL reference's new caveats: `++` and `--` evaluate
  left to right; string `-` trims only trailing spaces, not a trailing tab;
  `.NOT.` binds before a comparison, so write `.NOT. (s = "AB")`; and
  `.AND.` groups before `.OR.`.

### Maintenance
- The server advertises two custom requests, `ssl/syntaxTree` and
  `ssl/callGraph`, under `capabilities.experimental.ssl`. The extension
  does not use them.
- The corpus baseline is re-stamped for v0.29.0: 30 files in the corpus are
  over the limit and gain a `script_size_ceiling` warning. Every other count
  is unchanged, formatting stays idempotent and adds no errors.

## [1.25.2] - 2026-10-15

Bundles **starlims-lsp v0.28.2**, a follow-up formatting fix. Nothing changes
in settings or diagnostics.

### Fixed
- **A stray closing `}`, `)` or `]` no longer gets a `;`.** In a C-style
  block saved as a server script, the `;` made the next line a statement of
  its own, so formatting added an error. The line after a stray closer is
  now left as written when it does not parse (starlims-lsp#355, #129).
- **Range formatting a keyword line after code that does not parse**
  (`:ENDPROC`, `:ELSE` and so on) now gives the same result as a full format.

### Maintenance
- The corpus baseline is re-stamped for v0.28.2. Diagnostic counts are
  unchanged, and no corpus file gains errors from formatting any more, so
  the baseline drops its `filesGainingErrors` entry.

## [1.25.1] - 2026-10-14

Bundles **starlims-lsp v0.28.1**, a formatting fix. Nothing changes in
settings or diagnostics.

### Fixed
- **Formatting no longer adds errors to lines that do not parse**, such as
  raw SQL written outside a string. Semicolon enforcement put a `;` on every
  such line, so each became a statement of its own and one parse error
  became one per line. Those lines are now left as written, and a missing
  `;` after a statement that parses is still added (starlims-lsp#351, #127).
  One case remains: a `;` added after a stray `}` (starlims-lsp#355).

### Maintenance
- The corpus baseline is re-stamped for v0.28.1. Diagnostic counts are
  unchanged, and the known count of files that formatting gives more errors
  falls from 2 to 1.

## [1.25.0] - 2026-10-14

The extension becomes a thin client for the bundled starlims-lsp server
(still v0.28.0). Native fallback mode is removed, syntax highlighting now
comes from ssl-style-guide's canonical grammar, and several quick fixes that
had stopped working are fixed.

**Before upgrading:** 17 settings that only affected fallback mode are
removed, among them `ssl.languageServer.enabled`, `ssl.strictStyleGuideMode`,
`ssl.security.*`, `ssl.intellisense.customFunctions` and
`ssl.documentNamespaces` (see Removed). VS Code shows any you had set as
unknown, and they can be deleted. A stored `ssl.format.sql.style: "compact"`
is migrated to `canonicalCompact` automatically.

### Changed
- **The corpus harness (`npm run test:corpus`) defaults to the canonical
  corpus**, `starlims-corpus/script-codebase` checked out beside this
  repository, instead of the older `misc-test-files` snapshot. The baseline
  records which corpus produced it, and a run against a different one is
  reported as not comparable. The baseline also records `filesGainingErrors`,
  a count of files that formatting is known to give more errors. It is 2 with
  starlims-lsp v0.28.0 (mahoskye/starlims-lsp#351), and the check fails only
  if that number changes (#110).
- **Test fixtures are synthetic.** A handful of unit-test fixtures carried
  text from real deployments. They are rewritten with made-up names, and
  `docs/CORPUS_TESTING.md` states the rule (#110).
- **Syntax highlighting now comes from ssl-style-guide's canonical TextMate
  grammar.** `syntaxes/ssl.tmLanguage.json` is a synced copy of it
  (`npm run sync:grammar`). It records the upstream commit, and CI fails if
  the copy is edited by hand. Highlighting improves throughout:
  - `.T.` and `.F.` are highlighted after whitespace (`x := .T.;`).
  - An array index such as `aRows[i, 1]` is no longer colored as a bracket
    string.
  - Procedure, class, constructor and label names, `:INCLUDE` and
    `:INHERIT` targets, and code-block parameters are named.
  - `{|| ...}`, which does not compile, is marked invalid.
  - Colon keywords are matched case-sensitively, as the STARLIMS 12 lexer
    reads them, so `:try` is not highlighted as a keyword.

  SQL placeholders (`?nId?`) and ODBC escapes (`{fn ...}`) inside strings
  are still highlighted. They moved upstream first
  (mahoskye/ssl-style-guide#133). Themes see the same top-level scopes, but
  quote and comment delimiters no longer carry a separate punctuation scope.
  New grammar tests check that every keyword, built-in function, class and
  operator in the SSL reference is highlighted (#113, #108).

### Removed
- **Native fallback mode.** The bundled starlims-lsp server now provides
  every language feature, with no second implementation behind it:
  completion, hover, definition, references, symbols, folding, signature
  help, rename, inlay hints, formatting and diagnostics. Fallback mode
  duplicated the server in about 5,800 lines of TypeScript. Its hover and
  completion data had drifted from the SSL reference (#102), it scanned the
  workspace at startup even while the server ran, and CI never tested it.
  The server ships for every platform the extension is packaged for, so
  fallback mode only ran when something was already broken (#106).
  - If the server fails to start, an error says why and offers **Show
    Output** and **Retry**. The status bar shows `SSL · server stopped`, and
    **SSL: Restart Language Server** starts a stopped server.
  - These fallback-only settings are removed: `ssl.languageServer.enabled`,
    `ssl.strictStyleGuideMode`, `ssl.maxNumberOfProblems`,
    `ssl.security.preventSqlInjection`,
    `ssl.security.requireParameterizedQueries`,
    `ssl.naming.hungarianNotation.severity`,
    `ssl.styleGuide.maxParamsPerProcedure`, `ssl.intellisense.enabled`,
    `ssl.intellisense.completion.*`, `ssl.intellisense.customFunctions`,
    `ssl.intellisense.customClasses`,
    `ssl.intellisense.signatureHelp.enabled` and
    `ssl.intellisense.inlayHints.parameterNames`. The server's own settings
    and `ssl.diagnostics.rules` cover what they did.
  - `ssl.documentNamespaces` and **SSL: Configure Document Namespaces** are
    removed. Only the fallback providers read the mapping. The server
    resolves `DoProc` and `ExecFunction` targets from its own workspace
    index.
  - The status bar shows the version the server reports instead of an
    inventory count.
  - Code actions, CodeLens, document highlights, call hierarchy, the block
    closer, comment toggling and the Format SQL commands stay. The server
    does not provide them.
- **The retired `compact` SQL style** is no longer offered by
  `ssl.format.sql.style` or the **Format SQL (Pick Style)** command. It has
  been an alias for `canonicalCompact` since the 2026-08-28 SQL style
  review. A stored `compact` is rewritten to `canonicalCompact` on startup,
  in user, workspace and folder settings, with a one-time notice, so
  formatted output does not change. This is step 1 of starlims-lsp's
  removal plan: the next starlims-lsp minor release drops the alias, after
  which an unrecognized style formats as `standard` (#115).

### Fixed
- **The Suppress quick fixes no longer add an error.** They inserted
  `/* @ssl-disable-next-line <rule>; */`, but an SSL comment ends at its
  first `;`, so the trailing `*/` was code. Since starlims-lsp v0.27.0 the
  server reports that as a `comment_text_after_terminator` error. The
  actions now insert `/* @ssl-disable-next-line <rule>;`, and the README
  shows the correct form.
- **The Convert to DoProc quick fix works again.** It was keyed on a code
  only the old fallback diagnostics emitted, so with the language server it
  never appeared. It now fixes the server's `direct_procedure_call` when the
  called procedure is declared in the same file (the error tier). It is not
  offered for an unknown name, which may be a built-in (#109).
- **Settings reach the server once, with the right names.** The client
  also synchronized the raw `ssl` settings section, whose key names
  (`wrapLength`, `naming.*` and so on) are the extension's, not the
  server's, alongside the mapped tree it sends itself. Only the mapped tree
  is sent now, through one listener that no longer multiplies when the
  server restarts. Changing `editor.tabSize`, which sets the indent size in
  tab mode, now reaches the server too (#107).
- **`ssl.diagnostics.rules` is applied once, by the server.** The client
  re-applied it to every diagnostic batch, though the server has done so
  since starlims-lsp v0.5.0, and its copy did not know `hint`. `hint` is
  now offered (#107).
- **`ssl.trace.server` traces the language server.** It only set the
  extension's own log level. It now also traces LSP messages in the **SSL
  Language Server** output channel (#107).
- **Pressing Enter after `:CLASS Name;` no longer inserts `:ENDCLASS;`.**
  SSL has no `:ENDCLASS` keyword: a class runs to the end of its file, and
  the bundled server reports `:ENDCLASS` as an `endclass_invalid` error. The
  other block closers (`:ENDIF`, `:ENDWHILE`, `:NEXT`, `:ENDCASE`,
  `:ENDTRY`, `:ENDPROC`, `:ENDREGION`) were checked against the SSL
  reference and are unchanged. `:CLASS` also no longer opens a folding
  marker that nothing closes (#105).

### Documentation
- **Documentation describes the extension as it is** (#109):
  - The README is rewritten. It documents every setting and command, states
    the language target (written for STARLIMS 11, verified on STARLIMS 12),
    and says which features come from the server.
  - `AGENTS.md` covers the design decisions, build and test commands, data
    rules for this public repository, the sibling repositories, and the
    release process.
  - `docs/ARCHITECTURE.md` is a short current-state description. The
    original language-server design, the 2025 roadmap, the CI setup note and
    the old language notes move to `docs/archive/`.
  - `server/DOCUMENTATION.md`, which ships in the package, now describes the
    bundled server and links to its documentation.
  - The CHANGELOG has release links for every tagged version.

### Maintenance
- **Dependencies:**
  - TypeScript 5.1 → 6.0. TypeScript 7 waits on typescript-eslint, which
    supports versions below 6.1.
  - ESLint 8 → 10, with a flat config (`eslint.config.mjs`) and
    typescript-eslint 8.
  - mocha 10 → 12 and chai 4 → 6.
  - `vscode-languageclient` 9 → 10.
- **CI:**
  - It runs on `master` only; there is no `develop` branch.
  - CodeQL moves to `codeql-action` v4.
  - knip checks for unused files, exports and dependencies.
- **Dead code:**
  - `src/constants/language.ts` is trimmed to the SQL function list the
    Format SQL command uses.
  - Unused exports, test helpers and `media/icon.svg` are removed.
  - `.vscodeignore` no longer lists formatter-era folders, and it now keeps
    the SVG icon sources out of the package (#111).

## [1.24.0] - 2026-10-14

Bundles **starlims-lsp v0.28.0**, up from v0.23.0. This picks up five
server releases at once: v0.24.0 (the strict profile), v0.25.0 (the drift
audit), v0.26.0 (the formatter release), v0.27.0 (the verified-behavior
release) and v0.28.0 (the atoms-of-confusion release). Each is described in
starlims-lsp's CHANGELOG.

### Formatting changes: read before upgrading

Formatted output changes for most files. On a 6,228-file production
corpus, formatting with this release rewrites 5,350 files. Formatting stays
idempotent and adds no errors. The largest changes:
- brackets and declaration lists align their contents;
- one blank line separates the logical sections of a body (after the
  declarations, around control blocks, before a section comment and before
  a procedure's final `:RETURN`);
- embedded SQL packs within the line limit, and MERGE `UPDATE SET` lays out
  like a plain `UPDATE`;
- unary operators attach to their operands (`! Empty(x)` → `!Empty(x)`);
- formatting a selection gives exactly what a full format does.

To adopt it:
1. Reformat each codebase in one commit that contains nothing else.
2. Add that commit's hash to `.git-blame-ignore-revs`, so `git blame`
   skips it.
3. Only then turn on `ssl.format.formatOnSave`.

### Added
- **28 diagnostic codes** are in the `ssl.diagnostics.rules` enum, so each
  can be remapped or turned off:
  - v0.24.0: `comment_swallows_code`
  - v0.25.0: `builder_directive_outside_datasource`,
    `datasource_default_required`, `datasource_sql_question_placeholder`,
    `empty_parameters`, `endclass_invalid`, `equals_empty_string`,
    `exitcase_last_in_branch`, `include_quoted_target`, `inherit_position`,
    `inherit_qualified_name`, `inline_default_outside_datasource`,
    `internal_error`, `invalid_native_member`,
    `invariant_date_columns_quoted`, `nullasblank_value`,
    `stray_block_keyword`, `unqualified_field_read`
  - v0.27.0: `array_index_whole_number`, `branch_literal_target`,
    `non_logical_condition`, `parenthesize_negated_comparison`,
    `procedure_length_review`, `script_size_review`
  - v0.28.0: `increment_as_statement`, `one_assignment_per_statement`,
    `parenthesize_mixed_logical`, `prefer_explicit_trim_concat`
- **Size review settings** for the two info-tier review rules:
  - `ssl.diagnostics.maxProcedureCodeLines` (default `80`):
    `procedure_length_review`.
  - `ssl.diagnostics.maxScriptCodeLines` (default `400`) and
    `ssl.diagnostics.maxScriptProcedures` (default `12`):
    `script_size_review`.

  Blank and comment-only lines do not count, and `0` disables each. Both
  rules are prompts to review, not limits, so they show only with
  `ssl.diagnostics.infoDiagnostics` on or an explicit
  `ssl.diagnostics.rules` entry.

### Changed
- **Some files that were clean now show errors.** Each of these reports
  code that does not compile or fails at run time:
  - New error codes: `branch_literal_target` (a computed `Branch()` target
    never jumps), `non_logical_condition`, `array_index_whole_number`,
    most of the v0.25.0 codes above, and `parenthesize_negated_comparison`
    when the negated operand is a literal.
  - Raised to error: `datasource_sql_semicolon`, `code_block_structure`,
    `unknown_token`, `scientific_notation`, `named_sql_param_unsupported`
    and `comment_text_after_terminator`.
  - Lowered: `global_assignment` is a warning.

  On the production corpus, errors go from 125 to 236 and warnings from
  7,482 to 3,431, most of the drop being `mixed_type_operator` and
  `zero_based_array_index` false positives that the server no longer
  reports.
- **`ssl.format.maxConsecutiveBlankLines` defaults to `2`** (was `0`,
  disabled), matching the server. Runs of three or more blank lines
  collapse to two. Set it to `0` to keep the old behavior.
- **Blank lines between sections** are always on. The server's
  `blankLinesBetweenSections` option is not exposed as a setting: the
  server adds new formatter options only for compatibility or
  accessibility, not as style preferences, and applies its default (on)
  when the extension doesn't send one.

### Maintenance
- `scripts/fetch-lsp-release.mjs` records the bundled tag in
  `server/LSP_VERSION` and stamps the version in `server/DOCUMENTATION.md`,
  which had still said v0.14.0.
- `scripts/generate-diagnostic-slugs.mjs` reads the diagnostic codes at
  the bundled tag rather than at whatever `../starlims-lsp` has checked out,
  so the slug list always matches the shipped binaries.
- `tests/corpus-baseline.json` is re-stamped for v0.28.0.

## [1.23.0] - 2026-09-20

Bundles **starlims-lsp v0.23.0**, a small correction release.

### Fixed
- **An explicit `+` sign in a scientific-notation exponent is valid SSL,
  and the bundled server now reads it.** `9.0E+1` and `1.5e+3` lex as one
  number; previously the server stopped at `9.0` and reported nothing on
  the rest. `scientific_notation`'s suggestion for the missing-decimal
  form keeps the sign you wrote (`9E+1` → `9.0E+1`), and a well-formed
  number glued to a stray `E` (`2.0E+nVar`) is now reported by
  `unexpected_token` instead of passing silently. The style guide's
  matching correction shipped as schema 1.7.2.
- `x := +5;` is pinned as an `unexpected_token` finding: SSL has no
  unary plus.

No new slugs, no new settings.

## [1.22.0] - 2026-09-20

Bundles **starlims-lsp v0.22.0**, which closes the silence behind
starlims-lsp issue #240: four kinds of broken statement, and any
unterminated string, used to validate clean.

### Added
- **`unexpected_token`** (error, always on) — the first token in a
  statement that the SSL grammar cannot accept, anchored on that token
  with a message naming it and what was expected
  (`Unexpected identifier 'is' - expected an operator or ';'`). It catches
  `:FOR EACH x IN y;` (and says SSL has no such form), a line of prose,
  `foo bar baz;`, and a statement missing its `;` before the next line.
  It never consults declarations: an undeclared name inside a well-formed
  expression remains the opt-in undeclared-variable check's business.
- **`unterminated_string`** (error, always on) — a string literal that
  reaches end of file without its closing `"`, `'`, or `]`, reported on
  the opening delimiter. SSL strings span lines, so an unclosed one
  swallows the rest of the file; until now nothing said so.
- Both slugs are in the `ssl.diagnostics.rules` enum, so either can be
  remapped or turned off like any other rule. No new settings: both are
  default-on errors with no switch.

### Fixed
- **A call chain continued on the next line is no longer mangled.**
  `txt:ToString()` followed by `:Replace(...)` on its own line lexed
  `:Replace` as a keyword: the editor warned "unknown keyword" on every
  such line, and formatting recased it to `:REPLACE` and inserted a `;`
  after the receiver line, splitting one statement into three. The colon
  after a receiver is now member access even across a line break, and
  the formatter indents the continuation one level and leaves it alone.

## [1.21.0] - 2026-08-29

Bundles **starlims-lsp v0.21.0**, which splits the two Hungarian checks
onto separate switches.

### Added
- **New setting `ssl.naming.hungarianNotation.checkTypes`** (default
  `true`) — gates `hungarian_type_mismatch`, the check that warns when a
  variable's prefix promises one type while its assigned expression
  produces another (`nCode := SubStr(sText, 1, 4)`). It is independent of
  `ssl.naming.hungarianNotation.enabled`, and defaults on so the check
  keeps working for anyone who had it via that setting before v0.21.0.

### Changed
- **`ssl.naming.hungarianNotation.enabled` no longer controls
  `hungarian_type_mismatch`**; use the new `checkTypes` setting. The two
  are different findings: `enabled` audits every declared name against the
  convention and reports the ones without a prefix — on a codebase that
  does not use the convention, that is most of the file — while
  `checkTypes` reports a name contradicting its own prefix and only ever
  inspects names that already carry one. Users who want the correctness
  check without the convention audit can now set `enabled` to `false` and
  leave `checkTypes` on.

## [1.20.0] - 2026-08-29

Bundles **starlims-lsp v0.19.0** — the expression-AST release, which closes
the LSP's issue #184. The server gained an expression tree in v0.18.0 with
no consumers; v0.19.0 is what it was for, and most of what this bump
delivers is server-side behavior that needs no configuration.

### Added
- **New diagnostic rule slug `hungarian_type_mismatch`** in
  `ssl.diagnostics.rules` autocomplete (and `src/constants/diagnosticSlugs.ts`).
  The rule cross-checks the type a variable's Hungarian prefix promises
  against the type its assigned expression actually produces —
  `nCode := SubStr(sText, 1, 4)` stores a string in a number-named
  variable, `:DEFAULT bFlag, ""` gives a boolean a string default. It is
  opt-in under the **existing** `ssl.diagnostics.hungarianNotation`
  setting (default off), so this bump adds **no new settings**; per-rule
  severity or silencing goes through `ssl.diagnostics.rules` as usual.

- **`npm run test:corpus`** — opt-in harness that runs the bundled LSP over a
  local corpus of real SSL and checks that formatting never fails, is
  idempotent, and never introduces diagnostics, then diffs corpus-wide
  diagnostic counts per rule slug against `tests/corpus-baseline.json`.
  Intended for reviewing an LSP bundle bump. See
  [docs/CORPUS_TESTING.md](docs/CORPUS_TESTING.md).

### Changed
- `builtin_excess_arguments` and `format_arg_not_array` now run on the
  server's expression tree instead of token scanning. `format_arg_not_array`
  gains multi-token arguments it previously could not judge
  (`sFmt:Format(tpl, sA + sB)`), and both are output-identical on the
  6,228-file production corpus.

### Fixed
- **Rename no longer rewrites unrelated symbols that share a name.**
  Renaming a variable `sName` also edited the property in `oRec:sName` and
  a `:PROCEDURE sName;` header, silently corrupting code the user never
  meant to touch. Occurrences are now classified by role from the
  expression tree, so only the symbol under the cursor is renamed. The
  same classification fixes **go-to-definition** on a member name (it
  jumped to a like-named local) and **hover** (it reported that local's
  declaration).

- **A bare `:DECLARE` no longer hides every name it declares.** A
  declaration whose keyword stands alone on its line, with names on the
  following lines, registered none of its names — so they were invisible
  to `undeclared_variable` (each name flagged itself at its own
  declaration), to **document symbols**, to **rename**, and to the
  workspace index. Declarations are now read as statements.

- **`builtin_excess_arguments` no longer crashes** on a surplus argument
  run ending in skipped slots (`Left(sText, nA, nB,,)`), which previously
  replaced the file's entire diagnostic output with a single internal
  error.

- **The fallback integration suite was silently running zero tests.**
  `tests/integration-fallback/**/*` was missing from the tsconfig `include`, so
  it never compiled and `npm run test:integration-fallback` reported success
  against an empty suite. It now compiles and runs (4 tests).

### Removed
- **The native TypeScript document formatter.** Formatting is now provided
  solely by the bundled `starlims-lsp`. The fallback formatter that ran when
  the language server was disabled or failed to launch has been deleted along
  with its tests and fixtures (`src/sslFormattingProvider.ts` and the
  document-formatting half of `src/formatting/`). Running it over a 6,228-file
  production corpus showed it was non-idempotent on 18% of files — formatting
  twice produced different output — and appended stray semicolons to SQL in
  `.ds` documents. Every other native fallback provider is read-only; a
  formatter rewrites the user's file, so a second implementation that drifts
  from the server's is worse than none. With no formatter registered, VS Code
  now reports that plainly instead of damaging the document.
  - The **Format SQL** command is unaffected — it has always used its own
    formatter and is not gated on the language server.
  - Also removed the vacuous `test:format-fix` and `test:comments-preserved`
    scripts (both asserted against no-op or missing functions) and the debug
    and fixture-regeneration scripts for the deleted formatter.

## [1.19.0] - 2026-08-28

### Added
- **New setting `ssl.diagnostics.infoDiagnostics`** (default `false`) —
  enables the LSP's new opt-in info severity tier: 18 advisory rules
  (style observations and idiom notes, e.g. `sql_comma_join`,
  `c_style_comment_closer`, `negative_logic`) aimed at assistant/LLM
  consumers and teams that want the full picture. Off by default so the
  everyday surface stays errors/warnings/hints; a rule listed explicitly
  in `ssl.diagnostics.rules` always shows regardless of the gate (the
  per-rule promotion path).
- **New setting `ssl.format.sql.identifierCase`**
  (`preserve` | `lower` | `upper`, default `preserve`) — casing applied
  to table/column/alias identifiers in reflowed SQL. `preserve` is the
  new default because force-folding breaks queries on SQL Server
  case-sensitive collations; the old always-lowercase behavior is now
  the `lower` opt-in. Double-quoted identifiers and ODBC `{…}` escape
  interiors are always preserved.
- **Three new quick fixes** for LSP v0.18.0 rule codes:
  `trailing_skip_commas` (remove the redundant comma run),
  `exitcase_after_return` (remove the unreachable `:EXITCASE`), and
  `invalid_limstypeex_comparison` (replace the impossible literal with the
  nearest valid `LimsTypeEx` result string, e.g. `"NUMBER"` → `"NUMERIC"`).

### Changed
- **Bundled `starlims-lsp` v0.18.0** — the production-corpus release,
  validated against a 6,228-script production corpus:
  - **Twelve new diagnostics** from the runtime-verification batch,
    including `step_zero_literal` (`:STEP 0` never terminates),
    `invalid_limstypeex_comparison` (comparison against an impossible
    `LimsTypeEx` result string, e.g. `"NUMBER"` for `"NUMERIC"`),
    `builtin_excess_arguments` (silently dropped surplus arguments),
    `format_arg_not_array`, `runsql_non_dml` (discarded SELECT result),
    `mixed_error_handling_families` (`:ERROR`/`:RESUME` mixed with
    `:TRY`/`:CATCH`), `exitcase_after_return`, `trailing_skip_commas`,
    and info-tier notes.
  - **Seven info-tier SQL advisories** (`sql_comma_join`,
    `sql_legacy_outer_join`, `sql_inconsistent_alias`,
    `sql_literal_splice`, `sql_dialect_mix`, `sql_select_star`,
    `sql_suspect_placeholder`), all gated by
    `ssl.diagnostics.infoDiagnostics`.
  - **Four advisory rules reclassified to the info tier**
    (`max_block_depth`, `limit_public_vars`, `max_params_warning`,
    `negative_logic`) — they no longer show by default; re-enable via
    the info tier or promote per rule in `ssl.diagnostics.rules`.
  - **Formatter hardening from an adversarial review:** idempotent over
    the full corpus (1,008 unstable files → 0), multiple end-of-line
    comments on one line all survive, ODBC `{fn …}` escapes and `?…?`
    placeholders are atomic and byte-preserved,
    concatenation-continued SQL literals are byte-preserved, trailing
    whitespace inside multi-line strings is untouched, no forced
    semicolon after a bare `:PARAMETERS`/`:DECLARE` keyword, and SQL
    `--` comments in reflowed strings always end their line. Zero
    formatting-introduced diagnostics across the corpus.
  - **SQL style decisions:** the `compact` SQL style is retired in the
    LSP formatter (accepted as a deprecated alias for
    `canonicalCompact`), and the `standard` style now respects
    `ssl.format.wrapLength` with fixed continuation indent.
  - **`nil_method_call` understands qualification** — eliminated the
    corpus's largest false-positive class (1,391 hits).

## [1.18.0] - 2026-08-12

### Changed
- **Bundled `starlims-lsp` v0.17.0** — a real-world-corpus false-positive
  batch (eight false-positive classes fixed, issues #164–#171):
  - **`:REGION` bodies are now opaque.** Everything between
    `:REGION <name>;` and `:ENDREGION` is treated as stored raw text —
    no diagnostics fire inside, and the formatter passes region bodies
    through verbatim. Scripts wrapping HTML/JS/XML/SQL templates in
    regions now validate clean. An unclosed region still reports
    `unclosed_block`.
  - **`direct_procedure_call` severity is tiered.** Calling a
    `:PROCEDURE` declared in the same file remains an error; an unknown
    bare callable (possibly an unpublished vendor built-in) now warns
    instead.
  - **`me_outside_class` warns in include-library files.** A classless
    file made solely of `:PROCEDURE` blocks — the shape of an `:INCLUDE`
    library — warns instead of erroring, since `Me` is valid there at
    runtime.
  - **`zero_based_array_index` tracks .NET derivation.** Indexing `[0]`
    on a variable last assigned from a colon member call or
    `LimsNetConnect`/`LimsNetCast` result downgrades to the .NET
    warning.
  - **`bare_logical_operator` is position-aware.** Identifiers named
    `And`/`Or`/`Not` (e.g. WSDL-generated proxy members) no longer flag
    in declarations, assignment targets, or member access.
  - **Inline comments no longer break `:PARAMETERS` placement checks.**
    Multi-line parameter lists with interleaved comments no longer
    trigger `default_after_parameters` / `parameters_first`.
  - **`parameters_first` no longer contradicts `include_early`.**
    `:INCLUDE` is placement-transparent, and `:BEGININLINECODE` blocks
    are judged as their own scope.
  - **`global_assignment` respects in-file declarations.** Declared
    locals that case-insensitively collide with status keywords, and
    scripts assigning a `:PUBLIC` global they just declared, no longer
    flag.

## [1.17.0] - 2026-08-08

### Changed
- **Bundled `starlims-lsp` v0.16.0** — a SQL data-source hardening batch:
  - **`.ds` files classify as SQL by default.** The SQL-vs-SSL detector
    was inverted: a data-source file is now treated as SQL unless its
    body carries a strong, SQL-exclusive SSL marker (a non-directive
    colon keyword, a `:=` assignment, or a leading unterminated `/*`
    comment). This stops SSL diagnostics such as `bare_logical_operator`
    from leaking onto legitimate SQL (e.g. a `SELECT` list with implicit
    `col alias` aliases, or SQL `and`). Genuine SSL data sources keep the
    full diagnostic set.
  - **Zero-based indexing on .NET objects is now a warning, not an
    error.** The pattern is valid against .NET collections, so it no
    longer blocks.
  - **`undeclared_variable` / `dot_property_access` false positives on
    declaration names.** The qualified base name in `:INHERIT
    Category.ScriptName;` and the class name in `:CLASS Name;` are
    declarations, not variable uses, and no longer flag; the dots in an
    `:INHERIT` base name are path separators, not property access.

### Added
- **Two new data-source diagnostics** (surface in the
  `ssl.diagnostics.rules` setting):
  - `datasource_undeclared_placeholder` — a `@name` placeholder in a
    SQL-mode data-source body with no matching `:PARAMETERS` declaration
    warns; it is not substituted and fails when the query executes.
    `@@` system functions, declared placeholders, `@name` inside string
    literals and SQL comments, and `DECLARE`-scripted bodies stay silent.
  - `datasource_sql_semicolon` — a bare `;` outside comments and string
    literals in a SQL-mode data-source body warns; the body runs as a
    single SQL command and `;` separators may fail on some database
    platforms.

### Removed
- **`datasource_default_required` rule.** The data-source builder accepts
  `:PARAMETERS` without inline `:=` defaults, so no default-related
  diagnostic fires on a defaultless data-source parameter.

## [1.16.0] - 2026-08-07

### Changed
- **Bundled `starlims-lsp` v0.15.0**:
  - **Three new diagnostics.** `declare_initializer` flags `:DECLARE x
    := 1;` (SSL accepts only a comma-separated identifier list);
    `raiseerror_in_catch` warns when `RaiseError(` runs inside a
    `:CATCH` block; `execfunction_class_target` errors when an
    `ExecFunction` dispatch string resolves to class files only (the
    LSP's first cross-file diagnostic). All three appear in the
    `ssl.diagnostics.rules` setting.
  - **`prefer_exitcase` accepts `:RETURN` terminators.** A `:CASE`/
    `:OTHERWISE` clause ending in `:RETURN` no longer demands an
    unreachable `:EXITCASE`.
  - **SQL formatter fixes.** `KEEP (DENSE_RANK ...)` compounds stay
    glued to their aggregate with a correctly anchored `OVER (...)`;
    SQL-string assignments split across lines now converge to the
    canonical layout.
  - **Element data refresh.** Hover and completion pick up the
    error-handling and logging doctrine sweeps (caveats coverage
    363→400 elements, best practices 409→458).

### Fixed
- **"Show docs" quick fix pointed at the wrong category for
  `execfunction_class_target`.** The slug's `class` fragment steered
  the link to `reference/classes/ExecFunction.md`, which doesn't
  exist; it now resolves to the functions category.

### Added
- **"Show docs" quick fix for `raiseerror_in_catch`.** The diagnostic
  now offers a link to the `RaiseError` reference page.

## [1.15.1] - 2026-07-25

### Changed
- **Bundled `starlims-lsp` v0.14.1**:
  - **Element data refresh.** The vendored element reference and
    metadata pick up the latest reference-content fixes: nine expanded
    summaries and five newly parseable return descriptions now show in
    hover and member completion.

### Added
- **Third-party notices.** The extension now ships the LSP's
  `THIRD-PARTY-NOTICES.md` alongside the bundled server binaries,
  covering the licenses of the Go modules statically linked into them.
- **`ssl.security.requireParameterizedQueries` declared.** The setting
  was already honored by the native diagnostics provider but missing
  from the Settings UI.

### Fixed
- **Windows on ARM.** The client asked for a `windows-arm64` server
  binary that is never shipped; it now uses the amd64 binary, which
  Windows on ARM runs through x64 emulation.
- **`ssl.format.trimTrailingWhitespace` and
  `ssl.format.builtinFunctionCase` now reach the language server.**
  Both were visible in Settings but silently ignored; they are now
  forwarded to the LSP formatter (defaults unchanged).
- **Stale build artifacts no longer ship.** The bundler cleans `dist/`
  before building, so a leftover dev-build sourcemap can no longer be
  packaged into the vsix.
- **README corrections.** Fixed the documented defaults for
  `ssl.format.sql.style` (`canonicalCompact`), Hungarian prefixes
  (`fn`, `v` included), and inlay hints (enabled by default); removed a
  reference to a nonexistent `sql-formats.md`; refreshed the diagnostic
  slug count.
- **`ssl.intellisense.signatureHelp.enabled` now works.** The native
  signature-help provider previously ignored it.
- **`ssl.format.maxConsecutiveBlankLines` now reaches the language
  server.** Default changed from 2 to 0 (0 = no cap), matching the LSP
  formatter's existing behavior, so default formatting output is
  unchanged; set 1–5 to opt into collapsing blank-line runs.

### Removed
- **`ssl.format.sql.concatOperator`.** The setting was declared but no
  formatter (native or LSP) ever implemented it. It remains on the
  roadmap and will return with an implementation.

### Infrastructure
- **Platform-specific packages.** The Marketplace now receives one vsix
  per platform (win32 x64/arm64, linux x64/arm64, darwin x64/arm64),
  each bundling only its own server binary (~5 MB instead of ~23 MB),
  plus a universal fallback for other targets.
- **Verified LSP binary fetches.** `scripts/fetch-lsp-release.mjs`
  downloads server binaries and verifies each file's SHA-256 against
  the digest GitHub records for the release asset.
- **The published artifact is the tested artifact.** CI and the publish
  workflow both package all targets and smoke-test the result in a
  clean VS Code profile; publish uploads those exact files via
  `vsce publish --packagePath`.
- **Workflow hygiene.** All GitHub Actions pinned to commit SHAs,
  read-only token permissions everywhere, CodeQL now also scans
  `develop`, and the local `npm run publish` bypass was removed.

## [1.15.0] - 2026-07-25

### Changed
- **Bundled `starlims-lsp` v0.14.0** (includes v0.13.0):
  - **Cross-file references and rename.** Find-references on a procedure
    returns its dotted `DoProc`/`ExecFunction` call sites across the
    whole workspace; renaming a procedure produces a workspace-wide edit
    covering the declaration, identifier uses, and the procedure segment
    of every dispatch string that unambiguously resolves to it.
    Prepare-rename now works on the last segment of a dotted dispatch
    string. Conservative by design: ambiguous call sites are skipped and
    class-file procedures refuse cross-file rename (their
    `obj:Method()` callers are invisible to the LSP).
  - **Returns-object member surface.** Hover and completion for the 12
    returns-category objects (`HttpClient`, `HttpResponse`,
    `SoapClient`, …); in endpoint scripts, `Request:` / `Response:`
    complete from their real member sets. Variables assigned from
    producer chains (`oClient := WebServices{}:CreateHttpClient()`,
    follow-on hops, class-returning builtins) get typed member
    completion and hover.
  - **77 repaired method-name completions.** 42 class methods previously
    completed with empty labels and 35 inserted their full signature
    text (e.g. `IsRunning(vBatchId)`) — all now insert the bare name.
  - **OVER() window-spec layout.** Long window specs format per
    sql-canonical-compact-reference §3.1 — `OVER (` spaced, clauses
    indented from the window function's column, `) AS alias` aligned
    beneath it; short specs stay inline.
  - **Formatter hardening (v0.13.0).** All findings from the adversarial
    conformance review closed: corruption-class fixes (bracket-string
    reflow, English prose misdetected as SQL, glued dot-operator number
    consumption, SQL-mode data source mangling), format-on-save
    idempotence guarantees, canonical SQL layout conformance
    (INSERT/VALUES block style, DECODE alignment, MERGE, CTEs, INSERT
    ALL, WITHIN GROUP), and a rebuilt line-wrap engine with a
    conformance guarantee.

## [1.14.0] - 2026-07-22

### Changed
- **Bundled `starlims-lsp` v0.12.0**:
  - **Same-file `DoProc` hover.** Hovering the procedure-name string in
    `DoProc("Proc", {...})` — or a bare 1-part `ExecFunction` target —
    shows the local procedure's docblock hover (description, parameters,
    returns, declaration location), matched case-insensitively. Mirrors
    the existing go-to-definition behavior for same-file targets.
  - **No SSL diagnostics on plain-SQL data sources.** A `.ds`/`.ds.txt`
    file whose content is a plain SQL statement now produces zero
    diagnostics — SQL's `table.column` qualified names no longer trigger
    false "SSL uses colon ':' for property access" errors, and bare
    `AND`/`OR` and missing-semicolon noise is gone. Data sources written
    in SSL keep their full diagnostic set.

## [1.13.0] - 2026-07-03

### Changed
- **Bundled `starlims-lsp` v0.11.0** (includes v0.10.0):
  - **RunDS navigation.** Go-to-definition and hover inside
    `RunDS("Category.DataSource")` strings resolve to the data-source
    file, landing on its `:PARAMETERS` line; bare `RunDS("Name")`
    resolves by basename. Dispatch/`:INCLUDE` resolution no longer
    returns data-source files.
  - **`:INCLUDE`-aware diagnostics.** Variables declared by included
    scripts (`:DECLARE`/`:PUBLIC`/`:PARAMETERS`) count as declared in
    the including file for the undeclared-variable and SQL-parameter
    checks — transitively, following the full-splice semantics of
    `:INCLUDE`.
  - **UDObject member hover and go-to-definition.** Hovering `Prop` in
    `oObj:Prop` (where `oObj` has a CreateUDObject-inferred shape) shows
    the property's inferred type and definition line; go-to-definition
    jumps to the initializer key or the first `oObj:Prop := …`
    assignment. Unknown members on shaped receivers return null rather
    than matching unrelated symbols.

## [1.12.0] - 2026-07-03

### Changed
- **Bundled `starlims-lsp` v0.9.0** — cross-file navigation:
  - **Go-to-definition across files.** Dotted `DoProc`/`ExecFunction`
    targets and `:INCLUDE` paths jump to the defining script:
    `ExecFunction("Cat.Script")` lands on the entry-point `:PARAMETERS`,
    `"Cat.Script.Proc"` on the procedure. Works with the canonical
    STARLIMS export layout (`Server Scripts/CATEGORY/…`,
    `Applications/APP/MODULE/Server Scripts/…`) and degrades gracefully
    to flat checkouts (basename matching, workspace-unique procedure
    fallback). Ambiguous targets open the peek list.
  - **Cross-file hover.** Hovering a dispatch-target string shows the
    target procedure's signature and docblock ("defined in
    `Cat.Script`"); hovering an `:INCLUDE` shows the resolved script's
    summary.
  - **Smarter completion inside dispatch strings.** Category names
    before any dot, a category's scripts after `Category.`, and a
    script's procedures after `Category.Script.` — private
    (`/*@private;`/`/*@protected;`) procedures excluded.

## [1.11.0] - 2026-07-02

### Added
- **`ssl.diagnostics.unusedVariables` setting.** Opt-in for the LSP's
  unused_variable check (hint severity): reports declared variables
  that are never used. Off by default — usage counting is name-based
  and deliberately conservative. Forwarded via initializationOptions
  and hot-reloaded on change.

### Changed
- **Bundled `starlims-lsp` v0.8.0** — the behavior-catalog release.
  Every diagnostic, feature contract, and formatter decision now has a
  normative, executable spec in the LSP repo. Visible changes:
  - **Quieter diagnostics.** `region_legacy` removed (`:REGION` /
    `:ENDREGION` are current, supported SSL); false positives fixed for
    `class_instantiation_curly` (`oSvc:Email(...)`) and
    `me_outside_class` (`oObj:Me`).
  - **New `region_end_mismatch` diagnostic** (warning): an
    `/* endregion;` with no open `/* region;` to close. Region folding
    also improved: unclosed `:PROCEDURE` folds to end of file,
    single-line blocks produce no range.
  - **Constructor signature help** (`Email{`) now actually works over
    LSP, and DoProc/ExecFunction argument arrays get parameter-name
    inlay hints when the target procedure is a same-file string
    literal.
  - **References/rename respect code context**: no more matches inside
    comments or unrelated strings (DoProc dispatch strings are still
    updated on rename — that is intended); `includeDeclaration: false`
    honored from use sites.
  - **Seven formatter fixes**, including `trimTrailingWhitespace:
    false` and `maxConsecutiveBlankLines: 0` now actually working, and
    doc comments staying attached to their procedures.
  - New orphaned-prose comment-termination signal; `include_early` vs
    `include_in_procedure` are now separately configurable in
    `ssl.diagnostics.rules`.
- **Diagnostic slug list regenerated** (96 slugs): gains
  `region_end_mismatch`; drops removed `region_legacy`,
  `identifier_too_short`, `return_from_constructor`,
  `inherit_qualified_name` (existing `ssl.diagnostics.rules` overrides
  for dropped slugs become harmless no-ops).

## [1.10.7] - 2026-05-13

### Added
- **`ssl.diagnostics.endpointPatterns` setting.** New workspace setting
  (list of case-insensitive path substrings) that marks matching scripts
  as SSL endpoints. In endpoint scripts the `Request` / `Response`
  runtime ambients are pre-injected — they stop triggering
  `undeclared_variable`, hover surfaces their docs, and completion
  offers them. A leading `/* … Endpoint: …;` docblock in the first ~30
  lines also activates endpoint mode without configuration. Forwarded
  to the LSP via initializationOptions.

### Changed
- **Bundled `starlims-lsp` v0.7.7.** New LSP behavior visible in the
  editor:
  - **`unqualified_field_assignment` diagnostic.** Warns when a class
    method assigns to a bare identifier matching a `:DECLARE`d class
    field — in SSL that creates a method-local and silently leaves
    the field untouched. Fix is `Me:fieldName := …` (or `Base:`).
    Suppressed when a method-local `:DECLARE` / `:PARAMETERS` of the
    same name shadows the field. Covers `:=`, `+=`, `-=`, `*=`, `/=`,
    `^=`, `%=`.
  - **`Request` / `Response` endpoint ambients.** See new setting
    above; non-endpoint files still flag `Request` / `Response` as
    undeclared, which is correct (they fail at runtime there).
  - **Terminology: `:CLASS DECLARE` slots are "fields", not
    "properties."** Doc-comment fix on the `Me:` / `Base:` completion
    context description; all other "property" usage in the LSP refers
    to built-in class accessors / SSLExpando / AddProperty /
    CreateUdObject members and is unchanged.

## [1.10.6] - 2026-05-13

### Added
- **Auto-insert block closers on Enter (#72).** Pressing Enter on a
  line that opens a block (`:IF cond;`, `:WHILE`, `:FOR`, `:BEGINCASE`,
  `:TRY`, `:PROCEDURE`, `:CLASS`, `:REGION`) now drops the matching
  `:END...` keyword on the next line at the opener's indent. The
  insertion is suppressed when a matching closer already exists later in
  the file (a balanced scan handles arbitrary nesting), and the whole
  behavior can be toggled off via `ssl.editor.autoInsertBlockClosers`.
  The balance scan is string- and comment-aware: a `:ENDIF;` that sits
  inside a multi-line `"…"` / `'…'` string or a `/* … ;` block comment is
  text and does NOT satisfy an open `:IF`. A matching mini-lexer also
  prevents an opener line that is itself trapped inside such a string or
  comment from triggering a spurious insertion.

### Changed
- **Bundled `starlims-lsp` v0.7.6.** New LSP behavior visible in the editor:
  - **#73 (LSP #19) — UDObject property tracking across procedures.** When
    `oVar := CreateUDObject(...)` is later passed via `DoProc("Bar", {oVar})`,
    Bar's first parameter inherits oVar's property shape so completions
    inside Bar see the same properties the caller built up. Property
    assignments (`oVar:newProp := …`) also augment the shape live; the
    augmentation propagates onward through subsequent calls.
  - **#74 (LSP #18) — In-script procedure completion inside DoProc /
    ExecFunction string arguments.** Typing inside `DoProc("…")` or
    `ExecFunction("…")` offers the procedures defined in the current
    script (bare-name insert; the editor handles prefix filtering).
  - **#75 (LSP #17) — Procedure docblock surfaces in hover + completion.**
    The leading `/* Description: … Parameters: name - desc Returns: … ;`
    block above a `:PROCEDURE` is parsed and woven into hover and
    completion documentation panels.
  - **#76 (LSP #16) — Wrap no longer splits `oVar:property`.** The
    formatter treats the member-access `:` as atomic; long lines wrap at
    valid commas or operators instead.
  - **#77 (LSP #15) — Blank line between sibling control-flow blocks.**
    Adjacent `:IF / :ENDIF` blocks (and `:WHILE`, `:FOR`, `:BEGINCASE`,
    `:TRY`) at the same indent are now separated by a blank line for
    readability. Gated server-side by `BlankLineBetweenBlocks` (default
    on); the extension's existing format settings forward to it.
  - **#78 (LSP #14) — `equals_vs_strict_equals` no longer fires on `!=`.**
    `:IF oCurrent:status != "Done";` is a valid, non-misleading SSL
    pattern; the diagnostic was removed. The companion `=` prefix-matching
    warning still fires.

## [1.10.5] - 2026-05-08

### Changed
- **Bundled `starlims-lsp` v0.7.5.** New LSP behavior visible in the editor:
  - **`:` trigger no longer floods the popup with keywords in member
    positions.** Typing `foo:` (or any non-class/UDObject identifier
    followed by `:`) returns no completions instead of falling through to
    the keyword inventory. Closes starlims-lsp#11 (issue #68 here).
  - **Accepting a keyword from the `:` popup no longer duplicates the
    colon.** The LSP now ships a `TextEdit` covering the typed `:`, so the
    result is always `:IF` (not `::IF`) regardless of editor word-boundary
    heuristics. Closes starlims-lsp#12 (issue #69 here).
- **Auto-closing pair audit.** `(`, `[`, `{` no longer auto-close while
  the cursor is inside a string or comment scope; backtick was removed
  (not part of SSL syntax). The block-comment open `/*` still pairs to
  `;`. Closes #70.

### Changed (packaging)
- **Extension bundled with esbuild.** `vsce package` now ships **16 files
  (~21.6 MB, ~13 MB of which is per-platform LSP binaries)** instead of
  the previous 429 unbundled files. Cold-activation should be faster on
  first install and on every editor cold start. Closes part of #67.
- **`.vscodeignore` tightened** to a near-whitelist (everything excluded
  except the bundled `dist/extension.js`, server binaries, manifests, and
  static assets).

### Changed (CI)
- GitHub Actions bumped to Node.js 24-compatible versions
  (`actions/checkout@v5`, `actions/setup-node@v5`,
  `actions/upload-artifact@v5`); CI Node matrix moved from `[18, 20]` to
  `[20, 22]`; publish workflow now uses Node 22. Addresses the GH-Actions
  Node 20 deprecation warning surfaced during the v1.10.4 publish (closes
  the rest of #67).

### Fixed
- **Native completion fallback** (used only when
  `ssl.languageServer.enabled` is `false`): the `:` trigger now matches
  the LSP behavior — keyword completions are gated on whitespace before
  `:` and `obj:` with no member match returns `[]` instead of bleeding
  the full inventory. Mirrors the LSP fixes for #68/#69.

## [1.10.4] - 2026-05-06

### Changed
- **Bundled `starlims-lsp` v0.7.4.** New LSP behavior visible in the editor:
  - **Completion popup is much quieter while typing.** `,`, `.`, and `(` no
    longer auto-trigger completion. Only `:` does — and on `:` with no
    member-context match, only keyword completions are returned (not the
    full inventory). Use `Ctrl+Space` for the full list. Closes
    starlims-lsp#8.
  - **Signature help no longer auto-pops by default.** It remains available
    on hover and explicit invocation (`Ctrl+Shift+Space`). Set the new
    `ssl.intellisense.signatureHelp.autoTrigger` setting to `true` to
    restore the previous always-on behavior. Closes starlims-lsp#9.
  - **UDObject shape inference + `clone()` propagation.** Property
    completions now fire on `oVar:` for variables initialized via
    `CreateUDObject({...})`, and clones inherit the source's shape. Closes
    starlims-lsp#7.
  - **`comment_text_after_terminator` false-positive fix.** The multi-line
    "broken-out keyword" heuristic no longer fires when there's a blank
    line or another standalone comment between the suspect comment and the
    alleged code. The original positive case still fires. Closes
    starlims-lsp#6.

### Added
- `ssl.intellisense.signatureHelp.autoTrigger` (default `false`). Forwarded
  to the LSP at initialization; window reload required for changes to take
  effect because LSP capability advertisements are fixed at init time.

### Changed (extension internals)
- Native-fallback completion provider trigger chars trimmed to `:` only,
  matching the LSP server defaults (`src/extension.ts`).
- Native-fallback signature help provider registers `(` / `,` as triggers
  only when `ssl.intellisense.signatureHelp.autoTrigger` is `true`
  (`src/extension.ts`).

## [1.10.3] - 2026-05-02

### Fixed
- **Toggle-comment on a blank line is now round-trip safe (#65).** Commenting
  a blank line still produces `/* ;`, but uncommenting now restores the
  original blank line instead of leaving a stray `;`. `removeInlineComment`
  recognizes the bare `";"` shape produced by `addInlineComment`'s blank-line
  branch and reverses it back to the indented blank. New round-trip tests
  cover single blank, indented blank, and the mixed-selection repro from the
  issue.
- **Bundled `starlims-lsp` v0.7.3.** Picks up the user-reported LSP fixes:
  - **#55** — `ssl.globals` workspace setting is now applied at
    initialization (was silently dropped until a later
    `workspace/didChangeConfiguration`).
  - **#56** — `:INCLUDE File_Helpers.FileWork;` no longer flags the dotted
    segments as undeclared variables.
  - **#63** — `equals_vs_strict_equals` info diagnostic reworded to lead
    with what the user is doing right (`'!=' is exact-match negation`)
    instead of reading like `!=` is being flagged as wrong.
  - **#64** — inline SQL formatter leaves short single-line SQL alone, and
    when wrapping is required keeps the opening `"` glued to `:=`/`(`/`,`
    and the closing `"` on the line that owns the trailing punctuation.
  - SQL formatter rule A–F regression fixes (JOIN line breaks,
    `AND`/`OR`-in-`CASE` indentation, projection/alias splitting, arg-list
    hang indents, opening/closing-quote attachment).

## [1.10.2] - 2026-05-01

### Fixed
- **LSP startup deadlock on Windows.** Bundled `starlims-lsp` v0.7.2 fixes a
  pre-existing self-deadlock in the `initialized` notification handler. The
  handler synchronously called `client/registerCapability` to register
  file watchers — but glsp dispatches notifications on the same goroutine
  that reads incoming messages, so the server was blocked waiting for the
  client's response on the same goroutine that would have to deliver it.
  Manifested as `fatal error: all goroutines are asleep - deadlock!` and
  `Cannot call write after a stream was destroyed` on the client side. The
  registration now runs in a background goroutine. The bug had always been
  theoretically broken; v1.10.0 evidently shifted the Windows timing
  enough to make it deterministic.

## [1.10.1] - 2026-05-01

### Fixed
- **LSP server no longer dies on internal panics.** A v1.10.0 Windows user
  reported `fatal error: all goroutines are asleep - deadlock` after
  upgrading; the symptom matched a panic in a diagnostic check function
  killing the LSP process. Bundled `starlims-lsp` v0.7.1 wraps the
  diagnostic-collection path in `recover()` so any future panic surfaces
  as a single `internal_error` diagnostic plus a stack trace in the LSP
  output channel — the editor stays usable and bug reports include
  actionable detail.
- **Statically link the Linux amd64 server binary.** The host build was
  linking against the build runner's glibc; cross-compiled targets were
  already static. All targets now build with `CGO_ENABLED=0` so users on
  systems with older glibc no longer hit silent startup failures.

## [1.10.0] - 2026-05-01

### Added
- **`procedure_declaration_syntax` rule.** Bundled `starlims-lsp` v0.7.0 ships
  a new error-level diagnostic that catches two common procedure-declaration
  typos:
  - `PROCEDURE Name(...)` (missing the leading colon) — previously misfired
    `direct_procedure_call` on the procedure name. The new rule explains the
    actual problem: definitions are `:PROCEDURE Name;` (colon prefix, trailing
    semicolon, no parens; arguments via `:PARAMETERS`).
  - `:PROCEDURE Name(...)` — parens after a valid keyword. Same fix, same
    message.
  Slug `procedure_declaration_syntax` is now in `ssl.diagnostics.rules`.

### Changed
- **`mixed_type_operator` no longer false-fires** on three common patterns
  that the v0.6.0 inferencer mishandled:
  - **Uppercase-leading identifiers.** `DCUparseCat` (capital `D` is the
    start of an acronym) was being read as a `d`-prefixed Hungarian date.
    Type inference now requires a strict-case lowercase prefix before an
    uppercase rune; the lenient match still drives the `hungarian_notation`
    enforcer rule for `Sname`-style mistakes.
  - **Indexed access (`arr[i]`).** Was typed as the array, not the element.
    Now treated as opaque element type — no warning.
  - **Member access (`Me:Foo`, `obj:bar`).** Same treatment — opaque.
  Regression-guard: `"abc" + 5` still emits the warning, so the rule isn't
  silenced for genuine literal mismatches.
- **`class_member_order` no longer enforces Constructor position.** Real
  legacy classes routinely place the constructor first; the rule now only
  enforces `:INHERIT` < `:DECLARE` < methods.

### Removed
- **`skipped_param_spacing` rule.** Pure stylistic noise about whether
  `{a, , b}` should be `{a,,b}`. Removed in `starlims-lsp` v0.7.0; the slug
  is also gone from `ssl.diagnostics.rules`.

### Internal
- `npm run smoke` fixture updated to valid SSL (`:PROCEDURE Smoke; …
  :ENDPROC;`); the old fixture would now (correctly) trip the new
  `procedure_declaration_syntax` rule and confuse the smoke check.
- Bundled LSP binaries refreshed to v0.7.0.

## [1.9.1] - 2026-05-01

### Fixed
- **Packaged VSIX missing `vscode-languageclient`.** `.vscodeignore` had a
  blanket `node_modules/**` entry which excluded all runtime dependencies
  from the published `.vsix`. On a fresh install this surfaced as
  `Cannot find module 'vscode-languageclient/node'` from `lspClient.js`,
  preventing the extension from activating. Removed the blanket ignore;
  `vsce` now bundles production dependencies (and only those) as intended.

## [1.9.0] - 2026-04-30

### Added
- **Universal suppression code actions.** Every LSP-emitted diagnostic with
  a known rule slug now offers two extra lightbulb entries:
  - *"Suppress 'X' on this line"* — inserts `/* @ssl-disable-next-line X; */`
    on the line above, indented to match.
  - *"Suppress 'X' for this file"* — inserts `/* @ssl-disable X; */` at the
    top of the document.
  The LSP (v0.5.0+) honors both directives natively, so the diagnostic
  disappears on the next publishDiagnostics round. Legacy native codes
  (`ssl-*` kebab) skip these actions because the directives don't apply
  to them.
- **"Show docs for 'X'" code action.** When a diagnostic message names an
  SSL element (function, class, etc.), the lightbulb offers a jump straight
  to the corresponding ssl-docs page. The category is inferred from the
  rule slug; if the inference can't be made the action is omitted rather
  than shipping a broken link.

### Tests
- 4 new code-action unit tests covering line-scope suppress, file-scope
  suppress, the legacy-code skip path, and the docs-link URL shape.

## [1.8.0] - 2026-04-30

### Added
- **starlims-lsp bumped to v0.6.0.** Hover for built-in functions and classes
  now shows the documented exception triggers + canonical exception messages,
  caveats, and "Don't" anti-pattern lists straight from `ssl-docs`. Hovering
  `ExecFunction`, for example, surfaces *"Please provide at least one
  parameter for ExecFunction"* and *"Wrong parameters for {functionName}"*
  inline with the signature. The metadata covers 263 elements with
  exceptions, 343 with caveats, and 397 with do/don't lists.

This change requires no extension-side wiring — the LSP serves the enriched
hover content directly. The bundled `--export-signatures` payload also
carries the new fields if you want to consume them via tooling.

## [1.7.0] - 2026-04-30

### Added
- **Nine new quick-fix code actions** keyed on stable LSP rule slugs:
  `class_instantiation_curly`, `dot_property_access`, `step_spacing`,
  `comment_termination`, `redeclare_is_noop`, `equals_vs_strict_equals`,
  `parameters_first`, `default_after_parameters`, and `nested_iif`. The
  last one is offered as a `Refactor → Rewrite` action; the rest are
  `QuickFix`-kind. Combined with the four shipped in 1.6.0, the lightbulb
  now offers fixes for fourteen distinct LSP-emitted rules.
- **`ssl.diagnostics.rules` autocomplete.** The settings UI now lists the
  98 known rule slugs from the bundled LSP as `propertyNames.enum`, so
  users get IntelliSense on rule names when configuring per-rule severity
  overrides.
- New `npm run generate:slugs` script (sources from
  `../starlims-lsp/internal/providers/diagnostic_codes.go`) generates
  `src/constants/diagnosticSlugs.ts` and patches `package.json`'s
  `propertyNames.enum`. Run after bumping the bundled LSP.

### Changed
- **README** Feature Highlights now documents quick fixes (with a slug
  table), per-rule overrides, source-level `@ssl-disable` suppression
  comments, and the status-bar item.
- The status-bar renderer (`src/utils/statusRenderer.ts`) was extracted
  from `sslStatusBar.ts` so it can be unit-tested without resolving
  `vscode-languageclient` through the ts-node loader chain.
- The diagnostic-rule-overrides middleware moved to
  `src/utils/ruleOverrides.ts` for the same reason. `lspClient.ts` now
  imports it.

### Removed
- `INTEGRATION_STATUS.md` — planning artifact from the 1.4.0 LSP
  integration push, superseded by `CHANGELOG.md` and
  `docs/ARCHITECTURE.md`.

### Tests
- 9 new code-action unit tests covering each new handler.
- 5 new `applyRuleOverrides` middleware tests covering pass-through,
  drop-on-`off`, severity remap for `info`/`warn`/`error`, unknown
  override values, and codeless diagnostics.
- 4 new status-bar renderer tests covering all four state combinations.
- 1 new end-to-end integration test exercising LSP → middleware →
  code-action chain via `udobject_array_in_clause`.

## [1.6.0] - 2026-04-30

### Added
- **starlims-lsp bumped to v0.5.0.** Adds server-side support for the new
  `ssl.diagnostics.rules` setting, source-level suppression comments, and
  three formatter options that were previously fallback-only on the client:
  `ssl.format.trimTrailingWhitespace`, `ssl.format.maxConsecutiveBlankLines`,
  and `ssl.format.builtinFunctionCase`.
- **Suppression comments** (LSP-side, surfaced through the extension):
  `/* @ssl-disable <rule>; */` (file-scope) and
  `/* @ssl-disable-next-line <rule>; */` (line-scope) silence matching
  diagnostics. Comma-separated rule lists and the `*` wildcard are accepted.
- **Quick-fix code actions for LSP-emitted diagnostics.** Keyed on the stable rule slugs introduced by `starlims-lsp` v0.4.0:
  - `udobject_array_in_clause` — *Extract '<expr>' to local '<aLocal>' before SQL call*: inserts `:DECLARE aLocal;` and `aLocal := <expr>;` and rewrites the SQL placeholder.
  - `keyword_uppercase` — *Uppercase keyword: <KW>*.
  - `not_preferred_operator` — *Replace '<>' with '!='* (or `#` → `!=`).
  - `prefer_exitcase` — *Insert ':EXITCASE;' before next :CASE/:ENDCASE*.
- **`ssl.diagnostics.rules` setting.** Object map of rule slug → `"off" | "info" | "warn" | "error"`. Diagnostics matching a rule set to `off` are dropped on the client; other values remap severity. Forwarded to the LSP via `initializationOptions` for future server-side support, with client-side filtering as the immediate enforcement path.
- **Status-bar indicator.** When an SSL document is the active editor, a status-bar item displays `SSL · LSP <version> · <fns> fns · <classes> classes` (or `SSL · native` when running without the LSP). Click opens the SSL output channel.

### Changed
- The diagnostic middleware now applies `ssl.diagnostics.rules` overrides to every batch of LSP diagnostics before VS Code surfaces them.

## [1.5.1] - 2026-04-30

### Changed
- **starlims-lsp bumped to v0.4.0.** The LSP now populates the LSP `Diagnostic.code` field on every emitted diagnostic with a stable, machine-readable slug (e.g. `parameters_first`, `prefer_exitcase`, `udobject_array_in_clause`, `exitfor_in_finally`). Slugs match `ssl-style-guide.schema.yaml` `lints` rule names where the schema defines them; parser/lexer-level findings carry slugs derived from the producing check. This unblocks future client-side quick-fix code actions, suppression comments, and per-rule severity overrides keyed on `diagnostic.code`.
- **`InitializeResult.serverInfo.version`** now reports the real build version (was previously hardcoded to "0.2.0" regardless of the actual binary).

## [1.5.0] - 2026-04-30

### Added
- **starlims-lsp v0.3.0**: Refreshed bundled language-server binaries (Linux/macOS/Windows, amd64/arm64) from `v0.2.0` to `v0.3.0`. The previous bundle was a `v0.2.0-19-gd23fca8-dirty` development build dated 2026-04-06.
- **Class hover**: hovering a built-in class now lists its constructors, properties, and methods (LSP-provided).
- **Type and special-form hover**: the 8 SSL value types (`array`, `boolean`, `codeblock`, `date`, `netobject`, `number`, `object`, `string`) and the 6 special forms (`access-modifiers`, `base`, `code-block`, `code-organization`, `constructor`, `me`) now show inline reference content (LSP-provided).
- **Constructor signature help**: cursor inside `<ClassName>{...}` now triggers signature help for each published constructor form.
- **Context-aware completions**:
  - `<BuiltInClass>{` — constructor signatures
  - `Me:` / `Base:` inside a `:CLASS Foo;` file — `Foo`'s methods and properties
  - `<BuiltInClass>:` — that class's methods and properties
- **New diagnostic — UDObject array in IN-clause**: warns when a UDObject array property is used inside a SQL `IN (?obj:Prop?)` placeholder, which causes the runtime error *"The current array has more than 1 dimmension."*. Fix: copy the array to a local variable first. Emitted by the LSP.
- **New diagnostic — class-name collision**: warns when `:CLASS Foo;` declares a class whose name shadows a built-in (e.g. `Email`, `SQLConnection`).
- **Class inventory (LSP)**: exposes 7 classes that were previously hidden — `CDataColumn`, `CDataColumns`, `CDataField`, `CDataRow`, `SQLConnection`, `SSLError`, `SSLSQLError`.
- **Native fallback inventory now sourced from the bundled LSP.** On activation, the extension runs `<bundled-lsp> --export-signatures` once and feeds the result (330 functions, 29 classes, 38 keywords) to the native completion, hover, signature help, inlay hints, and diagnostic providers. When the LSP is enabled this is invisible — the LSP itself serves user-facing features. When `ssl.languageServer.enabled` is `false` (or the LSP fails to launch), the native providers see the same authoritative catalog instead of the small hardcoded subset. If the export call fails (binary missing, spawn error, malformed output), providers transparently fall back to the hardcoded subset in `src/constants/language.ts`.

### Changed
- **Diagnostic codes (native fallback only)** aligned to `ssl-style-guide.schema.yaml` rule slugs where an equivalent exists. The bundled LSP does not populate the LSP `code` field on its diagnostics, so this rename only affects native-emitted diagnostics:
  | Old | New |
  | --- | --- |
  | `ssl-block-depth` | `ssl-max-block-depth` |
  | `ssl-max-params` | `ssl-max-params-warning` |
  | `ssl-keyword-case` | `ssl-keyword-uppercase` |
  | `sql-sql-injection` | `ssl-sql-injection` |
  Other extension diagnostic codes have no schema equivalent and are unchanged.
- **Setting descriptions** clarified for client-only formatter options that have no LSP equivalent (`ssl.format.builtinFunctionCase`, `ssl.format.formatOnSave`, `ssl.format.trimTrailingWhitespace`, `ssl.format.maxConsecutiveBlankLines`, `ssl.format.sql.concatOperator`) — these apply only when `ssl.languageServer.enabled` is `false`.

### Removed (LSP behavior)
- The LSP's built-in function inventory shrank from 354 → 330. Calls to these legacy / licensing helpers now show "unknown function" diagnostics: `LPrint`, `TraceOn`, `TraceOff`, `SqlTraceOn`, `SqlTraceOff`, `StationName`, `UndeclaredVars`, `In64BitMode`, `NetFrameworkVersion`, `GetExecutionTrace`, `SetLocationOracle`, `SetLocationSQLServer`, `GetForbiddenAppIDs`, `GetForbiddenDesignerAppIDs`, `IsFeatureAuthorized`, `IsFeatureBasedLicense`, `IsDemoLicense`, `GetLicenseInfoAsText`, `ResetFeatures`, `GetInstallationKey`, `GetFeaturesAndNumbers`, `GetNumberOfInstrumentConnections`, `GetNumberOfNamedConcurrentUsers`, `GetNumberOfNamedUsers`. If your codebase still calls any of these, treat them as project-local declarations.

### Documentation
- `docs/ssl-sqlexecute-parameter-substitution.md`: added caveat block about UDObject array properties in `IN` clauses (this caveat tracks the same condition the LSP now flags).
- `docs/feature-roadmap.md`: added "Upstream Proposals" section listing client-only formatter settings to migrate to the LSP.

## [1.4.0] - 2026-03-28

### Added
- **LSP Integration**: Embedded the `starlims-lsp` language server (v0.2.0) with cross-platform binaries for Linux, macOS, and Windows (amd64/arm64).
  - When enabled (default), the LSP provides: completion, hover, definition, references, document symbols, folding ranges, signature help, formatting, diagnostics, rename, inlay hints, and workspace symbols.
  - Native TypeScript providers serve as automatic fallback when the LSP is disabled or fails to start.
  - New setting `ssl.languageServer.enabled` to toggle LSP on/off.
  - New setting `ssl.trace.server` to trace LSP communication for debugging.
  - New command `SSL: Restart Language Server` for troubleshooting.
- **LSP Configuration Sync**: Extension settings for formatting, diagnostics, and inlay hints are automatically synced to the LSP server via `initializationOptions` and `workspace/didChangeConfiguration`.
- **Integration Tests**: Added LSP integration tests (rename, inlay hints, workspace symbols, formatting, definitions, symbols, config sync) and fallback integration tests for native provider mode.

### Changed
- Rename provider, inlay hints provider, and workspace symbol provider are now delegated to the LSP when active (previously always used native providers).

## [1.3.3] - 2026-01-09

### Fixed
- Fixed CodeLens "0 references" issue for procedures called via `DoProc` and `ExecFunction` by correctly scanning string literals.
- **Issue #52**: Fixed comment terminator detection - semicolons inside comments now correctly trigger errors when followed by code.
- **Issue #53**: Fixed built-in function calls being incorrectly marked as undefined variables by:
  - Renaming diagnostic code from `ssl-undefined-variable` to `ssl-undeclared-variable` for clarity.
  - Tracking dynamically assigned variables (LHS of `:=`) as defined even without `:DECLARE`.
  - Only showing `ssl-invalid-sql-param` error for truly undefined variables in SQL parameters.

## [1.3.2] - 2025-12-09

### Fixed

#### Diagnostics & Validation
- **Missing Semicolon Fixes**: Resolved false positive `ssl-missing-semicolon` errors for:
  - Multi-line statements using assignment operators (`:=`, `+=`, etc.) as continuation.
  - Multi-line function calls where arguments start on a new line with `(`, `{`, or `,`.
  - Statements ending inside multi-line strings (e.g. `SQLExecute` calls).
- **Comment Syntax**: Fixed `Invalid syntax: '*'` diagnostic flagging lines that start with `*` inside a block comment.
- **Undefined Variable Check**: Resolved false positive `ssl-undefined-variable` errors for dot-separated operators/literals (e.g., `.AND.`, `.OR.`, `.NOT.`, `.T.`, `.F.`).
- **SQL Parameter Validation**: Updated `ssl-invalid-sql-param` diagnostic:
  - Changed severity from **Warning** to **Error**.
  - Simplified message to remove prescriptive variable naming advice.

## [1.3.1] - 2025-12-08

### Added

#### Integration Testing Framework
- **Comprehensive Integration Tests**: Added a robust integration test suite covering Diagnostics, Formatting, Hover, and Completions in a real VS Code environment.
  - `tests/integration/diagnostics.test.ts`: Validates error reporting for invalid SQL usage and ensures no false positives for `ALen`/`AEval`.
  - `tests/integration/formatting.test.ts`: Verifies indentation logic and SQL string formatting.
  - `tests/integration/hover.test.ts`: Checks tooltip documentation for built-in functions.
  - `tests/integration/completion.test.ts`: Tests procedure and keyword completion.
- **CI Integration**: Updated GitHub Actions workflow to run integration tests (using `xvfb` on Linux).

### Fixed

#### Parsing & Formatting
- **Block Indentation Bug**: Fixed a critical issue where `IF` blocks (and other keywords without colons) were not indenting correctly.
  - This was due to the Lexer misidentifying keywords like `IF` as identifiers.
  - Updated `Lexer` to check identifiers against `SSL_KEYWORDS` list to correctly classify them as `TokenType.Keyword`.
- **Inlay Hints Refresh**: Fixed an issue where inlay hints would not update immediately when moving the cursor.

#### Diagnostics & Validation
- **False Positive Diagnostics**: Resolved multiple false positive warnings:
  - `values` keyword in `SQLExecute` strings no longer flagged as invalid procedure call.
  - Multi-line `SQLExecute` strings with placeholders (`?var?`) at line ends no longer flagged.
  - Variables declared in multi-line `:DECLARE` statements are now correctly recognized.
  - `:PUBLIC` variable declarations are now fully supported.

### Changed
- **Performance**: Optimized `SSLCompletionProvider` to better handle local procedure lookups.

## [1.3.0] - 2025-12-08

### Added

#### Core Architecture
- **Tree-sitter Grammar**: Introduced a robust Tree-sitter based grammar for potentially more accurate parsing and syntax highlighting (internal).
- **SSL Style Guide**: Added comprehensive integration with the SSL Style Guide, providing stricter validation and formatting rules.

#### SQL Formatter
- **Dedicated SQL Engine**: Implemented a dedicated SQL formatting engine capable of complex indentation, subquery alignment, and handling of various SQL dialects (Oracle/SQL Server style nuances).
- **Advanced Wrapping**: Improved line wrapping for complex SQL statements, including correct handling of `VALUES` lists, `INSERT` columns, and string concatenations.

### Fixed

#### Document Formatter & Tests
- **Comment Syntax Validation**: Updated test fixtures to strictly enforce standard SSL block comment syntax (`/* ... ;`) and removed conflicting legacy test cases.
- **Test Harness Restoration**: Repaired corrupted structure in `tests/formatter.test.ts` to ensure complete coverage of comment and style guide fixtures.
- **Project Hygiene**: Resolved ESLint warnings in formatter logic.

#### Formatting Refinements
- **Comprehensive Fixes**: Verified and finalized fixes for reported regressions:
  - Array bracket parsing and alignment
  - proper parameter list wrapping
  - SQL `UPDATE` and `INSERT` statement indentation
  - Logical operator spacing matches

#### Code Quality / Refactoring
- **SQL Formatter**: Extracted helper methods for casing, preprocessing, and table.column handling.
- **Statement Printer**: Extracted `SPECIAL_FUNCTIONS` constant, `isSpecialFunctionFirstParam`, `calculateSqlIndent`, and `handleOperatorSpacing` helpers.
- **Whitespace Manager**: Extracted `normalizeKeyword` helper for repeated text normalization.
- **SQL Context**: Replaced hardcoded SQL function names with dynamic regex using `SQL_CONTEXT_FUNCTIONS` constant.
- **Parser**: Extracted `handleBlockStart`, `handleBlockEnd`, `handleBlockMiddle`, and `isStatementContinuation` helpers.
- **Lexer**: Removed dead code and improved string tokenization.
- **Formatter**: Split `visit` method into smaller visitor methods.


## [1.2.5] - 2025-12-05

### Fixed

#### Document Formatter
- **Operator Spacing**: Fixed issue where operators near string literals weren't spaced (e.g., `='VALUE'` now formats to `= 'VALUE'`)
  - Implemented masking strategy to safely format operators without affecting string contents
- **Unary Operator Spacing**: Fixed incorrect space insertion after unary `!` operator
  - `! Empty` is now correctly formatted as `!Empty`
- **Multi-line Comment Spacing**: Fixed bug where blank lines were incorrectly inserted inside multi-line comments
- **Commented Code Protection**: SQL formatting no longer attempts to format commented-out SQL code
- **String Literal Protection**: Fixed regression where `substr` was capitalized to `SubStr` inside string literals
  - enhanced multi-line string state tracking in `normalizeBuiltinFunctionCase`

## [1.2.4] - 2025-12-05

### Fixed

#### Document Formatter
- **String Concatenation Wrapping**: Fixed bug where trailing `+` operators were dropped when wrapping long concatenated strings
  - Ensures valid syntax is preserved when reformatting multi-line string concatenations

## [1.2.3] - 2025-12-05

### Changed

#### Document Formatter - SQL Handling
- **SQL Formatting Enabled by Default**: `ssl.format.sql.enabled` now defaults to `true`
- **Multi-line SQL String Support**: SQL strings spanning multiple lines are now properly captured and formatted
  - Regex now matches across newlines using `[\s\S]*?`
  - Processes entire text to handle SQL spanning multiple physical lines
- **Context-Preserving Indentation**: Continuation lines align with the opening quote position
  - Maintains visual context within SSL code structure

#### Document Formatter - Line Wrapping
- **Expanded Wrapping Patterns**: Now handles more line types:
  - Standalone function calls (e.g., `SQLExecute(...)`)
  - String concatenations with `+` operator
  - Logical expressions with `.AND.`/`.OR.` operators
- **Fixed Indentation Preservation**: Wrapped lines now correctly maintain original indentation
  - Helper functions return unindented lines
  - Caller applies originalIndent to all wrapped lines
  - Proper continuation alignment for function arguments

## [1.2.2] - 2025-12-05

### Fixed

#### Document Formatter
- **Multi-line SQL String Indentation**: Fixed incorrect bracket counting when multi-line SQL strings were present
  - Parentheses inside SQL strings were incorrectly counted as code, causing subsequent lines to be over-indented
  - Added `stripAllStringContent()` to properly handle partial strings that start but don't end on a line
  - Lines that end multi-line strings now correctly update bracket depth for code after the closing quote

#### SQL Formatting Styles
- **Canonical Compact Style**: Rewrote formatting to match documented examples in `sql-formats.md`
  - SELECT columns now stay on same line (wrap at 80 characters) instead of one per line
  - Added proper WHERE clause line breaks (was getting merged with ON conditions)
  - Fixed hanging operators: AND at 2-space indent, OR at 7-space alignment

## [1.2.0] - 2025-12-05

### Added

#### SQL Formatting (Issue #10)
- **Format SQL Command** with 5 customizable formatting styles:
  - `compact` - Single-line clauses with minimal line breaks
  - `expanded` - Multi-line with vertical column alignment
  - `hangingOperators` - AND/OR at line start with reduced indent
  - `knr` - K&R style with parenthesized condition blocks
  - `knrCompact` - K&R style with compact SELECT lists
- Context menu integration for quick style selection
- Configurable default style via `ssl.format.sql.style` setting

#### SQL Parameter Hover Hints (Issues #13, #15)
- Positional `?` placeholders now show parameter index and resolved value
- Named `?PARAM?` placeholders show variable value and declaration line
- Support for indexed array access like `?aCountries[2]?`
- Detects SQL function (RunSQL, LSearch, SQLExecute, etc.) and extracts parameters

#### UDObject IntelliSense (Issue #18)
- Built-in UDObject methods: `AddProperty`, `IsProperty`, `AddMethod`, `IsMethod`, `Clone`, `Serialize`, `Deserialize`
- Built-in `xmltype` property with documentation
- Scans for properties added via `AddProperty()` calls
- Scans for methods added via `AddMethod()` calls
- Proper sorting: built-in members before user-defined

#### Namespace-based File Linking (Issue #16)
- IntelliSense completions for DoProc/ExecFunction string arguments
- Current file procedures shown with priority sorting
- Workspace procedures with qualified namespace names (e.g., `Validation.ValidateInput`)

#### Project Assets
- New flask/star logo for the extension

### Fixed
- **#39**: Inlay hints no longer appear inside SQL string literals
- **#40**: Rename operations now correctly limited to procedure scope

### Changed
- ESLint configuration updated to allow underscore prefix for unused parameters

## [1.1.0] - 2025-11-19

### Added
- Command palette entry **SSL: Configure Document Namespaces** to help map namespace aliases to workspace folders without hand-editing `settings.json`.
- Diagnostic (`ssl-invalid-exec-target`) that warns when `ExecFunction` strings omit the required `Namespace.Script.Procedure` segments, preventing broken navigation strings.
- Diagnostic enforcement so SQL helpers that require positional `?` placeholders (RunSQL, LSearch, GetDataSet variants, etc.) flag accidental usage of `?param?` tokens, and vice versa for `SQLExecute`.

### 🎉 Major Bug Fix Release

This release fixes **16 critical bugs** across all major feature areas with **100% test coverage**. All fixes have been thoroughly tested and verified with 103 passing unit tests.

See [detailed release notes](docs/releases/RELEASE_NOTES_v1.1.0.md) for comprehensive information.

### Fixed

#### String Literal Protection (Critical)
- **#28**: SQL formatter incorrectly modified spacing and casing inside string literals (⚠️ data corruption risk)
  - Formatter no longer changes `AND (` to `AND(` or `substr` to `SubStr` inside SQL strings
- **#27**: SQL functions inside strings triggered hover hints for unrelated language functions
  - Hover hints now correctly excluded for content inside strings and comments
- **#24**: Syntax highlighting incorrectly applied to content inside string literals
  - Regex patterns and SQL syntax inside strings now treated as literal text
- **#21**: Parentheses inside comments were incorrectly syntax-highlighted
  - Grammar updated to prevent nested tokenization within comments

#### Formatter Architecture
- **#31**: Line breaking engine lost indentation when wrapping long lines
  - Wrapped lines now maintain block-level indentation
- **#33**: Formatter collapsed intentionally structured multi-line function calls
  - Multi-line expressions and array literals now preserve intentional structure
- **#32**: `:RETURN` not indented inside `:IF/:ENDIF` and other control blocks
  - `:RETURN` now indents correctly based on block depth

#### Essential UX
- **#14**: Language features unavailable in untitled/temporary files (⚠️ critical UX issue)
  - IntelliSense, hover, diagnostics, and all features now work before first save
- **#34**: Comment toggling (Ctrl+/) added extra semicolons and behaved inconsistently
  - SSL-aware comment toggling without duplication or syntax errors

#### Linter Accuracy
- **#36**: Procedure reference mapping triggered false positives outside valid execution contexts
  - "Find All References" now shows only actual procedure definitions and invocations
- **#26**: False "missing semicolon" warnings on multi-line function calls with array literals
  - Multi-line DoProc/ExecFunction calls no longer flagged incorrectly
- **#22**: False "undeclared variable" warnings for object property access
  - Object property access (`oUser:sValue`, `Me:sProperty`) now recognized correctly
- **#25**: Incorrect SQL parameter casing errors
  - SQL parameter validation now case-insensitive (`?SESSIONID?` matches `sessionId`)

#### Polish
- **#35**: Inlay hints inconsistently applied and disappeared unpredictably
  - Parameter hints now consistent across all visible lines
- **#37**: Hover hints displayed unnecessary "Usage Frequency: Moderate" line
  - Removed distracting frequency information for cleaner tooltips
- **#30**: `DoProc` hover hint missing required procedure name parameter in signature
  - Shows complete signature: `DoProc(string procedureName, object[] parameters)`

### Testing & Quality

- **Test Suite**: Expanded from 88 to 103 unit tests (+15 regression tests)
- **Regression Coverage**: 100% for all 25 fixed bugs (16 new + 9 previously closed)
- **Test Status**: ✅ 103/103 passing (0 failures)
- **New Test Files**: 7 new test files covering all feature areas
  - `tests/symbolProvider.test.ts` - Document symbol provider (8 tests)
  - `tests/hover.test.ts` - Hover provider string/comment exclusion (12 tests)
  - `tests/commentToggle.test.ts` - Comment toggling (5 tests)
  - `tests/diagnosticProvider.test.ts` - Diagnostic provider accuracy (10 tests)
  - `tests/referenceProvider.test.ts` - Reference provider (3 tests)
  - `tests/inlayHintsProvider.test.ts` - Inlay hints (1 test)
  - `tests/extension.test.ts` - Document selectors (1 test)

### Added

- **Mock Infrastructure**: Added `MockSymbolKind` and `MockDocumentSymbol` to test helpers
- **Document Selectors**: Canonical helper for both `file://` and `untitled://` schemes
- **Comment Controller**: Dedicated SSL-aware comment toggling command

### Documentation

- **Project Documentation**: Moved to `docs/project/` directory
  - Bug fix progress tracking
  - Testing verification reports
  - Regression test status
  - Completion summaries
- **Release Notes**: Detailed notes in `docs/releases/RELEASE_NOTES_v1.1.0.md`

### Upgrade Notes

**No Breaking Changes**: This is a pure bug fix release restoring correct behavior.

**Behavior Changes**:
1. `:RETURN` now indents inside control blocks (correct behavior)
2. String literals never modified by formatter (correct behavior)
3. Fewer false positive diagnostics
4. Language features work immediately in new files

**Recommended Actions**:
1. Re-save SSL files to apply corrected `:RETURN` indentation
2. Test untitled file workflow - IntelliSense should work immediately
3. Review disabled diagnostics - many false positives are now fixed

## [1.0.2] - 2025-11-15

### Added

- **Automatic Line Wrapping**: Comprehensive implementation of automatic line wrapping for long lines
  - Intelligently wraps lines exceeding the configured `ssl.format.wrapLength` (default: 90 characters)
  - Preserves logical structure and readability when breaking lines
  - Proper indentation for continuation lines

### Fixed

- **Comment Formatting**: Enhanced comment preservation during formatting
  - Fixed preservation of inline comments on the same line as code
  - Fixed preservation of spacing and indentation inside multi-line comments
  - Comments now maintain their position and formatting during code transformations

- **Diagnostics Improvements**: More accurate and cleaner diagnostic reporting
  - Fixed duplicate diagnostics for undeclared variables
  - Diagnostic ranges now exclude leading whitespace for clearer highlighting
  - Improved accuracy of diagnostic positioning

- **Symbol Recognition**: Better understanding of SSL language constructs
  - Fixed CLASS symbol tracking and nesting in document outline
  - CLASS 'Me' property access now properly recognized without false warnings
  - Multi-line expression continuation with logical operators (AND, OR, NOT) now correctly identified

## [1.0.1] - 2025-11-14

### Fixed

- **String Parsing**: Fixed incorrect escape sequence handling in string parsing and syntax highlighting
  - SSL does not support escape sequences - backslashes are literal characters, not escape characters
  - Removed incorrect `prevChar !== '\\'` check in `sslFormattingProvider.ts` that was treating backslashes as escape characters
  - Removed escape sequence patterns from TextMate grammar (`ssl.tmLanguage.json`) that were incorrectly highlighting `\s`, `\"`, etc. as escape sequences
  - A quote character always ends a string in SSL (e.g., `"\"` is a string containing a single backslash, followed by end-of-string)
  - String examples that now work correctly:
    - `"\"` - String containing a single backslash
    - `"\" for "/"` - Two separate strings: `"\"` and `"/"`
    - `"C:\string\"` - String containing `C:\string\` (backslashes are literal, quote ends the string)
    - `"test\"` - String containing `test\` (backslash is literal, quote ends the string)
  - Updated comments in `formatters.ts` and `sslFoldingProvider.ts` to clarify that SSL has no escape sequences

## [1.0.0] - 2025-11-14

### 🎉 Production Release

This marks the first production-ready release of the SSL VS Code extension. The extension now provides enterprise-grade language support with comprehensive testing, CI/CD automation, and cross-platform compatibility.

### 🚀 CI/CD & Infrastructure

- **GitHub Actions Workflows**: Automated testing on Ubuntu, Windows, and macOS with Node.js 18 & 20
- **CodeQL Security Scanning**: Weekly vulnerability analysis and security monitoring
- **Automated Publishing**: Streamlined releases to VS Code Marketplace
- **Package Optimization**: Reduced extension size from 524KB to 190KB (63% reduction)
- **Cross-Platform Testing**: Verified compatibility across all major operating systems

### 🧪 Testing & Quality Assurance

- **Comprehensive Test Suite**: 28 unit tests covering all major features
- **Mock VSCode API**: Isolated testing environment for reliable test execution
- **Style Guide Test Fixtures**: 21 test fixtures validating formatting rules
- **Test Coverage Documentation**: Detailed analysis of test coverage and gaps
- **Automated Test Scripts**: Scripts for format verification and comment preservation
- **Professional Logging System**: Structured logging with configurable levels (replaces console.log)

### 🎨 Enhanced Formatting

- **Operator Spacing Normalization**: Consistent spacing around all operators
- **Continuation Line Support**: Proper indentation for multi-line expressions
- **Multi-line Comment Handling**: Correct formatting within comment blocks
- **Multi-line String Support**: Improved handling of strings spanning multiple lines
- **Statement Splitting**: Automatic separation of multiple statements on one line
- **CASE/OTHERWISE Formatting**: Proper indentation for case statements
- **Configurable Tab Size**: Respects editor's tab size configuration
- **Comment Preservation**: Maintains comment positioning during formatting

### 🔍 Advanced Diagnostics

- **SQL Injection Detection**: Enhanced detection of non-parameterized queries
- **SQL Parameter Validation**: Validates that SQL parameters are declared variables
- **DoProc Parameter Checking**: Ensures correct parameter counts in procedure calls
- **Undeclared Variable Detection**: Identifies variables used before declaration
- **Scope-Aware Analysis**: Distinguishes between global and local variable scopes
- **Hungarian Notation Validation**: Enforces variable naming conventions
- **Block Depth Checking**: Warns about excessive nesting (configurable limit)
- **Parameter Count Validation**: Flags procedures with too many parameters

### 💡 IntelliSense Improvements

- **Enhanced DoProc Support**: Smart completion for procedure names in DoProc calls
- **Array Parameter Handling**: Proper signature help for array parameters
- **Inlay Hints Refresh**: Dynamic updates on cursor movement
- **Object Member Completion**: Completion after `:` for object properties
- **User-Defined Procedures**: Hover support for custom procedures
- **Built-in Classes**: Support for Email, SSLRegex, and other SSL classes
- **Extended Function Library**: Added ARRAYNEW, STR, GETLASTSSLERROR, and more

### 🏗️ Code Structure & Maintainability

- **Centralized Constants**: Organized language constants, patterns, and diagnostics
- **Modular Architecture**: Separated concerns into dedicated modules
- **Utility Functions**: Reusable formatting and validation utilities
- **Type Safety**: Improved TypeScript type definitions
- **Code Documentation**: Comprehensive inline documentation
- **Pattern Library**: Centralized regex patterns for consistent parsing

### 📚 Documentation

- **CI/CD Setup Guide**: Complete guide for GitHub Actions workflows
- **Test Suite Documentation**: Comprehensive test documentation and guides
- **Style Guide Integration**: Full integration with SSL Style Guide
- **Developer Documentation**: Architecture and contribution guidelines
- **Quick Start Guides**: Easy onboarding for new contributors

### 🐛 Bug Fixes

- **Multi-line Comment Detection**: Fixed comment boundary detection in references
- **:DEFAULT Syntax**: Corrected parameter separator syntax
- **:ENDCLASS Recognition**: Fixed class end detection
- **Import Paths**: Resolved module import issues
- **Comment Indentation**: Fixed indentation within comment blocks
- **Line Ending Compatibility**: Normalized line endings for cross-platform tests
- **Windows PATH Issues**: Fixed NODE_OPTIONS for Windows compatibility

### 🔧 Configuration

All existing configuration options remain available with improved defaults:

- `ssl.trace.server`: Enable logging output (off/messages/verbose)
- `ssl.format.*`: Comprehensive formatting options
- `ssl.naming.*`: Hungarian notation validation settings
- `ssl.styleGuide.*`: Code quality and style enforcement
- `ssl.security.*`: SQL injection prevention settings
- `ssl.intellisense.*`: IntelliSense and code intelligence features

### 📦 Package Contents

- **Extension Size**: 190KB (optimized)
- **Supported Files**: `.ssl`, `.srvscr`, `.ds`, `.ssl.txt`, `.ds.txt`
- **VS Code Version**: ^1.105.0+
- **Node.js Support**: 18.x, 20.x

---

## [0.4.0] - 2025-11-12

### Added

- **Workspace Symbol Search** (`Ctrl+T`): Search for procedures, classes, and regions across entire workspace
- **Document Highlight**: Automatic highlighting of symbol occurrences with read/write/definition distinction
- **Call Hierarchy**: Visual procedure call tree showing incoming and outgoing calls
- **Inlay Hints** (Experimental): Parameter name hints displayed inline in function calls
- **Configuration**:
  - `ssl.intellisense.inlayHints.enabled`: Enable inlay hints (default: false)
  - `ssl.intellisense.inlayHints.parameterNames`: Show parameter names (default: false)

### Changed

- Enhanced workspace-wide features for multi-file projects
- Improved symbol recognition across different file types

## [0.3.0] - 2025-11-12

### Added

- **Navigation & Code Intelligence**:
  - Go to Definition (F12) for procedures and variables
  - Find All References (Shift+F12) for symbols
  - Rename Symbol (F2) with Hungarian notation validation
  - Peek Definition (Alt+F12) for inline preview
- **Signature Help**: Parameter hints while typing function calls
- **CodeLens**: Reference counts displayed above procedures
- **Code Actions & Quick Fixes**:
  - Add missing semicolon
  - Fix keyword casing to UPPERCASE
  - Add missing :OTHERWISE clause to CASE statements
  - Lightbulb menu for quick access
- **Configuration**:
  - `ssl.intellisense.codeLens.enabled`: Toggle CodeLens display
  - `ssl.intellisense.signatureHelp.enabled`: Toggle signature help

### Changed

- Enhanced extension activation with all language features
- Improved README with navigation and quick fix documentation

## [0.2.0] - 2025-11-12

### Added

- **Enhanced TextMate Grammar**: Comprehensive SSL v11 syntax support
- **Code Formatting**: Full document and range formatting
  - Keyword casing normalization (UPPERCASE by default)
  - Built-in function casing (PascalCase by default)
  - Operator spacing normalization
  - Configurable indentation (tab/space)
  - Format on save support
- **IntelliSense Support**:
  - Code completion for keywords, functions, and snippets
  - Parameter hints for built-in functions
  - Smart code snippets (procedures, loops, error handling)
- **Hover Information**: Documentation on hover for keywords and functions
- **Document Symbols**: Outline view and breadcrumb navigation
- **Code Quality Diagnostics**:
  - Block depth checking
  - Parameter count validation
  - Hungarian notation validation
  - SQL injection prevention warnings
  - Missing semicolon detection
  - CASE statement completeness checking
- **Extended File Support**: `.srvscr`, `.ds`, `.ds.txt` extensions
- **Comprehensive Configuration**: 15+ customizable settings
- **SSL Style Guide Integration**: Based on SSL v11 style guide

### Changed

- Enhanced folding provider with better block detection
- Improved language configuration with auto-closing pairs
- Updated README with comprehensive documentation

## [0.1.0] - 2024-10-10

### Added

- Initial release
- Syntax highlighting for SSL files
- Code folding for SSL-specific constructs
- Special highlighting for folds in the minimap
- Basic language configuration

---

## Upgrade Notes

### Upgrading to 1.0.0

**Breaking Changes**: None. All existing configurations and features remain compatible.

**Recommended Actions**:
1. Review logging configuration: `ssl.trace.server` for debugging
2. Enable automated testing in your development workflow
3. Consider enabling format-on-save: `ssl.format.formatOnSave`

**New Features to Try**:
- Run tests locally: `npm run test:unit`
- Create VSIX package: `npm run package`
- View CI results on GitHub Actions

### Support

For issues, feature requests, or questions:
- [GitHub Issues](https://github.com/mahoskye/vs-code-ssl-formatter/issues)
- [GitHub Repository](https://github.com/mahoskye/vs-code-ssl-formatter)

---

<!-- Release links. Versions without one were never tagged: 1.20.0, 1.14.0, 1.9.1, 1.8.0, 1.7.0, 1.6.0, 1.5.1, 1.5.0, 1.4.0, 1.3.1, 1.3.0, 1.2.5, 1.1.0, 0.4.0, 0.1.0. -->
[Unreleased]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.29.0...HEAD
[1.29.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.28.0...v1.29.0
[1.28.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.27.1...v1.28.0
[1.27.1]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.27.0...v1.27.1
[1.27.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.26.0...v1.27.0
[1.26.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.25.2...v1.26.0
[1.25.2]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.25.1...v1.25.2
[1.25.1]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.25.0...v1.25.1
[1.25.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.24.0...v1.25.0
[1.24.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.23.0...v1.24.0
[1.23.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.22.0...v1.23.0
[1.22.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.21.0...v1.22.0
[1.21.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.19.0...v1.21.0
[1.19.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.18.0...v1.19.0
[1.18.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.17.0...v1.18.0
[1.17.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.16.0...v1.17.0
[1.16.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.15.1...v1.16.0
[1.15.1]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.15.0...v1.15.1
[1.15.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.13.0...v1.15.0
[1.13.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.12.0...v1.13.0
[1.12.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.11.0...v1.12.0
[1.11.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.10.7...v1.11.0
[1.10.7]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.10.6...v1.10.7
[1.10.6]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.10.5...v1.10.6
[1.10.5]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.10.4...v1.10.5
[1.10.4]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.10.3...v1.10.4
[1.10.3]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.10.2...v1.10.3
[1.10.2]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.10.1...v1.10.2
[1.10.1]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.10.0...v1.10.1
[1.10.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.9.0...v1.10.0
[1.9.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.3.3...v1.9.0
[1.3.3]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.3.2...v1.3.3
[1.3.2]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.2.4...v1.3.2
[1.2.4]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.2.3...v1.2.4
[1.2.3]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.2.2...v1.2.3
[1.2.2]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.2.0...v1.2.2
[1.2.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.0.2...v1.2.0
[1.0.2]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.0.1...v1.0.2
[1.0.1]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v1.0.0...v1.0.1
[1.0.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v0.3.0...v1.0.0
[0.3.0]: https://github.com/mahoskye/vs-code-ssl-formatter/compare/v0.2.0...v0.3.0
[0.2.0]: https://github.com/mahoskye/vs-code-ssl-formatter/releases/tag/v0.2.0
