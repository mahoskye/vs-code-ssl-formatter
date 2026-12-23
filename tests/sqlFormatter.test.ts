import { describe, it } from "mocha";
import { expect } from "chai";
import * as vscode from "vscode";
import { SqlLexer } from "../src/parsing/sqlLexer";
import { SqlFormatter, normalizeSqlStyle, type SqlFormattingOptions } from "../src/formatting/sqlFormatter";
import { detectSqlContext, findSqlStringInLine, looksLikeSql } from "../src/parsing/sqlContext";

describe("SqlLexer & SqlFormatter", () => {
	function format(sql: string, overrides: Partial<SqlFormattingOptions> = {}): string {
		const options: SqlFormattingOptions = {
			wrapLength: 90,
			insertSpaces: true,
			tabSize: 4,
			keywordCase: "upper",
			identifierCase: "preserve",
			indentSpaces: 4,
			style: "canonicalCompact",
			...overrides
		};
		const tokens = new SqlLexer(sql).tokenize();
		return new SqlFormatter(options).formatSqlTokens(tokens, "", 0);
	}

	it("preserves SQL line comments and block/optimizer-hint comments without dropping text", () => {
		const input = "SELECT /*+ INDEX(t idx) */ UserName -- fetch user\nFROM SampleItems WHERE Id = @nId";
		const out = format(input);
		expect(out).to.include("/*+ INDEX(t idx) */");
		expect(out).to.include("-- fetch user\n");
		expect(out).to.include("FROM SampleItems");
	});

	it("preserves identifier casing by default and never lowercases @Param names", () => {
		const input = "select UserName, OrderTotal from SampleItems where Id = @nOrderId";
		const preserved = format(input, { identifierCase: "preserve" });
		expect(preserved).to.include("UserName");
		expect(preserved).to.include("OrderTotal");
		expect(preserved).to.include("SampleItems");
		expect(preserved).to.include("@nOrderId");

		const lowered = format(input, { identifierCase: "lower" });
		expect(lowered).to.include("username");
		expect(lowered).to.include("sampleitems");
		expect(lowered).to.include("@nOrderId");

		const uppered = format(input, { identifierCase: "upper" });
		expect(uppered).to.include("USERNAME");
		expect(uppered).to.include("SAMPLEITEMS");
		expect(uppered).to.include("@nOrderId");
	});

	it("does not line-break before LEFT(...) / RIGHT(...) string functions while still breaking LEFT JOIN", () => {
		const funcSql = "SELECT LEFT(UserName, 3), RIGHT(Code, 2) FROM SampleItems WHERE Active = 1";
		const out = format(funcSql);
		expect(out).to.match(/SELECT LEFT\(UserName, 3\), RIGHT\(Code, 2\)/);

		const joinSql = "SELECT a.Id FROM Orders a LEFT JOIN Items b ON a.Id = b.OrderId";
		const joinOut = format(joinSql);
		expect(joinOut).to.include("\nLEFT JOIN Items b");
	});

	it("preserves binary minus spacing (Total - 1) while keeping unary -1 compact", () => {
		const sql = "SELECT Total - 1, Bonus + 2 FROM SampleItems WHERE Delta = -1 AND Margin = +5";
		const out = format(sql);
		expect(out).to.include("Total - 1");
		expect(out).to.include("Bonus + 2");
		expect(out).to.include("= -1");
		expect(out).to.include("= +5");
	});

	it("honors tab indentation when indentSpaces is undefined and insertSpaces is false", () => {
		const sql = "SELECT Id FROM SampleItems WHERE Active = 1 AND Deleted = 0";
		const tabbed = format(sql, { indentSpaces: undefined, insertSpaces: false, tabSize: 4 });
		expect(tabbed).to.include("\n\tAND Deleted = 0");

		const spaced2 = format(sql, { indentSpaces: undefined, insertSpaces: true, tabSize: 2 });
		expect(spaced2).to.include("\n  AND Deleted = 0");
	});

	it("formats expanded style with each SELECT column on its own line", () => {
		const sql = "SELECT Id, UserName, Email FROM SampleItems WHERE Active = 1";
		const expanded = format(sql, { style: "expanded" });
		expect(expanded).to.equal("SELECT\n    Id,\n    UserName,\n    Email\nFROM SampleItems\nWHERE Active = 1");

		const compact = format(sql, { style: "canonicalCompact" });
		expect(compact).to.not.equal(expanded);
	});

	it("keeps @Param names matching SQL keywords (@Order, @Select, @From) atomic and preserves casing", () => {
		const sql = "SELECT Id FROM Items WHERE CreatedAt >= @Order AND Status = @Select AND Kind = @From";
		for (const identifierCase of ["preserve", "lower", "upper"] as const) {
			const out = format(sql, { identifierCase });
			expect(out, identifierCase).to.include(">= @Order");
			expect(out, identifierCase).to.include("= @Select");
			expect(out, identifierCase).to.include("= @From");
			expect(out, identifierCase).to.not.include("@\n");
		}
	});

	it("does not prematurely close SQL block comments on /*/", () => {
		const sql = "SELECT /*/ not closed yet */ Id FROM Items";
		const out = format(sql);
		expect(out).to.include("/*/ not closed yet */");
	});

	it("disables line wrapping when wrapLength is 0", () => {
		const sql = "SELECT ColAlpha, ColBravo, ColCharlie, ColDelta, ColEcho, ColFoxtrot, ColGolf, ColHotel, ColIndia FROM SampleItems";
		const out = format(sql, { wrapLength: 0, style: "canonicalCompact" });
		const selectLine = out.split("\n")[0];
		expect(selectLine).to.include("ColAlpha");
		expect(selectLine).to.include("ColIndia");
	});

	it("preserves T-SQL [Bracketed Identifiers] atomically with spacing and verbatim interior casing", () => {
		const sql = "SELECT [First Name], [Order Date], [UserName] AS [Display Name] FROM [dbo].[Order Details] WHERE [Order] = 1 AND [Select] = 2";
		for (const identifierCase of ["preserve", "lower", "upper"] as const) {
			for (const keywordCase of ["upper", "lower"] as const) {
				const out = format(sql, { identifierCase, keywordCase });
				expect(out, `${identifierCase}/${keywordCase}`).to.include("[First Name]");
				expect(out, `${identifierCase}/${keywordCase}`).to.include("[Order Date]");
				expect(out, `${identifierCase}/${keywordCase}`).to.include("[UserName]");
				expect(out, `${identifierCase}/${keywordCase}`).to.include("[Display Name]");
				expect(out, `${identifierCase}/${keywordCase}`).to.include("[dbo].[Order Details]");
				expect(out, `${identifierCase}/${keywordCase}`).to.include("[Order] = 1");
				expect(out, `${identifierCase}/${keywordCase}`).to.include("[Select] = 2");
				expect(out, `${identifierCase}/${keywordCase}`).to.match(/\bSELECT \[First Name\]/i);
				expect(out, `${identifierCase}/${keywordCase}`).to.match(/\[UserName\] AS \[Display Name\]/i);
				expect(out, `${identifierCase}/${keywordCase}`).to.match(/\bFROM \[dbo\]\.\[Order Details\]/i);
			}
		}
		// Supports escaped `]]` inside bracketed identifiers and binary minus after delimited identifiers
		const escaped = format("SELECT [Col]]Name], [Total] - 1, \"Total\" - 1 FROM [Orders]");
		expect(escaped).to.include("SELECT [Col]]Name], [Total] - 1, \"Total\" - 1");
		expect(escaped).to.include("FROM [Orders]");

		// Wraps long [Bracketed Identifier] lines cleanly without splitting schema-qualified [dbo].[Order Details] across `.`
		const wrapped = format(
			"SELECT [First Column], [Second Column], [dbo].[Order Details].[Unit Price] FROM [dbo].[Order Details]",
			{ wrapLength: 40, style: "canonicalCompact" }
		);
		expect(wrapped).to.include("[dbo].[Order Details].[Unit Price]");
		expect(wrapped).to.include("FROM [dbo].[Order Details]");
		expect(wrapped).to.not.match(/\.\n/);
		expect(wrapped.split("\n").length).to.be.greaterThan(2);
	});

	it("preserves SQL Server N'...' Unicode literals and ODBC { ... } escapes atomically", () => {
		const unicodeSql = "SELECT N'Hello', n'World', N'', N'''', N'It''s' FROM Items WHERE colN IN('abc') AND Name = N'Test'";
		for (const identifierCase of ["preserve", "lower", "upper"] as const) {
			for (const keywordCase of ["upper", "lower", "title"] as const) {
				const out = format(unicodeSql, { identifierCase, keywordCase });
				expect(out, `${identifierCase}/${keywordCase}`).to.include("N'Hello', n'World', N'', N'''', N'It''s'");
				expect(out, `${identifierCase}/${keywordCase}`).to.include("= N'Test'");
				expect(out, `${identifierCase}/${keywordCase}`).to.not.include("N '");
				expect(out, `${identifierCase}/${keywordCase}`).to.not.include("n '");
			}
		}

		const odbcSql = "SELECT { d '2026-01-01' }, { fn LEFT([Col}Name], 3) }, { fn CONCAT('a}b', 'It''s } ok') }, { oj A LEFT OUTER JOIN { d '2026-01-01' } } FROM Items WHERE Id = 1";
		for (const identifierCase of ["preserve", "lower", "upper"] as const) {
			for (const keywordCase of ["upper", "lower", "title"] as const) {
				const out = format(odbcSql, { identifierCase, keywordCase });
				expect(out, `${identifierCase}/${keywordCase}`).to.include("{ d '2026-01-01' }");
				expect(out, `${identifierCase}/${keywordCase}`).to.include("{ fn LEFT([Col}Name], 3) }");
				expect(out, `${identifierCase}/${keywordCase}`).to.include("{ fn CONCAT('a}b', 'It''s } ok') }");
				expect(out, `${identifierCase}/${keywordCase}`).to.include("{ oj A LEFT OUTER JOIN { d '2026-01-01' } }");
			}
		}
	});

	it("preserves tab base indentation and counts tab visual width accurately", () => {
		const tokens = new SqlLexer("SELECT Id, Name FROM Items WHERE Active = 1 AND Deleted = 0").tokenize();
		const formatter = new SqlFormatter({
			wrapLength: 90,
			insertSpaces: false,
			tabSize: 4,
			indentSpaces: 4,
			style: "canonicalCompact"
		});
		const out = formatter.formatSqlTokens(tokens, "", 2, "\t\t");
		expect(out).to.equal("SELECT Id, Name\n\t\tFROM Items\n\t\tWHERE Active = 1\n\t\t    AND Deleted = 0");

		// Prove visualWidth uses tabSize when deciding wrap thresholds
		const longTokens = new SqlLexer("SELECT AlphaCol, BetaCol, GammaCol FROM Items").tokenize();
		const outTab4 = new SqlFormatter({
			wrapLength: 44,
			insertSpaces: false,
			tabSize: 4,
			indentSpaces: 4,
			style: "canonicalCompact"
		}).formatSqlTokens(longTokens, "", 2, "\t\t");
		const outTab8 = new SqlFormatter({
			wrapLength: 44,
			insertSpaces: false,
			tabSize: 8,
			indentSpaces: 4,
			style: "canonicalCompact"
		}).formatSqlTokens(longTokens, "", 2, "\t\t");
		expect(outTab8.split("\n").length).to.be.greaterThan(outTab4.split("\n").length);
	});

	it("clamps invalid negative/zero/NaN/fractional indentSpaces and tabSize and normalizes SQL styles safely", () => {
		const negIndent = format("SELECT Id FROM Items WHERE Active = 1 AND Deleted = 0", {
			indentSpaces: -2,
			tabSize: 0
		});
		expect(negIndent).to.include("\n    AND Deleted = 0");

		const negTab = format("SELECT Id FROM Items WHERE Active = 1 AND Deleted = 0", {
			indentSpaces: undefined,
			insertSpaces: true,
			tabSize: -4
		});
		expect(negTab).to.include("\n    AND Deleted = 0");

		const nanIndent = format("SELECT Id FROM Items WHERE Active = 1 AND Deleted = 0", {
			indentSpaces: Number.NaN,
			tabSize: Number.NaN
		});
		expect(nanIndent).to.include("\n    AND Deleted = 0");

		const fracIndent = format("SELECT Id FROM Items WHERE Active = 1 AND Deleted = 0", {
			indentSpaces: 2.9,
			tabSize: 4
		});
		expect(fracIndent).to.include("\n  AND Deleted = 0");

		expect(normalizeSqlStyle("standard")).to.equal("standard");
		expect(normalizeSqlStyle("canonicalCompact")).to.equal("canonicalCompact");
		expect(normalizeSqlStyle("expanded")).to.equal("expanded");
		expect(normalizeSqlStyle("compact")).to.equal("canonicalCompact");
		expect(normalizeSqlStyle("hangingOperators")).to.equal("canonicalCompact");
		expect(normalizeSqlStyle("")).to.equal("canonicalCompact");
		expect(normalizeSqlStyle(undefined)).to.equal("canonicalCompact");
	});

	it("treats OUTER as a SQL keyword and join modifier across identifierCase settings", () => {
		const out = format("SELECT a.Id FROM Orders a LEFT OUTER JOIN Users b ON a.UserId = b.Id", {
			keywordCase: "upper",
			identifierCase: "lower"
		});
		expect(out).to.include("\nLEFT OUTER JOIN users b");
		expect(out).to.not.include("LEFT outer JOIN");
	});
});

describe("sqlContext edge cases", () => {
	it("requires word boundaries and unquoted/unbracketed SQL keywords in looksLikeSql", () => {
		expect(looksLikeSql("SELECTION")).to.be.false;
		expect(looksLikeSql("UPDATED_AT")).to.be.false;
		expect(looksLikeSql('"SELECT Id FROM Items" + " WHERE Active = 1"')).to.be.false;
		expect(looksLikeSql("sMsg := 'Please SELECT an item'")).to.be.false;
		expect(looksLikeSql("sSql := [SELECT [Id] FROM [Items]];")).to.be.false;
		expect(looksLikeSql("[SELECT [Id] FROM [Items]] + [ WHERE Active = 1]")).to.be.false;
		expect(looksLikeSql('SQLExecute([SELECT [Id] FROM [Items]] + [ WHERE Active = 1], "DATA");')).to.be.false;
		expect(looksLikeSql("SELECT id FROM items")).to.be.true;
		expect(looksLikeSql("SELECT [Id] FROM [Items]")).to.be.true;
		expect(looksLikeSql("SELECT [Col]]Name] FROM [Orders]")).to.be.true;
	});

	it("extracts only the first SQL argument from multi-argument SQL function calls and rejects multi-statement/concatenated selections", () => {
		const multiArg = detectSqlContext('SQLExecute("SELECT Id, Name FROM Items WHERE Active = 1", "DATA");');
		expect(multiArg.type).to.equal("function");
		expect(multiArg.content).to.equal("SELECT Id, Name FROM Items WHERE Active = 1");
		expect(multiArg.prefix).to.equal('SQLExecute("');
		expect(multiArg.suffix).to.equal('", "DATA");');

		const nestedArg = detectSqlContext('RunSQL("SELECT Id FROM Items", aParams, GetDb());');
		expect(nestedArg.type).to.equal("function");
		expect(nestedArg.content).to.equal("SELECT Id FROM Items");
		expect(nestedArg.suffix).to.equal('", aParams, GetDb());');

		const twoStmts = detectSqlContext('SQLExecute("SELECT Id FROM Items", "DATA"); nLen := Len(aRows);');
		expect(twoStmts.type).to.equal("raw");
		expect(looksLikeSql(twoStmts.content)).to.be.false;

		const concat = detectSqlContext('"SELECT Id FROM Items" + " WHERE Active = 1"');
		expect(concat.type).to.equal("raw");
		expect(looksLikeSql(concat.content)).to.be.false;
	});

	it("preserves leading indentation in prefix for full-line raw SQL selections without double-indenting partial selections", () => {
		const fullLine = detectSqlContext("\t\tSELECT Id, Name FROM Items WHERE Active = 1");
		expect(fullLine.type).to.equal("raw");
		expect(fullLine.prefix).to.equal("\t\t");
		expect(fullLine.content).to.equal("SELECT Id, Name FROM Items WHERE Active = 1");

		const formattedFull = fullLine.prefix + new SqlFormatter({
			wrapLength: 90,
			insertSpaces: false,
			tabSize: 4,
			indentSpaces: 4,
			style: "canonicalCompact"
		}).formatSqlTokens(new SqlLexer(fullLine.content).tokenize(), "", 2, "\t\t");
		expect(formattedFull).to.equal("\t\tSELECT Id, Name\n\t\tFROM Items\n\t\tWHERE Active = 1");

		const partial = detectSqlContext("SELECT Id, Name FROM Items WHERE Active = 1");
		expect(partial.type).to.equal("raw");
		expect(partial.prefix).to.equal("");
		const formattedPartial = partial.prefix + new SqlFormatter({
			wrapLength: 90,
			insertSpaces: false,
			tabSize: 4,
			indentSpaces: 4,
			style: "canonicalCompact"
		}).formatSqlTokens(new SqlLexer(partial.content).tokenize(), "", 2, "\t\t");
		expect(formattedPartial).to.equal("SELECT Id, Name\n\t\tFROM Items\n\t\tWHERE Active = 1");

		// Blank-line-prefixed raw selections (LF and CRLF) preserve blank lines + indent in prefix
		const lfLeading = detectSqlContext("\n\t\tSELECT Id, Name FROM Items");
		expect(lfLeading.type).to.equal("raw");
		expect(lfLeading.prefix).to.equal("\n\t\t");
		expect(lfLeading.content).to.equal("SELECT Id, Name FROM Items");

		const crlfLeading = detectSqlContext("\r\n\t\tSELECT Id, Name FROM Items");
		expect(crlfLeading.type).to.equal("raw");
		expect(crlfLeading.prefix).to.equal("\r\n\t\t");
		expect(crlfLeading.content).to.equal("SELECT Id, Name FROM Items");
	});

	it("detects bracket-delimited SQL function arguments", () => {
		const ctx = detectSqlContext("GetSSLDataset([SELECT Id FROM Items])");
		expect(ctx.type).to.equal("function");
		expect(ctx.quoteChar).to.equal("[");
		expect(ctx.content).to.equal("SELECT Id FROM Items");
		expect(ctx.prefix).to.equal("GetSSLDataset([");
		expect(ctx.suffix).to.equal("])");
	});

	it("finds double-quoted, single-quoted, and bracket SQL strings including nested T-SQL [Identifier] brackets", async () => {
		const doc = await vscode.workspace.openTextDocument({
			language: "ssl",
			content: [
				'a := GetSSLDataset("SELECT Id FROM Items");',
				"b := SQLExecute([SELECT [Name] FROM [Orders] WHERE Id = 1]);",
				"c := [SELECT [Name] FROM [Orders]];",
				'd := "SELECTION ONLY";'
			].join("\n"),
			fileName: `/sql-ctx-${Math.random()}.ssl`
		} as any);

		expect(findSqlStringInLine(doc, 0)?.content).to.equal('"SELECT Id FROM Items"');
		expect(findSqlStringInLine(doc, 1)?.content).to.equal("[SELECT [Name] FROM [Orders] WHERE Id = 1]");
		expect(findSqlStringInLine(doc, 2)?.content).to.equal("[SELECT [Name] FROM [Orders]]");
		expect(findSqlStringInLine(doc, 3)).to.be.null;
	});
});
