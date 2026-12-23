import { describe, it } from "mocha";
import { expect } from "chai";
import * as vscode from "vscode";
import { SSLCallHierarchyProvider } from "../src/sslCallHierarchyProvider";

describe("SSLCallHierarchyProvider", () => {
	const token = new vscode.CancellationTokenSource().token;

	async function openDoc(content: string): Promise<vscode.TextDocument> {
		return vscode.workspace.openTextDocument({
			language: "ssl",
			content,
			fileName: `/call-hierarchy-${Math.random()}.ssl`
		} as any);
	}

	it("terminates on an unclosed :PROCEDURE at EOF (no infinite loop)", async () => {
		const doc = await openDoc(":PROCEDURE Unclosed;\n\t:RETURN 1;\n");
		const provider = new SSLCallHierarchyProvider();
		const item = provider.prepareCallHierarchy(doc, new vscode.Position(0, 11), token);
		expect(item).to.exist;
		expect(item!.name).to.equal("Unclosed");
		expect(item!.range.start.line).to.equal(0);
		expect(item!.range.end.line).to.equal(2);
	});

	it("terminates on adjacent :PROCEDURE headers without :ENDPROC", async () => {
		const doc = await openDoc(":PROCEDURE First;\n:PROCEDURE Second;\n\t:RETURN 1;\n:ENDPROC;\n");
		const provider = new SSLCallHierarchyProvider();

		const first = provider.prepareCallHierarchy(doc, new vscode.Position(0, 11), token);
		expect(first).to.exist;
		expect(first!.name).to.equal("First");
		expect(first!.range.end.line).to.equal(0);

		const second = provider.prepareCallHierarchy(doc, new vscode.Position(1, 11), token);
		expect(second).to.exist;
		expect(second!.name).to.equal("Second");
		expect(second!.range.start.line).to.equal(1);
		expect(second!.range.end.line).to.equal(3);
	});

	it("locates selectionRange on the actual procedure name when it is a substring of :PROCEDURE", async () => {
		const doc = await openDoc(":PROCEDURE PRO;\n\t:RETURN 1;\n:ENDPROC;\n");
		const provider = new SSLCallHierarchyProvider();
		const item = provider.prepareCallHierarchy(doc, new vscode.Position(0, 12), token);
		expect(item).to.exist;
		expect(item!.selectionRange.start.character).to.equal(11);
		expect(item!.selectionRange.end.character).to.equal(14);
	});

	it("tracks incoming and outgoing DoProc, bracket DoProc, ExecFunction, and nested method calls", async () => {
		const doc = await openDoc([
			":PROCEDURE Caller;",
			"\tDoProc(\"Callee\", {1});",
			"\tDoProc([Callee]);",
			"\tExecFunction('Callee');",
			"\tUpper(Me:Helper());",
			":ENDPROC;",
			"",
			":PROCEDURE Callee;",
			"\t:RETURN 1;",
			":ENDPROC;",
			"",
			":PROCEDURE Helper;",
			"\t:RETURN \"ok\";",
			":ENDPROC;",
			""
		].join("\n"));
		const provider = new SSLCallHierarchyProvider();

		const callerItem = provider.prepareCallHierarchy(doc, new vscode.Position(0, 12), token)!;
		expect(callerItem).to.exist;

		const outgoing = provider.provideCallHierarchyOutgoingCalls(callerItem, token);
		const outgoingNames = outgoing.map(o => o.to.name).sort();
		expect(outgoingNames).to.deep.equal(["Callee", "Helper"]);
		const calleeOut = outgoing.find(o => o.to.name === "Callee")!;
		expect(calleeOut.fromRanges.length).to.equal(3);

		const calleeItem = provider.prepareCallHierarchy(doc, new vscode.Position(7, 12), token)!;
		const incoming = provider.provideCallHierarchyIncomingCalls(calleeItem, token);
		expect(incoming.length).to.equal(1);
		expect(incoming[0].from.name).to.equal("Caller");
		expect(incoming[0].fromRanges.length).to.equal(3);
	});

	it("ignores calls and fake procedures inside comments, strings, :REGION, and :BEGININLINECODE", async () => {
		const doc = await openDoc([
			":PROCEDURE Caller;",
			"\t/* don't call Callee() or DoProc(\"Callee\");",
			"\tsText := \"DoProc('Callee')\";",
			"\t:REGION RawBlock;",
			"\t:PROCEDURE FakeInRegion;",
			"\tDoProc(\"Callee\");",
			"\t:ENDREGION;",
			"\t:BEGININLINECODE SqlBlock;",
			"\t:PROCEDURE FakeInInline;",
			"\tSELECT 'unclosed",
			"\tDoProc(\"Callee\");",
			"\t:ENDINLINECODE;",
			"\tDoProc(\"RealTarget\");",
			":ENDPROC;",
			"",
			":PROCEDURE Callee;",
			"\t:RETURN 1;",
			":ENDPROC;",
			"",
			":PROCEDURE RealTarget;",
			"\t:RETURN 2;",
			":ENDPROC;",
			""
		].join("\n"));
		const provider = new SSLCallHierarchyProvider();

		expect(provider.prepareCallHierarchy(doc, new vscode.Position(4, 15), token)).to.be.undefined;
		expect(provider.prepareCallHierarchy(doc, new vscode.Position(8, 15), token)).to.be.undefined;

		const callerItem = provider.prepareCallHierarchy(doc, new vscode.Position(0, 12), token)!;
		const outgoing = provider.provideCallHierarchyOutgoingCalls(callerItem, token);
		expect(outgoing.map(o => o.to.name)).to.deep.equal(["RealTarget"]);

		const calleeItem = provider.prepareCallHierarchy(doc, new vscode.Position(15, 12), token)!;
		expect(provider.provideCallHierarchyIncomingCalls(calleeItem, token)).to.deep.equal([]);
	});

	it("handles comment text before :PROCEDURE on same line, newline :ENDINLINECODE;, bare :ENDREGION, and rejects DoProc concatenation", async () => {
		const doc = await openDoc([
			":REGION Notes;",
			":ENDREGION without semicolon",
			":PROCEDURE FakeProc;",
			":ENDPROC;",
			":ENDREGION;",
			":BEGININLINECODE Q;",
			"SELECT 1",
			":ENDINLINECODE",
			";",
			"/* comment",
			"   Helper() ; :PROCEDURE Caller;",
			'\tDoProc("Helper" + sSuffix);',
			"\t:RETURN 1;",
			":ENDPROC;",
			"",
			":PROCEDURE Helper;",
			"\t:RETURN 2;",
			":ENDPROC;",
			""
		].join("\n"));
		const provider = new SSLCallHierarchyProvider();

		expect(provider.prepareCallHierarchy(doc, new vscode.Position(2, 12), token)).to.be.undefined;

		const callerItem = provider.prepareCallHierarchy(doc, new vscode.Position(10, 26), token)!;
		expect(callerItem).to.exist;
		expect(callerItem.name).to.equal("Caller");
		expect(provider.provideCallHierarchyOutgoingCalls(callerItem, token)).to.deep.equal([]);
	});
});
