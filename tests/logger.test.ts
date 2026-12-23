import { describe, it, afterEach } from "mocha";
import { expect } from "chai";
import * as vscode from "vscode";
import { Logger } from "../src/utils/logger";

describe("Logger", () => {
	const origCreate = vscode.window.createOutputChannel;

	afterEach(() => {
		Logger.dispose();
		(vscode.window as any).createOutputChannel = origCreate;
		vscode.workspace.getConfiguration("ssl").update("trace.server", "off");
	});

	function setupLoggerWithSpy() {
		const entries: Array<{ level: string; text: string }> = [];
		(vscode.window as any).createOutputChannel = () => ({
			debug: (text: string) => entries.push({ level: "debug", text }),
			info: (text: string) => entries.push({ level: "info", text }),
			warn: (text: string) => entries.push({ level: "warn", text }),
			error: (text: string) => entries.push({ level: "error", text }),
			show: () => { },
			dispose: () => { }
		});
		Logger.initialize({ subscriptions: [] } as any);
		return entries;
	}

	it("still logs errors and warnings when ssl.trace.server is 'off', while gating info/debug", () => {
		vscode.workspace.getConfiguration("ssl").update("trace.server", "off");
		const entries = setupLoggerWithSpy();

		Logger.debug("debug msg");
		Logger.info("info msg");
		Logger.warn("warn msg");
		Logger.error("error msg");

		expect(entries).to.deep.equal([
			{ level: "warn", text: "warn msg" },
			{ level: "error", text: "error msg" }
		]);
	});

	it("logs info when ssl.trace.server is 'messages' and debug when 'verbose'", () => {
		vscode.workspace.getConfiguration("ssl").update("trace.server", "messages");
		const entries = setupLoggerWithSpy();

		Logger.debug("hidden");
		Logger.info("visible info");
		expect(entries).to.deep.equal([{ level: "info", text: "visible info" }]);

		vscode.workspace.getConfiguration("ssl").update("trace.server", "verbose");
		Logger.updateLogLevel();
		Logger.debug("visible debug");
		expect(entries[1]).to.deep.equal({ level: "debug", text: "visible debug" });
	});
});
