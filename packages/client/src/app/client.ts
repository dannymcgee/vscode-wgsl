import * as cp from "child_process";
import * as path from "path";
import { regex } from "@vscode-devkit/grammar";
import { Uri, workspace } from "vscode";
import {
	DidChangeConfigurationNotification,
	LanguageClient,
	TransportKind,
} from "vscode-languageclient/node";

import { Configuration } from "./configuration";
import ctx from "./context";
import ext from "./extensions";
import { StringDecoder } from "string_decoder";

namespace client {
	export function create() {
		let exePath = path.join(__dirname, "./server");
		let exe = { command: exePath };

		// prettier-ignore
		let client = new LanguageClient("WGSL Language Server", {
			transport: TransportKind.stdio,
			run: exe,
			debug: exe,
		}, {
			documentSelector: [{ scheme: "file", language: "wgsl" }],
			synchronize: {
				fileEvents: workspace.createFileSystemWatcher("**/*.wgsl"),
			}
		});

		client.start().then(() => {
			const server = client["_serverProcess"] as cp.ChildProcess;

			const dateStamp = /[0-9]{4}-[0-9]{2}-[0-9]{2}/;
			const timeStamp = /[0-9]{2}:[0-9]{2}:[0-9]{2}\.[0-9]{3}/;
			const logPattern = regex`/^${dateStamp} ${timeStamp} +([A-Z]+) (.+)/`;

			const decoder = new StringDecoder("utf-8");

			server.stderr.on("data", (chunk: Buffer) => {
				let line = decoder.write(chunk);

				let match = line.match(logPattern);
				if (match) {
					let [, level, message] = match;
					switch (level) {
						case "TRACE": ctx.get()?.trace(message); break;
						case "DEBUG": ctx.get()?.debug(message); break;
						case "INFO": ctx.get()?.info(message); break;
						case "WARN": ctx.get()?.warn(message); break;
						case "ERROR": ctx.get()?.error(message); break;
						default: ctx.get()?.info(message);
					}
				} else {
					ctx.get()?.info(line);
				}
			});

			client.onNotification(ext.UNREAD_DEPENDENCY, async params => {
				let dependency = Uri.parse(params.dependency);
				// TODO: report error if path is invalid
				await workspace.openTextDocument(dependency);
			});

			ctx.get()?.subscriptions.push(
				workspace.onDidChangeConfiguration(change => {
					if (change.affectsConfiguration("wgsl")) {
						client.sendNotification(DidChangeConfigurationNotification.type, {
							settings: workspace.getConfiguration().get<Configuration>("wgsl"),
						});
					}
				})
			);
		});

		return client;
	}
}

export default client;
