import { ExtensionContext, LogOutputChannel, window } from "vscode";
import { LanguageClient } from "vscode-languageclient/node";

// prettier-ignore
class Context implements ExtensionContext {
	static instance?: Context;

	inner: ExtensionContext;
	client: LanguageClient;

	private _channel: LogOutputChannel;

	constructor(ctx: ExtensionContext, client: LanguageClient) {
		this.inner = ctx;
		this.client = client;
		this._channel = window.createOutputChannel("WGSL Language Client", { log: true });

		Context.instance = this;
	}

	get subscriptions() { return this.inner.subscriptions }
	get workspaceState() { return this.inner.workspaceState }
	get globalState() { return this.inner.globalState }
	get extensionUri() { return this.inner.extensionUri }
	get extensionPath() { return this.inner.extensionPath }
	get environmentVariableCollection() { return this.inner.environmentVariableCollection }
	get storageUri() { return this.inner.storageUri }
	/** @deprecated */
	get storagePath() { return this.inner.storagePath }
	get globalStorageUri() { return this.inner.globalStorageUri }
	/** @deprecated */
	get globalStoragePath() { return this.inner.globalStoragePath }
	get logUri() { return this.inner.logUri }
	/** @deprecated */
	get logPath() { return this.inner.logPath }
	get extensionMode() { return this.inner.extensionMode }
	get secrets() { return this.inner.secrets }
	get extension() { return this.inner.extension }

	get asAbsolutePath() { return this.inner.asAbsolutePath }

	append(value: string): void {
		this._channel.append(value);
	}

	appendLine(value: string): void {
		this._channel.appendLine(value);
	}

	trace(message: string, ...args: any[]): void {
		this._channel.trace(message, ...args);
	}

	debug(message: string, ...args: any[]): void {
		this._channel.debug(message, ...args);
	}

	info(message: string, ...args: any[]): void {
		this._channel.info(message, ...args);
	}

	warn(message: string, ...args: any[]): void {
		this._channel.warn(message, ...args);
	}

	error(error: string | Error, ...args: any[]): void {
		this._channel.error(error, ...args);
	}
}

namespace ctx {
	export function bootstrap(ctx: ExtensionContext, client: LanguageClient) {
		void new Context(ctx, client);
	}

	export function get() {
		return Context.instance;
	}

	export function trace(message: string, ...args: any[]): void {
		get()?.trace(message, ...args);
	}

	export function debug(message: string, ...args: any[]): void {
		get()?.debug(message, ...args);
	}

	export function info(message: string, ...args: any[]): void {
		get()?.info(message, ...args);
	}

	export function warn(message: string, ...args: any[]): void {
		get()?.warn(message, ...args);
	}

	export function error(error: string | Error, ...args: any[]): void {
		get()?.error(error, ...args);
	}
}

export default ctx;
