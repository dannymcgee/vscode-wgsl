import { ExecutorContext } from "@nx/devkit";
import cargoTest from "@nxrs/cargo/src/executors/test/executor";

import CliOptions from "./schema";

export default async function (opts: CliOptions, ctx: ExecutorContext) {
	let options = { ...opts };
	mergeEnv(options);

	return cargoTest(options, ctx);
}

function mergeEnv(options: CliOptions): void {
	if (!options.update)
		delete options.update;

	if (!options.neverCreateSnapshots)
		delete options.neverCreateSnapshots;

	let env = "env" in options && options.env != null
		? options.env
		: {};

	if (options.update) {
		env["WGSL_UPDATE_SNAPSHOTS"] = "true";
		delete options.update;
	}

	if (options.neverCreateSnapshots) {
		env["WGSL_NEVER_CREATE_SNAPSHOTS"] = "true";
		delete options.neverCreateSnapshots;
	}

	options.env = env;
}
