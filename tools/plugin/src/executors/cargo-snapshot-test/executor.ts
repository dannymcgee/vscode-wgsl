import { ExecutorContext } from "@nx/devkit";
import cargoTest from "@nxrs/cargo/src/executors/test/executor";

import CliOptions from "./schema";

export default async function (opts: CliOptions, ctx: ExecutorContext) {
	const options = { ...opts };
	mergeEnv(options);

	return cargoTest(options, ctx);
}

function mergeEnv(options: CliOptions): void {
	if (!options.update) {
		delete options.update;
		return;
	}

	delete options.update;

	if ("env" in options && options.env != null) {
		options.env["WGSL_UPDATE_SNAPSHOTS"] = "true";
	} else {
		options.env = { WGSL_UPDATE_SNAPSHOTS: "true" };
	}
}
