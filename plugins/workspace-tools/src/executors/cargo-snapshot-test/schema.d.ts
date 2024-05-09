import CargoTestOptions from "@nxrs/cargo/src/executors/test/schema";

export default interface Options extends CargoTestOptions {
	/** Update the snapshots instead of failing if they don't match. */
	update?: boolean;
}
