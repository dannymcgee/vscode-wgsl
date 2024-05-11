import CargoTestOptions from "@nxrs/cargo/src/executors/test/schema";

export default interface Options extends CargoTestOptions {
	/** Update the snapshots instead of failing if they don't match. */
	update?: boolean;
	/**
	 * When this is set, test cases with missing snapshots will fail instead of
	 * automatically creating a new snapshot. Primarily intended for CI/CD
	 * environments.
	 */
	neverCreateSnapshots?: boolean;
}
