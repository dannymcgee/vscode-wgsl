import { CargoSnapshotTestExecutorSchema } from "./schema";
import executor from "./executor";

const options: CargoSnapshotTestExecutorSchema = {};

describe("CargoSnapshotTest Executor", () => {
	it("can run", async () => {
		const output = await executor(options);
		expect(output.success).toBe(true);
	});
});
