/* eslint-disable */
export default {
	displayName: "@wgsl/tools/plugin",
	preset: "../../jest.preset.js",
	transform: {
		"^.+\\.[tj]s$": ["ts-jest", { tsconfig: "<rootDir>/tsconfig.spec.json" }],
	},
	moduleFileExtensions: ["ts", "js", "html"],
	coverageDirectory: "../../coverage/tools/plugin",
};
