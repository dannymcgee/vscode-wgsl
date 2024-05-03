import { TMGrammarScope } from "@vscode-devkit/grammar";

export const stringLiteral: TMGrammarScope = {
	name: "string.wgsl",
	begin: /"/,
	beginCaptures: {
		0: { name: "punctuation.definition.string.begin.wgsl" },
	},
	end: /(?<!\\)(")|\\\\(")/,
	endCaptures: {
		1: { name: "punctuation.definition.string.end.wgsl" },
		2: { name: "punctuation.definition.string.end.wgsl" },
	},
};

export const literal: TMGrammarScope = {
	patterns: [
		{
			include: "#stringLiteral",
		},
		{
			name: "meta.numeric.wgsl",
			match: /([0-9]*)(\.)([0-9]+)(?:([eE])([+-]?)([0-9]+))?([fhiu])?/,
			captures: {
				1: { name: "constant.numeric.wgsl" },
				2: { name: "keyword.operator.numeric.$2.wgsl" },
				3: { name: "constant.numeric.wgsl" },
				4: { name: "keyword.operator.numeric.e.wgsl" },
				5: { name: "keyword.operator.$5.wgsl" },
				6: { name: "constant.numeric.wgsl" },
				7: { name: "keyword.operator.numeric.$7.wgsl" },
			},
		},
		{
			name: "meta.numeric.wgsl",
			match: /([0-9]+)(\.)([0-9]*)(?:([eE])([+-]?)([0-9]+))?([fhiu])?/,
			captures: {
				1: { name: "constant.numeric.wgsl" },
				2: { name: "keyword.operator.numeric.$2.wgsl" },
				3: { name: "constant.numeric.wgsl" },
				4: { name: "keyword.operator.numeric.e.wgsl" },
				5: { name: "keyword.operator.$5.wgsl" },
				6: { name: "constant.numeric.wgsl" },
				7: { name: "keyword.operator.numeric.$7.wgsl" },
			},
		},
		{
			name: "meta.numeric.wgsl",
			match: /([0-9]+)([eE])([+-]?)([0-9]+)([fhiu])?/,
			captures: {
				1: { name: "constant.numeric.wgsl" },
				2: { name: "keyword.operator.numeric.e.wgsl" },
				3: { name: "keyword.operator.$3.wgsl" },
				4: { name: "constant.numeric.wgsl" },
				5: { name: "keyword.operator.numeric.$5.wgsl" },
			}
		},
		{
			name: "meta.numeric.wgsl",
			match: /(0)([xX])([0-9a-fA-F]+)([fhiu])?/,
			captures: {
				1: { name: "constant.numeric.wgsl" },
				2: { name: "keyword.operator.numeric.$2.wgsl" },
				3: { name: "constant.numeric.wgsl" },
				4: { name: "keyword.operator.numeric.$4.wgsl" },
			},
		},
		{
			name: "meta.numeric.wgsl",
			match: /([0-9]+)([fhiu])?/,
			captures: {
				1: { name: "constant.numeric.wgsl" },
				2: { name: "keyword.operator.numeric.wgsl" },
			},
		},
	],
};
