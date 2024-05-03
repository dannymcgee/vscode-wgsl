import { TMGrammarScope } from "@vscode-devkit/grammar";

export const comment: TMGrammarScope = {
	patterns: [
		{
			begin: /\/\//,
			beginCaptures: {
				0: { name: "punctuation.definition.comment.line.wgsl" },
			},
			end: /(?=$)/,
			name: "comment.line.wgsl",
		},
		{
			name: "comment.block.wgsl",
			begin: /\/\*/,
			beginCaptures: {
				0: { name: "punctuation.definition.comment.block.begin.wgsl" },
			},
			end: /\*\//,
			endCaptures: {
				0: { name: "punctuation.definition.comment.block.end.wgsl" },
			},
			patterns: [{ include: "#comment" }],
		},
	],
};
