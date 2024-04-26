import { TMGrammarScope, regex } from "@vscode-devkit/grammar";
import { IDENT } from "./identifiers";

export const preprocessor: TMGrammarScope = {
	patterns: [
		{
			name: "meta.preprocessor.conditional.wgsl",
			match: regex`/(#(ifn?def))\s+(${IDENT})/`,
			captures: {
				1: { name: "keyword.control.directive.$2.wgsl" },
				3: { name: "entity.name.function.preprocessor.wgsl" },
			},
		},
		{
			name: "meta.preprocessor.conditional.wgsl",
			begin: /#if\b/,
			beginCaptures: {
				0: { name: "keyword.control.directive.if.wgsl" },
			},
			end: /(?=$)/,
			patterns: [
				{
					match: /[_A-Z][_A-Z0-9]*/,
					name: "entity.name.function.preprocessor.wgsl",
				},
				{
					include: "source.wgsl",
				},
			],
		},
		{
			match: /#(else|endif)\b/,
			name: "meta.preprocessor.conditional.wgsl keyword.control.directive.$1",
		},
		{
			name: "meta.preprocessor.interpolation.wgsl",
			begin: /#\{/,
			beginCaptures: {
				0: { name: "punctuation.definition.template-expression.begin.wgsl" },
			},
			end: /\}/,
			endCaptures: {
				0: { name: "punctuation.definition.template-expression.end.wgsl" },
			},
			patterns: [
				{
					match: /[_A-Z][_A-Z0-9]*/,
					name: "entity.name.function.preprocessor.wgsl",
				},
				{
					include: "source.wgsl",
				},
			],
		},
	],
};
