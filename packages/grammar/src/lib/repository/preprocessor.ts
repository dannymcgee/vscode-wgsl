import { TMGrammarScope, regex } from "@vscode-devkit/grammar";
import { IDENT } from "./identifiers";

export const preprocessor: TMGrammarScope = {
	patterns: [
		{
			name: "meta.preprocessor.conditional.wgsl",
			begin: /#(ifn?def)\b/,
			beginCaptures: {
				0: { name: "keyword.control.directive.$1.wgsl" },
			},
			end: /(?=$)/,
			patterns: [
				{
					match: IDENT,
					name: "entity.name.function.preprocessor.wgsl",
				},
				{
					include: "source.wgsl",
				},
			],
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
					match: IDENT,
					name: "entity.name.function.preprocessor.wgsl",
				},
				{
					include: "source.wgsl",
				},
			],
		},
		{
			name: "meta.preprocessor.define.wgsl",
			begin: /#define\b/,
			beginCaptures: {
				0: { name: "keyword.control.directive.define.wgsl" },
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
			begin: /#else\b/,
			beginCaptures: {
				0: { name: "meta.preprocessor.conditional.wgsl keyword.control.directive.else.wgsl" },
			},
			end: /(?=$)/,
			patterns: [
				{
					match: regex`/\b(ifn?def)\s+(${IDENT})/`,
					captures: {
						1: { name: "keyword.control.directive.$1.wgsl" },
						2: { name: "entity.name.function.preprocessor.wgsl" },
					},
				},
				{
					begin: /\bif\b/,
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
					include: "#comment",
				},
			],
		},
		{
			name: "meta.preprocessor.conditional.wgsl",
			match: /#endif\b/,
			captures: {
				0: { name: "keyword.control.directive.endif.wgsl" },
			},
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
		{
			name: "meta.preprocessor.interpolation.wgsl",
			match: regex`/(#)(${IDENT})/`,
			captures: {
				1: { name: "punctuation.definition.template-expression.wgsl" },
				2: { name: "entity.name.function.preprocessor.wgsl" },
			},
		},
	],
};
