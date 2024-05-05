import { TMGrammarScope } from "@vscode-devkit/grammar";
import { IDENT } from "./identifiers";

export const modules: TMGrammarScope = {
	patterns: [
		{
			name: "meta.preprocessor.module.definition.wgsl",
			begin: /^\s*(#define_import_path)\b/,
			beginCaptures: {
				1: { name: "keyword.control.directive.define_import_path.wgsl" },
			},
			end: /(?=$)/,
			patterns: [
				{ include: "#punctuation" },
				{
					match: IDENT,
					name: "entity.name.namespace.wgsl",
				},
			],
		},
		{
			name: "meta.preprocessor.module.import.wgsl",
			begin: /^\s*(#import)\b/,
			beginCaptures: {
				1: { name: "keyword.control.directive.import.wgsl" },
			},
			end: /(?=$)/,
			patterns: [{ include: "#moduleImports" }],
		},
	],
};

export const moduleImports: TMGrammarScope = {
	patterns: [
		{
			name: "meta.module.import.block.wgsl",
			begin: /\{/,
			beginCaptures: {
				0: { name: "punctuation.brace.curly" },
			},
			end: /\}/,
			endCaptures: {
				0: { name: "punctuation.brace.curly" },
			},
			patterns: [{ include: "#moduleImports" }],
		},
		{
			include: "#punctuation",
		},
		{
			match: /\bas\b/,
			name: "keyword.control.as.wgsl",
		},
		{
			match: IDENT,
			name: "entity.name.namespace.wgsl",
		},
		{
			include: "#stringLiteral",
		}
	],
};
