import { TMGrammarScope } from "@vscode-devkit/grammar";

export const keyword: TMGrammarScope = {
	patterns: [
		{
			match:
				/\b(break|case|continu(e|ing)|default|else|enable|fallthrough|for|if|import|loop|return|switch|from)\b/,
			name: "keyword.control.$1.wgsl",
		},
		{
			match: /\b(struct|fn|const|var|let|override|alias)\b/,
			name: "storage.type.$1.wgsl",
		},
		{
			match: /\b(uniform|storage|export|read|write|read_write)\b/,
			name: "storage.modifier.$1.wgsl",
		},
		{
			match: /\b([fiu](?:8|16|32|64))\b/,
			name: "support.type.primitive.wgsl",
		},
		{
			match: /\b(vec[2-4][iufh]?)\b/,
			name: "entity.name.type.wgsl",
		},
		{
			match: /\b(mat[2-4]x[2-4][fh]?)\b/,
			name: "entity.name.type.wgsl",
		},
		{
			match: /\b(sampler|(binding_)?array|ptr|atomic)\b/,
			name: "entity.name.type.wgsl",
		},
		{
			// Yikes
			// https://regexr.com/7vrc3
			match: /\b(texture(_multisampled_2d|_external|_depth_(multisampled_)?(2d|cube)(_array)?|_(1d|2d(_array)?|3d)|_cube(_array)?|_storage_(1d|2d(_array)?|3d))?)\b/,
			name: "entity.name.type.wgsl",
		},
		{
			match: /\b(true|false)\b/,
			name: "constant.language.boolean.wgsl",
		},
	],
};
