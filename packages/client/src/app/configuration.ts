export interface Configuration {
	preprocessor: Preprocessor;
}

export interface Preprocessor {
	globalShaderDefs: Record<string, string>;
	shaderDefs: Record<string, Record<string, string>>;
	moduleSearchPaths: string[];
}
