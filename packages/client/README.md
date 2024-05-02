# WGSL Language Support

Rich language support for WebGPU Shading Language.

## Features

### Syntax Highlighting

This extension provides syntax highlighting with a fast and detailed TextMate
grammar, with semantic tokens from the language server as a progressive
enhancement for ambiguous symbols.

The TextMate grammar uses broadly recognized, standard token scopes for the
widest possible compability with existing themes.

![Syntax highlighting demonstration](https://raw.githubusercontent.com/dannymcgee/vscode-wgsl/main/packages/client/assets/syntax_animation.gif)

### Language Features Roadmap

- [x] Document Symbols / Outline
- [x] Semantic tokens
- [x] Hover tooltips
- [x] Go to definition
- [x] References
- [x] Code Lens (References)
- [x] Diagnostics / Error Reporting
- [ ] Module / Import Resolution (supporting [`naga-oil`](https://github.com/bevyengine/naga_oil) syntax)
- [ ] Rename
- [ ] Context-sensitive completions
- [ ] Folding Ranges
- [ ] Inlay Hints (inferred types)
- [ ] Signature Help
