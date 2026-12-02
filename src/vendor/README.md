# Tree-sitter sources

The native build uses the parser, tree and cursor portions of tree-sitter and the generated R parser and external scanner. All sources build with the package's C compiler.

| Source | Tag | GitHub source archive SHA-256 |
| --- | --- | --- |
| [tree-sitter/tree-sitter](https://github.com/tree-sitter/tree-sitter) | v0.27.2 | `356528363bf7fbad12a2cfeb5a2678c0118ef886a4d69ad9a379db5fdef0735f` |
| [r-lib/tree-sitter-r](https://github.com/r-lib/tree-sitter-r) | v1.3.0 | `35dde81835046514f01c07e66d058c943bb44dd10823c04f7028374080b151dc` |

For runtime updates, copy the C files included by `src/tree-sitter-runtime.c` and their headers from upstream `lib/src`, and copy `lib/include/tree_sitter/api.h`. Keep the Unicode headers from `lib/src/unicode` and `lib/src/portable/endian.h`. The local change to `stack.c` returns false when the debug graph printer has no output stream. Allocation goes through R's checked allocator.

For grammar updates, copy the upstream `src/parser.c`, `src/scanner.c` and `src/tree_sitter/*.h`. The license notices for both projects and the included Unicode and generated code are installed from `inst/COPYRIGHTS`.
