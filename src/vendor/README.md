# Tree-sitter sources

The native build uses the parser, tree and cursor portions of tree-sitter and the generated R parser and external scanner. All sources build with the package's C compiler. The local change to `stack.c` returns false when the debug graph printer has no output stream. Document trees use R’s checked allocator. Independent disk-index scans use bounded scratch arenas, including allocations in the external scanner.

From the repository root, run the following to download the pinned release archives, verify their SHA-256 digests, and compare the vendored sources and license notices byte for byte.

```sh
python3 tools/vendor-tree-sitter.py verify
```

To upgrade, review the new upstream release and change its tag and archive digest in `tools/vendor-tree-sitter.py`. Run `python3 tools/vendor-tree-sitter.py update`, review the diff, then rerun `verify` and the package checks. The script takes the runtime C file list from `src/tree-sitter-runtime.c` and maintains the matching headers, grammar sources and notices in `inst/COPYRIGHTS`.

Either command accepts local GitHub source archives for offline use.

```sh
python3 tools/vendor-tree-sitter.py verify --runtime-archive core.tar.gz --grammar-archive grammar.tar.gz
```
