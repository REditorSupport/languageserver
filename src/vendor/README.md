# Tree-sitter sources

The native build uses the parser, tree and cursor portions of tree-sitter and the generated R parser and external scanner. All sources build with the package's C compiler. Local CRAN-compatibility patches return false from `stack.c` when the debug graph printer has no output stream, guard NULL pointers in `array.h` (`_array__assign` and `_array__splice`) against GCC LTO `-Wstringop-overflow`, strip diagnostic-suppression pragmas from the vendored headers and parsers, and initialize `.inherited = false` explicitly in `ts_field_map_entries` for `-Wextra` cleanliness. Allocation goes through R's checked allocator.

From the repository root, run the following to download the pinned release archives, verify their SHA-256 digests, and compare the vendored sources and license notices byte for byte.

```sh
python3 tools/vendor-tree-sitter.py verify
```

To upgrade, review the new upstream release and change its tag and archive digest in `tools/vendor-tree-sitter.py`. Run `python3 tools/vendor-tree-sitter.py update`, review the diff, then rerun `verify` and the package checks. The script takes the runtime C file list from `src/tree-sitter-runtime.c` and maintains the matching headers, grammar sources and notices in `inst/COPYRIGHTS`.

Either command accepts local GitHub source archives for offline use.

```sh
python3 tools/vendor-tree-sitter.py verify --runtime-archive core.tar.gz --grammar-archive grammar.tar.gz
```
