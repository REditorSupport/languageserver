#!/usr/bin/env python3
"""Verify or update the tree-sitter sources and notices shipped with languageserver."""

import argparse
import hashlib
import io
from pathlib import Path, PurePosixPath
import re
import sys
import tarfile
from urllib.request import urlopen


ROOT = Path(__file__).resolve().parents[1]
RUNTIME = ("tree-sitter/tree-sitter", "v0.27.2",
           "356528363bf7fbad12a2cfeb5a2678c0118ef886a4d69ad9a379db5fdef0735f")
GRAMMAR = ("r-lib/tree-sitter-r", "v1.3.0",
           "35dde81835046514f01c07e66d058c943bb44dd10823c04f7028374080b151dc")
RUNTIME_DIR = Path("src/vendor/tree-sitter")
GRAMMAR_DIR = Path("src/vendor/tree-sitter-r")
NOTICES = Path("inst/COPYRIGHTS")


def runtime_files(names):
    wrapper = (ROOT / "src/tree-sitter-runtime.c").read_text(encoding="utf-8")
    sources = re.findall(r'^#include "vendor/tree-sitter/([\w-]+\.c)"$', wrapper, re.MULTILINE)
    if not sources:
        raise ValueError("No vendored C sources found in src/tree-sitter-runtime.c")
    files = {"lib/src/" + name: RUNTIME_DIR / name for name in sources}
    for name in names:
        path = PurePosixPath(name)
        if str(path.parent) in ("lib/src", "lib/src/unicode") and path.suffix == ".h":
            files[name] = RUNTIME_DIR / path.relative_to("lib/src")
    files["lib/src/portable/endian.h"] = RUNTIME_DIR / "portable/endian.h"
    files["lib/include/tree_sitter/api.h"] = RUNTIME_DIR / "include/tree_sitter/api.h"
    files["LICENSE"] = NOTICES / "tree-sitter.txt"
    files["lib/src/unicode/LICENSE"] = NOTICES / "tree-sitter-unicode.txt"
    return files


def grammar_files(names):
    files = {f"src/{name}": GRAMMAR_DIR / name for name in ("parser.c", "scanner.c")}
    for name in names:
        path = PurePosixPath(name)
        if str(path.parent) == "src/tree_sitter" and path.suffix == ".h":
            files[name] = GRAMMAR_DIR / path.relative_to("src")
    files["LICENSE"] = NOTICES / "tree-sitter-r.txt"
    files["bindings/r/LICENSE.note"] = NOTICES / "tree-sitter-r-headers.txt"
    return files


def read_source(pin, local_archive, select):
    repo, tag, digest = pin
    if local_archive is None:
        with urlopen(f"https://codeload.github.com/{repo}/tar.gz/refs/tags/{tag}", timeout=60) as response:
            data = response.read()
    else:
        data = local_archive.read_bytes()
    if hashlib.sha256(data).hexdigest() != digest:
        raise ValueError(f"SHA-256 mismatch for {repo} {tag}")

    prefix = repo.split("/")[1] + "-" + tag.lstrip("v") + "/"
    with tarfile.open(fileobj=io.BytesIO(data), mode="r:gz") as archive:
        members = {m.name[len(prefix):]: m for m in archive if m.name.startswith(prefix) and m.isfile()}
        return {dest: archive.extractfile(members[src]).read() for src, dest in select(members).items()}


def local_files():
    files = set()
    for directory in (RUNTIME_DIR, GRAMMAR_DIR):
        if (ROOT / directory).is_symlink():
            raise ValueError(f"Unexpected symlink: {directory}")
        files.update(p.relative_to(ROOT) for p in (ROOT / directory).rglob("*") if p.is_file() or p.is_symlink())
    files.update(p.relative_to(ROOT) for p in (ROOT / NOTICES).glob("tree-sitter*.txt"))
    return files


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=("verify", "update"), default="verify", nargs="?")
    parser.add_argument("--runtime-archive", type=Path, help="read the pinned runtime tar.gz from disk")
    parser.add_argument("--grammar-archive", type=Path, help="read the pinned R grammar tar.gz from disk")
    args = parser.parse_args()
    expected = read_source(RUNTIME, args.runtime_archive, runtime_files)
    expected.update(read_source(GRAMMAR, args.grammar_archive, grammar_files))

    def patch(rel_path, old, new, label):
        if expected[rel_path].count(old) != 1:
            raise ValueError(f"Review the {label} patch for this vendored version")
        expected[rel_path] = expected[rel_path].replace(old, new)

    patch(
        RUNTIME_DIR / "stack.c",
        b"  if (!f) f = stderr;",
        b"  if (!f) return false;",
        "stack.c debug graph",
    )
    patch(
        RUNTIME_DIR / "array.h",
        (
            b"\n#ifdef _MSC_VER\n#pragma warning(push)\n#pragma warning(disable : 4101)\n"
            b"#elif defined(__GNUC__) || defined(__clang__)\n#pragma GCC diagnostic push\n"
            b'#pragma GCC diagnostic ignored "-Wunused-variable"\n#endif\n'
        ),
        b"",
        "runtime array.h pragma push",
    )
    patch(
        RUNTIME_DIR / "array.h",
        (
            b"\n#ifdef _MSC_VER\n#pragma warning(pop)\n"
            b"#elif defined(__GNUC__) || defined(__clang__)\n#pragma GCC diagnostic pop\n#endif\n"
        ),
        b"",
        "runtime array.h pragma pop",
    )
    patch(
        RUNTIME_DIR / "array.h",
        b"  memcpy(new_contents, other_contents, *self_size * element_size);",
        b"  if (new_contents && other_size > 0) {\n    memcpy(new_contents, other_contents, *self_size * element_size);\n  }",
        "runtime array.h assign guard",
    )
    patch(
        RUNTIME_DIR / "array.h",
        b"  char *contents = (char *)new_contents;\n  if (*size > old_end) {",
        b"  char *contents = (char *)new_contents;\n  if (contents && *size > old_end) {",
        "runtime array.h splice memmove guard",
    )
    patch(
        RUNTIME_DIR / "array.h",
        b"  if (new_count > 0) {\n    if (elements) {",
        b"  if (contents && new_count > 0) {\n    if (elements) {",
        "runtime array.h splice copy guard",
    )
    patch(
        RUNTIME_DIR / "wasm_store.c",
        (
            b"\n#ifdef _MSC_VER\n#pragma warning(push)\n#pragma warning(disable : 4100)\n"
            b"#elif defined(__GNUC__) || defined(__clang__)\n#pragma GCC diagnostic push\n"
            b'#pragma GCC diagnostic ignored "-Wunused-parameter"\n#endif\n'
        ),
        b"",
        "wasm_store.c pragma push",
    )
    patch(
        RUNTIME_DIR / "wasm_store.c",
        (
            b"\n#ifdef _MSC_VER\n#pragma warning(pop)\n"
            b"#elif defined(__GNUC__) || defined(__clang__)\n#pragma GCC diagnostic pop\n#endif\n"
        ),
        b"",
        "wasm_store.c pragma pop",
    )
    patch(
        GRAMMAR_DIR / "parser.c",
        (
            b"\n#if defined(__GNUC__) || defined(__clang__)\n"
            b'#pragma GCC diagnostic ignored "-Wmissing-field-initializers"\n#endif\n'
        ),
        b"",
        "grammar parser.c pragma",
    )
    parser_c = GRAMMAR_DIR / "parser.c"
    field_map_match = re.search(
        rb"static const TSFieldMapEntry ts_field_map_entries\[\] = \{.*?\n\};",
        expected[parser_c],
        re.DOTALL,
    )
    if field_map_match is None:
        raise ValueError("Review the grammar parser.c field map patch for this vendored version")
    patched_block, field_map_count = re.subn(
        rb"(    \{field_[a-z_]+, \d+)\},",
        rb"\1, .inherited = false},",
        field_map_match.group(0),
    )
    if field_map_count == 0:
        raise ValueError("Review the grammar parser.c field map patch for this vendored version")
    expected[parser_c] = (
        expected[parser_c][: field_map_match.start()]
        + patched_block
        + expected[parser_c][field_map_match.end() :]
    )
    patch(
        GRAMMAR_DIR / "tree_sitter/array.h",
        (
            b"\n#ifdef _MSC_VER\n#pragma warning(push)\n#pragma warning(disable : 4101)\n"
            b"#elif defined(__GNUC__) || defined(__clang__)\n#pragma GCC diagnostic push\n"
            b'#pragma GCC diagnostic ignored "-Wunused-variable"\n#endif\n'
        ),
        b"",
        "grammar array.h pragma push",
    )
    patch(
        GRAMMAR_DIR / "tree_sitter/array.h",
        (
            b"\n#ifdef _MSC_VER\n#pragma warning(pop)\n"
            b"#elif defined(__GNUC__) || defined(__clang__)\n#pragma GCC diagnostic pop\n#endif\n"
        ),
        b"",
        "grammar array.h pragma pop",
    )

    local = local_files()
    changes = []
    for name in sorted(local | expected.keys()):
        path = ROOT / name
        if path.is_symlink():
            raise ValueError(f"Unexpected symlink: {name}")
        if name not in expected:
            changes.append(("extra", name))
        elif name not in local:
            changes.append(("missing", name))
        elif path.read_bytes() != expected[name]:
            changes.append(("changed", name))

    for status, name in changes:
        print(f"{status}: {name}")
        if args.action == "update":
            path = ROOT / name
            if status == "extra":
                path.unlink()
            else:
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_bytes(expected[name])
    if changes and args.action == "verify":
        return 1
    print(f"{len(expected)} vendored files match {RUNTIME[1]} and {GRAMMAR[1]}")
    return 0


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (OSError, ValueError, KeyError, tarfile.TarError) as error:
        sys.exit(str(error))
