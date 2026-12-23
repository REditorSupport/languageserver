#!/usr/bin/env bash
# Build the latest entry in releases.json. An explicit revision also works
# before a maintainer knows the SHA-256 to add for the next release.
set -euo pipefail
cd "$(dirname "$0")/../.."
work=$(mktemp -d)
revision=${1:-$(jq -r '.[-1].sourceRevision' .github/webr/releases.json)}
[[ "$revision" =~ ^[0-9a-f]{40}$ ]] || { echo "Expected a full source commit ID" >&2; exit 1; }
echo "Building $revision in $work"
git archive "$revision" src | tar -xf - -C "$work"

# Compile with the SDK and R headers from the same webR distribution.
if [[ -n "${R_INCLUDE:-}" ]]; then
    python3 .github/webr/compile.py "$work" "$R_INCLUDE"
else
    image=ghcr.io/r-wasm/webr@sha256:d03094d9e74d67b21da178fd2d5a5503bd32cb6e9ec7b867c548df533780ed91
    cp .github/webr/compile.py "$work/"
    docker run --rm --platform linux/amd64 --network none -v "$work:/work" -w /work \
        "$image" python3 compile.py /work /opt/webr/wasm/R-4.6.0/lib/R/include
fi
git rev-parse "$revision:src" > "$work/src/languageserver.src-tree"

# Only the worker distribution is needed, with no npm install or lifecycle scripts.
curl -fsSL --retry 3 https://registry.npmjs.org/webr/-/webr-0.6.1.tgz -o "$work/webr.tgz"
sha512=74ec882b6ba5e336edadbca571f49d812f2e0bbbf282be9fe2e51b09525aaa929a3e548da3672bf9c8e3235460ceb4b91928b0026ae655223ef8cf1f4e742ea6
echo "$sha512  $work/webr.tgz" | shasum -a 512 -c -
tar -xzf "$work/webr.tgz" -C "$work"
node .github/webr/build.cjs "$revision" "$work/src/languageserver.so" \
    "$work/package/dist" "$work/cache" "$work/out"
if [[ $# == 0 ]]; then
    digest=$(jq -r '.[-1].sha256' .github/webr/releases.json)
    echo "$digest  $work/out/languageserver.tgz" | shasum -a 256 -c -
fi
echo "Archive: $work/out/languageserver.tgz"
if [[ -n "${GITHUB_OUTPUT:-}" ]]; then
    echo "archive=$work/out/languageserver.tgz" >> "$GITHUB_OUTPUT"
fi
