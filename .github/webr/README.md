# languageserver for webR

The [Pages workflow](../workflows/pages.yml) publishes selected builds of the
installed R package for clients of `languageserver::run_embedded()`. Each
[manifest entry](releases.json) pins a source commit, webR version, R version
and SHA-256. The R package version alone can span several development builds.

## Reproduce or update a package

Use Bash, Git 2.38 or later, Node.js 24, Python 3, jq, curl, shasum and Docker
with Linux amd64 support. Run these commands from a checkout that contains the
selected commit.

```sh
# Rebuild the newest entry and check its digest.
bash .github/webr/build.sh

# Build another committed revision and report its digest and archive path.
bash .github/webr/build.sh "$(git rev-parse HEAD)"
```

The pinned webR image supplies Emscripten 5.0.7 and the target R 4.6.0
headers. To use a local SDK instead, activate that compiler and set
`R_INCLUDE` to the target include directory. The assembler verifies the
webR npm archive and [R dependencies](dependencies.json), installs the R
code without byte compilation, and retains the compiled parser, help and
licenses. A fresh worker loads the resulting archive and checks that a
definition resolves across two open documents.

Append one entry to `releases.json` in a PR. Keep all previously published
entries. The workflow rebuilds the selected source when the webR files
change and makes the tested archive available as a workflow artifact.
A PR cannot publish a release.

## Publication and recovery

On master, a separate job publishes `languageserver.tgz` as a GitHub
prerelease tagged `webr-<sha256>`. The tag identifies the build recipe.
The manifest and release notes identify the R source revision. The job
verifies the uploaded bytes and never replaces an existing asset. Normal
R releases continue to determine which documentation appears at the site root.

Every Pages deployment checks the manifest against published tags and restores
all the archives from Releases. A missing file or digest mismatch stops the
deployment before it replaces the existing site. Check the
[public manifest](https://reditorsupport.github.io/languageserver/webr/releases.json)
and fetch both a new and an older pin from an empty cache after an update.
Clients should verify the expected SHA-256 before loading the downloaded bytes.

```sh
digest=$(jq -r '.[-1].sha256' .github/webr/releases.json)
curl -fsSL -H 'Origin: https://vscode.dev' -D - \
  "https://reditorsupport.github.io/languageserver/webr/$digest.tgz" -o "$digest.tgz"
echo "$digest  $digest.tgz" | shasum -a 256 -c -
```

Check for `Access-Control-Allow-Origin: *` and test from the actual browser
and desktop clients before switching their pins. If publication is interrupted,
check for an incomplete draft release and finish it with the verified bytes.
Re-run Pages on master to rebuild the latest entry and restore the site.
Run `node --test .github/webr/mirror.test.cjs` to test retention locally.

The build scripts were adapted from
[vscode-R](https://github.com/REditorSupport/vscode-R/tree/8862db1f0029a162f4973ba801378bc5ea24fd2c/scripts/webr-languageserver)
under the [MIT license](LICENSE).
