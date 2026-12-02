# Selecting and extending package manifests

Languageserver can read a package's official manifest, replace it with a local or third-party file, or add a team's rules alongside it. The selected R installation and library paths determine which package release the manifest must describe. A manifest is UTF-8 JSON. Reading it does not load the package or run R code from a model provider.

## Choose a configuration

The `r.lsp.package_semantics` setting accepts these values.

| Value | Behavior |
| --- | --- |
| `true` (default) | Discover manifests for packages used in the workspace and use compatible bundled models where available. |
| `false` | Disable the declarative reader. |
| Local path string | Read a [configuration object](config.schema.json) from this file. A relative path starts at the workspace root. |
| Configuration object | Use inline project settings. Local paths in the object start at the workspace root. |

The equivalent R startup option is `languageserver.package_semantics`. It takes precedence over LSP settings. For example, a team can commit `r-package-semantics.json` and set the following in its server startup configuration.

```r
options(languageserver.package_semantics = "r-package-semantics.json")
```

Clients that send workspace configuration can supply the path as a setting.

```json
{ "r.lsp.package_semantics": "r-package-semantics.json" }
```

The file is read when explicitly selected. Paths inside a configuration file start at **the directory containing that file**, including when it is outside the workspace. Standalone buffers can use absolute paths. R users specifying an inline object use named lists for JSON objects and unnamed lists for JSON arrays, e.g. `list(packages = list(polars = list(base = list(path = "team/polars.json"))))`.

## Add team rules and customize one official rule

```json
{
  "packages": {
    "polars": {
      "base": "auto",
      "overlays": [
        { "package": "TeamModels", "file": "semantics/polars-extra.json" },
        { "path": "semantics/polars-local.json", "replace": ["select"] }
      ]
    }
  }
}
```

The first overlay adds rules from the installed `TeamModels` package. Its author ships the file at `inst/semantics/polars-extra.json`. Languageserver locates the installed file in the project's library paths without loading the companion namespace. A package-relative `file` must stay inside the package tree. The second overlay can add new rule IDs and deliberately replace the entire official `select` rule. For example, to add `scan_csv`, a team overlay could contain this complete manifest:

```json
{
  "format": "r-package-semantics",
  "version": "0.1",
  "package": { "name": "polars", "version_range": ">= 2.1.0, < 2.1.1" },
  "rules": [{
    "id": "scan-csv",
    "requires": ["table@1"],
    "match": { "kind": "member", "root": "pl", "name": "scan_csv" },
    "effects": [
      { "op": "table.unknown" },
      { "op": "core.type", "id": "polars::frame" }
    ]
  }]
}
```

The project can select a complete replacement using `"base": { "path": "semantics/my-polars.json" }`. It can instead choose a complete third-party base using `"base": { "package": "TeamModels", "file": "semantics/polars.json" }`. An optional `"sidecar"` accepts the same two source forms and supplies an automatic base for packages without official metadata.

## Selection and conflict resolution

1. Select the target installation in the active R library paths. A package source tree opened at the workspace root uses its own `DESCRIPTION` and `inst/r-package-semantics/manifest.json`. Other installations use `r-package-semantics/manifest.json` beneath the installed package directory.
2. For `"base": "auto"` (also the default), try the target's official manifest, a configured sidecar, then a compatible bundled entry. An explicit base selects that exact source. A malformed or incompatible selected source reports a configuration error. Each base and overlay must name the same target and accept its actual version. A missing automatic base simply contributes no model; a configured overlay needs a base.
3. Apply overlays in listed order. IDs are local to the target. The `replace` array must exactly equal the set of IDs in this overlay already present in the accumulated model. An accidental collision, a misspelled replacement or a replacement abandoned by a newer upstream release rejects composition for this target. Other configured packages continue independently. Replacement is by whole rule, including guards and profile requirements.
4. Compile the resulting rule set. An unsupported required profile declines its entire rule. Distinct IDs can still describe the same call. If more than one rule matches the resolved event and its guards, the reader declines the event. Overlay order determines which rule is named by an explicit replacement and has no semantic matching priority.

The loader indexes rules per workspace and reuses validated model content by hash. It checks tracked configuration, manifest and package identity file metadata on demand at most once per second on a warm registry. Creation of an official manifest or a higher-priority installation also triggers a rebuild. A reconfiguration rebuilds immediately at the next request. Changed effective rules invalidate dependent analysis caches. Errors appear in the server log with the target identity. The runtime loads at most 1 MiB per JSON file and bounds the number of targets per configuration. These limits protect interactive use.

## Performance measurements

The [benchmark](../benchmarks/package-semantics.R) exercises the server's completion reply on accepted parses. Two passes ran in fresh R 4.6.1 processes on macOS arm64, reversing the order of default and disabled mode. Each figure below is a median of seven timed batches. The benchmark checks the returned columns and measures registry activation separately. Elapsed times exclude editor transport, parse scheduling and startup of the R process.

| Workload | Local median |
| --- | ---: |
| Ordinary identifier in 501 lines, disabled / default | 1.00 / 1.05 ms |
| Unrelated quoted string in 501 lines, disabled / default | 0.675 / 0.675 ms |
| Polars projection with alias, cold / cached model | 1.50 / 0.125 ms |
| Same cold projection after 500 unused scalar declarations | 1.50 ms |
| 100 columns through eight filters, cold / cached model | 5.00 / 0.150 ms |
| Candidate lookup in Polars model, alone / with 256 additional selectors | 0.004 / 0.004 ms |

Reading and compiling the installed Polars registry took 21–23 ms on first use. Candidate lookup timings cover dispatch only. The wide completion case returned ten matching names.
