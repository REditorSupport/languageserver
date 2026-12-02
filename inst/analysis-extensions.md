# Experimental analysis extension API, version 1

An extension describes what a quoted argument can refer to at a particular position in R source. The host uses the same names and declaration locations for completion and Go to Definition. It owns parsing, lexical bindings, quoted text edits, position encoding, request scheduling and caches. The first implementation handles member selectors such as `polars::pl$col("…")` and explicitly qualified functions such as `grDevices::hcl.colors(5, palette = "…")`.

The [declarative framework](language-spec/README.md) reads package behavior from JSON and includes models for Polars, dplyr, data.table, ggplot2, box, R6 and S7. Select the base and optional overlays with [package semantics configuration](language-spec/configuration.md).

## Install and try the Polars example

From the languageserver source checkout, install the host and the example in the R library used by your editor.

```sh
R CMD INSTALL .
R CMD INSTALL inst/examples/polars.languageserver
```

Enable the example in the R startup configuration used by the server, then restart it.

```r
options(languageserver.extensions = "polars.languageserver")
```

Clients that send LSP settings can also send an `extensions` array under `r.lsp`. An empty array disables all extensions. As with other server settings, an R option takes precedence. Enable only packages you trust to execute in the server process. The setting applies to this server process, and package discovery uses its R library paths. Restart the process after replacing an installed extension.

Open an unsaved R buffer with this code and invoke completion between the quotes on the last line.

```r
library(polars)
sales <- pl$DataFrame(revenue = 10, cost = 6)
q <- sales$lazy()$with_columns((pl$col("revenue") - pl$col("cost"))$alias("profit"))
q <- q$select("profit")
q$filter(pl$col("") > 0)
```

The sole suggestion is `profit`. After inserting it, Go to Definition takes you to the `alias("profit")` declaration. The example infers these names from source. It can also infer explicit projections after a file scan without opening the file. Its supported operations are documented in the [companion package](examples/polars.languageserver/R/extension.R).

## Package contract

Declare `Config/languageserver/Extension: 1` in the extension package's `DESCRIPTION`. Export a zero-argument function called `languageserver_extension`. The server calls the factory on activation. It reads the installed package declaration before loading its namespace. Packages named in the user's document do not enable extensions.

The factory returns a named list with these fields.

| Field | Meaning |
| --- | --- |
| `api_version` | The number `1L`. |
| `target` | The package whose exported identifiers this extension recognizes. |
| `roots`, `selectors` | For member calls, exported object names and the `$` methods that accept reference literals. The Polars example declares `"pl"` and `"col"`. |
| `functions` | Exported function names accepting reference literals in an explicit `target::fun(...)` call. A function-only extension can omit `roots` and `selectors`. |
| `infer_call(call, ctx)` | Return a schema for a source expression, or `NULL` when the expression is unknown. Return `NULL` for unused inference in a fixed set of suggestions. |
| `locate_reference(site, ctx)` | Return the schema that supplies the names for this argument, or `NULL` to decline the site. |

For example, a provider could offer known palette names in a specific argument of `grDevices::hcl.colors()`. This descriptor also runs directly in the public test helper.

```r
palettes <- list(
    api_version = 1L,
    target = "grDevices",
    functions = "hcl.colors",
    infer_call = function(call, ctx) NULL,
    locate_reference = function(site, ctx) {
        if (site$call$args[[site$argument]]$name != "palette") return(NULL)
        list(names = c("Inferno", "Viridis"),
             origins = list(NULL, NULL), complete = FALSE)
    }
)
code <- 'grDevices::hcl.colors(8, palette = "")'
column <- regexpr('"', code, fixed = TRUE)[[1L]] + 1L
languageserver::analyze_extension(palettes, code, line = 1L, column = column)$names
```

### Syntax and facts

A call has `name`, optional `package` and `receiver`, and ordered `args`. Each argument has `name` (empty for a positional argument), `node` (its value), and `tag` (the source of its name, when present). The site supplies `call`, a one-based `argument` index, and `ancestors` ordered from the nearest enclosing call outwards. An extension decides which surrounding calls preserve its interpretation. For example, a comparison inside a Polars filter preserves the input frame, while passing the expression to an unknown R function may change its meaning.

Node handles are opaque and valid only during the callback. Use the context to read them.

| Operation | Result |
| --- | --- |
| `ctx$call(node)` | A call view or `NULL`. The view can also describe a parenthesis or a supported infix operation. |
| `ctx$literal(node)` | A decoded literal string or `NULL`. |
| `ctx$is_scalar(node)` | Whether the source node is a supported scalar literal. |
| `ctx$is_root(node, name)` | Whether a node resolves to this target package's declared root, accounting for supported aliases and shadowing. |
| `ctx$infer(node)` | The current extension's schema for an expression. The host follows preceding unambiguous source bindings in the same executing scope, memoizes intermediate results, and bounds recursive work. |
| `ctx$origin(node)` | A source location suitable for the schema's origins. String origins select the contents inside the quotes. |

A schema is `list(names = character(), origins = list(), complete = TRUE)`. Supply unique nonempty names in source order and one origin per name. Use `NULL` for an individual unknown origin. Mark `complete = FALSE` when additional names may exist. An unknown receiver can still yield known names after a literal projection. A known name may lack a unique declaration and still be a useful completion. Go to Definition requires an exact name and a supplied origin. The completion prefix and the replacement range belong to the host.

## Execution and performance

The host builds dispatch tables on configuration changes. The disabled path checks an empty registry. On an accepted parse, the host finds the cursor token through its existing syntax index and considers extensions registered for that spelling and package identity. Providers run in configured order. The first valid schema handles the site. A declined site or a failing callback allows the next provider or the existing server behavior to take over.

Extension callbacks run synchronously on a cache miss. They must use source facts, return promptly, and keep their answer independent of mutable external state. The host bounds the work performed by its own lookup helpers. Arbitrary R code inside a callback can still block the process. Package-specific computation belongs behind the dispatch check. Never evaluate expressions from the document to learn their values, or open a data source while the user types.

Parsed documents and callbacks stay in their respective processes. The parser workers need no extension registration. A document-local, bounded cache shares facts between completion and navigation. It is keyed by the accepted document and extension context. The prototype keeps up to 64 sites or 1 MiB of serialized facts per document, visits at most 128 inference nodes per request, and accepts up to 4,096 names per schema. The cursor prefix is computed from the current buffer. For an unfinished string at the end of an R buffer, it can recover a prefix of up to 128 lines and 16 KiB. Run the [request benchmark](benchmarks/analysis-extensions.R) for baseline, disabled and enabled hosts. It verifies returned values and reports warm and uncached inference separately.

### Local measurements

The [benchmark](benchmarks/analysis-extensions.R) exercised the completion request handler on macOS arm64 with R 4.6.1 and 500 preceding ordinary assignments. Each cell gives the range of batch medians from two runs in opposite configuration order. Baseline used upstream `beef692`. Request timings start with an accepted parse and exclude stdio transport. A cold request recomputes the schema.

| Workload | Upstream | Prototype disabled | Polars enabled |
| --- | ---: | ---: | ---: |
| Ordinary identifier completion | 0.95–1.20 ms | 1.10–1.20 ms | 0.95–1.45 ms |
| Unrelated string argument | 0.64–0.76 ms | 0.77–0.80 ms | 0.65–0.75 ms |
| Polars query, uncached / cached | | | 0.65–0.80 / 0.15–0.18 ms |
| 100 columns through eight filters, uncached / cached | | | 4.50–5.00 / 0.34–0.36 ms |

Loading the installed Polars extension took 2–3 ms in fresh processes. With 128 additional synthetic extensions registered for different selectors, the cached query took 0.17–0.22 ms and invoked none of their callbacks. Ordinary completion timings varied between runs.

## Scope of the prototype

Version 1 covers quoted reference sites and one document's source bindings. It deliberately leaves class declarations, implicit method scopes, embedded languages, reference enumeration and Rename for separately tested capabilities. Before stabilizing a general class API, exercise a class or module extension, including interactions such as inherited S7 properties on S4 objects. The cursor helper and an end-to-end client test provide separate checks for extension semantics and editor behavior.
