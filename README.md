# languageserver: An implementation of the Language Server Protocol for R

[![R-CMD-check](https://github.com/REditorSupport/languageserver/actions/workflows/rcmdcheck.yml/badge.svg)](https://github.com/REditorSupport/languageserver/actions/workflows/rcmdcheck.yml)
[![codecov](https://codecov.io/gh/REditorSupport/languageserver/graph/badge.svg)](https://app.codecov.io/gh/REditorSupport/languageserver)
[![CRAN\_Status\_Badge](https://www.r-pkg.org/badges/version/languageserver)](https://cran.r-project.org/package=languageserver)
[![CRAN Downloads](https://cranlogs.r-pkg.org/badges/grand-total/languageserver)](https://cran.r-project.org/package=languageserver)
[![r-universe](https://reditorsupport.r-universe.dev/badges/languageserver)](https://reditorsupport.r-universe.dev/#package:languageserver)

`languageserver` brings completion, hover help, navigation, refactoring, diagnostics, and formatting to R editors through the [Language Server Protocol](https://microsoft.github.io/language-server-protocol/).

[Documentation](https://reditorsupport.github.io/languageserver/) · [Five-minute walkthrough](https://reditorsupport.github.io/languageserver/articles/quick-start.html) · [Guide sources](vignettes/)

<a id="services-implemented"></a>

## Editor providers

These providers are available in the workspace server on this branch. For CRAN 0.3.22 or an editor using an embedded R worker, check the [release comparison](https://reditorsupport.github.io/languageserver/articles/development.html#compare-feature-availability) or the [embedded provider table](https://reditorsupport.github.io/languageserver/articles/embedded.html#choose-the-server-for-an-editor-feature).

| Provider | What you can do in your editor |
| --- | --- |
| [Completion](https://reditorsupport.github.io/languageserver/articles/provider-assistance.html#completion) | Complete names in scope, package exports, named arguments, paths in `source()`, and members after `$` or `@`. Inspect a suggestion before inserting it. |
| <a id="s3-method-information"></a>[Hover](https://reditorsupport.github.io/languageserver/articles/provider-assistance.html#hover) and [Signature Help](https://reditorsupport.github.io/languageserver/articles/provider-assistance.html#signature-help) | Read help for the symbol under the cursor. Inside a call, see the active parameter and, where the dispatch class is known, a method-specific signature. |
| [Inlay hints](https://reditorsupport.github.io/languageserver/articles/provider-assistance.html#inlay-hints) and [inline values](https://reditorsupport.github.io/languageserver/articles/provider-document.html#inline-values) | Show parameter names beside positional arguments. During debugging, a supporting editor can show variable values beside the paused code. |
| <a id="go-to-definition-for-s4-methods"></a><a id="go-to-definition-for-project-helpers"></a><a id="generated-package-definitions"></a>[Definition](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#definition), [Type Definition](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#type-definition), and [Implementation](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#implementation) | Jump to a binding, its source class, or the method selected for a generic call. Inspect [generated source](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#generated-definitions) for an installed function. |
| [References](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#references), [Rename](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#rename), and [document highlights](https://reditorsupport.github.io/languageserver/articles/provider-document.html#document-highlights) | Find uses of a binding across files, preview a project-wide rename, or highlight occurrences in the current buffer. |
| [Call hierarchy](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#call-hierarchy), [CodeLens](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#code-lens), and [type hierarchy](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#type-hierarchy) | Browse callers and callees, inspect call counts above functions, and follow parent and child classes. |
| [Document symbols](https://reditorsupport.github.io/languageserver/articles/provider-document.html#document-symbols) and [workspace symbols](https://reditorsupport.github.io/languageserver/articles/provider-document.html#workspace-symbols) | Jump to functions, class members, and sections from the file outline, or search for declarations across the project. |
| [Semantic tokens](https://reditorsupport.github.io/languageserver/articles/provider-document.html#semantic-tokens), [document links](https://reditorsupport.github.io/languageserver/articles/provider-document.html#document-links), and [document colors](https://reditorsupport.github.io/languageserver/articles/provider-document.html#document-colors) | Color R code by its role, open a linked source file, and edit a color literal through a swatch. |
| [Folding](https://reditorsupport.github.io/languageserver/articles/provider-document.html#folding-ranges), [selection ranges](https://reditorsupport.github.io/languageserver/articles/provider-document.html#selection-ranges), and [linked editing](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#linked-editing) | Collapse a block, expand a selection through enclosing expressions, or edit a parameter and its roxygen tag together. |
| <a id="refactoring"></a>[Diagnostics](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#diagnostics) and [code actions](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#code-actions) | Inspect lint findings, apply quick fixes, suppress a finding, or refactor code by extracting or inlining an expression. |
| [Document](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#document-formatting), [selection](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#range-formatting), and [on-type formatting](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#on-type-formatting) | Format a file, selected R code, or a line as you type. Available operations depend on the selected backend. |

<a id="documenting-argument-return-and-member-types"></a>

For a method stored in an object, the server can complete its name after `$`, show its signature on hover, and jump to its definition. When the source leaves the object's class open, a roxygen type hint can identify it. [Member indexing](https://reditorsupport.github.io/languageserver/articles/member-indexing.html) · [Roxygen type hints](https://reditorsupport.github.io/languageserver/articles/roxygen-type-hints.html) · [R expressions in glue strings](https://reditorsupport.github.io/languageserver/articles/glue-expressions.html) · [All providers and client support](https://reditorsupport.github.io/languageserver/reference/languageserver-capabilities.html)

## Installation

Install the CRAN release in the R library your editor uses.

```r
install.packages("languageserver")
```

For the default diagnostics and formatting tools, also install `lintr` and `styler`. Linux users building from source may need system libraries. The guides describe the source version they accompany. If you installed an earlier release, compare its features or try a development build from r-universe. [Release compatibility](https://reditorsupport.github.io/languageserver/articles/development.html#compare-feature-availability) · [Linux build prerequisites](https://reditorsupport.github.io/languageserver/articles/editors.html#linux-source-installation) · [Development installation](https://reditorsupport.github.io/languageserver/articles/development.html#install-a-development-build)

## Language Clients

Open an R file in VS Code, Neovim, Emacs, or another LSP client. The setup guide shows how to connect the editor and check the connection by jumping to a local function. [Set up your editor](https://reditorsupport.github.io/languageserver/articles/editors.html)

### Embedded hosts and webR

A notebook or browser editor can use `run_embedded()` in a dedicated R worker and exchange JSON-RPC messages directly. Navigation uses open buffers in the same workspace folder. Hosts can supply their session's package search order. [Embed the server](https://reditorsupport.github.io/languageserver/articles/embedded.html) · [R API](https://reditorsupport.github.io/languageserver/reference/run_embedded.html)

## Settings

Configure the server through the editor or the R profile that its R process reads. Packages that include these guides provide the settings reference through `help("languageserver-settings", package = "languageserver")` and the walkthrough through `vignette("quick-start", package = "languageserver")` in R. [Server settings](https://reditorsupport.github.io/languageserver/reference/languageserver-settings.html) · [Server launch options](https://reditorsupport.github.io/languageserver/reference/run.html)

## FAQ

For missing completions, definitions, or formatting commands, work through the checks for your symptom. [Troubleshooting](https://reditorsupport.github.io/languageserver/articles/troubleshooting.html)

### Linters

Configure lintr in the project and inspect diagnostics in the editor. [Read a lint finding](https://reditorsupport.github.io/languageserver/articles/diagnostics-formatting.html#read-a-lint-finding)

### Selecting diagnostics and formatting backends

Choose lintr or Jarl for diagnostics, and styler or Air for formatting. [Choose a backend](https://reditorsupport.github.io/languageserver/articles/diagnostics-formatting.html#choose-a-backend)

### Custom R adapters

Supply a custom diagnostics or formatting function through an R option. [Custom adapters](https://reditorsupport.github.io/languageserver/reference/languageserver-backends.html#adapter-contract)

### Customizing server capabilities

Override the capabilities the server advertises at startup. [Capability overrides](https://reditorsupport.github.io/languageserver/reference/languageserver-capabilities.html#override-an-advertised-capability)

### Customizing formatting style

Give styler a formatting style function in the server's R profile. [Custom styles](https://reditorsupport.github.io/languageserver/reference/languageserver-backends.html#change-how-styler-formats-a-selection)
