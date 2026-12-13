# languageserver: An implementation of the Language Server Protocol for R

[![R-CMD-check](https://github.com/REditorSupport/languageserver/actions/workflows/rcmdcheck.yml/badge.svg)](https://github.com/REditorSupport/languageserver/actions/workflows/rcmdcheck.yml)
[![codecov](https://codecov.io/gh/REditorSupport/languageserver/graph/badge.svg)](https://app.codecov.io/gh/REditorSupport/languageserver)
[![CRAN\_Status\_Badge](https://www.r-pkg.org/badges/version/languageserver)](https://cran.r-project.org/package=languageserver)
[![CRAN Downloads](https://cranlogs.r-pkg.org/badges/grand-total/languageserver)](https://cran.r-project.org/package=languageserver)
[![r-universe](https://reditorsupport.r-universe.dev/badges/languageserver)](https://reditorsupport.r-universe.dev/#package:languageserver)

`languageserver` brings completion, hover help, navigation, refactoring, diagnostics, and formatting to R editors through the [Language Server Protocol](https://microsoft.github.io/language-server-protocol/).

[Documentation](https://reditorsupport.github.io/languageserver/) · [Five-minute walkthrough](https://reditorsupport.github.io/languageserver/articles/quick-start.html) · [Guide sources](vignettes/)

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

## Services Implemented

- Complete package functions and members, read hover help, and see argument suggestions. [Write and understand R](https://reditorsupport.github.io/languageserver/articles/writing-r.html)
- Follow a call into another file, find references, and rename a parameter. [Navigate and refactor a project](https://reditorsupport.github.io/languageserver/articles/navigation.html)
- Edit and format executable R chunks in a mixed-language document. [R Markdown and Quarto](https://reditorsupport.github.io/languageserver/articles/literate.html)
- Browse the editor providers, the commands that use them, and worked examples. [Feature index](https://reditorsupport.github.io/languageserver/reference/languageserver-capabilities.html) · [Release history](https://reditorsupport.github.io/languageserver/news/index.html)

The server uses incremental tree-sitter parsing for responsive completion, selections, outlines, and folding while you type. The server uses its usual analysis when a syntax tree cannot answer reliably. [Read code while you type](https://reditorsupport.github.io/languageserver/articles/reading-code.html#read-code-while-you-type)

### Package semantics

A package can describe column selections, class members or module exports with
a versioned JSON manifest. The syntax query engine finds source constructs.
The semantic rules resolve their meaning for completion, navigation and diagnostics.
[Package semantics proposal](inst/language-spec/README.md) · [Configure package models and overlays](inst/language-spec/configuration.md)

### Documenting argument, return, and member types

The server can use explicit roxygen type annotations for member completion, signature help, navigation, and S3 dispatch. A parameter or return value can name a source class, and `@inheritParams` can share parameter descriptions across functions. [Try roxygen type hints](https://reditorsupport.github.io/languageserver/articles/roxygen-type-hints.html)

### S3 method information

Signature Help can show method-specific arguments when the server can infer the input class. [Try an S3 generic](https://reditorsupport.github.io/languageserver/articles/writing-r.html#find-the-arguments-for-an-s3-method)

### Refactoring

Select an expression to extract a variable, select statements to extract a function, or inline a local value when its evaluation is preserved. [Try an extraction](https://reditorsupport.github.io/languageserver/articles/navigation.html#extract-an-expression)

### Go to Definition for S4 methods

Use Go to Definition on an S4 generic to open its source declaration and registered methods. [Explore S4 declarations](https://reditorsupport.github.io/languageserver/articles/development.html#go-to-definition-for-s4-methods)

### Go to Definition for project helpers

Map a test file to its project helpers so Go to Definition can find them while they are closed. [Configure project helpers](https://reditorsupport.github.io/languageserver/articles/development.html#find-a-helper-loaded-by-your-test-runner)

### Generated package definitions

Inspect the generated body of an installed function when its original source file is unavailable. [Open a package definition](https://reditorsupport.github.io/languageserver/articles/navigation.html#generated-package-definitions)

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
