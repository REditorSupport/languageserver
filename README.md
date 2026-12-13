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

| [Provider guides](https://reditorsupport.github.io/languageserver/reference/languageserver-capabilities.html) | [LSP 3.18 specification](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/) |
| --- | --- |
| [Call hierarchy](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#call-hierarchy) | [`textDocument/prepareCallHierarchy`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_prepareCallHierarchy) · [`callHierarchy/incomingCalls`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#callHierarchy_incomingCalls) · [`callHierarchy/outgoingCalls`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#callHierarchy_outgoingCalls) |
| <a id="refactoring"></a>[Code actions](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#code-actions) | [`textDocument/codeAction`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_codeAction) |
| [CodeLens](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#code-lens) | [`textDocument/codeLens`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_codeLens) · [`codeLens/resolve`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#codeLens_resolve) |
| <a id="documenting-argument-return-and-member-types"></a>[Completion](https://reditorsupport.github.io/languageserver/articles/provider-assistance.html#completion) | [`textDocument/completion`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_completion) · [`completionItem/resolve`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#completionItem_resolve) |
| [Diagnostics](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#diagnostics) | [`textDocument/publishDiagnostics`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_publishDiagnostics) · [`textDocument/diagnostic`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_diagnostic) · [`workspace/diagnostic/refresh`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#diagnostic_refresh) |
| [Document colors](https://reditorsupport.github.io/languageserver/articles/provider-document.html#document-colors) | [`textDocument/documentColor`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_documentColor) · [`textDocument/colorPresentation`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_colorPresentation) |
| [Document formatting](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#document-formatting) | [`textDocument/formatting`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_formatting) |
| [Document highlights](https://reditorsupport.github.io/languageserver/articles/provider-document.html#document-highlights) | [`textDocument/documentHighlight`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_documentHighlight) |
| [Document links](https://reditorsupport.github.io/languageserver/articles/provider-document.html#document-links) | [`textDocument/documentLink`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_documentLink) · [`documentLink/resolve`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#documentLink_resolve) |
| [Document symbols](https://reditorsupport.github.io/languageserver/articles/provider-document.html#document-symbols) | [`textDocument/documentSymbol`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_documentSymbol) |
| [Execute command](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#execute-command) | [`workspace/executeCommand`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#workspace_executeCommand) |
| [Find references](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#references) | [`textDocument/references`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_references) |
| [Folding ranges](https://reditorsupport.github.io/languageserver/articles/provider-document.html#folding-ranges) | [`textDocument/foldingRange`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_foldingRange) |
| <a id="go-to-definition-for-s4-methods"></a><a id="go-to-definition-for-project-helpers"></a>[Go to definition](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#definition) | [`textDocument/definition`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_definition) |
| [Go to implementation](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#implementation) | [`textDocument/implementation`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_implementation) |
| [Go to type definition](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#type-definition) | [`textDocument/typeDefinition`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_typeDefinition) |
| [Hover](https://reditorsupport.github.io/languageserver/articles/provider-assistance.html#hover) | [`textDocument/hover`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_hover) |
| [Inlay hints](https://reditorsupport.github.io/languageserver/articles/provider-assistance.html#inlay-hints) | [`textDocument/inlayHint`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_inlayHint) · [`inlayHint/resolve`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#inlayHint_resolve) |
| [Inline values](https://reditorsupport.github.io/languageserver/articles/provider-document.html#inline-values) | [`textDocument/inlineValue`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_inlineValue) |
| [Linked editing](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#linked-editing) | [`textDocument/linkedEditingRange`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_linkedEditingRange) |
| [On-type formatting](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#on-type-formatting) | [`textDocument/onTypeFormatting`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_onTypeFormatting) |
| [Range formatting](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#range-formatting) | [`textDocument/rangeFormatting`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_rangeFormatting) · [`textDocument/rangesFormatting`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#documentRangesFormattingParams) |
| [Rename](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#rename) | [`textDocument/prepareRename`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_prepareRename) · [`textDocument/rename`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_rename) |
| [Selection ranges](https://reditorsupport.github.io/languageserver/articles/provider-document.html#selection-ranges) | [`textDocument/selectionRange`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_selectionRange) |
| [Semantic tokens](https://reditorsupport.github.io/languageserver/articles/provider-document.html#semantic-tokens) | [`textDocument/semanticTokens/full`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#semanticTokens_fullRequest) · [`textDocument/semanticTokens/full/delta`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#semanticTokens_deltaRequest) · [`textDocument/semanticTokens/range`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#semanticTokens_rangeRequest) · [`workspace/semanticTokens/refresh`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#semanticTokens_refreshRequest) |
| <a id="s3-method-information"></a>[Signature help](https://reditorsupport.github.io/languageserver/articles/provider-assistance.html#signature-help) | [`textDocument/signatureHelp`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_signatureHelp) |
| <a id="generated-package-definitions"></a>[Text document content (generated definitions)](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#generated-definitions) | [`workspace/textDocumentContent`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#workspace_textDocumentContent) · [`workspace/textDocumentContent/refresh`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#workspace_textDocumentContentRefresh) |
| [Type hierarchy](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#type-hierarchy) | [`textDocument/prepareTypeHierarchy`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#textDocument_prepareTypeHierarchy) · [`typeHierarchy/supertypes`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#typeHierarchy_supertypes) · [`typeHierarchy/subtypes`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#typeHierarchy_subtypes) |
| [Workspace symbols](https://reditorsupport.github.io/languageserver/articles/provider-document.html#workspace-symbols) | [`workspace/symbol`](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/#workspace_symbol) |

[Release compatibility](https://reditorsupport.github.io/languageserver/articles/development.html#compare-feature-availability) · [Embedded providers](https://reditorsupport.github.io/languageserver/articles/embedded.html#choose-the-server-for-an-editor-feature)

### Package semantics

A package can describe column selections, class members or module exports with
a versioned JSON manifest. The syntax query engine finds source constructs.
The semantic rules resolve their meaning for completion, navigation and diagnostics.
[Package semantics proposal](inst/language-spec/README.md) · [Configure package models and overlays](inst/language-spec/configuration.md)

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
