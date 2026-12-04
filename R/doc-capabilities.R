#' Editor features and language server providers
#'
#' Choose an editor action below to see an R example. The actions below apply to the
#' workspace server started by [run()]. Actions are available in **CRAN 0.3.22**
#' unless marked **Development**. The development build adds navigation providers and
#' an [embedded server][run_embedded] for open documents. [Development
#' examples](https://reditorsupport.github.io/languageserver/articles/development.html) and
#' [Release history](https://reditorsupport.github.io/languageserver/news/index.html)
#'
#' # Which editor features can I use?
#'
#' ## Write and read R
#'
#' - [Complete a name, argument, value, or
#'   member](https://reditorsupport.github.io/languageserver/articles/writing-r.html) and
#'   [inspect the selected
#'   suggestion](https://reditorsupport.github.io/languageserver/articles/writing-r.html#inspect-a-completion).
#'   `textDocument/completion`, `completionItem/resolve`.
#' - [Hover over a symbol for its definition, signature, or
#'   documentation](https://reditorsupport.github.io/languageserver/articles/writing-r.html#inspect-a-completion).
#'   `textDocument/hover`.
#' - [See a call's signature and active
#'   parameter](https://reditorsupport.github.io/languageserver/articles/writing-r.html#match-arguments-as-you-type).
#'   `textDocument/signatureHelp`.
#' - [Show parameter names beside arguments and inspect a
#'   hint](https://reditorsupport.github.io/languageserver/articles/reading-code.html#show-parameter-hints).
#'   `textDocument/inlayHint`, `inlayHint/resolve`.
#' - [Highlight occurrences of the symbol under the
#'   cursor](https://reditorsupport.github.io/languageserver/articles/reading-code.html#highlight-a-symbol).
#'   `textDocument/documentHighlight`.
#' - [Color code by its role in
#'   R](https://reditorsupport.github.io/languageserver/articles/reading-code.html#read-semantic-highlighting),
#'   across a file, after edits, or in a range. `textDocument/semanticTokens/full`,
#'   `textDocument/semanticTokens/full/delta`, `textDocument/semanticTokens/range`.
#' - [Show a swatch and choose a new color
#'   literal](https://reditorsupport.github.io/languageserver/articles/reading-code.html#edit-a-color).
#'   `textDocument/documentColor`, `textDocument/colorPresentation`.
#' - [See variable values beside the source during a debugging
#'   session](https://reditorsupport.github.io/languageserver/articles/reading-code.html#see-values-while-debugging).
#'   `textDocument/inlineValue`.
#'
#' ## Explore a file or project
#'
#' - [Open the outline and jump to a section or
#'   declaration](https://reditorsupport.github.io/languageserver/articles/reading-code.html#navigate-the-outline).
#'   `textDocument/documentSymbol`.
#' - [Search for symbols across the
#'   workspace](https://reditorsupport.github.io/languageserver/articles/navigation.html#find-symbols-across-a-workspace).
#'   `workspace/symbol`.
#' - [Go to a source
#'   definition](https://reditorsupport.github.io/languageserver/articles/navigation.html#follow-a-function-into-another-file).
#'   `textDocument/definition`.
#' - [Inspect a generated definition for an installed package
#'   function](https://reditorsupport.github.io/languageserver/articles/navigation.html#generated-package-definitions).
#'   `workspace/textDocumentContent`. The server can request
#'   `workspace/textDocumentContent/refresh` when the content changes.
#' - [Find references to a
#'   binding](https://reditorsupport.github.io/languageserver/articles/navigation.html#find-references-and-rename-a-binding).
#'   `textDocument/references`.
#' - [Discover callers and callees in Call
#'   Hierarchy](https://reditorsupport.github.io/languageserver/articles/navigation.html#inspect-incoming-and-outgoing-calls).
#'   `textDocument/prepareCallHierarchy`, `callHierarchy/incomingCalls`,
#'   `callHierarchy/outgoingCalls`.
#' - [Show and open a call-count
#'   CodeLens](https://reditorsupport.github.io/languageserver/articles/navigation.html#read-call-counts-with-codelens).
#'   `textDocument/codeLens`, `codeLens/resolve`.
#' - [Browse parent and child classes in Type
#'   Hierarchy](https://reditorsupport.github.io/languageserver/articles/classes-and-methods.html#browse-a-type-hierarchy).
#'   `textDocument/prepareTypeHierarchy`, `typeHierarchy/supertypes`,
#'   `typeHierarchy/subtypes`.
#' - [Detect a file link and open its
#'   target](https://reditorsupport.github.io/languageserver/articles/reading-code.html#follow-a-file-link).
#'   `textDocument/documentLink`, `documentLink/resolve`.
#' - [Fold code or progressively expand a
#'   selection](https://reditorsupport.github.io/languageserver/articles/reading-code.html#fold-code-and-expand-a-selection).
#'   `textDocument/foldingRange`, `textDocument/selectionRange`.
#'
#' ## Change code
#'
#' - [Check a rename target and update its
#'   uses](https://reditorsupport.github.io/languageserver/articles/navigation.html#find-references-and-rename-a-binding).
#'   `textDocument/prepareRename`, `textDocument/rename`.
#' - [Edit a roxygen parameter tag and its formal
#'   together](https://reditorsupport.github.io/languageserver/articles/reading-code.html#link-a-parameter-to-its-documentation).
#'   `textDocument/linkedEditingRange`.
#' - [Fix or suppress a finding, Fix All, extract, or inline
#'   code](https://reditorsupport.github.io/languageserver/articles/editing-actions.html).
#'   `textDocument/codeAction`.
#' - [Open the refactoring guide from a code-action
#'   menu](https://reditorsupport.github.io/languageserver/articles/editing-actions.html#open-refactoring-help).
#'   `workspace/executeCommand` with client support for `window/showDocument`.
#'
#' ## Diagnose and format
#'
#' - [See lint findings in the buffer or the Problems
#'   list](https://reditorsupport.github.io/languageserver/articles/diagnostics-formatting.html#read-a-lint-finding).
#'   The server sends `textDocument/publishDiagnostics` to the editor.
#' - [Format an entire
#'   document](https://reditorsupport.github.io/languageserver/articles/diagnostics-formatting.html).
#'   `textDocument/formatting`.
#' - [Format a selection or multiple disjoint
#'   selections](https://reditorsupport.github.io/languageserver/articles/diagnostics-formatting.html#format-one-or-more-selections).
#'   `textDocument/rangeFormatting`, `textDocument/rangesFormatting`.
#' - [Format while
#'   typing](https://reditorsupport.github.io/languageserver/articles/diagnostics-formatting.html#format-as-you-type).
#'   `textDocument/onTypeFormatting`.
#'
#' ## Development providers
#'
#' - [Go to the source class of an
#'   object](https://reditorsupport.github.io/languageserver/articles/classes-and-methods.html#open-the-type-or-implementation).
#'   `textDocument/typeDefinition`.
#' - [Go to the selected implementation of a
#'   generic](https://reditorsupport.github.io/languageserver/articles/classes-and-methods.html#open-the-type-or-implementation).
#'   `textDocument/implementation`.
#'
#' For features built on these providers, see the guides to [data frames and
#' Polars](https://reditorsupport.github.io/languageserver/articles/data-analysis.html),
#' [classes and
#' methods](https://reditorsupport.github.io/languageserver/articles/classes-and-methods.html),
#' [roxygen type hints (development)](https://reditorsupport.github.io/languageserver/articles/roxygen-type-hints.html),
#' and [R Markdown and
#' Quarto](https://reditorsupport.github.io/languageserver/articles/literate.html). The
#' [development
#' guide](https://reditorsupport.github.io/languageserver/articles/development.html)
#' describes additions to the released providers.
#'
#' # Which features can an embedded host use?
#'
#' **Development.** A host such as a dedicated webR worker starts [run_embedded()]
#' and exchanges JSON-RPC strings with its editor. The host reads the response to
#' `initialize` to discover which capabilities this server advertises.
#'
#' - **Reading and writing.** Completion and item resolution, hover, Signature Help,
#'   document symbols and highlights, folding, and full-document semantic tokens are
#'   available. Embedded hosts use full token requests for semantic highlighting.
#' - **Navigation and editing.** Go to Definition, Find References, and Rename use open
#'   documents in the same workspace folder. A client can negotiate generated read-only
#'   package definitions and Prepare Rename. A rename that could affect closed files needs
#'   client support for confirming an annotated open-document edit.
#' - **Diagnostics.** The client requests syntax diagnostics with `textDocument/diagnostic`.
#'   When lintr is available and selected, the server also checks infix spacing.
#'   Following a change to the effective diagnostics configuration, a client that supports
#'   refresh can receive `workspace/diagnostic/refresh`.
#' - **Formatting.** With styler installed, the host can request whole-document formatting.
#'   For workspace indexing, call or type hierarchy, code actions, and additional
#'   formatting modes, use the workspace server.
#'
#' [Embedded hosts and webR](https://reditorsupport.github.io/languageserver/articles/embedded.html)
#' shows a complete exchange and how to share a separate R session's package search order.
#'
#' # How does the editor keep results up to date?
#'
#' - **Open buffers.** The editor sends `textDocument/didOpen`, incremental
#'   `textDocument/didChange`, `textDocument/didSave`, and `textDocument/didClose`.
#'   Positions use UTF-16. The server reads unsaved text for completion and navigation and
#'   drops superseded work after edits.
#' - **Projects.** Adding or removing a workspace folder sends
#'   `workspace/didChangeWorkspaceFolders`. Changes to watched files arrive through
#'   `workspace/didChangeWatchedFiles`. The server uses these to update project information
#'   and lint or formatter configuration. Clients supporting work-done progress can display
#'   indexing updates through `window/workDoneProgress/create` and `$/progress`. [Workspace
#'   indexing][languageserver-settings]
#' - **Settings.** The editor sends `workspace/didChangeConfiguration` when its settings
#'   change. For clients supporting dynamic registration, the server uses
#'   `client/registerCapability` and `client/unregisterCapability` to update the available
#'   formatting commands. If a selected backend is unavailable, `window/showMessage` can
#'   display the reason. [Server settings][languageserver-settings]
#' - **Session.** The editor and server negotiate capabilities with `initialize` and
#'   `initialized`. Clients can cancel a pending request with `$/cancelRequest`, change
#'   protocol tracing with `$/setTrace`, and end a session with `shutdown` and `exit`.
#'   [Collect a server
#'   log](https://reditorsupport.github.io/languageserver/articles/troubleshooting.html#capture-a-server-log)
#'
#' # Why can two editors show different results?
#'
#' - **Installed package source.** Go to Definition can show a generated function body when
#'   a definition has no source location. An editor supporting LSP text document content can
#'   open it as a read-only virtual document and refresh it. Other clients receive a
#'   generated temporary file. Editing that copy has no effect on the installed function.
#' - **Formatting commands.** With dynamic registration the editor can update its formatting
#'   commands when the backend changes. A client with static capabilities learns the
#'   available modes when it starts. For that client, set the formatting backend in the
#'   server's R profile and restart it. [Available formatting
#'   modes](https://reditorsupport.github.io/languageserver/articles/diagnostics-formatting.html)
#' - **Refactoring help.** Editors supporting both code-action documentation and opening a
#'   URL can show a documentation link in the refactoring menu. [Navigation and
#'   refactoring](https://reditorsupport.github.io/languageserver/articles/navigation.html)
#' - **Glue highlighting (development).** An editor that supports
#'   `workspace/semanticTokens/refresh` can recolor already-open documents when you change
#'   glue highlighting settings. [Glue
#'   templates](https://reditorsupport.github.io/languageserver/articles/development.html#edit-r-inside-a-glue-string)
#'
#' # Override an advertised capability
#'
#' If another tool already supplies a feature, set the corresponding capability in the R
#' profile read at server startup. For example, to leave Go to Definition to another
#' provider, add this to `.Rprofile` and restart the server.
#'
#' ```r
#' options(languageserver.server_capabilities = list(
#'     definitionProvider = FALSE
#' ))
#' ```
#'
#' See the capability definitions for the CRAN release and the development branch. [CRAN
#' 0.3.22
#' capabilities](https://github.com/REditorSupport/languageserver/blob/v0.3.22/R/capabilities.R)
#' and [Development
#' capabilities](https://github.com/REditorSupport/languageserver/blob/master/R/capabilities.R)
#'
#' @seealso [run()], [run_embedded()], [languageserver-settings], [languageserver-backends]
#' @name languageserver-capabilities
NULL
