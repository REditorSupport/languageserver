#' Editor features and language server providers
#'
#' Choose a provider below for its editor action, the R code it understands, and a worked example. The workspace server started by
#' [run()] uses the capabilities negotiated with your editor. For open documents in an
#' embedded host, see the features of [run_embedded()] below. To check a different
#' package version, [compare feature
#' availability](https://reditorsupport.github.io/languageserver/articles/development.html#compare-feature-availability).
#'
#' # Which editor features can I use?
#'
#' Several providers use the same R source information. See [member
#' indexing](https://reditorsupport.github.io/languageserver/articles/member-indexing.html),
#' [R expressions in glue strings](https://reditorsupport.github.io/languageserver/articles/glue-expressions.html),
#' [data frames and
#' Polars](https://reditorsupport.github.io/languageserver/articles/data-analysis.html),
#' [classes and
#' methods](https://reditorsupport.github.io/languageserver/articles/classes-and-methods.html),
#' [roxygen type hints](https://reditorsupport.github.io/languageserver/articles/roxygen-type-hints.html),
#' and [R Markdown and
#' Quarto](https://reditorsupport.github.io/languageserver/articles/literate.html).
#'
#' ## Write and read R
#'
#' - [Completion](https://reditorsupport.github.io/languageserver/articles/provider-assistance.html#completion).
#'   Suggest names, arguments, and members (`textDocument/completion`), then inspect a suggestion (`completionItem/resolve`).
#' - [Hover](https://reditorsupport.github.io/languageserver/articles/provider-assistance.html#hover).
#'   Read the signature, value, or help for the binding under the cursor (`textDocument/hover`).
#' - [Signature Help](https://reditorsupport.github.io/languageserver/articles/provider-assistance.html#signature-help).
#'   Show a call's signature and active parameter (`textDocument/signatureHelp`).
#' - [Inlay hints](https://reditorsupport.github.io/languageserver/articles/provider-assistance.html#inlay-hints).
#'   Label positional arguments and inspect their parameter help (`textDocument/inlayHint`, `inlayHint/resolve`).
#'
#' - [Document highlights](https://reditorsupport.github.io/languageserver/articles/provider-document.html#document-highlights).
#'   Highlight occurrences of a binding in the current buffer (`textDocument/documentHighlight`).
#' - [Semantic tokens](https://reditorsupport.github.io/languageserver/articles/provider-document.html#semantic-tokens).
#'   Color R code by role across a file, after edits, or within a range
#'   (`textDocument/semanticTokens/full`, `textDocument/semanticTokens/full/delta`, `textDocument/semanticTokens/range`).
#' - [Document colors](https://reditorsupport.github.io/languageserver/articles/provider-document.html#document-colors).
#'   Show color swatches and replace a color literal (`textDocument/documentColor`, `textDocument/colorPresentation`).
#' - [Inline values](https://reditorsupport.github.io/languageserver/articles/provider-document.html#inline-values).
#'   Identify variables the debugger can display beside the paused code (`textDocument/inlineValue`).
#'
#' ## Explore a file or project
#'
#' \if{html}{\out{<a id="development-providers"></a>}}
#'
#' - [Document symbols](https://reditorsupport.github.io/languageserver/articles/provider-document.html#document-symbols).
#'   Jump to a section or declaration from the outline (`textDocument/documentSymbol`).
#' - [Workspace symbols](https://reditorsupport.github.io/languageserver/articles/provider-document.html#workspace-symbols).
#'   Search for declarations across a project (`workspace/symbol`).
#'
#' - [Go to Definition](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#definition).
#'   Locate the declaration of a binding or member (`textDocument/definition`).
#' - [Go to Type Definition](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#type-definition).
#'   Open the source class for an object (`textDocument/typeDefinition`).
#' - [Go to Implementation](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#implementation).
#'   Open the method selected for a generic call (`textDocument/implementation`).
#' - [Generated package definitions](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#generated-definitions).
#'   Read installed function source in a virtual document (`workspace/textDocumentContent`).
#'   The server can request `workspace/textDocumentContent/refresh` when its content changes.
#' - [Find References](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#references).
#'   List uses of the selected binding (`textDocument/references`).
#' - [Call hierarchy](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#call-hierarchy).
#'   Explore callers and callees (`textDocument/prepareCallHierarchy`, `callHierarchy/incomingCalls`, `callHierarchy/outgoingCalls`).
#' - [CodeLens](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#code-lens).
#'   Show and open call counts above functions (`textDocument/codeLens`, `codeLens/resolve`).
#' - [Type hierarchy](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#type-hierarchy).
#'   Browse parent and child classes (`textDocument/prepareTypeHierarchy`, `typeHierarchy/supertypes`, `typeHierarchy/subtypes`).
#'
#' - [Document links](https://reditorsupport.github.io/languageserver/articles/provider-document.html#document-links).
#'   Open a linked file (`textDocument/documentLink`, `documentLink/resolve`).
#' - [Folding ranges](https://reditorsupport.github.io/languageserver/articles/provider-document.html#folding-ranges).
#'   Collapse code or document sections (`textDocument/foldingRange`).
#' - [Selection ranges](https://reditorsupport.github.io/languageserver/articles/provider-document.html#selection-ranges).
#'   Grow a selection through enclosing expressions (`textDocument/selectionRange`).
#'
#' ## Change code
#'
#' - [Rename](https://reditorsupport.github.io/languageserver/articles/provider-navigation.html#rename).
#'   Check a rename target and update its uses (`textDocument/prepareRename`, `textDocument/rename`).
#'
#' - [Linked editing](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#linked-editing).
#'   Edit a roxygen parameter tag and its formal together (`textDocument/linkedEditingRange`).
#' - [Code actions](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#code-actions).
#'   Fix or suppress a finding, apply Fix All, extract code, or inline a variable (`textDocument/codeAction`).
#' - [Execute command](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#execute-command).
#'   Open refactoring help from the code-action menu (`workspace/executeCommand` with client support for `window/showDocument`).
#'
#' ## Diagnose and format
#'
#' - [Diagnostics](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#diagnostics).
#'   Receive findings in the buffer and Problems list (`textDocument/publishDiagnostics`).
#' - [Document formatting](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#document-formatting).
#'   Format an entire file (`textDocument/formatting`).
#' - [Range formatting](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#range-formatting).
#'   Format one selection or several disjoint selections (`textDocument/rangeFormatting`, `textDocument/rangesFormatting`).
#' - [On-type formatting](https://reditorsupport.github.io/languageserver/articles/provider-editing.html#on-type-formatting).
#'   Format as you type a trigger character (`textDocument/onTypeFormatting`).
#'
#' # Which features can an embedded host use?
#'
#' A host such as a dedicated webR worker starts [run_embedded()]
#' and exchanges JSON-RPC strings with its editor. The host reads the response to
#' `initialize` to discover which capabilities this server advertises.
#'
#' - **Reading and writing.** Completion and item resolution, hover, Signature Help,
#'   document symbols and highlights, folding, and selection ranges are available.
#'   Embedded hosts can request semantic tokens for the full document or a range.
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
#' - **Glue highlighting.** An editor that supports
#'   `workspace/semanticTokens/refresh` can recolor already-open documents when you change
#'   glue highlighting settings. [Glue
#'   templates](https://reditorsupport.github.io/languageserver/articles/glue-expressions.html)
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
#' The server's response to `initialize` shows the capabilities enabled for that client.
#'
#' @seealso [run()], [run_embedded()], [languageserver-settings], [languageserver-backends]
#' @name languageserver-capabilities
NULL
