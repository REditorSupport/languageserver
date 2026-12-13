#' R language server settings
#'
#' To change a setting for one editor, send it in that client's R language server
#' configuration. For example, this LSP configuration asks for inline signatures and value
#' previews in the completion list.
#'
#' ```json
#' {
#'   "r": {
#'     "lsp": {
#'       "completion_label_details": true
#'     }
#'   }
#' }
#' ```
#'
#' These tables describe the workspace server started by [run()]. For the diagnostics
#' controls supported by [run_embedded()] and its host-supplied package context, see
#' the [embedded host guide](https://reditorsupport.github.io/languageserver/articles/embedded.html).
#'
#' Clients use different configuration files. In VS Code's `settings.json`, the
#' corresponding key is `"r.lsp.completion_label_details"`. To set the same value in R, put
#' the following in an `.Rprofile` read by the **server's R process**, then restart the
#' language server.
#'
#' ```r
#' options(languageserver.completion_label_details = TRUE)
#' ```
#'
#' An explicit `languageserver.*` R option takes precedence over the corresponding workspace
#' setting. The entries below give the key after `r.lsp.` or `languageserver.`, its default
#' as an R value, and its effect.
#'
#' # Completion, help, and the outline
#'
#' \if{html}{\out{<a id="development-settings"></a>}}
#'
#' \describe{
#' \item{\code{package_semantics}}{\code{TRUE}.
#' Read compatible JSON package semantics. Use \code{FALSE} to disable, a project-relative
#' configuration file or an inline configuration object to select bases and overlays.}
#' \item{\code{extensions}}{\code{character(0)}.
#' Installed R packages explicitly enabled as experimental executable analysis providers.}
#' \item{\code{member_completion}}{\code{TRUE}.
#' Infer members such as `obj$field` and S4 slots such as `obj@slot`. Also supplies member
#' arguments, signatures, hover help, and definitions where the source is known.}
#' \item{\code{s3_dispatch}}{\code{TRUE}.
#' Use inferred S3 methods for argument suggestions, signature help, and hover. Can be set
#' independently of member completion.}
#' \item{\code{roxygen_type_hints}}{\code{TRUE}.
#' Use leading type markers in source roxygen comments to infer members and S3 dispatch.
#' Changing this setting leaves ordinary inference from code available.}
#' \item{\code{roxygen_advisory_type_hints}}{\code{FALSE}.
#' When roxygen type hints are enabled, also use verified Markdown class links and
#' recognized class descriptions to suggest members. S3 dispatch and annotation Rename
#' require explicit markers. See the [roxygen type hints
#' guide](https://reditorsupport.github.io/languageserver/articles/roxygen-type-hints.html).}
#' \item{\code{snippet_support}}{\code{TRUE}.
#' Insert supported completions as snippets in clients that accept them.}
#' \item{\code{completion_label_details}}{\code{FALSE}.
#' Show signatures and type or value previews alongside suggestions in clients that display
#' label details. Selected-item details also work with the default.}
#' \item{\code{max_completions}}{\code{200}.
#' Maximum number of suggestions to return.}
#' \item{\code{rich_documentation}}{\code{TRUE}.
#' Render installed-package help as rich Markdown when `rmarkdown` and Pandoc are available.
#' Otherwise the server uses text help.}
#' \item{\code{inlay_hints_minimum_arguments}}{\code{2L}.
#' Minimum number of supplied arguments for a call to show parameter-name hints.}
#' \item{\code{inlay_hints_minimum_argument_length}}{\code{2L}.
#' Minimum number of characters in a parameter name for a hint. An initial dot is excluded.}
#' \item{\code{nline_to_break_succession}}{\code{2L}.
#' Number of consecutive blank lines that separate section groups in the outline and folding
#' ranges.}
#' \item{\code{glue_highlighting}}{\code{TRUE}.
#' Use semantic tokens to color embedded R in recognized glue templates.}
#' \item{\code{glue_highlight_functions}}{\code{list()}.
#' Customize highlighting by exact call spelling. Set its value to the position of an
#' unnamed template argument (starting at 1), a named argument, or `FALSE` to disable
#' highlighting for that spelling.}
#' \item{\code{link_file_size_limit}}{\code{16777216}.
#' Maximum size in bytes (16 MiB) of the target file when resolving a document link.}
#' }
#'
#' # Diagnostics and formatting
#'
#' \describe{
#' \item{\code{diagnostics}}{\code{TRUE}.
#' Publish diagnostics from the selected linter.}
#' \item{\code{diagnostics_backend}}{\code{"lintr"}.
#' Select `lintr` or `jarl` for diagnostics.}
#' \item{\code{formatting_backend}}{\code{"styler"}.
#' Select `styler` or `air` for formatting.}
#' \item{\code{backend_options}}{\code{list()}.
#' Per-backend overrides for the executable, timeout in seconds (10 by default), and named
#' environment variables.}
#' \item{\code{lint_cache}}{\code{FALSE}.
#' Allow lintr to cache results for files on disk.}
#' \item{\code{diagnostics_cache_ttl}}{\code{5}.
#' Seconds the server can reuse matching diagnostics in memory. Set to `0` to disable
#' reuse.}
#' \item{\code{diagnostics_delay}}{\code{0.75}.
#' Seconds to wait before linting after a parse.}
#' \item{\code{parse_delay}}{\code{0.15}.
#' Seconds to wait before parsing after a text change.}
#' \item{\code{diagnostics_cache_max_mb}}{\code{16}.
#' Memory budget in MiB for a workspace's diagnostics cache.}
#' \item{\code{parse_cache_max_mb}}{\code{64}.
#' Memory budget in MiB for a workspace's cached document parses.}
#' }
#'
#' The server creates the two memory budgets when it opens a workspace. Set them in the
#' server's R profile before opening the project. For installation commands and the
#' formatting modes available with each backend, see [Diagnose and format
#' code](https://reditorsupport.github.io/languageserver/articles/diagnostics-formatting.html).
#' To supply an R function as the formatting style or a custom backend, see [Custom styles
#' and adapters][languageserver-backends].
#'
#' # Workspace indexing
#'
#' \describe{
#' \item{\code{index_mode}}{\code{"auto"}.
#' `auto` discovers package sources and indexes ordinary declarations before loading their
#' full semantic analysis on demand. In script folders it selects `lazy`. Explicit `full`
#' also loads package documents eagerly. `lazy` starts with open files and their static source dependencies.
#' `off` disables workspace indexing and uses the legacy package-loading behavior.}
#' \item{\code{project_helpers}}{\code{list()}.
#' Map caller globs to workspace-relative helper filenames for Go to Definition. Requires an
#' active workspace index.}
#' \item{\code{index_include}}{\code{"**/*.R"}.
#' Workspace-relative glob or list of globs to include. Matching ignores case.}
#' \item{\code{index_exclude}}{\code{c("**/.git/**", "**/.svn/**", "**/.hg/**",
#'   "**/renv/**", "**/packrat/**", "**/.Rproj.user/**",
#'   "**/.cache/**", "**/node_modules/**", "**/build/**", "**/dist/**")}.
#' Workspace-relative glob or list of globs to exclude.}
#' \item{\code{index_max_files}}{\code{10000L}.
#' Maximum number of eligible R files discovered per workspace.}
#' \item{\code{index_max_file_size_mb}}{\code{2}.
#' Maximum size in MiB of each file included in the index.}
#' \item{\code{index_batch_size}}{\code{20L}.
#' Maximum number of shallow file summaries to build in one idle batch.}
#' \item{\code{index_time_budget_ms}}{\code{25}.
#' Approximate time budget in milliseconds for each batch.}
#' \item{\code{index_persistent_cache}}{\code{TRUE}.
#' Save workspace summaries and reusable closed package source parses under
#' `file.path(tools::R_user_dir("languageserver", "cache"), "workspace-index")`.
#' Package workspaces in automatic mode use this cache. The server checks the
#' current file inventory and reuses valid entries on reopen. In automatic mode,
#' a fully indexed closed source with certified names and no unaccounted
#' cross-file effects can answer catalog queries before its syntax is loaded.
#' Open editor
#' buffers take precedence. Lazy indexes live in memory.}
#' }
#'
#' Package metadata and rendered help use a separate disk cache rooted at
#' `tools::R_user_dir("languageserver", "cache")`. Set the R option
#' `languageserver.package_cache_dir` to a directory or to `FALSE` to disable this cache.
#' The environment variable `R_LANGSVR_PACKAGE_CACHE_DIR` can set the directory when the R
#' option is absent. If metadata workers time out on a slow machine, set
#' `R_LANGSVR_TIMEOUT_SCALE` to a multiplier such as `3` to give them more time.
#'
#' # Logging and client capabilities
#'
#' \describe{
#' \item{\code{debug}}{\code{FALSE}.
#' Log details about startup and server activity.}
#' \item{\code{trace}}{\code{FALSE}.
#' Include protocol trace output. A client can also change tracing during a session.}
#' \item{\code{log_file}}{\code{NULL}.
#' Write logs to standard error by default. Supply a path to append to a file.}
#' \item{\code{server_capabilities}}{\code{list()}.
#' Override individual entries in the capabilities advertised to the client. See [Client
#' capabilities][languageserver-capabilities].}
#' }
#'
#' @seealso [languageserver-backends], [languageserver-capabilities], [run()]
#' @name languageserver-settings
NULL
