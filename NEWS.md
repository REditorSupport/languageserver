# languageserver (development version)

- Completion, Hover and Signature Help follow the instances returned by
  `arrow::ReadableFile$create(path)` and `arrow::RecordBatchFileReader$create(f)`
  when the installed Arrow 26.x factories match their known implementations.

- Completion, Hover and Signature Help recognize custom methods on R6
  class generators from installed packages, including methods like `$create()`.

- When a large package exceeds the member metadata limit, Completion and
  Hover can still use its exported R6 classes and their inherited members.

- Repeated type hierarchy requests reuse indexed source paths while
  continuing to prefer unsaved editor buffers.

- Parameter References and Rename can skip more closed files by checking
  named arguments, including partial matches and quoted names. A glue
  expression containing a possible named call still receives full analysis.

- Reopening a package starts the index worker alongside package metadata
  preparation. Small cached summaries share a transfer while the server
  continues to check for edits between batches.

- Find References and Rename for a package function's parameter can skip
  files that cannot supply a named call. The server checks both the old
  and proposed names for possible matches before returning edits.

- Completion and Hover can show fields and methods of a simple R6 class
  from a closed package file while unrelated metadata jobs are running.
  This also works just after assigning an instance with `box <- Box$new()`.

- Go to Definition can load just the file declaring a class generator in
  another package source. Go to Type Definition and Prepare Type Hierarchy
  can follow a unique R6 generator. Parent and child lookups use indexed
  class declarations when available.

- Completion help preserves paragraphs, lists and code from installed R
  documentation, including the selection helpers in `dplyr::select` (#527).

- Hover and Go to Definition now agree on known columns in data.table,
  dplyr, `with()` and `subset()` expressions. Hovering over `.env$name`
  in a dplyr expression shows the enclosing variable.

- In package projects, Go to Definition can follow a name to its declaration
  in the same file without loading every source file. Preparing a type
  hierarchy at a class declaration can use the open document directly.

# languageserver 0.3.23

- Signature help recognizes backticked function names, including calls such as
  ``base::`%in%`(1, 1:10)``.

- Package name completions insert `::` in R expressions and open suggestions
  for the package's exports in VS Code. Package arguments such as
  `library(package = ...)` complete to the plain name (#523).

- Add an experimental syntax query API for package authors. A portable rule
  can locate calls, identifiers and source ranges using either parser. See
  `?syntax_query_compile` for a column-selector example.

- Completion now tells the editor which text to replace. In R Markdown, accepting
  a name with a dot such as `is.na` no longer repeats the part before the dot
  (REditorSupport/vscode-R#821). Names following an infix operator such as
  `%>%` can still complete when an older native lexer is loaded (#951).

- Document highlights now wait for the current editor text after opening or
  editing a file. Clicking a lexical name can highlight its occurrences while
  package indexing continues.

- CodeLens call counts yield to edits, hover, and other editor requests while
  searching a prepared workspace. Cancelling a lens drops its remaining work.

- During package startup, semantic tokens, name completion, hover and signature
  help can answer from the open buffer and available package information.
  A closed declaration is loaded on demand. Background file parses leave
  capacity for edits, including when an unrelated package lookup is running.

- Go to Definition can follow an edited arithmetic read to an unshadowed
  parameter or an unambiguous scalar binding in the same document while its
  semantic analysis is pending.

- Fix startup and workspace indexing when the R library or workspace path
  contains non-ASCII characters (#943).

- On Windows, reopening a workspace picks up in-place source edits that
  preserve file size and modification time. Unchanged files can reuse their
  workspace index entries (#960).

- Return folding ranges and ordinary document symbols from current plain R
  source during edits and startup. In large files, edits to an isolated
  arithmetic expression can reuse previously requested folds and outlines.

- Speed up package workspace indexing by prioritizing source files over
  background metadata jobs, sharing equivalent S3 lookups and storing smaller
  disk summaries. The server renders documentation for closed-file functions
  on first use. Existing workspace index caches rebuild once after updating.

- Show the number of remaining R package metadata jobs in the editor, including
  after workspace files have finished indexing.

- Reopening a package with editor tabs can now show parameter-name hints
  for ordinary calls without loading every package source. Restoring cached
  member information also spends less time validating S3 methods.

- On a warm reopen, the index worker can checkpoint just the changed files
  and open-buffer removals. Fresh member workers reuse validated package
  installation information across requests. The metadata cache retains up to
  2,048 records within its 256 MiB disk budget so that a full-package read
  can reuse more S3 and member records across import contexts.

- Automatic code actions, document links, call counts and parameter hints
  use the package catalog to find the sources they need. An ambiguous
  display request loads additional files in cancellable batches and keeps
  automatic indexing in catalog mode. The server can return parameter
  hints and quick fixes when an unrelated package file cannot be parsed.

- Reuse recently completed package metadata for up to ten minutes when opening
  R files with the same imports. Compact cache entries keep more import
  combinations in memory. Qualifying a package that was successfully attached,
  such as calling `R6::R6Class()` after `library(R6)`, can reuse its result.
  Overlapping workers now preserve the latest package metadata after a save,
  including when a fresh result is usable only for the waiting documents.

- Use incremental tree-sitter syntax trees for completion in open R documents
  and executable R Markdown and Quarto cells. Typing a qualified name such as
  `stats::med` can use the available package information immediately. Simple
  accessor edits can also return a current outline and folding ranges while
  background analysis runs. Large files and slow syntax queries fall back to
  the normal analysis path to keep the editor responsive.

- Preserve the scope of surrounding functions during recovery from an isolated
  unfinished accessor. A top-level `box$` following a long function now
  offers fields of the global `box` even if the function defines its own.

- Offer member completion for package objects when `library()` or `require()`
  is called inside `suppressPackageStartupMessages()`, `try()`, `tryCatch()`,
  or another supported base R wrapper, including on the first completion request.

- Add `run_embedded()` to serve open R documents over JSON-RPC messages
  in a dedicated webR worker or another R host without subprocesses.
  Notebook cells resolve symbols in their owning workspace folder, generated
  package definitions open read-only, and R Markdown and Quarto diagnostics
  identify errors in individual R chunks. Hosts can supply the execution
  session's package search order, including attached packages whose metadata
  the server cannot inspect.

- Fix a native symbol collision that broke `collections` stack operations
  when languageserver was loaded first in webR (#902).

- Member providers and S3 dispatch now read types from roxygen `@param` and
  `@return` descriptions. In this example, `box$` inside the function and
  `copy_box(Box$new())$` at the call site both offer `value`. A function that
  sometimes returns `NULL` can use `` @return (`Box | NULL`) ``.
  A description can also begin with an Rd marker such as `[\code{Box}]`.
  A hint after grouped parameter names applies to each argument. Enable
  `r.lsp.roxygen_advisory_type_hints` (off by default) to use verified
  Markdown class links such as `` [`Box`] `` and class descriptions for member completion.
  S3 dispatch and Rename require explicit type markers. Set
  `r.lsp.roxygen_type_hints` to `false` to disable documentation-derived inference.
  Renaming a generator updates its references in type annotations.
  A function can inherit argument hints from a local source topic with
  `@inheritParams donor`, `@inherit donor params`, or `@inherit donor`.
  Local `@param` descriptions take precedence. Renaming a donor function
  also updates verified references to its default topic name in these tags. R6 `@field`, S4 `@slot` and S7 `@prop`
  support the same syntax. In the example below, completion inside
  `stored_value()` follows the `ANY` slot and offers the box's `value` field.

  ```r
  Box <- R6::R6Class("Box", public = list(value = 1L))

  #' @slot contents (`Box`) The stored box.
  Crate <- methods::setClass("Crate", slots = c(contents = "ANY"))
  #' @param crate (`Crate`) A crate to inspect.
  stored_value <- function(crate) crate@contents$value
  stored_value(Crate(contents = Box$new()))  # 1L

  #' @param box (`Box`) A box to copy.
  #' @return [\code{Box}] A copy of the box.
  copy_box <- function(box) box$clone()

  copy_box(Box$new())$value  # 1L
  ```

- Rename and Find References distinguish lexical variables from column names
  in data.table queries and common dplyr and base R data masks. An explicit
  `.env$name` selects the enclosing binding. Rename declines edits when a
  bare name could also come from the caller. Go to Definition can locate a
  column declared by a known table constructor.

- Go to Definition can find top-level names in closed project helpers.
  Map test or script globs to helper filenames with `r.lsp.project_helpers`
  (#253, #386, #508).

- Speed up S3 metadata lookup on R versions before 4.6 so signature help can
  show method-specific arguments sooner after startup.

- Release temporary R documents outside the workspace when the editor closes
  them. This prevents memory use and indexing time from growing as Quarto
  opens successive virtual documents (#888).

- Use completion, hover, signature help, Go to Definition, Find References,
  document highlights, and Rename inside `{…}` in quoted or raw strings passed to
  `glue()`, `glue_data()`, `str_glue()`, and `str_glue_data()`. Typing the
  opening `{` can trigger completion. Navigation recognizes named glue
  arguments and statically known data columns (#633, #882).

- Highlight interpolated R with semantic tokens in R files and executable
  R Markdown and Quarto cells. Set `r.lsp.glue_highlighting` to `false` to
  turn this off, or register a wrapper and its template argument with
  `r.lsp.glue_highlight_functions` to highlight it (#777, #886).

- Index chained assignment aliases and quoted operator names in package
  sources. Local navigation now finds parameters of functions assigned with
  `=`, and workspace symbol search handles open files without definitions.

- Follow R6 clones and S7 validator properties in editor requests. Go to
  Definition can open a generated body for installed methods such as
  `pl$scan_csv()` when the package has no source location.

- Follow declarations and reassignments across standalone `{ ... }` blocks
  in workspace symbols, references, rename, member completion and S3 dispatch.
  Extract Function and Inline Variable also recognize statements grouped this way.

- Recognize S7 1.0 class and generic declarations made with `:=` in scripts
  and package sources. Completion and hover follow stored property updates,
  S4 subclasses and typed method arguments.

- S7 argument completion, signature help and inlay hints account for the
  `name` supplied by `:=`. Calls to a source generic can offer the selected
  method's arguments when its dispatch classes are known. Property completion
  and navigation also recognize quoted property names, replacement assignments
  and names forwarded by `deprecated_property()`.

- Speed up parsing and document refactorings in large R files, Fix All with
  many diagnostics, and edits to Quarto or R Markdown documents. Member
  completion in long functions and S3 dispatch across many files also take
  less time.

- Find References on a top-level package function parameter can return its
  declaration, body uses, and named callers while other package files are
  still being indexed.

- Find References, Rename, highlights, call hierarchy and call-count lenses
  distinguish source members by their declarations. Named argument references
  include matching calls to source functions and methods.
- Show parameter hints for resolved member calls. Argument completion, hover
  and signature help recognize extracted functions, quoted member names and
  source reference classes. Class outlines, workspace symbols and semantic
  tokens include declared methods and properties.
- Go to Implementation opens the selected S3 method when static dispatch
  identifies it. Go to Type Definition opens the source class of a receiver
  with a uniquely identified declaration.
- Verify cold package implementations in cancellable background workers.
  Generated file targets distinguish packages with same-named methods.
- Preserve list updates and saved reads when offering Extract Function and
  Inline Variable. Debugger inline values look up the receiver of a field
  access, and documented method parameters support linked editing.
- Complete file paths in quoted `source()` and `sys.source()` arguments,
  recognize static source paths in document links, fold multiline double
  brackets, and provide selection ranges for mixed R and prose selections.

- Make `stringi` optional for a smaller source installation. Install it for
  ICU-based Unicode matching and detection of legacy text encodings (#574).

- Go to Definition on an S4 generic shows its source declaration and visible
  method registrations. This also works for replacement calls, operators and
  literal generic names in calls such as `selectMethod()` (#628).

- Keep highlighting, navigation, completions, outlines, folding, and hints
  available in recoverable R code while typing incomplete expressions such as
  `pkg::`. R Markdown and Quarto recover each R cell independently. Rename and
  refactorings use recovered scopes when their edits can be determined (#869).

- Show nested named functions under their enclosing functions in the document
  outline. For repeated local assignments to the same name, the outline uses
  the last assignment in source order and shows it if it defines a function
  (#559).

- Track functions added to lists and environments with `$` or literal `[[` assignment. Member
  completion, argument suggestions, hover and signature help use the visible
  declaration. Go to Definition opens its source when available (#524).

- Keep the server connection open after responding to `shutdown` until the
  client sends `exit`, preventing broken-pipe errors when clients stop the
  server. Stop background workers and reject further requests while waiting
  for `exit` (#862).

- Make `roxygen2` optional, using plain source-comment text for documentation
  when it is unavailable. Function signatures and installed-package help remain
  available without the package-documentation dependency chain (#125).

- Metadata worker time limits can be raised on slow or heavily loaded machines
  by setting the `R_LANGSVR_TIMEOUT_SCALE` environment variable to a multiplier
  greater than one. The defaults are unchanged.

- The README and website now organize editor features by provider. The guides
  show how completion, hover, navigation, and other providers use the same
  member declarations and expressions inside glue strings.

# languageserver 0.3.22

- Speed up server startup by caching the startup S3 and member metadata bundles
  on disk across sessions, and by probing attached startup packages without
  loading `languageserver` in the child process. A bundle is reused only when
  every package in its dependency graph is unchanged on disk and free of load
  hooks, and it is keyed by the library paths in use (#852).

- Fix `Namespace exceeds snapshot budget` errors when preparing member metadata
  for R6-heavy packages such as `processx`, `httr` and `testthat`. R6 private
  and super member tables are now stored once per class instead of being copied
  into every method (#853).

- Fix the same `Namespace exceeds snapshot budget` error for packages installed
  with source references (`R_KEEP_PKG_SOURCE=yes` or `keep.source.pkgs = TRUE`),
  such as `testthat`. Source references are now stripped from function syntax,
  so member snapshots no longer depend on how a package was installed (#858).

- Fix an undefined-behaviour sanitizer report on CRAN (null pointer passed to
  `memset()`) when indexing empty parse data (#850).

- Speed up XML-backed providers (inlay hints, semantic tokens, folding ranges,
  document symbols, type hierarchy, and code actions) by rewriting XPath queries
  to avoid broad node-set scans and using namespace-free `xml2` lookup wrappers
  (#847, #846).

- Expand semantic token coverage across both parse-data and XML paths while
  retaining R 4.0 compatibility (#845): emit `keyword` tokens for control-flow
  keywords, `\` lambdas, and unqualified `return()` calls (#839); broaden
  `operator` coverage including `=>`, `=`, `::`/`:::`, `@`, `~`, `?`, `:`,
  infix `%...%`, comparison, logical, and arithmetic operators (#840); emit
  `parameter` tokens for named call arguments and scoped formal parameter
  references while respecting local shadowing (#842); attach `readonly` and
  `defaultLibrary` modifiers to built-in constants (`NULL`, `TRUE`, `FALSE`,
  unshadowed `T`/`F`, `Inf`, `NaN`, `NA*`), ellipsis symbols, and the `_` pipe
  placeholder (#843); and split `{roxygen2}` `#'` comments into documentation
  comment, `@tag` macro, and `@param` parameter tokens (#844).

- Show short value, type and shape previews in member completion. The
  `completion_label_details` setting enables inline signatures and tips for
  both members and ordinary symbols; completion lists stay compact by default
  (#857).
- Keep inline completion responsive before full parsing, inspect package
  signatures without invoking active or unforced bindings, and preserve initial
  label annotations during resolution unless the client supports changing them
  (#857).

- Share equivalent ordered package-resolution and member-metadata requests
  across documents, reuse recent successful results, and stop abandoned workers
  when temporary documents close. Retain isolated workers and invalidate reuse
  after package, library, or resolution-setting changes (#836, #834).

- Skip temporary diagnostics through symlink aliases, including macOS `/var`
  and `/private/var`, even after temporary files or directories are deleted
  (#835, #833).

- Resolve relative file definitions and document links against the owning
  workspace folder, including nested folders added or removed during a session
  (#829).

- Keep quoted local names and parameters in capped completion results by
  comparing decoded symbol names with the typed prefix. Preserve quoting,
  escaped names and completion edits when many packages are installed (#828, #827).
- Retry failed or incomplete startup S3 metadata preparation with a cooldown,
  and recover missing startup catalogs asynchronously for open source documents.
  Isolate provider tests from installed packages and startup worker timing while
  retaining real workspace/index coverage and conservative S3 precedence (#828, #827).

- Prepare member metadata with indexed namespace function matching and direct
  eviction of unprotected cache entries, preserving exact identities, LRU order
  and memory limits (#826).
- Coalesce repeated member refreshes: queued work is promoted and running work
  finishes before one fresh validation, instead of restarting on every save.
  Changed document, workspace and package contexts still replace obsolete work (#826).
- Split debug task timings into total, queued and running time using the elapsed
  clock. Redact common credential variables from the debug session header (#826).

- Preserve manual line breaks, delimiters, literal tokens and blank lines when
  formatting on Enter. Indent incomplete control-flow and function headers
  without adding unmatched braces, respect tab indentation, and reject custom
  style edits that would change source tokens or line positions (#832, #771, #697).

- Keep numeric and string request IDs distinct during cancellation, background
  formatting and response dispatch. Normalize equivalent numeric IDs across
  their integer and double representations (#826).
- Discover sourced files inside computed callees, including immediately invoked
  anonymous functions, without evaluating project expressions. Refresh older
  workspace-index caches so unchanged files recover these dependencies (#826).

- Keep argument-value completion working with namespace-qualified default
  helpers and missing arguments. Escape suggested string literals so quotes,
  backslashes and newlines retain their original values (#826).
- Preserve quoted symbol identity and complete ranges in definitions,
  references, highlights and rename, including multiline names with Unicode.
  Quote nonsyntactic replacement names and exclude shadowed local calls from
  workspace function CodeLens counts (#826).
- Rename explicit roxygen `@param` names together with their function parameters,
  preserving descriptions and documentation attached to other functions (#831, #806).
- Decode raw strings and escaped class, slot and member names in type hierarchy
  and class member symbols without evaluating declarations (#826).
- Restart pending parses and refresh diagnostics when documents move between
  workspace folders. Restore saved package content after closing an unsaved
  buffer with workspace indexing disabled (#826).
- Reduce repeated copying during default extraction and rename edit creation,
  invalidate pending disk snapshots once per edit, and share one UTF-8 byte
  index across each CLI diagnostic batch (#826).

- Lint client-only and new file buffers through temporary text sources when
  their paths do not exist on the server. Preserve accessible local or owning
  workspace configuration, inline exclusions and terminal-newline checks
  without caching temporary filenames (#830, #688). Refresh diagnostics when a local
  source path appears or disappears, even when the open buffer text is unchanged.

- Improve test suite robustness across older `callr` versions and R builds that
  reject `NA` file timestamps (#838, #837).

**Closed issues:**

- New documents always start a fresh R process for package resolution (follow-up to #754) (#834)
- Temp-directory guard in schedule_diagnostics() never matches on macOS (/var vs /private/var) (#833)
- CRAN check failures in 0.3.21 on Fedora and macOS arm64 (#827)
- Rename roxygen `@param` tags at same time as argument names (#806)
- Inappropriate format on type for `if ()` blocks (#771)
- Issue with newline within function (#697)
- lintr diagstic support in Docker / remote servers (just by file content) (#688)
- Outline view disappears after adding new section headers in R scripts (#685)
- custom style guide in README (#664)
- Daignostics failed on all .R files (#448)

**Merged pull requests:**

- Strip source references from member function syntax (#858)
- Add compact member tips and optional inline completion details (#857)
- Bind R6 private environments dynamically to avoid snapshot bloat (#853)
- Cache startup metadata bundles and avoid loading namespace in package probe (#852)
- Speed up coverage workflow with O(N) trace pre-merge and balanced sharding (#851)
- Avoid passing null pointer to memset on empty syntax data (#850)
- Use empty_ns() wrappers for xml2 XPath and child lookups (#847)
- Apply xpath-style findings for efficiency, robustness (#846)
- Keep semantic token parsing compatible with R 4.0 (#845)
- Split {roxygen2} #' comments into documentation, macro, and parameter semantic tokens (#844)
- Emit readonly defaultLibrary semantic tokens for built-in constants and placeholders (#843)
- Emit parameter semantic tokens for named arguments and scoped formal references (#842)
- Expand operator semantic token coverage across parse data and XML paths (#840)
- Emit keyword semantic tokens for control-flow keywords and return() (#839)
- Skip setting an NA stamp on certain R builds (#838)
- Make test more robust to old callr (#837)
- Reuse package resolution across short-lived documents (#836)
- Fix temporary diagnostic filtering through symlink aliases (#835)
- Preserve line breaks and delimiters when formatting on Enter (#832)
- Rename roxygen parameter tags with function arguments (#831)
- Fix lintr diagnostics for files unavailable on the server (#830)
- Fix relative file paths in multi-root workspaces (#829)
- Fix quoted completion ranking and startup S3 recovery (#828)
- Fix language-feature edge cases and speed up member preparation (#826)

# languageserver 0.3.21

- Preserve member completion for Polars conversions such as
  `dt <- as_polars_df(iris)` and for `pl$` after calls using the converted frame.
  Prepare bounded S3 method return summaries with their owning namespace.
  Retain namespace ownership through chained methods and nested argument
  expressions. Extend cold member analysis in place from 250 ms up to two
  seconds of CPU time, allowing up to five seconds elapsed on busy hosts.
  Retain node and depth bounds and cache completed uncertain receivers for
  repeated completion, signature help and hover requests. Offer
  common known method members as possible-receiver suggestions when a
  conversion's input class is unresolved, without claiming a definite type.
  Share these possible receivers with signature help and hover when the member
  implementation is unambiguous, and display an uncertainty note. Preserve
  possible results through member calls and subsequent assignments and aliases.
  Reuse completed binding summaries across member-name and argument edits,
  following-code changes and different cursor positions. Validate unchanged
  preceding source and package attachment context without retaining source
  closures or mutable object identities across edits.

- Share bounded semantic analysis caches across member and S3 inference,
  source signature/documentation providers and package NAMESPACE parsing.
  Reuse completed S3 binding summaries across edits and cursor positions while
  validating peer-source contents, metadata and registration context. Exclude
  exhausted and scratch-state results from reuse. Retain exact-text signature
  and documentation facts across reparses, including unchanged comment blocks
  in persistent parse workers.

- Persist package member models, startup datasets, S3 catalogs, documentation
  summaries and rendered help in a shared bounded cache. Reuse unchanged models
  across saves and server sessions; invalidate changes to package files,
  loaded namespace values, dependencies, registered methods, cache format or
  server implementation. Verify serialized payload checksums before restoring
  cached values.

- Avoid a server crash when completion, hover or signature help is requested
  inside `function()`, `if`, `for` or `while` while package metadata is loading.
  Report errors from queued request readiness checks without stopping the server.

- Avoid suggesting function arguments after `$` or `@` inside a call when
  member or slot completion cannot resolve the receiver, including names
  enclosed in backticks, single quotes or double quotes.

- Keep signature help visible while editing quoted and raw string arguments,
  including strings spanning multiple lines.

- Use LSP 3.18 capabilities for read-only generated package definitions,
  linked editable names in extraction refactorings, and signature help with no
  highlighted parameter when an argument matches no formal. Preserve existing
  behavior for clients without these capabilities, and add documentation links
  to compatible refactoring menus. Preserve multiline string contents during
  extraction.

- Restore nested sections, definitions and code chunks in document outlines
  and breadcrumbs, preserving class member symbols (#814, #685).
- Promote pending parses for outline requests after edits and report completed
  parse-worker failures instead of leaving later outline requests queued.
- Resolve ordinary S3 methods from statically inferred input classes for
  argument completion, argument-value suggestions, hover and signature help
  (#805). Share method identity and documentation across providers; support
  source aliases, registered namespace methods, datasets, guarded constructors,
  namespace-qualified calls and pipes. Preserve generic information when the
  input or dispatch is uncertain, and allow S3 inference to be disabled with
  `r.lsp.s3_dispatch` independently of member completion.

- Select the correct active signature parameter and parameter-name inlay hints
  in native and magrittr piped calls (including `%T>%`), accounting for the
  implicit first argument and explicit native `_` or magrittr `.` placeholders.
- Preserve member completion, hover and signatures for native pipe callees;
  resolve piped class names and inheritance in type hierarchy; count bare
  magrittr stages in call hierarchy and CodeLens. Allow extraction of independent
  expressions inside pipe arguments, while keeping whole-RHS and placeholder-dependent
  expressions in their pipe context; whole-pipe extraction remains available.

- Restore diagnostics and queued document color/CodeLens replies when opening
  files or untitled buffers without a workspace folder (#794).

- Keep known R6 member signatures and hover when initializer analysis reaches
  its inference limit. Select members directly from the inferred receiver and
  allow more time in parallel tests without changing the normal request budget.

- Complete bindings available in R6 method scopes, including `self`, `private`,
  `super`, inherited members in non-portable classes, and nested closures,
  using static context analysis during incomplete edits. Respect method-local
  shadowing and prefer class bindings over enclosing declarations. Include
  class information in completion, hover and signature help, and derive R6
  `new()` signatures and argument completion from public initializers.

- Preserve Polars member completion, signature help and hover when other
  packages are cached. Prefer receiver roots over incidental exported names
  and keep metadata requested by open documents ahead of background entries.
  Retain compact inert snapshots so indexes evicted from the decoded cache
  can be restored when multiple open documents need large package metadata.
  Use compact catalogs for context selection and restore full namespace indexes
  only when inference needs them, avoiding repeated eviction on each request.

- Keep parameter-name inlay hints for untouched calls during incomplete edits,
  moving their positions with incremental changes and refreshing after a valid
  parse, so a temporary syntax error does not clear hints across the document.

- Enclose non-syntactic completion names in backticks and preserve escaped names
  in function snippets, including completion inside partially typed quoted names (#781).
- Complete chained `$` members using static receiver analysis, including source
  list/environment factories, declarative R6 classes and package method
  registries. Package metadata is prepared in a background worker; completion
  never calls document expressions, constructors, methods or active getters.
- Preserve member completion for assigned and reassigned Polars query chains,
  including DataFrame results after `collect()`, within the inference budget.
- Use the same static member inference for signature help and hover, including
  chained methods and named argument documentation. Member requests wait for the
  current parse after edits, fixing stale completions on the first `$` trigger.
- Resolve member names across line breaks and infer `self`, `super` and
  `private` inside supported R6 methods for completion, hover and signatures.
- Extend member completion, signature help and hover to package factories backed
  by internal R6 classes and methods assigned during initialization. Support
  namespace-qualified factories and R6 constructors without a `library()` call,
  without executing constructors, methods or user arguments.
- Complete S4 `@` slots from source declarations and installed class metadata,
  including inheritance, aliases and factory results. Show slot types on hover
  and signatures for slots whose function definitions are known statically.
- Complete S7 `@` properties and constructor arguments from source declarations
  and installed descriptors, with constructor/property hover and signatures.
  Infer inheritance, nested properties and supported custom constructors
  without calling constructors, getters, setters, validators or defaults.
  Follow installed S7 constructor semantics, including 1.0 development class
  references, forwarding constructors, named bindings, list property updates,
  external class references, S4 parents and deprecation declarations.
- Resolve `$` and `@` member completion, signature help, and hover for static
  namespace objects, lists, data frames, pairlists, stored S4/R6 values, and
  lazy-loaded package datasets without invoking custom accessors or coercion
  hooks (#818).
- Make `index_mode = "auto"` package-aware so standalone workspaces index open
  files and their static `source()`/`sys.source()` dependencies lazily while
  triggering shared background scans on demand for workspace symbols and global
  references (#815).
- Keep hover, signature help, and completion responsive while workspace indexing,
  parsing, S3 catalog building, and member-model preparation run in the
  background, streaming indexing progress via `window/workDoneProgress` (#812, #811, #798).
- Support pluggable diagnostics and formatting backends through R adapters,
  including built-in support for `jarl` diagnostics and `air` formatting
  alongside the default `lintr` and `styler` backends (#809, #776). `lintr` and
  `styler` have moved from `Imports` to `Suggests`, so the language server
  itself does not require `lintr` or `styler` and
  `install.packages("languageserver")` no longer installs them automatically;
  users must install or upgrade `lintr` (>= 3.3.0-1) and install `styler` to
  keep the default diagnostics and formatting, or select other backends.
- Skip `COMMENT` parse nodes and ignore computed callees when resolving function
  calls and placing inlay hints (#807, #800, #799).
- Reduce worker scheduling, parse, and hot-path provider latency by precomputing
  shared syntax/scope indexes in C, omitting eager XML serialization from worker
  snapshots, and caching receiver analysis per document (#802, #795, #793).
- Preserve R6 class context for `self`, `super`, `private`, and aliases after
  member assignments within methods (#797).
- Fix URI escaping for reserved filename characters, multiline `$`/`::`/`:::`
  reference classification, overlapping raw-string scanning, and unsaved buffer
  transfers across workspace folder changes (#796).
- Require R (>= 4.0.0) and modernize R 4.0 syntax; require `lintr` (>= 3.3.0-1)
  when using the `lintr` diagnostics backend, dropping legacy `lintr`
  workarounds (#813, #783).
- Honor `.lintr` settings from the working directory when linting pathless and
  untitled documents (#782).
- Prevent function completions from inserting duplicate call parentheses when
  an opening parenthesis already follows the token (#779, #778).
- Populate `NAMESPACE` imports and `DESCRIPTION` `Depends` packages in
  diagnostics globals so `lintr::object_usage_linter()` recognizes imported
  symbols and cross-file package functions (#775, #773, #652).
- Preserve missing terminal newline state during diagnostics and provide a preferred quick fix for `trailing_blank_lines_linter` (#774, #772).
- Respond to `shutdown` with a `null` result instead of `[]`, which clients that type the result strictly fail to decode (#789).

**Closed issues:**

- Hierarchical outline broken since 0.3.17 (#814)
- Intellisense / suggestion of arguments not depending on input (#805)
- No diagnostics, and documentColor/codeLens never answered, when the workspace folder is null (Windows, 0.3.20) (#794)
- enclose non syntactic names in backticks (#781)
- Existing brackets are ignored when function is autocompleted (#778)
- Support pluggable linting and formatting backends (#776)
- The object_usage_linter won't acknowledge bindings from @import or @importFrom (#773)
- Missing terminal newline lint is not reported in VSCode Problem Pane (#772)
- Autocompletion Slow (#687)
- Auto-completion for S7 classes? (#682)
- LSP diagnostics shows `lintr` error although `lintr::lint_package()` does not (#652)
- lsp sees things that lintr doesnt (#567)
- `languageserver` doesn't use `.lintr` file? (#557)

**Merged pull requests:**

- Cache package metadata across sessions and fix Polars member completion (#825)
- Prevent server crash when editing function headers (#824)
- Fix argument completion after member access (#820)
- Fix signature help in quoted arguments (#819)
- Fix member completion for static namespace objects (#818)
- Add capability-gated LSP 3.18 editor improvements (#817)
- Restore document outline hierarchy and recover outline requests after edits (#816)
- Use package-aware indexing and faster workspace discovery (#815)
- R 4.0.0 modernizations (#813)
- Keep basic providers responsive during parsing and metadata preparation (#812)
- Keep R providers responsive during large workspace indexing (#811)
- Balance CI coverage across eight shards (#810)
- Support pluggable diagnostics and formatting backends (#809)
- Add static S3 dispatch to completion, hover and signature help (#808)
- Ignore computed callees when resolving inlay hint function calls (#807)
- Bump ghcr.io/rocker-org/devcontainer-features/r-rig from 1.2.4 to 2.0.0 (#804)
- Handle pipe context across signature help, inlay hints, and providers (#803)
- Reduce worker scheduling and parse latency (#802)
- Fix diagnostics and pending replies in folderless sessions (#801)
- Skip parser comments correctly throughout the codebase (#800)
- Skip COMMENT nodes when placing inlay hints (#799)
- Keep large workspace loading responsive and report indexing progress (#798)
- Preserve R6 references after member assignments (#797)
- Fix URI handling, references, raw strings, and workspace buffer transfers (#796)
- Reduce hot-path latency with worker indexes and responsive scheduling (#795)
- Reduce member completion, hover and signature-help latency (#793)
- Preserve R6 member providers after inference timeouts (#792)
- Complete and describe R6 scope symbols and constructor signatures (#791)
- Keep Polars member providers available across metadata eviction (#790)
- Respond to shutdown with `null` result instead of `[]` (#789)
- Quote non-syntactic completion names and preserve snippet escapes (#788)
- Stabilize inlay hints during incomplete edits (#787)
- Extend member completion, signature help, and hover for R6 APIs (#786)
- Fix member completion for assigned and collected Polars queries (#785)
- Support static member and constructor intelligence for R6, S4 and S7 (#784)
- Require lintr (>= 3.3.0-1) and drop workarounds for older lintr (#783)
- fix: honor lintr settings for pathless documents (#782)
- fix: preserve existing call parentheses in completions (#779)
- Populate NAMESPACE and Depends imports in diagnostics globals for object_usage_linter() (#775)
- Enable detecting missing terminal newline (#774)

# languageserver 0.3.20

- Run full-document, range, and multiple-range formatting in a lazy, cancellable
  background worker so other editor requests remain responsive during formatting (#764, #251).
- Stabilize diagnostics for Quarto and R Markdown documents by preserving
  source-specific settings, custom suppression markers, and exclusions when linting
  extracted code, while normalizing paths on Windows (#763, #726).
- Clear published diagnostics and cancel queued or running lint tasks when diagnostics
  are disabled (#763).
- Strictly enforce mutual exclusivity of `result` and `error` in JSON-RPC responses
  per the JSON-RPC 2.0 specification, preventing strict clients like Neovim from
  disconnecting on errors (#768, #766).
- Prevent undefined behavior in `reference_resolve_local_c()` by guarding `qsort` and
  avoiding zero-length allocations when definitions or occurrences are empty (#767).
- Speed up test-coverage workflow by utilizing 4 CPUs, path filtering, and 4-way
  balanced test sharding (#769).

**Closed issues:**

- Ensure error and result are mutually exclusive in JSON-RPC responses (#766)
- Quarto / R Markdown / new file buffers ignoring nested `.lintr` config and diagnostics not clearing when disabled (#726)
- Non-blocking formatting: run explicit formatting in background (#251)

**Merged pull requests:**

- Speed up test-coverage workflow with 4 CPUs, sharding, and path filtering (#769)
- Ensure error and result are mutually exclusive in JSON-RPC responses (#768)
- Avoid passing null or zero-length buffers to qsort in reference resolution (#767)
- Run explicit formatting in the background (#764)
- Stabilize diagnostics (#763)

# languageserver 0.3.19

- Add a shared Quarto/R Markdown region model with `.qmd` and Quarto language
  ID detection, independent R-cell parsing, nested fenced-div folding, and
  provider isolation from YAML, Markdown, cell options, and non-R engines.
- Index complete R projects with bounded, cached shallow summaries while fully
  parsing only packages, open files, and static `source()` closures. Keep
  unrelated standalone scripts isolated in semantic editor features.
- Retire persistent `callr` workers when cancelling tasks so a late interrupt
  cannot leak into the next diagnostics run.
- Prevent a dead persistent worker from crashing the language server when a
  task is dispatched to its closed command pipe.
- Keep task callback and polling failures from terminating the server or
  permanently consuming scheduler capacity.
- Scale persistent workers to queued demand and make task-manager shutdown
  best-effort and idempotent.
- Add preferred quick fixes for common `lintr` diagnostics and a conflict-aware
  `source.fixAll` action, while making multi-line `nolint` actions apply to every
  affected line.
- Add previewable `refactor.extract` actions for variables and functions with
  local free-variable analysis, plus a conservative `refactor.inline` action
  for single-use local variables.
- Add LSP 3.18 capability updates, including multiple-range formatting,
  explicit UTF-16 position encoding, and the semantic token `label` type.
- Add R-focused code lenses for function call counts, linked editing between
  roxygen parameters and function formals, debugger inline values, and
  parameter-name inlay hints.
- Make parameter-name inlay hints conservative by default and open VS Code's
  semantic call hierarchy when a function call-count lens is clicked.
- Show function signatures and argument documentation in parameter-name inlay
  hint tooltips, consistent with function-argument hovers.
- Use incremental document synchronization, reject stale background results,
  cache workspace routing, and reduce event-loop latency for more responsive
  editing.
- Pre-index document completion candidates during background parsing with a
  native parse-tree traversal, bound broad result sets before constructing
  completion items, and use deterministic native top-N selection.
- Make on-type formatting robust for incomplete R expressions by using
  parse-validated sentinel completion with a conservative indentation fallback.
- Precompute semantic tokens and symbol/call indexes in parse workers, support
  semantic-token deltas, and make range providers honor requested ranges.
- Prioritize and supersede background work by document version, start persistent
  workers asynchronously, keep warm workers available, and defer diagnostics
  until the current parse is ready.
- Bound parse and diagnostics caches by memory and reuse indexed references for
  rename, highlights, call hierarchy, and code-lens call counts.
- Track the last successful ordered package request for each document, avoiding
  redundant `callr` subprocesses after transient parse errors or representation
  changes while preserving package attachment order (#754).
- Classify function assignment names as function semantic tokens and fix semantic token regression assertions (#756, #757).
- Prefer `STR_CONST` in `xdoc_find_token()` at ambiguous punctuation/string boundaries (#739, #740).
- Update documentation for Emacs Eglot setup and libuv system dependency (#732, #733).
- Reduce provider and typing latency with native C indexes, cached provider and namespace metadata, and responsive completion during typing (#758).
- Safely handle namespaced calls in argument default values within `extract_default_values()` (#759).

**Closed issues:**

- Package resolution (`resolve_attached_packages`) spawns fresh R subprocess on keystrokes in Quarto/R Markdown documents (#754)
- `xdoc_find_token` resolves to adjacent punctuation instead of string literal at unspaced quote (#739)
- Type hierarchy supertypes and subtypes return empty for S4 / RefClass (#738)
- `diagnose_file`: empty path crash and `.lintr` config never applied when using `text=` argument (#722)
- Segfault with invalid permissions in Neovim context (#721)
- Support directory-nested R packages (monorepo support) (#619)
- Document installation for Emacs (#354)
- Add extract and inline refactorings (#94)
- Extend completion with source by recursive parsing (#20)

**Merged pull requests:**

- Protect extract_default_values for namespaced calls (#759)
- Reduce provider and typing latency with native indexes and serialization (#758)
- Fix semantic token regression test assertion and update semantic (#757)
- Classify function assignment names as function semantic tokens (#756)
- Avoid redundant package resolution (#755)
- Add extract and inline refactorings (#753)
- Add Quarto and R Markdown region model (#752)
- Add scalable project-wide R indexing (#751)
- Improve task manager reliability (#750)
- Fix broken pipe crash in task sessions (#749)
- Fix diagnostics cancellation interrupt race (#748)
- Raise test coverage above 95% (#747)
- Improve code actions (#746)
- Improve language server responsiveness (#745)
- Improve inlay hint argument tooltips (#744)
- Improve completion responsiveness (#743)
- Make on-type formatting robust for incomplete expressions (#742)
- Update LSP 3.18 providers and improve responsiveness (#741)
- `xdoc_find_token()` now prefers `STR_CONST` at ambiguous punctuation/string boundaries (#740)
- Bump actions/cache from 5 to 6 (#737)
- Bump actions/checkout from 6 to 7 (#736)
- Bump codecov/codecov-action from 6 to 7 (#734)
- Added emacs eglot setup instructions (#733)
- Added missing libuv dependency to README.md (#732)

# languageserver 0.3.18

**Closed issues:**

- Failed to run diagnostics: ! in callr subprocess. Caused by error in `call[[1L]]` (#723)

**Merged pull requests:**

- fix: protect SEXP objects in C code (#728)
- feat: add stringr to Suggests for roxygen2 8.0.0 (#729)
- Bump codecov/codecov-action from 5 to 6 (#724)
- fix: avoid rlang formatting crash in callr subprocess (#723) (#725)
- Multi root support (#719)
- test: enable parallel execution and streamline CI workflows (#720)

# languageserver 0.3.17

**Closed issues:**

- Support semanticTokens (#692)
- lintr 3.3.0-1 changed default parse_settings to FALSE for lint() (#709)
- LanguageClient-neovim is abandoned (#701)
- languageserver does not respect lintr file (#700)
- languageserver warns about undefined global functions even when they are imported via NAMESPACE (#698)
- Semantic highlighting appears incomplete (#694)
- Completions without {library}:: (#686)
- Disabling indentation warnings, can't disable `lintr` warnings (#674)

**Merged pull requests:**

- Ignore didSave without didOpen (#714)
- Implement semantic tokens support (#692)
- Implement type hierarchy provider (#703)
- explicit parse_settings = TRUE (#706)
- Update comment folding to ignore `# %%` code chunks (#644)
- Add `nline_to_break_succession` as option (#643)
- Check path in diagnose_file (#654)
- Add devcontainer configs (#655, #656)
- Use built-in LSP instead of abandoned LanguageClient-neovim (#702)
- Fix covr readRDS error by gracefully closing background sessions
- Fix test failure: only send shutdown request if language server is alive
- Support class members for document symbols
- Performance improvements with C implementation of semantic tokens and encoding

# languageserver 0.3.16

**Closed issues:**

- Error in Neovim: “attempt to compare string with number” (#609)
- On-type formatter adds extra indentations after pipes (#607)
- Add `nline_to_break_succession` option to control section collapsing (#643)

**Merged pull requests:**

- Handle vscode-notebook-cell in `path_from_uri` (#610)
- Skip incomplete lines in on-type-formatting (#615)
- Enable the folding of binary operations (#613)
- make sure column is defined (#614)
- Use code and codeDescription in diagnostic (#611)
- Fix path_from_uri (#612)
- Fix regex pattern to match chunk label after comma (#608)
- Include pacman Suggests dependency in DESCRIPTION (#604)
- Add link to R-Nova extension for Nova (#598)

# languageserver 0.3.15

**Closed issues:**
- package::function() autocompletion doesn't include re-exported functions (#590)
- Server failed to start probably due to hard-coded installation path ERROR (#579)

**Merged pull requests:**

- Include all exports in namespace objects (#591)
- Disable linters actions (#589)
- Avoid emitting a negative activeSignature (#586)
- fix CRAN check warnings (#583)
- Ignore error on checking is.function of namespace objects (#582)

# languageserver 0.3.14

**Closed issues:**

- NA introduced into position when opening curly braces (#564)
- `html-to-markdown.lua` error: attempt to call a nil value (#555)
- R6Class finalize() method is public, but it should be private as of R6 2.4.0 (#551)

**Merged pull requests:**

- Drop diagnostics on callback if disabled (#577)
- Bump styfle/cancel-workflow-action from 0.10.1 to 0.11.0 (#576)
- Bump styfle/cancel-workflow-action from 0.10.0 to 0.10.1 (#573)
- Provide package symbols before lint in diagnostics (#568)
- Support completion item labelDetails (#571)
- Enable multiple-level fold section of R document like RStudio (#566)
- fix NA introduced into position (#565)
- Requires lintr 3.0.0 (#562)
- Bump styfle/cancel-workflow-action from 0.9.1 to 0.10.0 (#560)
- Use lua-filter when pandoc_version >= 2.11 (#556)
- Update link to the lintr package (#554)
- Use private finalizers for R6 classes (#553)

# languageserver 0.3.13

**Closed issues:**

- Language Server crashing sporadically (#368)
- Why not set up r-universe? (#536)
- Signature help not show up in if-else branch (#530)
- Some of the tables of arguments are too complex to be represented by GFM (#533)
- Rmd detection ignores front matter (#507)
- Range formatting and onTypeFormatting are performed in Rmd non-code content (#224)
- Respect document language specified from editor (#510)
- "No newline at end of file" after formatting file in VS Code (#462)
- completionItem/resolve result may not be null (#504)
- Disabling linting has no effect (#497)

**Merged pull requests:**

- R 4.2 supports Unicode on Windows (#549)
- read may return -1 on error (#548)
- R universe (#542)
- do not pop the unbalance brackets in the current row (#541)
- Update GItHub Actions version (#537)
- Bump actions/upload-artifact from 1 to 3 (#540)
- Bump styfle/cancel-workflow-action from 0.9.0 to 0.9.1 (#539)
- Bump actions/cache from 2 to 3 (#538)
- convert the table of arguments to the sections of arguments with Lua filter (#534, thanks @atusy))
- Added an entry for BBEdit (#532)
- Support arg completion for primitive functions (#526)
- Check rmd scope in on type formatting (#525)
- Respect document `languageId` (#511)
- Document formatting ensures trailing empty line (#509)
- Only call `fs::path_abs` with existing files (#506)
- `completionItem/resolve` always returns `completionItem` (#505)
- Unpublish diagnostics when disabled (#498)
- add whitespace to NEWS.md (#490)

# languageserver 0.3.12

**Closed issues:**

- Documentation not working with R 4.1.1 (#468)
- Clean up dependencies (#470)
- Documentation for functions assigned with `=` differs from functions assigned with `<-` (#466)
- Bug when hovering variables (#463)
- Null workspace folder not working with untitled documents (#460)

**Merged pull requests:**

- Add installation steps of OS-specific dependencies (#247)
- Use internal `get_help` instead of repr (#469)
- Remove desc from imports (#471)
- Fix hover on function defined with `EQ_ASSIGN` (#467)
- Fix several bugs (#464)
- Fix handling null workspace folder and untitled document (#461)

# languageserver 0.3.11

**Closed issues:**

- documentation only loaded for packages named in a library() call, not with p_load() (#257)
- Minimal {styler} version requirement (#457)
- If load package via pacman::p_load(), the autocompletion will be not able to work well (#426)
- If I wrap library call in suppressPackageStartUpLanguages, autocompletion won't work (#451)
- Handle `workspace/didChangeWatchedFiles` (#446)
- Environment variable LANG (#435)
- Support lambda as function (#427)
- Support pipe operator in onTypeFormatting (#430)
- Exclusions in .lintr not working (#282)
- Packages not loaded prior to linting with coc-r-lsp (#238)
- Provide diagnostics on non-installed packages (#80)

**Merged pull requests:**

- Require styler >= 1.5.1 (#458)
- Support unscoped functions and library functions (#452)
- Handle `workspace/didChangeWatchedFiles` (#447)
- Add code action to disable linters (#408)
- Improve handling configuration settings (#439)
- check if lintr is new enough (#437)
- Use lint text if supported (#284)
- output text as is (#436)
- consolidate github action jobs (#434)
- Lambda support (#428)
- Use a function call as the completer in on-type-formatting (#431)
- support trace in InitializeParams (#423)

# languageserver 0.3.10

**Closed issues:**

- definitionProvider should work with file path (#415)
- Null value in documentation does not trigger signature (#417)
- Improve completion performance (#412)
- Completion not working before close parenthesis (#410)
- Use `styler::style_text(base_indention=)` for `styler > 1.4.0` (#400)
- Segfault on incorrect coordinates (#395)
- Case-insensitive and fuzzy match in completion (#401)
- Non-interactive setup of persistent {R.cache} cache for {styler} (#402)
- Document link should work with limited file extensions or file size (#391)
- get_document_symbol_kind error (#390)
- Support Call Hierarchy (#361)
- [FR] Display promise / active-binding objects in the OUTLINE (#362)

**Merged pull requests:**

- Definition provider works with file path (#416)
- Fix null doc_string in signature (#418)
- Faster completion (#413)
- fix raw string detection (#411)
- Use styler base_indention (#404)
- support R 4.0 raw string search (#276)
- fix a segfault issue (#407)
- Remove symbols starting with `._` from namespace (#406)
- Provide case-insensitive completion (#405)
- Update README.md (#403)
- fix missing whitespace (#399)
- Limit link file size (#393)
- Full testthat v3 compatibility (#394)
- Make headers in help hover look prettier (#392)
- Options completion (#389)
- Improve hover for function docs (#387)
- Implement Call Hierarchy provider (#373)
- Remove '(' from completion trigger chars (#374)
- Improve token completion (#372)
- Preserve argument order in argument completion (#370)
- Add '(' to completion trigger characters (#369)
- Use empty string instead of NULL as default signature doc (#371)
- Add hover to function symbol formals (#367)
- Implement selectionRangeProvider (#366)
- Recognize symbols created by delayedAssign / assign / makeActiveBinding (#364)
- use expect_setequal() may fit better (#363)

# languageserver 0.3.9

- skip tests on solaris

# languageserver 0.3.8

- When closing a file, "Problems" should be removed (#348)
- Implement renameProvider (#337)
- Hover on symbol in a function with functional argument causes parse error (#345)
- Hover on non-function symbol in other document should show definition and - documentation (#343)
- Check if symbol on rhs of assignment in definition (#341)
- Implement referencesProvider (#336)
- Add comment of notice above temp code of definition (#353)
- Implement renameProvider (#339)
- Fix tests (#351)
- Update coc help in README (#350)
- Remove diagnostics of closed files in non-package workspace (#349)
- Fix hover func arg (#346)
- Fix hover on non-function symbol (#344)
- Fix checking symbol on rhs of assignment expression (#342)
- Implement referencesProvider (#338)
- Do not load sysdata.rda (#347)
- release v0.3.7 (#335)

# languageserver 0.3.7

- Local function support (#330)
- Update xpaths to adapt to token change in parse data in R 4.0 (#328)
- Exclude existing completion items in token_completion (#326)
- Add token completion (#324)
- Only provide imported completions without package (#323)
- Improve folding (#317)
- More robust rmd chunk pattern (#318)
- Limit string length to provide color and link (#314)
- Minor improvements (#312)
- Improve xpath to work with cursor on token ending (#311)
- Support folding ranges for comments (#309)
- fix covr test (#310)
- Not trigger on-type-formatting on comment line (#308)
- Convert roxygen comments to documentation (#305)
- Support all symbols in definitions (#295)
- Use isf=FALSE (#303)
- Support startup library specified in profile (#302)
- Fix rmd chunk pattern (#297)
- Try parsing string in link and color (#300)
- Implement foldingRangeProvider (#294)
- Check uri in diagnostics_callback (#292)
- Fix for #283 - "unexpected '/'" on save (#291)
- use mac.binary instead of mac.binary.el-capitan (#293)
- Change dev version download script in the README (#287)
- Use sortText in completions (#286)
- Rmd chunk symbol (#280)
- make sure the path is UTF-8 (#278)
- make sure process is alive (#275)
- Fix handling raw string in link and color (#274)
- Indent all elements except braces in apply_initial_indention (#271)
- Use old behavior if formatting scope < indention (#269)
- Fix range formatting handling initial indentation (#268)
- Use more conservative pool_size (#267)
- add session pool for task manager (#265)

# languageserver 0.3.6

- Show error message when diagnostics failed
- fix enclosed_by_quotes
- fix a bug in returning NA locations
- requires collections 0.3.0
- Run tasks with delay to reduce CPU usage on input
- Refine args (Merge 9fd102b)
- respect NAMESPACE file


# languageserver 0.3.5

- Remove dependency on readr
- Use stringi to replace stringr
- Respect snippetSupport
- Respect linter_file in diagnostics


# languageserver 0.3.4

- on-type-formatting
- documentLinkProvider
- textDocument/documentColor
- use writeLines to write raw data in Windows
- Support section/subsection in document symbols
- make sure the output are UTF8
- set O_BINARY for stdin/stdout
- allows user to override ServerCapabilities
- Incremental resolving packages
- Disable lintr for temp files
- and a lot of minor fixes and improvements


# languageserver 0.3.3

- xml based parsing which provides more information on hovering, definitions and completions
- a bug fix in reading stdin
- unicode support improvement
- some internal refactoring

# languageserver 0.3.2

- read other header fields
- require newer version of collections
- allow colon to trigger completion
- specify kind for non exported package objects
- Only provide package exported objects at :: (#84)
- run tests on github actions
- implementation of scope completion using xpath
- Allow user customizable formatting style
- use readr's read_lines and write_lines
- use a better function name
- Provide completion for language constants
- bump lintr to 2.0.0


# languageserver 0.3.1

- Recursive parsing (#56)
- improve way to check if process becomes orphan
- unicode support


# languageserver 0.3.0

- added symbol definitions
- added document and workspace symbols

# languageserver 0.2.6

- fix a bug in completion items
- lower bound lintr to 1.0.3
- fix a bug in desc_get_deps
- better support vscode settings

# languageserver 0.2.5

- deprecate languageserver.default_linters

# languageserver 0.2.4

- require latest styler release
- handle windows crlf
- disable homedir config until lintr is released
- concat multiple lines in signature
- Allow package name to contain dots (e.g. data.table)
- completing variables defined in document
- support completions and function signatures from documents
- improve worksync consistency
- sync all R files of a package
- load packages in Depends field


# languageserver 0.2.3

- ensure unicode documentation
- use * as itemBullet for hover help
- check if rootUri is NULL
