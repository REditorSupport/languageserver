# languageserver: An implementation of the Language Server Protocol for R

[![R-CMD-check](https://github.com/REditorSupport/languageserver/actions/workflows/rcmdcheck.yml/badge.svg)](https://github.com/REditorSupport/languageserver/actions/workflows/rcmdcheck.yml)
[![codecov](https://codecov.io/gh/REditorSupport/languageserver/graph/badge.svg)](https://app.codecov.io/gh/REditorSupport/languageserver)
[![CRAN\_Status\_Badge](https://www.r-pkg.org/badges/version/languageserver)](https://cran.r-project.org/package=languageserver)
[![CRAN Downloads](https://cranlogs.r-pkg.org/badges/grand-total/languageserver)](https://cran.r-project.org/package=languageserver)
[![r-universe](https://reditorsupport.r-universe.dev/badges/languageserver)](https://reditorsupport.r-universe.dev/#package:languageserver)

`languageserver` is an implementation of the Microsoft's [Language Server Protocol](https://microsoft.github.io/language-server-protocol/) for the language of R.

- [Installation](#installation)
- [Language Clients](#language-clients)
- [Services Implemented](#services-implemented)
- [Settings](#settings)
- [FAQ](#faq)
  - [Linters](#linters)
  - [Selecting diagnostics and formatting backends](#selecting-diagnostics-and-formatting-backends)
  - [Custom R adapters](#custom-r-adapters)
  - [Customizing server capabilities](#customizing-server-capabilities)
  - [Customizing formatting style](#customizing-formatting-style)

## Installation

A few dependencies are required beforehand:

```bash
# On Debian, Ubuntu, etc.
apt install --assume-yes --no-install-recommends build-essential libcurl4-openssl-dev libssl-dev libxml2-dev libuv1-dev r-base

# On Fedora, Centos, etc.
dnf install --assumeyes --setopt=install_weak_deps=False @development-tools libcurl-devel libxml2-devel openssl-devel libuv-devel R

# On Alpine
apk add --no-cache curl-dev g++ gcc libxml2-dev linux-headers make R R-dev
```

`languageserver` is released on CRAN and can be easily installed by

```r
install.packages("languageserver")
```

The default diagnostics and formatting backends require optional R packages:

```r
install.packages(c("lintr", "styler"))
```

For a minimal source installation, install mandatory dependencies only and select
the CLI backends below, or disable diagnostics. Completion, navigation and other
language features work without lintr or styler. Selecting an unavailable backend
reports an actionable error; the server does not choose a different backend.

For structured documentation from local `#'` comments, optionally install
`roxygen2` (>= 7.0.0). Without it, source comments are shown as plain text;
function signatures and installed-package documentation remain available.

```r
install.packages("roxygen2")
```

Base R reads UTF-8 source files and UTF-16 or UTF-32 files with a byte-order
mark. Installing the optional `stringi` package enables ICU's Unicode case matching
for completion and workspace search, and helps Go to Definition recognize legacy-encoded text
files when following a quoted path. For example, ICU can match a fuzzy search
for `ß` against `ss` and recognize unmarked Shift_JIS text.

To try the latest features, install the daily development build from our [r-universe](https://reditorsupport.r-universe.dev) repository:

```r
install.packages("languageserver", repos = c(
    reditorsupport = "https://reditorsupport.r-universe.dev",
    getOption("repos")
))
```

Or install the latest development version from our GitHub repository:

```r
# install.packages("remotes")
remotes::install_github("REditorSupport/languageserver")
```

## Language Clients

Workspace discovery and indexing run in the background. Clients that advertise
LSP work-done progress support can show an **Indexing R workspace** indicator
while R files are discovered, indexed, and parsed. Reports include file counts
and a percentage once discovery completes. The client chooses whether to show
this in its status bar, progress panel, or another location.

The following editors are supported by installing the corresponding extensions:

- VS Code: [vscode-R](https://github.com/REditorSupport/vscode-R)

- Atom: [atom-ide-r](https://github.com/REditorSupport/atom-ide-r)

- Sublime Text: [R-IDE](https://github.com/REditorSupport/sublime-ide-r)

- NeoVim: NeoVim's LSP client with settings

    ```lua
    vim.lsp.config['r_language_server'] = {
    	settings = {
    		filetypes = { "r", "rmd" },
    	},
    }
    vim.api.nvim_create_autocmd("FileType", {
    	pattern = { "r", "rmd" },
    	callback = function()
    		vim.lsp.start(vim.lsp.config["r_language_server"])
    	end,
    }
    ```

  or, if you use [coc.nvim](https://github.com/neoclide/coc.nvim), you can do one of two things:
  
  - Install [coc-r-lsp](https://github.com/neoclide/coc-r-lsp) with:

    ```vim
    :CocInstall coc-r-lsp
    ```

  - or install the languageserver package in R

    ```r
    install.packages("languageserver")
    # or install the developement version
    # remotes::install_github("REditorSupport/languageserver")
    ```

    Then add the following to your Coc config:

    ```json
    "languageserver": {
        "R": {
            "command": "/usr/bin/R",
            "args" : [ "--no-echo", "-e", "languageserver::run()"],
            "filetypes" : ["r"]
        }
    }
    ```

- Emacs: [eglot-mode](https://elpa.gnu.org/devel/doc/eglot.html) (native LSP client)

    ```elisp
    (use-package ess :ensure t)
    (add-hook 'ess-r-mode-hook 'eglot-ensure)
    ```
    To check if it is working, open an R file, place the cursor on a line and run `M-x ess-eval-line`.

- Emacs: [lsp-mode](https://github.com/emacs-lsp/lsp-mode)

- JupyterLab: [jupyterlab-lsp](https://github.com/jupyter-lsp/jupyterlab-lsp)

- [BBEdit](https://www.barebones.com/products/bbedit/): preconfigured in version 14.0 and later; see the [BBEdit LSP support page](https://www.barebones.com/support/bbedit/lsp-notes.html) for complete details.

- [Nova](https://nova.app): [R-Nova](https://github.com/jonclayden/R-Nova)

### Embedded hosts and webR

A host with an R interpreter can pass complete LSP messages directly to a
server. Use a dedicated worker, create one server per client, and feed it
messages in arrival order.

```r
dispatch <- languageserver::run_embedded()
replies <- dispatch('{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}')
```

Each returned string is a JSON-RPC reply to forward to the client. Send editor
text with `didOpen`, incremental edits with `didChange`, and `didClose` when a
buffer closes. The server parses the latest text before servicing requests.
Notebook cells share their owning workspace folder with its open R scripts.
Adding or removing a folder reassigns its open buffers, including unsaved edits.
Navigation and references cover open documents. Generated package source opens
read-only and has its own scope. A function-body local can be renamed within its lexical
scope. Renaming a project-level binding or an externally usable formal needs
explicit client confirmation that closed files will be skipped. Clients without
annotated rename support receive a request error. A workspace containing only
untitled buffers and no workspace folders can rename across its open scratch
documents. Inside `source()` and `sys.source()`, relative path completion uses
the editor's open documents. String-literal definitions never search the host
filesystem.

Completion and hover can use packages installed in the embedded R library.
When an editor binds a document to a separate execution session, it can mount
that session’s package binaries and pass a `package_context` callback to
`run_embedded()`. Its `installed` and `attached` vectors define package
visibility and search order for that client while preserving unsaved buffers
across attachment changes. Include every attached package in search order and
list any packages the analysis runtime cannot inspect in `unavailable`.
For example, if dplyr precedes stats but dplyr's metadata is unavailable,
language features for `filter()` may resolve to `stats::filter`.

Changing `revision` invalidates the server's package caches. R retains loaded
namespaces and DLLs. When the host replaces or removes a package already loaded
in the analysis runtime, it must start a fresh runtime (a new worker in webR),
create a new dispatcher, and replay initialization and open documents.

On request, diagnostics report syntax errors and, when lintr is installed,
infix-spacing issues without reading project lint configuration. The embedded server honors the `diagnostics`
switch and selects this spacing rule only for `diagnostics_backend = "lintr"`;
other selections receive syntax diagnostics. In R Markdown and Quarto, each R
chunk gets its own diagnostics. Full-document formatting uses styler when
installed and skips chunks it cannot format. Native formatter selection, external linters, project
indexing and other native workspace settings are not synchronized by this
entry point. See `?run_embedded` for the message and lifecycle contract.

## Services Implemented

The server maintains a tree-sitter syntax tree on demand for an open R file
or an executable R cell in R Markdown and Quarto. It uses the current tree
to locate a package or object accessor as you type. Package completion can
use an available namespace immediately. R supplies binding information,
package metadata and the parser used for semantic analysis. The R grammar
and tree-sitter runtime build with the package's C sources.

`languageserver` is still under active development, the following services have been implemented:

- [x] [textDocumentSync](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_synchronization)
- [x] [publishDiagnostics](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_publishDiagnostics)
- [x] [hoverProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_hover)
- [x] [completionProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_completion)
- [x] [completionItemResolve](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#completionItem_resolve)
- [x] [signatureHelpProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_signatureHelp)
- [x] [definitionProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_definition)
- [x] [typeDefinitionProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_typeDefinition)
- [x] [implementationProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_implementation)
- [x] [referencesProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_references)
- [x] [documentHighlightProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_documentHighlight)
- [x] [documentSymbolProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_documentSymbol)
- [x] [workspaceSymbolProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#workspace_symbol)
- [x] [codeActionProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_codeAction)
- [x] [codeLensProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_codeLens)
- [x] [documentFormattingProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_formatting)
- [x] [documentRangeFormattingProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_rangeFormatting)
- [x] [documentOnTypeFormattingProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_onTypeFormatting)
- [x] [renameProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_rename)
- [x] [prepareRenameProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_prepareRename)
- [x] [documentLinkProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_documentLink)
- [x] [documentLinkResolve](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#documentLink_resolve)
- [x] [colorProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_documentColor)
- [x] [colorPresentation](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_colorPresentation)
- [x] [foldingRangeProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_foldingRange)
- [x] [selectionRangeProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_selectionRange)
- [x] [prepareCallHierarchy](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_prepareCallHierarchy)
- [x] [callHierarchyIncomingCalls](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#callHierarchy_incomingCalls)
- [x] [callHierarchyOutgoingCalls](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#callHierarchy_outgoingCalls)
- [x] [prepareTypeHierarchy](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_prepareTypeHierarchy)
- [x] [typeHierarchySupertypes](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#typeHierarchy_supertypes)
- [x] [typeHierarchySubtypes](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#typeHierarchy_subtypes)
- [x] [semanticTokens](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_semanticTokens)
- [x] [linkedEditingRange](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_linkedEditingRange)
- [x] [executeCommandProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#workspace_executeCommand) (refactoring documentation)
- [x] [inlineValueProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_inlineValue)
- [x] [inlayHintProvider](https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_inlayHint)

Inline values are a debugger-facing feature rather than normal editor
annotations. When execution is paused, a compatible editor and debug adapter
request variable lookup ranges from the language server, evaluate them in the
selected stack frame, and render the resulting values beside the source. They
have no visible effect when the client or R debug adapter does not request
`textDocument/inlineValue`.

Find References, Rename, document highlights and call hierarchy can follow a
source-defined member through `obj$run` and `obj[["run"]]`. When two objects
define a method named `run`, results are tied to the declaration of the
selected method. Method call-count lenses use the same locations. Renaming
a source parameter includes named arguments at calls the server can resolve.
Rename requires an editable declaration and can decline an ambiguous edit.

Completion, hover, signature help, Go to Definition, references, highlights
and rename work inside `{…}` in directly quoted templates passed to `glue()`,
`glue_data()`, `str_glue()` and `str_glue_data()`, including package-qualified
calls. In `glue::glue("{x}", x = value)`, Go to Definition on the interpolated
`x` selects the named argument. Renaming it updates the argument and its
interpolated uses. With `glue_data()`, the server can also identify columns
declared in a list or data frame.

Both ordinary quoted strings and R raw strings support interpolation with
the default glue delimiters and transformer. For example,
`glue::glue(r"{value = {str1}}")` resolves `str1` in the same way as
`glue::glue("value = {str1}")`. Doubled braces are literal. Rename requires
a definite binding and a source range that can be edited as one piece.

Typing the opening `{` of a glue expression can open the completion list in
editors that support trigger characters. In VS Code, typing letters in an
existing expression follows the editor's string suggestion setting. To have
the list reopen automatically in R files, add this to VS Code's `settings.json`:

```json
{
    "[r]": {
        "editor.quickSuggestions": { "strings": "on" }
    }
}
```

This enables automatic suggestions throughout R strings. Use the `[rmd]`
language block for R Markdown files. **Trigger Suggest** also works on demand.

Editors with LSP semantic highlighting enabled can color R expressions inside
these templates in R files and executable R Markdown or Quarto cells. For
example, `glue::glue("Total {sum(x, 1)}")` uses the editor theme's function,
variable and number colors while keeping `Total ` in the string color.
Highlighting covers one interpolation level. A quoted string inside the
embedded expression keeps its ordinary R string color.
To disable interpolation highlighting, set `r.lsp.glue_highlighting` to
`false` or put `options(languageserver.glue_highlighting = FALSE)` in `.Rprofile`.

To highlight a wrapper that uses the same `{…}` dialect, register the spelling
of the call and its template argument. This `.Rprofile` example highlights the
first unnamed argument of `my_glue()` and the named `template` argument of
`reports::render()`. It also disables highlighting for the qualified
`stringr::str_glue()` spelling. Bare and package-qualified registrations are
independent. These registrations apply to semantic highlighting only.

```r
options(languageserver.glue_highlight_functions = list(
    my_glue = 1L,
    "reports::render" = "template",
    "stringr::str_glue" = FALSE
))
```

Inside the file argument of `source()` or `sys.source()`, completion offers
matching files and directories from the workspace root and the script's
directory. Document links also recognize static paths assembled with
`file.path()`.

### Documenting argument, return, and member types

Start a roxygen `@param`, `@return`, or `@returns` description with a type
marker. For new documentation, use a parenthesized code span such as
`` (`Book`) `` or `` (`Book | Film`) ``. The server also reads an Rd marker such as
`[\code{Book}]`. The description can begin on the next roxygen line. One
marker after `@param left,right` applies to both arguments.

```r
Book <- R6::R6Class("Book", public = list(title = "Field guide", pages = 80L))
Film <- R6::R6Class("Film", public = list(title = "The garden", minutes = 12L))

#' @param item (`Book | Film`) Item to display.
item_title <- function(item) item$title

#' @inheritParams item_title
has_title <- function(item) nzchar(item$title)

#' @param left,right (`Book`) Books to compare.
same_title <- function(left, right) identical(left$title, right$title)

#' @return
#'   [\code{Book}] The book stored in the serialized bytes.
decode_book <- function(bytes) unserialize(bytes)

item_title(Film$new())                          # "The garden"
has_title(Book$new())                           # TRUE
same_title(Book$new(), Book$new())              # TRUE
bytes <- serialize(Book$new(), NULL)
decode_book(bytes)$pages                        # 80L
```

Inside `item_title()`, typing `item$` offers `title` because both classes declare
it. After `decode_book(bytes)$`, completion also offers `pages`. The server can
resolve these members without executing `unserialize()`. When the body itself
reveals a more specific result, such as a list with known fields, the providers
keep that information. A later assignment updates the inferred type.

Enable `r.lsp.roxygen_advisory_type_hints`, or set
`options(languageserver.roxygen_advisory_type_hints = TRUE)` in `.Rprofile`, to
use Markdown class links and class descriptions for member completion. With
this option enabled, a link supplies a type when its target resolves to a
known class or built-in type in the declaration's scope. In `` [`Book`] or [`Film`] ``
both alternatives must resolve. The server also recognizes an opening phrase
such as ``An object of class [`Book`].`` or ``The [`Book`] object to read.``
A description such as ``A list of [`Book`] objects.`` leaves the type to
ordinary inference. S3 dispatch uses explicit type markers. References and
Rename also require an explicit marker and a verified generator binding before
treating a documented class name as a variable reference. Markdown topics and
natural-language class descriptions provide advisory evidence for completion.

Set `r.lsp.roxygen_type_hints` to `false` to disable documentation-derived
inference independently of member completion and S3 dispatch. Both settings
take effect on open files. The parenthesized form can name a user-defined S3 class
which has no generator binding.

`has_title()` inherits the same union for `item` from `item_title()`. The server
follows `@inheritParams` between source topics in the same file or indexed
package, including unsaved edits. `@inherit item_title params` and unrestricted
`@inherit item_title` also inherit parameters. `@inherit item_title title`
inherits only the title. The class names resolve where the parameter was
documented. A local `@param` takes precedence, even if it contains only prose.
With multiple donors, the first applicable description wins. Parameter
inheritance also supports named selections such as `@inheritParams item_title item`,
exclusions, and ranges of documented names. Grouped parameters are inherited
together. Return hints are declared separately. A donor must have a unique
source topic, usually its function name. A qualified donor such as
`mypkg::item_title` refers to installed help even when editing `mypkg`.
The server skips installed help, `@noRd` donors and multi-block shared pages.
Reading source hints works without installing `roxygen2`. Renaming an
implicitly named donor also updates verified `@inheritParams` uses. Explicit
`@name` topics keep their documented names. Rename declines edits that would
capture another topic or invalidate an inherited parameter or selector.

To share parameter definitions without a donor function, give a standalone
roxygen block an `@name`, document its parameters, and put `NULL` on the next
line. Use `@keywords internal` for an internal topic. In this package, a helper
can use `@inheritParams server-objects` to pick up just the matching
`workspace`, `document`, or `doc` parameters. [Shared parameter definitions](R/params.R)

Renaming the `Book` generator updates its references in the type annotations.
An ordinary comment or blank line between a roxygen block and the function
keeps the annotation associated with that function.

Hints also guide S3 dispatch. Inside `year_text()` below, signature help on
`format(day, ...)` uses `format.Date`.

```r
#' @param day (`Date`) A calendar day.
year_text <- function(day) format(day, "%Y")
year_text(as.Date("2000-01-01"))  # "2000"
```

Use the same type syntax for a stored member. Place an R6 `@field` immediately
above the field or active binding, an S4 `@slot` on the class, and an S7
`@prop` on the class for a computed property. In S7, `@param` on a class can
also describe a property supplied by its generated constructor.

```r
Card <- R6::R6Class("Card", public = list(title = "Atlas"))

Wallet <- R6::R6Class("Wallet", public = list(
  #' @field card (`Card`) The card currently in the wallet.
  card = NULL
))
wallet <- Wallet$new()
wallet$card <- Card$new()
wallet$card$title                                  # "Atlas"

#' @slot item (`Card`) The card stored in this sleeve.
Sleeve <- methods::setClass("Sleeve", slots = c(item = "ANY"))
#' @param sleeve (`Sleeve`) A card sleeve.
card_title <- function(sleeve) sleeve@item$title
card_title(Sleeve(item = Card$new()))              # "Atlas"

#' @param entry (`Card`) The card on display.
#' @prop current (`Card`) The card visible to a visitor.
Display <- S7::new_class("Display", properties = list(
  entry = S7::class_any,
  current = S7::new_property(getter = function(self) self@entry)
))
Display(entry = Card$new())@current$title          # "Atlas"
```

For example, after `Display(entry = Card$new())@current$`, completion offers
`title` without running the getter. Member hints can also use a union. The
declared members determine which names are available, and a concrete supplied
value or a specific slot or property class takes precedence.

An R6 method can document its own arguments and return value. For a missing
argument description, the server checks the class-level `@param`, the matching
`@field` for `initialize()`, and the same method in a parent class. An S4
registration such as `setMethod()` can document the formals of its inline
function. An S7 method can put its own block above
`method(generic, Class) <- function(...)`. A documented S7 generic can supply
a return hint when a call's result would otherwise be unknown.

An R6 generator name denotes its public instances, including inherited methods.
Use `package::Class` to identify the owner of a package class. A union accepts
up to 32 alternatives. Member completion uses their shared names, and signature
help and Go to Definition require an unambiguous target. S3 dispatch selects a
method when all alternatives agree. Go to Type Definition can open each source
class in the union.

The built-in `numeric` hint covers both integer and double values. Use
`integer` or `double` when the storage type is known. A concrete argument
such as `1L` still selects the integer method when one exists.

Parameter hints use the resolved signature of member calls. For example, if
`draw` is declared as `function(width, height)`, `canvas$draw(40, 20)` can
show `width =` and `height =` inline. R6 active bindings, S4 slots and S7
properties appear in class outlines and workspace symbol searches.

Go to Type Definition opens the class declaration of a source-defined R6,
RefClass, S4 or S7 receiver when its origin is known. Go to Implementation
opens the S3 method selected for a call. For example, on a source generic
`render(x)`, F12 can open `render` and Go to Implementation can open
`render.data.frame` when `x` is known to be a data frame.

R6 member inference has a known limitation after field assignments inside a
method. The written reference keeps its class context, but field information
is not synchronized across aliases or the saved receivers for `private` and
`super` methods. For example, after `alias <- self; self$data <- list(new = 1)`,
completion on `alias$data$` may still use the earlier `data` value. The same
can occur when a private or superclass method returns `self$data`.

## S3 method information

Argument completion, hover and signature help select an ordinary S3 method when
the input object's dispatch classes can be inferred from source or package
metadata. This includes literal classes, aliases, simple source factories,
package datasets and guarded constructor summaries such as `data.frame()` and
`lm()`. Namespace-qualified and piped calls use the same resolver.

For example, `summary(iris, ...)` uses `summary.data.frame`, while
`predict(lm(mpg ~ wt, data = mtcars), ...)` uses `predict.lm`. Method-specific
argument names, literal argument choices and parameter documentation are shown
without executing document code, constructors, methods or defaults. See
[the demo script](inst/examples/s3-dispatch.R).

With datawizard installed, `datawizard::rescale(iris, ...)` uses its registered
`rescale.data.frame` method and offers arguments such as `select`, `exclude`
and `append` before the document is executed.

Unknown or ambiguous classes retain the generic's information. Dynamic method
registration, opaque reflection and unsupported constructor transformations
also retain the generic fallback. Group/internal generics and additional
parameters forwarded through sophisticated `NextMethod()` chains are outside
this inference path. A method's extra arguments are offered only when the
generic can accept them.

## Refactoring

Select an expression and choose **Extract expression to variable**, or select
complete statements and choose **Extract selection to function**. Extraction
keeps the selected code in its original scope and identifies the inputs needed
by an extracted function. A local variable can also be replaced with its value
using **Inline variable** when doing so preserves evaluation and binding behavior.
Literal constants and simple arithmetic on small numeric literals can move into
call arguments. Reads of other bindings or members must stay in the next statement
at an eager use, such as a direct assignment or the first operand of base arithmetic.

These actions use static analysis and are offered only when the transformation
can be determined safely. Unsupported selections, ambiguous bindings, and code
whose evaluation would change may have no available action. Review the proposed
edits before applying them.

In editors supporting snippet workspace edits, eligible extractions let you edit
a name linked between the new declaration and its use. Edits overlapping multiline
strings or quoted names use ordinary text edits to preserve their contents.
Ordinary edits use a unique generated name, which can be changed with Rename.
Compatible editors also offer a documentation link in the refactoring menu.

Try [the LSP 3.18 demo script](inst/examples/lsp-3-18.R) for signature help,
linked extraction names, multiline string preservation, generated package
definitions and refactoring documentation.

## Go to Definition for S4 methods

Go to Definition on `compileStanModel(object)` opens the visible
`setGeneric("compileStanModel", ...)` and `setMethod("compileStanModel", ...)`
declarations in your source files. When several methods are registered, the
editor can show each implementation. You can use this before running the code
or knowing the class of `object`.

On `x + y`, Go to Definition includes methods registered for `+`, `Arith`
and `Ops`. On `value(x)[i] <- y`, selecting `value` opens the replacement
method for `value<-`. You can also navigate from a literal generic name in
calls such as `selectMethod("compileStanModel", "Model")`. In an indexed
workspace, targets come from the current package's R sources or the script's
static source dependencies.

## Go to Definition for project helpers

Tests and scripts sometimes use helper functions without an explicit
`source()` call. To make Go to Definition (F12) find those helpers even when
their files are closed, map a caller glob to one or more helper filenames in
your project's `.Rprofile`. Paths are relative to the workspace root. In a
multi-root workspace the caller and helper must belong to the same folder.

```r
options(languageserver.project_helpers = list(
    "tests/testthat/test-*.R" = c("tests/testthat/helper-data.R", "tests/testthat/helper-model.R"),
    "analysis/**/*.R" = "scripts/common.R"
))
```

Only caller patterns accept `*`, `**` and `?`. For a matching caller, Go to
Definition checks its ordinary local and project definitions first, then the
listed helpers, then installed packages. If several helpers define the name,
the editor receives all matching locations in configuration order. Open
helpers use the current editor text. Closed helpers are indexed on demand for
their top-level definitions, subject to the workspace index's include,
exclude and file-size settings. This setting applies only to Go to Definition
and requires an index mode of `auto`, `lazy`, or `full`.

## Generated package definitions

When a package function has no source-file location, Go to Definition shows its
generated body. Editors supporting LSP text document content open it as a
read-only document owned by that R language server. Requesting the definition
again refreshes the body if it has changed. Generated bodies share a bounded
cache; an evicted document can be restored by requesting its definition again.
Other editors receive the existing generated temporary file, whose edits have
no effect on the package function.

## Settings

`languageserver` exposes the following settings via LSP configuration.

settings | default | description
----     | -----   | -----
`r.lsp.debug`  | `false` | increase verbosity for debug purpose
`r.lsp.log_file` | `null` | file to log debug messages, fallback to stderr if empty
`r.lsp.diagnostics` | `true` | enable diagnostics from the selected backend
`r.lsp.diagnostics_backend` | `"lintr"` | diagnostics backend: `lintr` or `jarl`
`r.lsp.formatting_backend` | `"styler"` | formatting backend: `styler` or `air`
`r.lsp.backend_options` | `{}` | per-CLI-backend executable, timeout in seconds (default 10), and environment overrides
`r.lsp.inlay_hints_minimum_arguments` | `2` | minimum supplied arguments before parameter-name inlay hints are shown
`r.lsp.inlay_hints_minimum_argument_length` | `2` | minimum argument-name length for an inlay hint, excluding an initial `.`
`r.lsp.rich_documentation` | `true` | rich documentation with enhanced markdown features
`r.lsp.snippet_support` | `true` | enable snippets in auto completion
`r.lsp.completion_label_details` | `false` | show inline function signatures and value/type tips for members and ordinary symbols when supported by the editor; selected-item details remain available
`r.lsp.max_completions` | 200 | maximum number of completion items
`r.lsp.roxygen_type_hints` | `true` | use documented types alongside ordinary code and class inference
`r.lsp.roxygen_advisory_type_hints` | `false` | also use verified Markdown class links and class descriptions for member completion when roxygen type hints are enabled
`r.lsp.s3_dispatch` | `true` | use static S3 dispatch for argument completion, hover and signature help, independently of member completion
`r.lsp.member_completion` | `true` | use static analysis for `$` member and S4 `@` slot completion, named arguments, signature help, hover and go-to-definition when a source location is available
`r.lsp.lint_cache` | `false` | toggle caching of lint results
`r.lsp.parse_delay` | `0.15` | seconds to debounce parsing after an edit
`r.lsp.diagnostics_delay` | `0.75` | seconds to debounce diagnostics after the current parse
`r.lsp.parse_cache_max_mb` | `64` | maximum memory used by cached document parse versions
`r.lsp.diagnostics_cache_max_mb` | `16` | maximum memory used by cached diagnostics
`r.lsp.index_mode` | `"auto"` | eagerly index package workspaces; lazily index open files and static source dependencies otherwise; `"full"` forces workspace discovery, `"lazy"` defers it, and `"off"` restores legacy package-only loading
`r.lsp.index_include` | `"**/*.R"` | glob or character vector of globs included in workspace indexing
`r.lsp.index_exclude` | common VCS, dependency, cache, and output directories | glob or character vector of globs excluded from workspace indexing
`r.lsp.index_max_files` | `10000` | maximum number of eligible R files discovered per workspace
`r.lsp.index_max_file_size_mb` | `2` | maximum size of a file included in the workspace index
`r.lsp.index_batch_size` | `20` | maximum number of shallow summaries built in one idle batch
`r.lsp.index_time_budget_ms` | `25` | approximate event-loop budget for each shallow-index batch
`r.lsp.index_persistent_cache` | `true` | persist validated summaries for full indexes; lazy indexes stay in memory
`r.lsp.project_helpers` | `{}` | map caller globs to workspace-relative helper filenames for Go to Definition
`r.lsp.glue_highlighting` | `true` | highlight embedded R in recognized templates using semantic tokens
`r.lsp.glue_highlight_functions` | `{}` | map an exact function spelling to a 1-based unnamed argument, a named argument, or `false` to disable that spelling
`r.lsp.server_capabilities` | `{}` | override server capabilities defined in [capabilities.R](https://github.com/REditorSupport/languageserver/blob/master/R/capabilities.R). See FAQ below.
`r.lsp.link_file_size_limit` | 16384 | maximum file size (in bytes) that supports document links

These settings could also specified in `.Rprofile` file via `options(languageserver.<SETTING_NAME> =  <VALUE>)`. For example,

```r
options(languageserver.snippet_support = FALSE)
```

will turn off snippet support globally. LSP configuration settings are always overriden by `options()`.

Inline completion annotations are intentionally off by default for both members
and ordinary symbols. Previously, the server supplied signature annotations only
during completion-item resolution. VS Code does not support changing labels at
that stage, so that server output did not ensure visible inline signatures.
Selected-item details and signature help remain available. Set
`options(languageserver.completion_label_details = TRUE)` to show signatures and
value/type tips in the initial completion list when supported by the editor.

Package member models, startup datasets, S3 catalogs, documentation summaries and
rendered help share a persistent cache under `tools::R_user_dir("languageserver", "cache")`.
It keeps up to 512 entries and 256 MiB, removing older entries as needed. Package
file, loaded namespace, dependency, registry, R version and server implementation changes invalidate
cached results; incompatible or corrupt entries are rebuilt. Member inference
follows direct assignments with `env$fun` or `lst[["fun2"]]` and literal
`source("file.R")` calls in workspace scripts without running the code.
File contents are checksummed on first use and after changes to file identity,
size, modification time or change time; warm lookups reuse the checksum. Help
uses the actual database location, and checks its identity before using memory
or disk results. Immutable help database copies live under
`file.path(tempdir(), "languageserver-help")` for the session, avoiding stale
bytes in R's own lazy-load cache without relying on internal R APIs. Rendered
help and documentation memory caches are bounded. Server keys cover the cache
schema, loaded R/native implementation, functions and inert constants, so
incompatible server versions or development builds do not share entries.
Conversions with unresolved input classes can offer the common members of known
method results as suggestions, marked `[possible receiver]` or `[possible member]`.
These suggestions do not establish the receiver's type; known conflicting method
outcomes and local method overrides suppress them. Signature help and hover also
use unambiguous common members and display a note when the receiver is uncertain.
Possible results propagate through member calls, assignments and aliases so
completion and provider information remain available on derived objects.
Set `options(languageserver.package_cache_dir = "/path/to/cache")` or the
`R_LANGSVR_PACKAGE_CACHE_DIR` environment variable to choose another cache root;
set `options(languageserver.package_cache_dir = FALSE)` to disable disk caching.
These options are also passed to metadata workers. Workers that prepare package
metadata are abandoned after a few seconds and retried later; on a slow or heavily
loaded machine, set the `R_LANGSVR_TIMEOUT_SCALE` environment variable to a
multiplier greater than one (for example `3`) to give them more time. Cold member analysis starts
with a 250 ms allowance and extends the same traversal as needed, up to two
seconds of CPU time and five seconds elapsed. This allows for CPU contention
without restarting analysis. Node and depth bounds remain in place. Completed
receivers, including uncertain results, are reused across completion, signature
help and hover. Completed binding summaries also survive edits to member names,
call arguments and following code, and can serve requests at different cursor
positions. Source-prefix fingerprints are prepared by the parser; preceding
code, attachment-context or package-metadata changes invalidate those summaries.
They remain in a bounded in-memory cache for the current document. Source
closures and mutable object identities are excluded from reuse across edits.

Shared analysis caches also reuse completed S3 class summaries across requests
and edits, checking package metadata, attachment/registration context and exact
peer-source contents. Budget-exhausted and mutable scratch-state results are
excluded. Local signature and documentation facts use their exact source text
as keys and survive reparses; persistent parse workers reuse unchanged comment
blocks. Package NAMESPACE declarations are read for current content and reuse
their parsed facts when that content is unchanged. These bounded caches are
allocated on demand and store serialized results for independent requests.

Automatic indexing recognizes a package by its `DESCRIPTION` with a `Package`
field and its `R/` directory. Package indexing runs in the background and
prioritizes package sources. A workspace containing standalone scripts starts
without recursively discovering files or loading a saved whole-workspace index.
Opening a script indexes its statically resolvable `source()` and `sys.source()`
dependencies recursively. Opening a nested package source activates that
package's `R/` namespace without scanning neighboring projects. Closing standalone scripts
or removing source relationships releases files that are no longer relevant.

Workspace symbol searches, global references, and global renames request a full
background scan when needed and wait for the required source files. Local
references remain local. Cancelling a query cancels its reply; the shared index
may continue building for subsequent queries. Completion, hover, and signature
help do not wait for unrelated workspace files. A requested full index is retained
until the language server is restarted or indexing settings change. Dynamic source expressions
remain unresolved, and full discovery does not merge unrelated scripts into a
single execution scope. Include/exclude patterns and file limits still apply.
The file limit is shared by automatic discovery across activated packages.
Files loaded for open buffers or required static source dependencies remain
available even when they exceed that limit and do not consume additional discovery
slots. Automatically discovered files retain their slots until they are removed.

Project indexing is deliberately two-tiered. Package `R/` files, open files,
and the transitive dependencies of static `source()` or `sys.source()` calls
receive full semantic parsing. Other discovered scripts receive only a lightweight symbol
and source-call summary, so they appear in workspace symbol search without
polluting completion, definition, references, or rename in unrelated scripts.
Static paths built from string literals, `file.path()`, and `here::here()` are
recognized; project code is never executed to resolve a path.

## FAQ

### Linters

The default backend requires [lintr](https://github.com/r-lib/lintr) >= 3.3.0-1.
Specify rules in `.lintr` or `.lintr.R`, including the `.github/linters/`
project locations supported by lintr; see the lintr
[documentation](https://lintr.r-lib.org/articles/lintr.html).

Files whose paths do not exist on the server are linted from the supplied text,
including files opened through a container without matching host paths. Lintr
uses configuration beside the file when its parent directory exists locally;
otherwise it uses the owning workspace directory when available, falling back
to the server working directory. Explicit `lintr.*` options and
inline exclusion markers are preserved. Filename-specific exclusions and package
context require an accessible local path; client-only paths are not mapped to
server files. Temporary text sources are not added to lintr's persistent cache.

### Selecting diagnostics and formatting backends

Install [Jarl](https://jarl.etiennebacher.com/) >= 0.7.1 and
[Air](https://posit-dev.github.io/air/) >= 0.12.0 separately, then select them:

```r
options(
    languageserver.diagnostics_backend = "jarl",
    languageserver.formatting_backend = "air",
    languageserver.backend_options = list(
        jarl = list(executable = "/path/to/jarl", timeout = 10),
        air = list(executable = "/path/to/air", timeout = 10,
            env = c(XDG_CONFIG_HOME = "/path/to/config"))
    )
)
```

Without an executable override, commands are resolved on `PATH`. Equivalent LSP
settings use the names in the table above, with JSON objects for `backend_options`
and `env`. R options take precedence over workspace settings. Rule/style settings
belong in `.lintr`, `jarl.toml` or `air.toml`. Relevant R backend options and
`languageserver.formatting_style` are copied into workers for each invocation.

Jarl and Air receive current editor contents over stdin, including unsaved changes,
with the original absolute filename for configuration discovery. The working
directory is the nearest existing directory of the document. Pathless buffers use
the applicable workspace directory, or the server's working directory in a
folderless session, and a synthetic `__languageserver_untitled__.R` filename that
is not created. Lintr retains its existing text-only handling of pathless buffers.

Jarl currently supports R diagnostics; Air supports full-document R formatting.
CLI literate-document diagnostics return no results. Unsupported formatting modes
or document types return an explicit request error. Clients supporting dynamic
formatting registration, including vscode-R, receive updated providers after
workspace settings arrive and whenever the backend changes. Clients using static
capabilities retain the modes selected at startup; configure the backend through
R options before starting those clients. Their handlers still enforce the current
backend after a workspace setting change, but restarting with the same late
workspace settings cannot update their static capabilities.
On-type formatting with styler adjusts whitespace and indentation on Enter,
preserving manual line breaks, delimiters and literal tokens. Typing a closing
parenthesis or brace retains the usual expression-formatting behavior.
On-type formatting with Air uses the server's local indentation fallback for
newlines, without starting a CLI. Lintr and styler retain their R
Markdown/Quarto, selection, and on-type behavior. Air follows its project formatting
settings rather than overriding them with LSP `tabSize`/`insertSpaces`. CLI edits use
LF line endings and otherwise preserve the formatter's terminal-newline output.

Changing the backend, execution options, or native configuration cancels obsolete
work and refreshes diagnostics. Configuration files are watched where supported;
a bounded background poll also refreshes idle buffers, including after a nearer
configuration file is created or deleted. A missing backend produces one
availability notification per relevant configuration state; explicit formatting
requests receive an error.

### Custom R adapters

An R option can supply an adapter descriptor instead of a built-in name:

```r
options(languageserver.diagnostics_backend = list(
    id = "my-linter",
    document_types = "r",
    needs_workspace_globals = FALSE,
    config_files = "my-linter.toml",
    run = function(request) {
        # Inspect request$content and return plain LSP Diagnostic lists.
        list()
    }
))
```

Formatting descriptors additionally declare `modes`, a subset of `document`,
`range`, `ranges`, and `on_type`, and return plain LSP TextEdit lists. Document
types are `r` and `literate`. Requests contain immutable buffer contents (a vector
of lines), URI, original/virtual path, language, workspace root, working directory,
resolved options, and formatting mode/ranges or on-type position/character. Ranges
and on-type positions use zero-based `row`/`col` code-point coordinates; returned
LSP positions must use UTF-16. Diagnostics receive the descriptor's `id` as their
source, keeping lintr code actions restricted to lintr diagnostics.

Adapters requesting workspace globals receive `request$globals`, including package
imports and static source dependencies. Configuration filenames in `config_files`
are checked in document ancestors; absolute paths are also supported. Use a stable,
unique ID and replace the descriptor when captured mutable configuration changes.
Custom functions must be serializable into an R worker and must not publish LSP
notifications or construct response objects. JSON settings select named built-ins;
custom descriptors are supplied through R options.

### Customizing server capabilities

Server capabilities are defined in
[capabilities.R](https://github.com/REditorSupport/languageserver/blob/master/R/capabilities.R).
Users could override the capabilities by specifying the LSP configuration setting
`server_capabilities` or
`options(languageserver.server_capabilities)` in `.Rprofile`. For example, to turn off `definitionProvider`, one could either use LSP configuration

```json
"r": {
    "lsp": {
        "server_capabilities": {
            "definitionProvider": false
        }
    }
}
```

or R options

```r
options(
    languageserver.server_capabilities = list(
        definitionProvider = FALSE
    )
)
```

### Customizing formatting style

The default formatting backend uses [`styler`](https://github.com/r-lib/styler). It uses `styler::tidyverse_style(indent_by = options$tabSize)` as the default style where `options` is the [formatting
options](https://microsoft.github.io/language-server-protocol/specifications/specification-3-14/#textDocument_formatting).

The formatting style can be customized by specifying `languageserver.formatting_style` option which
is supposed to be a function that accepts an `options` argument mentioned above. You could consider to put the code in `.Rprofile`.

[`styler::tidyverse_style`](<https://styler.r-lib.org/reference/tidyverse_style.html>) provides numerous arguments to customize the formatting behavior. For example, to make it only work at indention scope:

```r
options(languageserver.formatting_style = function(options) {
    styler::tidyverse_style(scope = "indention", indent_by = options$tabSize)
})
```

To disable assignment operator fix (replacing `=` with `<-`):

```r
options(languageserver.formatting_style = function(options) {
    style <- styler::tidyverse_style(indent_by = options$tabSize)
    style$token$force_assignment_op <- NULL
    style
})
```

To further customize the formatting style, please refer to [Customizing styler](https://styler.r-lib.org/articles/customizing_styler.html).
