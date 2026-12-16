skip_on_cran()

test_that("embedded requests use current open editor text and retain original URIs", {
    local_mocked_bindings(workspace_startup_packages = function() stop("native package probe"),
        workspace_startup_members = function() stop("native member probe"),
        workspace_startup_s3 = function() stop("native S3 probe"))
    e <- embedded_client()
    a <- "vscode-vfs://github/owner/project/helpers.R"
    b <- "untitled:Untitled-2"
    e$open(a, "double_it <- function(x) x * 2\nstop('do not execute my script')")
    e$open(b, "double_it(9)\ndoub")
    def <- e$ask("definition", b, 0, 3)
    expect_identical(def$id, "rq")
    expect_identical(def$result$uri, a)
    expect_identical(def$result$range$start$line, 0L)
    expect_match(e$ask("hover", b, 0, 3)$result$contents, "double_it")
    items <- e$ask("completion", b, 1, 4)$result$items
    expect_true("double_it" %in% vapply(items, "[[", character(1), "label"))
    expect_match(e$ask("signatureHelp", b, 0, 10)$result$signatures[[1L]]$label, "double_it")
    expect_identical(e$ask("documentSymbol", a)$result[[1L]]$name, "double_it")
    expect_true(length(e$ask("semanticTokens/full", b)$result$data) > 0L)
    refs <- e$ask("references", b, 0, 2, context = list(includeDeclaration = TRUE))$result
    expect_setequal(vapply(refs, "[[", character(1), "uri"), c(a, b))
    expect_match(e$ask("rename", b, 0, 2, newName = "twice")$error$message, "closed files")
    e$close(a)
    expect_null(e$ask("definition", b, 0, 3)$result)
})

test_that("changes, including UTF-16 ranges, become visible across buffers", {
    e <- embedded_client()
    a <- "untitled:declaration"
    b <- "untitled:caller"
    e$open(a, paste0('"', "\U0001f600", '"; twice <- function(x) 2 * x'))
    e$open(b, "twice(2)")
    expect_identical(e$ask("definition", b, 0, 1)$result$range$start$character, 6L)
    edit <- list(range = list(start = list(line = 0L, character = 6L),
        end = list(line = 0L, character = 11L)), text = "thrice")
    e$change(a, 2L, list(edit))
    e$change(b, 3L, list(list(text = "thrice(9)")))
    e$change(b, 2L, list(list(text = "stale(9)")))
    expect_identical(e$ask("definition", b, 0, 2)$result$uri, a)
    e$send("textDocument/didSave", list(textDocument = list(uri = a), text = "saved <- 1"))
    expect_identical(e$ask("documentSymbol", a)$result[[1L]]$name, "saved")
    e$close(a)
    e$open(a, "reopened <- 2")
    expect_identical(e$ask("documentSymbol", a)$result[[1L]]$name, "reopened")
})

test_that("embedded instances and workspace folders have independent open documents", {
    folder <- function(uri) list(uri = uri, name = uri)
    outer <- "vscode-vfs://example/repo"
    inner <- paste0(outer, "/sub")
    e <- embedded_client(list(folder(outer), folder(inner)))
    d <- paste0(outer, "/a.R")
    e$open(d, "outer_func <- function(x) x")
    b <- paste0(inner, "/b.R")
    e$open(b, "outer_func(3)")
    expect_null(e$ask("definition", b, 0, 2)$result)
    e$open(paste0(inner, "/d.R"), "outer_func <- function(y) y")
    expect_identical(e$ask("definition", b, 0, 2)$result$uri, paste0(inner, "/d.R"))
    independent <- embedded_client()
    expect_null(independent$ask("documentSymbol", d)$result)
    expect_null(e$send("shutdown", id = 9L)$result)
    expect_identical(e$ask("documentSymbol", d)$error$code, -32600L)
    e$send("exit")
    expect_null(e$ask("documentSymbol", d))
})

test_that("embedded capabilities cover installed packages and optional formatting", {
    withr::local_options(styler.cache_name = NULL)
    e <- embedded_client()
    expect_true(e$capabilities$definitionProvider)
    expect_null(e$capabilities$workspaceSymbolProvider)
    expect_identical(e$capabilities$documentFormattingProvider, requireNamespace("styler", quietly = TRUE))
    d <- "untitled:packages"
    e$open(d, "stats::lm(mpg ~ wt, data = mtcars)\nstats::l")
    items <- e$ask("completion", d, 1, 8)$result$items
    expect_true("lm" %in% vapply(items, "[[", character(1), "label"))
    sig <- e$ask("signatureHelp", d, 0, 15)$result
    expect_match(sig$signatures[[1L]]$label, "lm\\(formula")
    if (isTRUE(e$capabilities$documentFormattingProvider)) {
        e$open(d, "x<-1+2")
        edits <- e$ask("formatting", d, options = list(tabSize = 2L, insertSpaces = TRUE))$result
        expect_match(edits[[1L]]$newText, "x <- 1 \\+ 2")
    }
    expect_identical(e$ask("unsupported", d)$error$code, -32601L)
})

test_that("embedded completion follows the receiver of a spaced namespace operator", {
    e <- embedded_client()
    u <- "untitled:spaced-namespace"
    e$open(u, "median_local <- 1\nstats :: med")
    complete <- function() {
        vapply(e$ask("completion", u, 1L, 12L)$result$items, "[[", character(1), "label")
    }
    expect_true("median" %in% complete())
    expect_false("median_local" %in% complete())
    e$change(u, 2L, list(list(text = "median_local <- 1\nutils :: med")))
    expect_false("median" %in% complete())
    expect_false("median_local" %in% complete())
})

test_that("embedded requests only return package locations the client can open", {
    uri <- "untitled:pkg"
    plain <- embedded_client()
    plain$open(uri, "stats::lm(1)")
    expect_null(plain$ask("definition", uri, 0, 8)$result)

    receive <- run_embedded()
    send <- function(method, params = list(), id = 1L) {
        msg <- list(jsonrpc = "2.0", method = method, params = params)
        if (!is.null(id)) msg$id <- id
        reply <- receive(as.character(jsonlite::toJSON(msg, auto_unbox = TRUE)))
        if (length(reply)) jsonlite::fromJSON(reply, simplifyVector = FALSE)
    }
    cap <- send("initialize", list(capabilities = list(workspace = list(textDocumentContent = list()))))
    scheme <- cap$result$capabilities$workspace$textDocumentContent$schemes[[1L]]
    send("textDocument/didOpen", list(textDocument = list(uri = uri, languageId = "r",
        version = 1L, text = "stats::lm(1)")), id = NULL)
    loc <- send("textDocument/definition", list(textDocument = list(uri = uri),
        position = list(line = 0L, character = 8L)))$result
    expect_true(startsWith(loc$uri, paste0(scheme, ":/")))
    expect_match(send("workspace/textDocumentContent", list(uri = loc$uri))$result$text, "function")
    expect_identical(send("workspace/textDocumentContent", list(uri = "file:///x"))$error$code, -32803L)
})

test_that("embedded transport rejects malformed requests and coalesces edits", {
    receive <- run_embedded()
    result <- function(msg) jsonlite::fromJSON(receive(msg), simplifyVector = FALSE)
    expect_identical(result("{")$error$code, -32700L)
    expect_identical(result("1")$error$code, -32600L)
    expect_identical(result('{"id":"a","jsonrpc":"2.0","method":"shutdown"}')$error$code, -32002L)
    expect_identical(receive('{"jsonrpc":"2.0","id":1,"result":null}'), character())
    count <- 0L
    parse <- parse_document
    local_mocked_bindings(parse_document = function(...) { count <<- count + 1L; parse(...) })
    e <- embedded_client()
    u <- "untitled:coalesce"
    e$open(u, "first <- 0")
    e$change(u, 2L, list(list(text = "second <- 0")))
    e$change(u, 3L, list(list(text = "final <- 0")))
    expect_identical(count, 0L)
    expect_identical(e$ask("documentSymbol", u)$result[[1L]]$name, "final")
    expect_identical(count, 0L)
    e$ask("hover", u, 0L, 2L)
    expect_identical(count, 1L)
    e$ask("documentSymbol", u)
    expect_identical(count, 1L)
})

test_that("pull diagnostics use open text, UTF-16 positions and current settings", {
    e <- embedded_client()
    u <- "untitled:errors"
    e$open(u, paste0('"', "\U0001f600", '";\t)'))
    result <- e$ask("diagnostic", u)$result
    expect_identical(result$kind, "full")
    fault <- result$items[[1L]]
    expect_identical(fault$severity, 1L)
    expect_identical(fault$range$start$character, 6L)
    expect_match(fault$message, "unexpected")
    expect_identical(e$ask("diagnostic", u, previousResultId = result$resultId)$result$kind, "unchanged")
    e$change(u, 2L, list(list(text = "y <- 1")))
    clean <- e$ask("diagnostic", u, previousResultId = result$resultId)$result
    expect_identical(clean$kind, "full")
    expect_length(clean$items, 0L)
    e$change(u, 3L, list(list(text = "x <-")))
    eof <- e$ask("diagnostic", u)$result$items[[1L]]
    expect_identical(eof$range$start, list(line = 0L, character = 4L))
    e$send("workspace/didChangeConfiguration", list(settings = list(r = list(lsp = list(diagnostics = FALSE)))))
    expect_length(e$ask("diagnostic", u)$result$items, 0L)
})

test_that("embedded lintr uses only the selected non-evaluating rule", {
    skip_if_not_installed("lintr")
    dir <- withr::local_tempdir()
    withr::local_dir(dir)
    writeLines('linters: stop("must not load project config")', ".lintr")
    e <- embedded_client()
    u <- "untitled:style"
    e$open(u, 'stop("must not run the document")\nx<-1+2')
    lints <- e$ask("diagnostic", u)$result$items
    expect_length(lints, 2L)
    expect_true(all(vapply(lints, function(x) x$source == "lintr" && x$range$start$line == 1L, logical(1))))
})

test_that("pull diagnostics refresh after effective configuration changes", {
    configure <- function(client, ...) client$send("workspace/didChangeConfiguration", list(settings = list(...)))
    supported <- embedded_client(diagnostic_refresh = TRUE)
    off <- configure(supported, diagnostics = FALSE)
    expect_identical(off$method, "workspace/diagnostic/refresh")
    expect_null(configure(supported, diagnostics = FALSE))
    expect_null(configure(supported, diagnostics_backend = "jarl"))
    on <- configure(supported, diagnostics = TRUE)
    expect_identical(on$method, off$method)
    expect_false(identical(on$id, off$id))
    withr::local_options(languageserver.diagnostics = TRUE)
    expect_null(configure(supported, diagnostics = FALSE))
    other <- embedded_client()
    expect_null(configure(other, diagnostics_backend = "jarl"))
})

test_that("a session controls visible packages and the unqualified search path for live buffers", {
    installed <- c("base", "stats", "utils")
    ctx <- list(installed = installed, attached = installed)
    e <- embedded_client(package_context = function() ctx)
    u <- "vscode-interactive-input:/InteractiveInput-1"
    e$open(u, "library(jsonli)\njsonlite::fromJSON(\"1\")\nbase64_en")
    labels <- function(line, col) vapply(e$ask("completion", u, line, col)$result$items,
        "[[", character(1), "label")
    expect_false("jsonlite" %in% labels(0, 14))
    expect_false("fromJSON" %in% labels(1, 15))
    h <- e$ask("hover", u, 1, 2)$result
    expect_match(h$contents, "not installed", fixed = TRUE)
    expect_null(e$ask("hover", u, 1, 12)$result)

    ctx$installed <- c(installed, "jsonlite")
    expect_true("jsonlite" %in% labels(0, 14))
    expect_true("fromJSON" %in% labels(1, 15))
    expect_false("base64_enc" %in% labels(2, 9))
    ctx$attached <- c("jsonlite", installed)
    expect_true("base64_enc" %in% labels(2, 9))
    ctx$attached <- installed
    expect_false("base64_enc" %in% labels(2, 9))
    expect_true("fromJSON" %in% labels(1, 15))
    ctx$installed <- installed
    expect_false("jsonlite" %in% labels(0, 14))
    expect_null(e$ask("hover", u, 1, 12)$result)

    ctx <- NULL
    expect_true("jsonlite" %in% labels(0, 14))
})

test_that("uninspectable installed names complete without exposing the worker's private namespace", {
    ctx <- list(installed = c("base", "stats", "jsonlite"), attached = c("jsonlite", "base"),
        unavailable = "jsonlite")
    e <- embedded_client(package_context = function() ctx)
    u <- "untitled:private.R"
    e$open(u, "library(jsonli)\njsonlite::fromJSON('1')\nbase64_en\nstats::median(1)\nlocal_value <- 1")
    items <- e$ask("completion", u, 0, 14)$result$items
    item <- Filter(function(x) identical(x$label, "jsonlite"), items)[[1L]]
    resolved <- e$send("completionItem/resolve", item, "name")$result
    expect_match(resolved$documentation$value, "metadata is unavailable", fixed = TRUE)
    labels <- function(line, col) vapply(e$ask("completion", u, line, col)$result$items,
        "[[", character(1), "label")
    expect_false("fromJSON" %in% labels(1, 15))
    expect_false("base64_enc" %in% labels(2, 9))
    expect_match(e$ask("hover", u, 1, 2)$result$contents, "metadata is unavailable", fixed = TRUE)
    expect_null(e$ask("hover", u, 1, 12)$result)
    expect_true("median" %in% labels(3, 12))
    expect_true(any(vapply(e$ask("documentSymbol", u)$result, function(x) x$name == "local_value", logical(1))))
    ctx$unavailable <- character()
    expect_true("fromJSON" %in% labels(1, 15))
    expect_true("base64_enc" %in% labels(2, 9))
})

test_that("a mounted data.table supports package-name and empty namespace completions", {
    skip_if(!length(find.package("data.table", quiet = TRUE)), "data.table binary unavailable")
    ctx <- list(installed = c("base", "utils"), attached = "base")
    e <- embedded_client(package_context = function() ctx)
    u <- "untitled:runtime-library"
    e$open(u, "library(data.t)\ndata.table::")
    matches <- function(line, col) vapply(e$ask("completion", u, line, col)$result$items,
        "[[", character(1), "label")
    expect_false("data.table" %in% matches(0, 14))
    expect_length(matches(1, 12), 0L)
    ctx$installed <- c(ctx$installed, "data.table")
    expect_true("data.table" %in% matches(0, 14))
    expect_true("as.data.table" %in% matches(1, 12))
    expect_equal(e$ask("documentSymbol", u)$id, "rq")
})

test_that("embedded package qualifiers respect the session in quoted names and glue", {
    skip_if_not_installed("glue")
    ctx <- list(installed = c("base", "glue"), attached = c("base", "glue"))
    client <- embedded_client(package_context = function() ctx)
    uri <- "untitled:qualifiers"
    client$open(uri, paste(c(
        "jsonlite::fromJSON(1)",
        '"\U0001f600"; `jsonlite`::fromJSON(1)',
        'glue::glue("\U0001f600 {jsonlite::fromJSON(1)}")',
        "`jsonlite`::fromJ",
        "`jsonlite`:::fromJSON_str"
    ), collapse = "\n"))
    starts <- c(0L, 7L, 16L)
    check <- function(label, available = FALSE) {
        for (i in seq_along(starts)) {
            row <- i - 1L
            start <- starts[[i]]
            hover <- client$ask("hover", uri, row, start + 2L)$result
            expect_match(hover$contents, label, fixed = TRUE)
            expect_identical(hover$range$start, list(line = row, character = start))
            expect_identical(hover$range$end, list(line = row, character = start + 8L))
        }
        member <- client$ask("hover", uri, 1L, 22L)$result
        expect_identical(!is.null(member), available)
        functions <- c("fromJSON", "fromJSON_string")
        ends <- c(17L, 25L)
        for (i in seq_along(functions)) {
            items <- client$ask("completion", uri, i + 2L, ends[[i]])$result$items
            if (available) {
                item <- Filter(function(x) identical(x$label, functions[[i]]), items)[[1L]]
                expect_equal(item$kind, CompletionItemKind$Function)
                expect_identical(item$data$package, "jsonlite")
            } else {
                expect_length(items, 0L)
            }
        }
    }
    check("not installed")
    ctx$installed <- c(ctx$installed, "jsonlite")
    ctx$unavailable <- "jsonlite"
    check("metadata is unavailable")
    ctx$unavailable <- character()
    check(utils::packageDescription("jsonlite", fields = "Title"), available = TRUE)
})

test_that("escaped namespace spellings keep their source ranges and session visibility", {
    skip_if_not_installed("glue")
    ctx <- list(installed = c("base", "glue"), attached = c("base", "glue"))
    client <- embedded_client(package_context = function() ctx)
    uri <- "untitled:escaped-package"
    other <- "untitled:ambient"
    client$open(other, "fromJ_local <- 1")
    client$open(uri, paste(c(
        '"\U0001f600"; `json\\x6cite` :: `fromJSON`(1)',
        'glue::glue("\U0001f600 {`json\\\\x6cite` :: fromJ}")',
        'glue::glue("{jsonlite :: for}")',
        "jsonlite :: fromJ"
    ), collapse = "\n"))

    check <- function(message, visible) {
        for (col in c(9L, 16L)) {
            reply <- client$ask("hover", uri, 0L, col)$result
            expect_match(reply$contents, message, fixed = TRUE)
            expect_identical(reply$range$start, list(line = 0L, character = 7L))
            expect_identical(reply$range$end, list(line = 0L, character = 18L))
        }
        hover <- client$ask("hover", uri, 0L, 28L)$result
        expect_identical(!is.null(hover), visible)
        glued <- client$ask("completion", uri, 1L, 39L)$result$items
        ordinary <- client$ask("completion", uri, 3L, 16L)$result$items
        if (visible) {
            for (items in list(glued, ordinary)) {
                item <- Filter(function(x) identical(x$label, "fromJSON"), items)[[1L]]
                expect_identical(item$data$package, "jsonlite")
                expect_equal(item$kind, CompletionItemKind$Function)
            }
            edit <- glued[[1L]]$textEdit
            expect_identical(edit$range$start, list(line = 1L, character = 34L))
            expect_identical(edit$range$end, list(line = 1L, character = 39L))
        } else {
            expect_length(glued, 0L)
            expect_length(ordinary, 0L)
        }
        items <- client$ask("completion", uri, 2L, 27L)$result$items
        expect_false("formals" %in% vapply(items, "[[", "", "label"))
    }
    check("not installed", FALSE)
    ctx$installed <- c(ctx$installed, "jsonlite")
    ctx$unavailable <- "jsonlite"
    check("metadata is unavailable", FALSE)
    ctx$unavailable <- character()
    check(utils::packageDescription("jsonlite", fields = "Title"), TRUE)
})

test_that("attachment order survives unavailable namespace metadata", {
    packages <- c("graphics", "base")
    workspace <- function(order, unavailable = character()) {
        ctx <- embedded_package_context(list(installed = packages, attached = order,
            unavailable = unavailable))
        Workspace$new(NULL, open_documents_only = TRUE, package_context = ctx)
    }
    # graphics reexports the base plot generic. The first inspectable match wins.
    expect_identical(workspace(packages)$guess_namespace("plot"), "graphics")
    expect_identical(workspace(rev(packages))$guess_namespace("plot"), "base")

    for (order in list(packages, rev(packages))) {
        ws <- workspace(order, unavailable = "graphics")
        expect_identical(ws$package_context$attached, order)
        ws$update_loaded_packages()
        expect_identical(rev(ws$loaded_packages_for_context()), order)
        expect_null(ws$get_namespace("graphics"))
        expect_identical(ws$guess_namespace("plot"), "base")
    }
})

test_that("unavailable context never drops edits or exposes obsolete completion help", {
    u <- "untitled:provider"
    failed <- FALSE
    ctx <- list(installed = c("base", "jsonlite"), attached = "base")
    e <- embedded_client(package_context = function() {
        if (failed) stop("context unavailable")
        ctx
    })
    e$open(u, "x <- 1")
    failed <- TRUE
    e$change(u, 2L, list(list(text = "updated <- 1")))
    expect_match(e$ask("documentSymbol", u)$error$message, "context unavailable")
    failed <- FALSE
    ctx$revision <- "new"
    expect_identical(e$ask("documentSymbol", u)$result[[1L]]$name, "updated")
    ctx$installed <- "base"
    result <- e$send("completionItem/resolve", list(label = "jsonlite",
        data = list(type = "package", context_uri = u)), "pending")
    expect_identical(result$error$code, -32800L)
})

test_that("embedded definition never probes disk for a string literal", {
    entry <- withr::local_tempfile()
    writeLines("exists on disk", entry)
    e <- embedded_client()
    u <- "untitled:strings"
    e$open(u, paste0('source("', entry, '")'))
    local_mocked_bindings(with_wd = function(...) stop("must not visit the filesystem"))
    reply <- e$ask("definition", u, 0L, 9L)
    expect_null(reply$error)
    expect_null(reply$result)
})

test_that("embedded rename distinguishes lexical locals, project bindings and unsaved scratch", {
    owner <- "file:///project/owner.R"
    caller <- "file:///project/caller.R"
    folder <- list(list(uri = "file:///project", name = "project"))
    populate <- function(e, a = owner, b = caller) {
        e$open(a, "double_it <- function(arg) { local_value <- arg * 2; local_value }", version = 7L)
        e$open(b, "double_it(arg = 21)", version = 3L)
    }
    simple <- embedded_client(folder)
    populate(simple)
    expect_identical(simple$capabilities$renameProvider, TRUE)
    expect_identical(simple$ask("prepareRename", caller, 0L, 2L)$error$code, -32803L)
    expect_match(simple$ask("rename", caller, 0L, 2L, newName = "twice")$error$message, "closed files")
    expect_match(simple$ask("rename", owner, 0L, 23L, newName = "new_arg")$error$message, "closed files")
    local <- simple$ask("rename", owner, 0L, 34L, newName = "local_result")
    expect_null(local$error)
    expect_length(local$result$changes[[owner]], 2L)

    capable <- embedded_client(folder, client = list(
        workspace = list(workspaceEdit = list(documentChanges = TRUE,
            changeAnnotationSupport = list(groupsOnLabel = TRUE))),
        textDocument = list(rename = list(prepareSupport = TRUE, honorsChangeAnnotations = TRUE))))
    populate(capable)
    expect_true(capable$capabilities$renameProvider$prepareProvider)
    expect_false(is.null(capable$ask("prepareRename", caller, 0L, 2L)$result))
    edit <- capable$ask("rename", caller, 0L, 2L, newName = "twice")$result
    expect_null(edit$changes)
    expect_true(edit$changeAnnotations$openDocuments$needsConfirmation)
    expect_match(edit$changeAnnotations$openDocuments$label, "open documents only")
    groups <- edit$documentChanges
    expect_setequal(vapply(groups, function(x) x$textDocument$uri, ""), c(owner, caller))
    expect_setequal(vapply(groups, function(x) x$textDocument$version, integer(1)), c(7L, 3L))
    expect_true(all(vapply(groups, function(x) all(vapply(x$edits, function(y) identical(y$annotationId, "openDocuments"), logical(1))), logical(1))))

    scratch <- embedded_client()
    populate(scratch, "untitled:owner", "untitled:caller")
    edits <- scratch$ask("rename", "untitled:caller", 0L, 2L, newName = "twice")$result
    expect_setequal(names(edits$changes), c("untitled:owner", "untitled:caller"))
})

test_that("workspace-folder changes move unsaved buffers and discard obsolete scopes", {
    folder <- function(uri) list(uri = uri, name = uri)
    outer <- "vscode-vfs://example/repo"
    inner <- paste0(outer, "/sub")
    a <- paste0(outer, "/a.R")
    b <- paste0(inner, "/b.R")
    e <- embedded_client(list(folder(outer)), client = list(workspace = list(workspaceFolders = TRUE)))
    expect_true(e$capabilities$workspace$workspaceFolders$changeNotifications)
    e$open(a, "outer <- function(x) x")
    e$open(b, "outer(3)", version = 1L)
    e$change(b, 2L, list(list(text = "local_value <- 1\nouter(3)")))
    lookup <- function() e$ask("definition", b, 1L, 2L)$result$uri
    expect_identical(lookup(), a)
    change <- function(added, removed) e$send("workspace/didChangeWorkspaceFolders",
        list(event = list(added = added, removed = removed)))
    change(list(folder(inner)), list())
    expect_null(lookup())
    expect_identical(e$ask("documentSymbol", b)$result[[1L]]$name, "local_value")
    e$change(b, 1L, list(list(text = "stale <- 0")))
    change(list(), list(folder(inner)))
    expect_identical(lookup(), a)
    expect_identical(e$ask("documentSymbol", b)$result[[1L]]$name, "local_value")
})

test_that("closing embedded documents releases parse snapshots and empty workspaces", {
    e <- embedded_client()
    owner <- "untitled:owner"
    caller <- "untitled:caller"
    released <- new.env(parent = emptyenv())
    parse <- parse_document
    parse_open <- embedded_parse_open
    watch <- TRUE
    on_parse_release <- function(value) released$parse <- TRUE
    on_workspace_release <- function(value) released$workspace <- TRUE
    local_mocked_bindings(
        parse_document = function(uri, ...) {
            result <- parse(uri, ...)
            if (identical(uri, owner)) reg.finalizer(result, on_parse_release)
            result
        },
        embedded_parse_open = function(workspace) {
            if (watch) {
                watch <<- FALSE
                reg.finalizer(workspace, on_workspace_release)
            }
            parse_open(workspace)
        })
    e$open(owner, "target <- function() 1")
    e$open(caller, "target()")
    expect_identical(e$ask("definition", caller, 0L, 2L)$result$uri, owner)
    e$close(owner)
    gc()
    gc()
    expect_true(isTRUE(released$parse))
    expect_null(released$workspace)
    expect_null(e$ask("definition", caller, 0L, 2L)$result)
    e$close(caller)
    gc()
    gc()
    expect_true(isTRUE(released$workspace))

    # Late messages from a client need no new workspace after the last close.
    local_mocked_bindings(Workspace = list(new = function(...) stop("unexpected workspace")))
    e$close(caller)
    expect_null(e$ask("hover", caller)$error)
    expect_identical(e$ask("diagnostic", caller)$result$items, list())
})
