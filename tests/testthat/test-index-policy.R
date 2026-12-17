test_that("auto chooses package indexing and lazy standalone indexing", {
    policy_settings()
    root <- withr::local_tempdir()
    expect_identical(WorkspaceIndex$new(root)$mode, "lazy")
    descriptor <- file.path(root, "DESCRIPTION")
    stamp <- as.POSIXct("2024-01-01", tz = "UTC")
    writeLines("Imports: policyfixture", descriptor)
    Sys.setFileTime(descriptor, stamp)
    dir.create(file.path(root, "R"))
    expect_identical(WorkspaceIndex$new(root)$mode, "lazy")
    writeLines("Package: policyfixture", descriptor)
    Sys.setFileTime(descriptor, stamp)
    expect_identical(WorkspaceIndex$new(root)$mode, "full")
    lsp_settings$set("index_mode", "lazy")
    expect_identical(WorkspaceIndex$new(root)$mode, "lazy")
    lsp_settings$set("index_mode", "full")
    expect_identical(WorkspaceIndex$new(withr::local_tempdir())$mode, "full")
    lsp_settings$set("index_mode", "off")
    expect_false(WorkspaceIndex$new(root)$enabled)
})

test_that("package detection handles same-tick coarse ctime edits and aged cache hits", {
    policy_settings()
    root <- withr::local_tempdir()
    descriptor <- file.path(root, "DESCRIPTION")
    stamp <- as.POSIXct("2024-01-01", tz = "UTC")
    frozen <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
    clock <- as.numeric(frozen)
    raw_stat <- index_raw_file_info
    advance_after_stat <- FALSE
    testthat::local_mocked_bindings(
        index_now = function() clock,
        index_raw_file_info = function(paths) {
            info <- raw_stat(paths)
            info$ctime[] <- frozen
            if (advance_after_stat) {
                clock <<- as.numeric(frozen) + 60
                advance_after_stat <<- FALSE
            }
            info
        },
        .package = "languageserver"
    )
    dir.create(file.path(root, "R"))
    writeLines("Imports: policyfixture", descriptor)
    Sys.setFileTime(descriptor, stamp)
    # Advancing the clock after stat (e.g., slow read.dcf) must not trust a racy ctime.
    advance_after_stat <- TRUE
    expect_identical(WorkspaceIndex$new(root)$mode, "lazy")
    writeLines("Package: policyfixture", descriptor)
    Sys.setFileTime(descriptor, stamp)
    expect_identical(WorkspaceIndex$new(root)$mode, "full")

    # Once ctime ages past the 2-second window before stat, cache reuse kicks in.
    writeLines("Imports: policyfixture", descriptor)
    Sys.setFileTime(descriptor, stamp)
    expect_identical(WorkspaceIndex$new(root)$mode, "full")
})

skip_on_cran()

test_that("lazy startup avoids discovery and cached unrelated summaries", {
    policy_settings(index_persistent_cache = TRUE)
    root <- withr::local_tempdir()
    for (i in seq_len(1000L)) writeLines("unrelated <- function(x) x", file.path(root, paste0(i, ".R")))
    workspace <- policy_workspace(root)
    server <- PolicyServer$new(workspace)
    testthat::local_mocked_bindings(index_worker_discover = function(...) stop("startup crawled workspace"),
        .package = "languageserver")
    unlockBinding("load_cache", workspace$index)
    workspace$index$load_cache <- function(...) stop("startup loaded a whole cache")
    server$load_workspace(workspace)
    expect_false(workspace$index$discovering)
    expect_null(workspace$index$cache_file())
    workspace$index$process_batch()
    expect_identical(server$index_task_manager$tasks$size(), 0L)
    doc <- policy_open(server, file.path(root, "main.R"), c("hello <- function(value) value", "print()", "hel"))
    text_document_completion(server, 1L, list(textDocument = list(uri = doc$uri), position = position(2L, 3L)))
    expect_true("hello" %in% vapply(server$replies[[1L]]$result$items, `[[`, "", "label"))
    text_document_signature_help(server, 2L, list(textDocument = list(uri = doc$uri), position = position(1L, 6L)))
    text_document_hover(server, 3L, list(textDocument = list(uri = doc$uri), position = position(1L, 2L)))
    server$parse_task_manager$finish()
    server$process_pending_replies(time_budget_ms = Inf)
    expect_length(server$replies, 3L)
    expect_identical(workspace$index$files$size(), 1L)
    expect_false(workspace$index$has_definition("unrelated"))
})

test_that("lazy source graphs produce useful first provider replies and prune on close", {
    policy_settings()
    root <- withr::local_tempdir()
    writeLines(c("source('helper.R')", "helper_fun()", "helper_f"), file.path(root, "main.R"))
    writeLines(c("source('leaf.R')", "helper_fun <- function(value = 1) value"), file.path(root, "helper.R"))
    writeLines(c("source('main.R')", "leaf_fun <- function(x) x"), file.path(root, "leaf.R"))
    writeLines("unrelated <- function(x) x", file.path(root, "unrelated.R"))
    workspace <- policy_workspace(root)
    server <- PolicyServer$new(workspace)
    server$load_workspace(workspace)
    doc <- policy_open(server, file.path(root, "main.R"))
    text_document_completion(server, 1L, list(textDocument = list(uri = doc$uri), position = position(2L, 8L)))
    text_document_signature_help(server, 2L, list(textDocument = list(uri = doc$uri), position = position(1L, 11L)))
    text_document_hover(server, 3L, list(textDocument = list(uri = doc$uri), position = position(1L, 3L)))
    policy_drain(server)
    expect_identical(workspace$index$files$size(), 3L)
    expect_length(server$replies, 3L)
    replies <- stats::setNames(server$replies, vapply(server$replies, function(reply) as.character(reply$id), ""))
    expect_true("helper_fun" %in% vapply(replies$`1`$result$items, `[[`, "", "label"))
    expect_match(replies$`2`$result$signatures[[1L]]$label, "helper_fun(value", fixed = TRUE)
    expect_match(paste(replies$`3`$result$contents, collapse = " "), "helper_fun", fixed = TRUE)
    expect_false(workspace$index$full_started)
    doc$did_close()
    server$prune_index_documents(workspace)
    expect_identical(workspace$documents$size(), 0L)
    expect_identical(workspace$index$files$size(), 0L)
})

test_that("opening nested packages discovers their namespace without scanning neighbors", {
    policy_settings()
    root <- withr::local_tempdir()
    for (package in c("one", "two")) {
        dir.create(file.path(root, package, "R"), recursive = TRUE)
        writeLines(paste0("Package: ", package), file.path(root, package, "DESCRIPTION"))
        for (file in c("first", "second")) writeLines(paste0(file, " <- function(x) x"),
            file.path(root, package, "R", paste0(file, ".R")))
    }
    writeLines("standalone <- 1", file.path(root, "main.R"))
    workspace <- policy_workspace(root)
    server <- PolicyServer$new(workspace)
    server$load_workspace(workspace)
    policy_open(server, file.path(root, "main.R"))
    policy_drain(server)
    policy_open(server, file.path(root, "one", "R", "first.R"))
    policy_drain(server)
    expect_identical(workspace$index$files$size(), 3L)
    expect_true(workspace$index$has_definition("standalone"))
    expect_false(workspace$index$files$has(path_to_uri(file.path(root, "two", "R", "first.R"))))
    policy_open(server, file.path(root, "two", "R", "first.R"))
    policy_drain(server)
    expect_identical(workspace$index$files$size(), 5L)
    expect_false(workspace$index$full_started)
})

test_that("lazy watchers ignore unrelated files but resolve missing source targets", {
    policy_settings()
    root <- withr::local_tempdir()
    writeLines("source('future.R')", file.path(root, "main.R"))
    workspace <- policy_workspace(root)
    server <- PolicyServer$new(workspace)
    server$load_workspace(workspace)
    policy_open(server, file.path(root, "main.R"))
    policy_drain(server)
    unrelated <- file.path(root, "other.R")
    writeLines("other <- 1", unrelated)
    workspace_did_change_watched_files(server, list(changes = list(list(uri = path_to_uri(unrelated), type = 1L))))
    expect_identical(server$index_task_manager$tasks$size(), 0L)
    expect_length(workspace$index$pending, 0L)
    future <- file.path(root, "future.R")
    writeLines("future <- function(x) x", future)
    workspace_did_change_watched_files(server, list(changes = list(list(uri = path_to_uri(future), type = 1L))))
    policy_drain(server)
    expect_true(workspace$index$has_definition("future"))
    expect_false(workspace$index$has_definition("other"))
    unlink(future)
    workspace_did_change_watched_files(server, list(changes = list(list(uri = path_to_uri(future), type = 3L))))
    policy_drain(server)
    expect_identical(workspace$index$files$size(), 1L)
    expect_false(workspace$index$has_definition("future"))
})

test_that("package descriptor changes reselect auto policy without losing open buffers", {
    policy_settings()
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("helper <- function(x) x", file.path(root, "R", "helper.R"))
    writeLines("saved <- 1", file.path(root, "main.R"))
    workspace <- policy_workspace(root)
    server <- PolicyServer$new(workspace)
    server$load_workspace(workspace)
    doc <- policy_open(server, file.path(root, "main.R"), "unsaved <- 2")
    policy_drain(server)
    descriptor <- file.path(root, "DESCRIPTION")
    writeLines("Package: converted", descriptor)
    workspace_did_change_watched_files(server, list(changes = list(list(uri = path_to_uri(descriptor), type = 1L))))
    policy_drain(server)
    expect_identical(workspace$index$mode, "full")
    expect_true(workspace$index$has_definition("helper"))
    expect_identical(workspace$documents$get(doc$uri), doc)
    expect_identical(doc$content, "unsaved <- 2")
    unlink(descriptor)
    workspace_did_change_watched_files(server, list(changes = list(list(uri = path_to_uri(descriptor), type = 3L))))
    policy_drain(server)
    expect_identical(workspace$index$mode, "lazy")
    expect_identical(workspace$index$files$size(), 1L)
    expect_false(workspace$index$has_definition("helper"))
    expect_true(workspace$index$has_definition("unsaved"))
})

test_that("root descriptor events compare normalized index paths", {
    policy_settings()
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("helper <- function(x) x", file.path(root, "R", "helper.R"))
    writeLines("saved <- 1", file.path(root, "main.R"))
    normalize <- index_normalize_path
    testthat::local_mocked_bindings(index_normalize_path = function(path) {
        normalize(chartr("\\", "/", path))
    }, .package = "languageserver")
    # Workspace retains the caller's path spelling; its index canonicalizes
    # separators, as it does for a Windows root received through file URIs.
    workspace <- policy_workspace(chartr("/", "\\", root))
    expect_false(identical(workspace$root, workspace$index$root))
    server <- PolicyServer$new(workspace)
    server$load_workspace(workspace)
    doc <- policy_open(server, file.path(root, "main.R"), "unsaved <- 2")
    policy_drain(server)
    descriptor <- file.path(root, "DESCRIPTION")
    writeLines("Package: converted", descriptor)
    workspace_did_change_watched_files(server, list(changes = list(list(uri = path_to_uri(descriptor), type = 1L))))
    policy_drain(server)
    expect_identical(workspace$index$mode, "full")
    expect_true(workspace$index$has_definition("helper"))
    expect_identical(workspace$documents$get(doc$uri), doc)
    expect_identical(doc$content, "unsaved <- 2")
})

test_that("local references stay lazy and stale global refactoring requests are cancelled", {
    policy_settings()
    root <- withr::local_tempdir()
    writeLines("shared <- function() { value <- 1; value }", file.path(root, "main.R"))
    workspace <- policy_workspace(root)
    server <- PolicyServer$new(workspace)
    server$load_workspace(workspace)
    doc <- policy_open(server, file.path(root, "main.R"))
    policy_drain(server)
    params <- list(textDocument = list(uri = doc$uri), position = position(0L, 24L))
    text_document_references(server, 1L, params)
    expect_false(workspace$index$full_started)
    expect_length(server$replies[[1L]]$result, 2L)
    params$position <- position(0L, 3L)
    text_document_references(server, 2L, params)
    expect_identical(server$index_requests$size(), 1L)
    doc$set_content(2L, "replacement <- 1")
    server$process_index_requests()
    expect_identical(server$index_requests$size(), 0L)
    expect_identical(tail(server$replies, 1L)[[1L]]$error$code, -32800)
})

test_that("global symbol queries explicitly complete a full scan and remain cancellable", {
    policy_settings()
    root <- withr::local_tempdir()
    writeLines("closed_fun <- function(x) x", file.path(root, "closed.R"))
    workspace <- policy_workspace(root)
    server <- PolicyServer$new(workspace)
    server$load_workspace(workspace)
    workspace_symbol(server, 1L, list(query = "closed_fun"))
    expect_true(workspace$index$full_started)
    expect_length(server$replies, 0L)
    policy_drain(server)
    expect_length(server$replies[[1L]]$result, 1L)
    workspace$index$discover()
    workspace_symbol(server, 2L, list(query = "closed_fun"))
    cancel_request(server, list(id = 2L))
    expect_identical(tail(server$replies, 1L)[[1L]]$error$code, -32800)
    expect_identical(server$index_requests$size(), 0L)
})

test_that("global references and renames include unopened source consumers", {
    policy_settings()
    root <- withr::local_tempdir()
    helper <- file.path(root, "helper.R")
    caller <- file.path(root, "caller.R")
    writeLines("shared <- function(x) x", helper)
    writeLines(c("source('helper.R')", "shared(1)"), caller)
    writeLines("shared(1)", file.path(root, "unrelated.R"))
    workspace <- policy_workspace(root)
    server <- PolicyServer$new(workspace)
    server$load_workspace(workspace)
    doc <- policy_open(server, helper)
    policy_drain(server)
    params <- list(textDocument = list(uri = doc$uri), position = position(0L, 3L), newName = "renamed")
    text_document_references(server, 1L, params)
    policy_drain(server)
    refs <- server$replies[[1L]]$result
    expect_setequal(vapply(refs, `[[`, "", "uri"), c(doc$uri, path_to_uri(caller)))
    text_document_rename(server, 2L, params)
    policy_drain(server)
    expect_setequal(names(server$replies[[2L]]$result$changes), c(doc$uri, path_to_uri(caller)))
    expect_false(workspace$index$has_definition("shared", uri = path_to_uri(file.path(root, "unrelated.R"))))
})

test_that("unrelated definitions cannot block cached help after a full scan", {
    policy_settings(index_mode = "full")
    root <- withr::local_tempdir()
    writeLines("print()", file.path(root, "main.R"))
    writeLines("print <- function(unrelated) unrelated", file.path(root, "other.R"))
    workspace <- policy_workspace(root)
    server <- PolicyServer$new(workspace)
    server$load_workspace(workspace)
    doc <- policy_open(server, file.path(root, "main.R"))
    policy_drain(server)
    expect_true(workspace$index$has_definition("print"))
    expect_false(workspace$index$has_definition("print", uri = doc$uri))
    server$resolve_task_manager$tasks$set(doc$uri, list())
    text_document_signature_help(server, 1L, list(textDocument = list(uri = doc$uri), position = position(0L, 6L)))
    text_document_hover(server, 2L, list(textDocument = list(uri = doc$uri), position = position(0L, 2L)))
    expect_length(server$replies, 2L)
    expect_match(server$replies[[1L]]$result$signatures[[1L]]$label, "print(x", fixed = TRUE)
})

test_that("disabling the index retains open editors and follows package source changes", {
    policy_settings(index_mode = "full")
    root <- format(fs::path(withr::local_tempdir()))
    dir.create(file.path(root, "R"))
    writeLines("Package: legacywatch", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, c("R/kept.R", "script.R", "outside.R", "R/new.R"))
    uris <- unname(vapply(paths, path_to_uri, character(1L)))
    writeLines("kept <- 1", paths[[1L]])
    workspace <- policy_workspace(root)
    server <- PolicyServer$new(workspace)
    open <- policy_open(server, paths[[2L]], "unsaved <- TRUE")
    for (i in c(1L, 3L)) workspace$documents$set(uris[[i]], Document$new(uris[[i]]))

    lsp_settings$set("index_mode", "off")
    reset_workspace_index(server, workspace)
    expect_false(workspace$index$enabled)
    expect_setequal(as.character(workspace$documents$keys()), uris[1:2])
    expect_identical(workspace$documents$get(open$uri), open)
    expect_identical(open$content, "unsaved <- TRUE")

    watch <- function(i, type) {
        workspace_did_change_watched_files(server, list(changes = list(list(uri = uris[[i]], type = type))))
    }
    writeLines("created <- 1", paths[[4L]])
    watch(4L, FileChangeType$Created)
    expect_identical(workspace$documents$get(uris[[4L]])$content, "created <- 1")
    writeLines("changed <- 2", paths[[4L]])
    watch(4L, FileChangeType$Changed)
    expect_identical(workspace$documents$get(uris[[4L]])$content, "changed <- 2")
    watch(3L, FileChangeType$Changed)
    expect_false(workspace$documents$has(uris[[3L]]))
    unlink(paths[[4L]])
    workspace$type_hierarchy_cache$set("old", TRUE)
    watch(4L, FileChangeType$Deleted)
    expect_false(workspace$documents$has(uris[[4L]]))
    expect_false(workspace$type_hierarchy_cache$has("old"))
})

test_that("a package viewport can answer before its parse and workspace inventory", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: viewportfixture", file.path(root, "DESCRIPTION"))
    caller <- file.path(root, "R", "caller.R")
    peer <- file.path(root, "R", "peer.R")
    writeLines(c("# glue::glue() appears only in this comment", "f <- function(x) {", "    x + 1L", "}"), caller)
    writeLines("peer <- function() 42L", peer)
    w <- policy_workspace(root)
    server <- PolicyServer$new(w)
    server$register_handlers()
    server$load_workspace(w)
    doc <- policy_open(server, caller)
    area <- range(position(2L, 0L), position(3L, 0L))
    request <- Request$new(1L, "textDocument/semanticTokens/range", list(textDocument = list(uri = doc$uri), range = area))
    server$handle_request(request)
    expect_null(doc$parse_data)
    expect_equal(server$replies[[1L]]$result$data,
        c(2L, 4L, 1L, 7L, 0L, 0L, 2L, 1L, 21L, 0L, 0L, 2L, 2L, 19L, 0L))
    policy_drain(server)
    expect_identical(server$replies[[1L]]$result$data, semantic_data_for_range(doc$parse_data$semantic_data, area)$encoded)
    expect_identical(w$index$package_documents, "catalog")
    expect_false(w$documents$has(path_to_uri(peer)))
})

test_that("automatic package inventory serves symbols and promotes an exact closed definition", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: catalogfixture", file.path(root, "DESCRIPTION"))
    files <- file.path(root, "R", c("caller.R", "peer.R", "other.R", "dynamic.R"))
    writeLines("peer()", files[[1L]])
    writeLines("peer <- function(x = 1L) x", files[[2L]])
    writeLines("other <- function() 2L", files[[3L]])
    writeLines("assign('dynamic', function() 3L)", files[[4L]])
    w <- policy_workspace(root)
    server <- PolicyServer$new(w)
    server$register_handlers()
    server$load_workspace(w)
    doc <- policy_open(server, files[[1L]])
    uris <- vapply(files, path_to_uri, "", USE.NAMES = FALSE)
    symbols <- list(id = 10L, method = "workspace/symbol", params = list(query = ""))
    server$handle_request(symbols)
    policy_drain(server)
    expect_identical(w$index$package_documents, "catalog")
    expect_setequal(w$documents$keys(), uris[c(1L, 4L)])
    expect_setequal(vapply(server$replies[[1L]]$result, `[[`, "", "name"), c("peer", "other", "dynamic"))

    definition <- list(id = 20L, method = "textDocument/definition",
        params = list(textDocument = list(uri = doc$uri), position = position(0L, 2L)))
    server$handle_request(definition)
    expect_length(server$replies, 1L)
    server$process_workspace_documents(time_budget_ms = Inf)
    # The read matched the certified summary. A symbol request can now
    # finish during the separate on-demand semantic parse of that file.
    expect_true(w$index$catalog_complete())
    expect_false(w$index$complete())
    symbols$id <- 11L
    server$handle_request(symbols)
    expect_identical(server$replies[[2L]]$id, 11L)
    policy_drain(server)
    result <- server$replies[[3L]]
    expect_identical(result$id, 20L)
    expect_identical(result$result$uri, uris[[2L]])
    expect_equal(result$result$range, w$index$summaries$get(uris[[2L]])$definitions$peer$range)
    expect_setequal(w$documents$keys(), uris[c(1L, 2L, 4L)])

    references <- definition
    references$id <- 30L
    references$method <- "textDocument/references"
    references$params$context <- list(includeDeclaration = TRUE)
    server$handle_request(references)
    policy_drain(server)
    server$process_index_requests()
    expect_false(w$documents$has(uris[[3L]]))
    expect_identical(w$index$package_documents, "catalog")
    expect_setequal(vapply(server$replies[[4L]]$result, `[[`, "", "uri"), uris[1:2])
})

test_that("inlay requests with no visible argument need only the current document", {
    f <- provider_fixture(c("f <- function(x, y) x + y", "value <- 1", "f(10, 20)"))
    doc <- f$document
    area <- range(position(1L, 0L), position(2L, 0L))
    request <- list(method = "textDocument/inlayHint", params = list(range = area))
    expect_false(package_request_uses_context(request, doc, list(), f$workspace))
    expect_length(inlay_hint_reply(1L, f$uri, f$workspace, doc, area)$result, 0L)
    request$params$range <- range(position(2L, 0L), position(3L, 0L))
    expect_true(package_request_uses_context(request, doc, list(), f$workspace))
    doc$apply_content_changes(2L, list(list(range = area, text = "a <- 22\n")))
    expect_true(is.na(package_request_uses_context(request, doc, list(), f$workspace)))
})

test_that("cancelled closed definition requests cannot reply to a newer document", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: catalogfixture", file.path(root, "DESCRIPTION"))
    target <- file.path(root, "R", "target.R")
    writeLines("target <- function() 1L", target)
    w <- policy_workspace(root)
    server <- PolicyServer$new(w)
    server$register_handlers()
    server$load_workspace(w)
    doc <- policy_open(server, file.path(root, "R", "caller.R"), "target()")
    policy_drain(server)
    request <- list(id = 1L, method = "textDocument/definition",
        params = list(textDocument = list(uri = doc$uri), position = position(0L, 2L)))
    server$handle_request(request)
    cancel_request(server, list(id = 1L))
    expect_identical(server$replies[[1L]]$error$code, ErrorCodes$RequestCancelled)
    request$id <- 2L
    server$handle_request(request)
    doc$set_content(2L, "target <- 4L")
    policy_drain(server)
    expect_length(server$replies, 2L)
    expect_identical(server$replies[[2L]]$error$code, ErrorCodes$RequestCancelled)
})

test_that("direct structural requests can load a closed package document", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: catalogfixture", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("one.R", "two.R"))
    for (path in paths) writeLines("hello <- function() 1", path)
    w <- policy_workspace(root)
    server <- PolicyServer$new(w)
    server$register_handlers()
    server$load_workspace(w)
    policy_drain(server)
    expect_identical(w$documents$size(), 0L)
    uri <- path_to_uri(paths[[1L]])
    server$handle_request(list(id = 1L, method = "textDocument/documentSymbol",
            params = list(textDocument = list(uri = uri))))
    policy_drain(server)
    expect_identical(vapply(server$replies[[1L]]$result, `[[`, "", "name"), "hello")
    expect_setequal(w$documents$keys(), uri)
    expect_identical(w$index$package_documents, "catalog")
})

test_that("closed peer promotion preserves alternate-spelling editor overlays", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: overlayfixture", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("caller.R", "peer.R"))
    writeLines("peer()", paths[[1L]])
    writeLines("peer <- function() 1L", paths[[2L]])
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    caller <- policy_open(s, paths[[1L]])
    policy_drain(s)
    disk <- path_to_uri(paths[[2L]])
    alias <- sub("peer.R$", "p%65er.R", disk)
    request <- list(id = 1L, method = "textDocument/definition",
        params = list(textDocument = list(uri = caller$uri), position = position(0L, 2L)))
    s$handle_request(request)
    policy_drain(s)
    expect_true(w$documents$has(disk))
    expect_identical(s$replies[[1L]]$result$uri, disk)
    text_document_did_open(s, list(textDocument = list(uri = alias, languageId = "r", version = 1L,
                text = "# unsaved\npeer <- function() 99L")))
    policy_drain(s)
    workspace_did_change_watched_files(s, list(changes = list(list(uri = disk, type = FileChangeType$Changed))))
    request$id <- 2L
    s$handle_request(request)
    policy_drain(s)
    expect_false(w$documents$has(disk))
    expect_identical(s$replies[[2L]]$result$uri, alias)
    expect_equal(s$replies[[2L]]$result$range$start$line, 1)
    expect_equal(w$index$summaries$get(disk)$definitions$peer$range$start$line, 1)
})

test_that("local class navigation can finish before package discovery and unrelated metadata", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: navigationfixture", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("owner.R", "other.R"))
    code <- c('Widget <- R6::R6Class("Gadget")', "make <- function() Widget$new()", "make()")
    writeLines(code, paths[[1L]])
    writeLines("other <- function() 1", paths[[2L]])
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    doc <- policy_open(s, paths[[1L]])
    ask <- function(id, method, line, col) {
        s$handle_request(Request$new(id, paste0("textDocument/", method), list(
            textDocument = list(uri = doc$uri), position = position(line, col))))
    }
    reply <- function(id) s$replies[[match(id, vapply(s$replies, `[[`, integer(1L), "id"))]]
    ask(1L, "prepareTypeHierarchy", 0L, 2L)
    ask(2L, "definition", 1L, 21L)
    expect_length(s$replies, 0L)
    s$parse_task_manager$finish()
    s$process_index_requests(time_budget_ms = Inf)
    expect_true(w$index$discovering)
    expect_length(s$replies, 2L)
    cls <- reply(1L)$result[[1L]]
    expect_identical(cls$name, "Gadget")
    expect_equal(cls$range, range(position(0L, 0L), position(0L, 6L)))
    target <- reply(2L)$result
    expect_identical(target$uri, doc$uri)
    expect_equal(target$range, range(position(0L, 0L), position(0L, nchar(code[[1L]]))))
    ask(3L, "prepareTypeHierarchy", 0L, 25L)
    expect_identical(reply(3L)$result[[1L]], cls)

    # A bare function call can also have S4 registrations. Wait for the
    # catalog to rule them out, but leave unrelated files closed.
    ask(4L, "definition", 2L, 1L)
    expect_length(s$replies, 3L)
    s$resolve_task_manager$has_work <- function() TRUE
    s$resolve_task_manager$tasks$set(path_to_uri(paths[[2L]]), TRUE)
    policy_drain(s)
    expect_equal(reply(4L)$result$range$start, position(1L, 0L))
    expect_identical(w$index$package_documents, "catalog")
    expect_false(w$documents$has(path_to_uri(paths[[2L]])))

    # A new request must wait for the changed document, even at the old
    # class name's position. An intervening version cancels the request.
    doc$set_content(2L, sub("Widget", "Second", code))
    s$text_sync(doc$uri, doc, parse = TRUE)
    ask(5L, "prepareTypeHierarchy", 0L, 2L)
    expect_length(s$replies, 4L)
    doc$set_content(3L, sub("Gadget", "Newest", code))
    s$text_sync(doc$uri, doc, parse = TRUE)
    ask(6L, "prepareTypeHierarchy", 0L, 2L)
    policy_drain(s)
    expect_identical(reply(5L)$error$code, ErrorCodes$RequestCancelled)
    expect_identical(reply(6L)$result[[1L]]$name, "Newest")
    expect_identical(w$index$package_documents, "catalog")
})

test_that("only a direct receiver bound to its R6 declaration qualifies during discovery", {
    lines <- c('Widget <- R6::R6Class("Widget")', "Widget$new()", "object$Widget$new()",
        "f <- function(Widget) Widget$new()", "Widget <- another", "Widget$new()")
    p <- parse_document("file:///receiver.R", lines)
    selected <- function(line, col) local_r6_generator(p, navigation_token(p, line, col))
    expect_true(selected(2L, 2L))
    expect_false(selected(2L, 9L))
    expect_false(selected(3L, 9L))
    expect_false(selected(4L, 25L))
    expect_false(selected(6L, 2L))

    registered <- provider_fixture(c(lines[[1L]],
            'methods::setGeneric("Widget", function(x) standardGeneric("Widget"))', lines[[2L]]))
    result <- definition_reply(1L, registered$uri, registered$workspace, registered$document,
        list(row = 2L, col = 2L))$result
    expect_equal(result$range$start, position(1L, 0L))
})

test_that("an S4 generic can promote a same-file function but cannot own an R6 receiver", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: promotionfixture", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("owner.R", "registration.R"))
    writeLines(c('Widget <- R6::R6Class("Widget")', "Widget$new()", "draw <- function(x) x", "draw(1)"), paths[[1L]])
    writeLines(c('methods::setGeneric("Widget", function(x) standardGeneric("Widget"))',
            'methods::setGeneric("draw", function(x) standardGeneric("draw"))'), paths[[2L]])
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    doc <- policy_open(s, paths[[1L]])
    policy_drain(s)
    for (line in c(3L, 1L)) {
        s$handle_request(Request$new(line, "textDocument/definition", list(
            textDocument = list(uri = doc$uri), position = position(line, 2L))))
        policy_drain(s)
    }
    expect_identical(s$replies[[1L]]$result$uri, path_to_uri(paths[[2L]]))
    expect_identical(s$replies[[2L]]$result$uri, doc$uri)
    expect_equal(s$replies[[2L]]$result$range$start, position(0L, 0L))
})

test_that("literal source R6 classes preserve class/member records and promote their exact owner", {
    policy_settings(diagnostics = FALSE, member_completion = TRUE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: memberfixture", file.path(root, "DESCRIPTION"))
    writeLines("exportPattern('^[A-Z]')", file.path(root, "NAMESPACE"))
    paths <- file.path(root, "R", c("caller.R", "Widget.R", "Spare.R"))
    uris <- vapply(paths, path_to_uri, "", USE.NAMES = FALSE)
    text <- c('Widget <- R6::R6Class("LocalWidget",', "    public = list(value = 1L, gain = function(x) self$value),",
        "    private = list(secret = 2L), active = list(limit = function() 3L))")
    writeLines("Widget$new()$gain", paths[[1L]])
    writeLines(text, paths[[2L]])
    writeLines(sub("Widget", "Spare", text, fixed = TRUE), paths[[3L]])
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    caller <- policy_open(s, paths[[1L]])
    policy_drain(s)
    expect_setequal(w$documents$keys(), uris[[1L]])
    summary <- w$index$summaries$get(uris[[2L]])
    parsed <- parse_document(uris[[2L]], text, include_xml = FALSE)
    expected <- class_search_definitions(as.list(parsed$definitions), parsed$class_data$declarations)
    expect_identical(class_search_definitions(summary$definitions, summary$class_declarations), expected)
    expect_identical(summary$class_declarations, parsed$class_data$declarations)
    expect_true(w$index$package_has_r6(caller$uri))
    expect_true(summary$catalog_declarations)
    expect_identical(expected$Widget$kind, SymbolKind$Class)
    expect_identical(expected$gain$containerName, "Widget")
    request <- function(method, col, id) {
        s$handle_request(list(id = id, method = method,
                params = list(textDocument = list(uri = caller$uri), position = position(0L, col))))
        policy_drain(s)
        tail(s$replies, 1L)[[1L]]$result
    }
    definition <- request("textDocument/definition", 15L, 1L)
    expect_identical(definition$uri, uris[[2L]])
    expect_equal(definition$range, expected$gain$range)
    expect_setequal(w$documents$keys(), uris[1:2])
    completion <- request("textDocument/completion", 15L, 2L)
    items <- completion$items
    labels <- vapply(items, `[[`, "", "label")
    item <- items[[match("gain", labels)]]
    expect_identical(item$kind, CompletionItemKind$Method)
    expect_match(item$detail, "gain(x)", fixed = TRUE)
    expect_identical(w$index$package_documents, "catalog")

    # A same-named consumer variable, another constructor shape and names
    # inside a literal cannot certify this class's owner.
    for (line in c("Widget$new(source)$gain", "other$gain", "'Widget$new()$gain'")) {
        alt <- Document$new(caller$uri, "r", 9L, line)
        alt$did_open()
        pd <- parse_document(alt$uri, line, include_xml = FALSE)
        pd$version <- 9L
        alt$update_parse_data(pd)
        expect_null(package_r6_member_candidate(w$index, alt, position(0L, nchar(line))))
    }
    # The generator's unfinished top-level accessor can use the current tree.
    gen <- Document$new(caller$uri, "r", 9L, "Widget$")
    gen$did_open()
    pd <- parse_document(gen$uri, gen$content, include_xml = FALSE)
    pd$version <- 9L
    gen$update_parse_data(pd)
    expect_identical(package_r6_member_candidate(w$index, gen, position(0L, 7L)), uris[[2L]])

    # The already-promoted owner is now edited through the normal open/close
    # notifications. Reopening its disk source must restore the method range.
    text_document_did_open(s, list(textDocument = list(uri = uris[[2L]], languageId = "r", version = 2L,
                text = paste(c("# unsaved", text), collapse = "\n"))))
    policy_drain(s)
    moved <- request("textDocument/definition", 15L, 3L)
    expect_equal(moved$range$start$line, definition$range$start$line + 1)
    text_document_did_close(s, list(textDocument = list(uri = uris[[2L]])))
    policy_drain(s)
    expect_identical(request("textDocument/definition", 15L, 4L), definition)
})

test_that("only literal R6 declaration shapes qualify for the source catalog", {
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: classfixture", file.path(root, "DESCRIPTION"))
    path <- file.path(root, "R", "class.R")
    cases <- list(
        plain = 'C <- R6::R6Class("C", public = list(x = 1, run = function(x) x))',
        imported = 'C <- R6Class("C", public = list(x = 1))',
        alias = c("make <- R6::R6Class", 'C <- make("C")'),
        opaque = 'C <- R6::R6Class("C", public = members)',
        dynamic = 'C <- R6::R6Class("C", public = list(x = build()))',
        parent = 'C <- R6::R6Class("C", inherit = Base)',
        control = c('C <- R6::R6Class("C")', 'C$set("public", "field", 1)'),
        s4 = 'C <- methods::setClass("C", slots = c(x = "integer"))',
        s7 = 'C <- S7::new_class("C")')
    flags <- vapply(cases, function(lines) {
        writeLines(lines, path)
        isTRUE(index_shallow_summary(path, lines, root)$catalog_declarations)
    }, logical(1L))
    expect_identical(names(flags)[flags], "plain")
    writeLines(cases$plain, path)
    cache <- file.path(root, "index.rds")
    policy_settings(index_persistent_cache = TRUE)
    index <- WorkspaceIndex$new(root, cache_path = cache)
    one <- index$update_path(path)
    index$save_cache()
    restore <- WorkspaceIndex$new(root, cache_path = cache)
    restore$load_cache()
    uri <- path_to_uri(path)
    expect_identical(restore$summaries$get(uri)$class_declarations, one$class_declarations)
    expect_true(restore$package_has_r6(uri))
    restore$remove(uri)
    expect_false(restore$package_has_r6(uri))
})

test_that("ordinary package references and call lenses promote only possible source owners", {
    policy_settings(diagnostics = FALSE, member_completion = TRUE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: refcatalog", file.path(root, "DESCRIPTION"))
    writeLines('exportPattern("^[a-z]")', file.path(root, "NAMESPACE"))
    lines <- list(owner = "pending_fun <- function(x) x", caller = "caller <- function() pending_fun(1)",
        extra = "extra <- function() pending_fun(2)", masked = "masked <- function(pending_fun) pending_fun(9)",
        escaped = "escaped <- function() `pending_\\x66un`(3)",
        alias = "alias <- function() { fn <- pending_fun; fn(4) }", spare = "spare <- function() 0",
        glue = 'via_glue <- function() glue::glue("{pending_fun(5)}")',
        mask = "via_mask <- function(df) with(df, pending_fun)")
    paths <- file.path(root, "R", paste0(names(lines), ".R"))
    uris <- stats::setNames(vapply(paths, path_to_uri, "", USE.NAMES = FALSE), names(lines))
    for (i in seq_along(lines)) writeLines(lines[[i]], paths[[i]])
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    caller <- policy_open(s, paths[[2L]])
    policy_drain(s)
    expect_setequal(w$documents$keys(), uris[["caller"]])
    # The source request must never wait for the unrelated package job.
    s$resolve_task_manager$has_work <- function() TRUE
    s$resolve_task_manager$has <- function(...) TRUE
    count <- length(s$replies)
    request <- list(id = 1L, method = "textDocument/references",
        params = list(textDocument = list(uri = caller$uri), position = position(0L, 24L), context = list(includeDeclaration = TRUE)))
    s$handle_request(request)
    policy_drain(s)
    refs <- tail(s$replies, 1L)[[1L]]
    expect_gt(length(s$replies), count)
    expect_null(refs$error)
    expect_setequal(vapply(refs$result, `[[`, "", "uri"), unname(uris[c("owner", "caller", "extra", "escaped", "alias", "glue")]))
    expect_length(refs$result, 6L)
    # All candidates are now current. Checking this fact must not deliver a
    # References response; dispatch still owns parameters and the reply ID.
    verified <- new.env(parent = emptyenv())
    before <- length(s$replies)
    expect_true(s$.__enclos_env__$private$package_request_ready(request, w, caller, verified))
    expect_true(verified$verified)
    expect_length(s$replies, before)
    uses <- request
    uses$id <- 11L
    uses$params$context$includeDeclaration <- FALSE
    s$handle_request(uses)
    result <- tail(s$replies, 1L)[[1L]]
    expect_identical(result$id, 11L)
    expect_length(result$result, 5L)
    expect_false(uris[["owner"]] %in% vapply(result$result, `[[`, "", "uri"))
    expect_true(w$documents$has(uris[["mask"]]))
    mask <- w$documents$get(uris[["mask"]])
    column <- regexpr("pending_fun", mask$content, fixed = TRUE)[[1L]] + 2L
    expect_null(package_reference_candidates(w, mask, list(position = position(0L, column))))
    glue <- w$documents$get(uris[["glue"]])
    embedded <- regexpr("pending_fun", glue$content, fixed = TRUE)[[1L]] + 2L
    expect_null(package_reference_candidates(w, glue, list(position = position(0L, embedded))))
    expect_identical(w$index$package_documents, "catalog")
    expect_false(w$documents$has(uris[["spare"]]))
    request$method <- "textDocument/rename"
    request$id <- 2L
    request$params$newName <- "new_name"
    s$handle_request(request)
    policy_drain(s)
    edits <- tail(s$replies, 1L)[[1L]]
    # The existing data-mask guard still has the complete ambiguous file
    # available, even when its spelling could be reached from another scope.
    expect_identical(edits$error$code, ErrorCodes$RequestFailed)
    expect_match(edits$error$message, "data-mask")
    expect_identical(w$index$package_documents, "catalog")
    lens_params <- list(range = list(start = position(0L, 0L), end = position(0L, 0L)),
        data = list(symbol = "pending_fun", uri = uris[["owner"]]))
    invoked <- new.env(parent = emptyenv())
    invoked$count <- 0L
    handler <- s$request_handlers[["codeLens/resolve"]]
    s$request_handlers[["codeLens/resolve"]] <- function(server, id, params) {
        invoked$count <- invoked$count + 1L
        handler(server, id, params)
    }
    s$handle_request(list(id = 3L, method = "codeLens/resolve", params = lens_params))
    policy_drain(s)
    lens <- tail(s$replies, 1L)[[1L]]
    expect_identical(lens$result$command$title, "3 calls")
    expect_identical(invoked$count, 1L)
    unlink(paths[[match("mask", names(lines))]])
    workspace_did_change_watched_files(s, list(changes = list(list(uri = uris[["mask"]], type = FileChangeType$Deleted))))
    policy_drain(s)
    request$id <- 4L
    s$handle_request(request)
    policy_drain(s)
    edits <- tail(s$replies, 1L)[[1L]]
    expect_null(edits$error)
    expect_setequal(names(edits$result$changes), unname(uris[c("owner", "caller", "extra", "escaped", "alias", "glue")]))
    expect_identical(w$index$package_documents, "catalog")
    expect_false(w$documents$has(uris[["spare"]]))
})

test_that("reference prefilters are bounded and leave special forms available for verification", {
    names_for <- function(x) index_reference_names(parse(text = x, keep.source = FALSE), x)
    expect_true("wanted" %in% names_for("f <- function() `wan\\x74ed`()")$names)
    expect_true("wanted" %in% names_for("f <- function(x = wanted()) x")$names)
    expect_true("wanted" %in% names_for("f <- function() { alias <- wanted; alias() }")$names)
    expect_null(names_for('f <- function() glue::glue("{wanted()}")'))
    expect_true(names_for("f <- function(x) with(x, wanted)")$lexical_only)
    expect_true(names_for('f <- function() get("wanted")')$lexical_only)
    expect_null(names_for(paste0("f <- function() {", paste0("v", seq_len(2200L), collapse = ";"), "}")))
    expect_null(index_reference_names(expression(x), rep("", 65537L)))
})

test_that("ordinary package Hover and Signature Help return while unrelated metadata is queued", {
    policy_settings(diagnostics = FALSE)
    for (signature in c(FALSE, TRUE)) {
        root <- withr::local_tempdir()
        dir.create(file.path(root, "R"))
        writeLines("Package: localfixture", file.path(root, "DESCRIPTION"))
        paths <- file.path(root, "R", c("caller.R", "peer.R"))
        lines <- if (signature) {
            c("helper <- function(a, b = 2L) a + b", "helper(1L, 3L)")
        } else {
            c("#' @param arg input", "helper <- function(arg) {", "  local <- 1L", "  arg + local", "}")
        }
        writeLines(lines, paths[[1L]])
        writeLines("peer <- function(x) x", paths[[2L]])
        w <- policy_workspace(root)
        server <- PolicyServer$new(w)
        server$register_handlers()
        server$load_workspace(w)
        doc <- policy_open(server, paths[[1L]])
        policy_drain(server)
        peer <- path_to_uri(paths[[2L]])
        server$member_task_manager <- policy_manager()
        for (manager in list(server$resolve_task_manager, server$member_task_manager)) {
            manager$has_work <- function() TRUE
            manager$tasks$set(peer, TRUE)
        }
        method <- if (signature) "textDocument/signatureHelp" else "textDocument/hover"
        positions <- if (signature) list(position(1L, 11L)) else list(position(1L, 20L),
            position(3L, 3L), position(3L, 9L))
        query <- function(id, point) {
            server$handle_request(list(id = id, method = method, params = list(
                textDocument = list(uri = doc$uri), position = point)))
            reply <- server$replies[[length(server$replies)]]
            expect_identical(reply$id, id)
            expect_null(reply$error)
            reply$result
        }
        initial <- lapply(seq_along(positions), function(i) query(i, positions[[i]]))
        expect_identical(w$index$package_documents, "catalog")
        expect_false(w$documents$has(peer))
        expect_true(server$resolve_task_manager$has(peer))
        expect_true(server$member_task_manager$has(peer))
        if (signature) {
            expect_match(initial[[1L]]$signatures[[1L]]$label, "helper(a, b = 2L)", fixed = TRUE)
            expect_equal(initial[[1L]]$activeParameter, 1L)
        } else {
            expect_match(paste(initial[[2L]]$contents, collapse = " "), "function(arg)", fixed = TRUE)
            expect_match(paste(initial[[3L]]$contents, collapse = " "), "local <- 1L", fixed = TRUE)
        }
        server$resolve_task_manager$tasks$remove(peer)
        server$member_task_manager$tasks$remove(peer)
        w$index$package_documents <- "full"
        server$load_index_document(w, peer)
        policy_drain(server)
        for (i in seq_along(positions)) expect_identical(query(i + 10L, positions[[i]]), initial[[i]])
    }
})

test_that("package local provider shortcuts preserve ambiguous and metadata-dependent cases", {
    workspace <- list(index = list(catalog_complete = function() TRUE, multiple_definition_files = function(...) FALSE,
        package_has_type_hints = function(...) FALSE, package_has_hint_inheritance = function(...) FALSE,
        package_has_r6 = function(...) FALSE))
    check <- function(content, method, row, col, ws = workspace) {
        doc <- provider_fixture(content)$document
        package_local_provider(paste0("textDocument/", method), doc, position(row, col), ws)
    }
    signature <- function(content, ws = workspace) check(c(content, "helper(1L, 2L)"), "signatureHelp",
        length(content), 11L, ws)
    helper <- "helper <- function(a, b) a + b"
    for (prefix in list(c(helper, "remove(helper)"), c(helper, "another <- assign('helper', 2L)"),
            c(helper, "helper <- function(a) a"), "helper <- function(a, b) UseMethod('helper')", "helper <- other")) {
        expect_false(signature(prefix))
    }
    other <- workspace
    other$index$multiple_definition_files <- function(...) TRUE
    expect_false(signature(helper, other))
    other$index$multiple_definition_files <- function(...) FALSE
    other$index$package_has_r6 <- function(...) TRUE
    expect_false(signature(helper, other))
    expect_false(check(c("f <- function(arg) {", "  with(data, arg)", "}"), "hover", 1L, 15L))
    expect_false(check(c("f <- function(arg) {", "  arg <- 2L", "  arg", "}"), "hover", 2L, 3L))
    expect_false(check(c("state <- 1L", "state"), "hover", 1L, 2L))
    expect_false(check(c("f <- function(arg) {", "  obj$arg", "}"), "hover", 1L, 7L))
})

test_that("package formal references use caller readiness without waiting for package metadata", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: formalfixture", file.path(root, "DESCRIPTION"))
    lines <- list(owner = "api <- function(long_arg) long_arg", caller = "caller <- function() api(long_arg = 2)",
        nested = "outer <- function() { inner <- function(no_peer) no_peer; inner(no_peer = 1) }",
        # An indirect tag requires the original buffer-based caller scan.
        other = "other <- function() obj$method(long_arg = 1)")
    paths <- file.path(root, "R", paste0(names(lines), ".R"))
    names(paths) <- names(lines)
    for (i in seq_along(lines)) writeLines(lines[[i]], paths[[i]])
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    owner <- policy_open(s, paths[["owner"]])
    nested <- policy_open(s, paths[["nested"]])
    policy_drain(s)
    s$resolve_task_manager$has_work <- function() TRUE
    s$resolve_task_manager$has <- function(...) TRUE
    ask <- function(id, document, name) {
        at <- regexpr(name, document$content, fixed = TRUE)[[1L]]
        s$handle_request(list(id = id, method = "textDocument/references", params = list(
            textDocument = list(uri = document$uri), position = position(0L, at), context = list(includeDeclaration = TRUE))))
    }
    ask(1L, nested, "no_peer")
    expect_length(s$replies, 1L)
    expect_length(s$replies[[1L]]$result, 3L)
    expect_false(w$documents$has(path_to_uri(paths[["caller"]])))
    ask(2L, owner, "long_arg")
    expect_length(s$replies, 1L)
    pending <- s$index_requests$get(request_id_key(2L))
    expect_identical(pending$formal_query$callee, "api")
    expect_null(pending$package_request)
    policy_drain(s)
    expect_length(s$replies, 2L)
    refs <- s$replies[[2L]]$result
    expect_length(refs, 3L)
    expect_setequal(vapply(refs, `[[`, "", "uri"), c(owner$uri, path_to_uri(paths[["caller"]])))
    expect_identical(w$index$package_documents, "catalog")
})

test_that("external scratch buffers see the active workspace catalog and resolve its owners", {
    policy_settings()
    root <- withr::local_tempdir()
    scratch <- withr::local_tempfile(fileext = ".R")
    dirs <- c(root, file.path(root, "nested"))
    paths <- file.path(dirs, "R", "api.R")
    labels <- c("first_api", "nested_api")
    for (i in seq_along(dirs)) {
        dir.create(file.path(dirs[[i]], "R"), recursive = TRUE)
        writeLines("Package: example", file.path(dirs[[i]], "DESCRIPTION"))
        writeLines(paste(labels[[i]], "<- function(value) value"), paths[[i]])
    }
    idx <- WorkspaceIndex$new(root)
    idx$package_documents <- "catalog"
    for (path in paths) idx$update_path(path)
    uri <- path_to_uri(scratch)
    expect_setequal(idx$package_completion_labels(uri)$functions, labels)
    expect_identical(package_named_sources(idx, list(uri = uri), "nested_api", TRUE), path_to_uri(paths[[2L]]))
    expect_identical(idx$package_completion_labels(path_to_uri(paths[[1L]]))$functions, "first_api")
    expect_length(package_named_sources(idx, list(uri = path_to_uri(paths[[1L]])), "nested_api", TRUE), 0L)
    expect_null(idx$package_completion_labels(path_to_uri(file.path(root, "scripts", "local.R"))))
})

test_that("admitting a package-wide parse yields between source files for editor requests", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: fixture", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", paste0("api", seq_len(12L), ".R"))
    for (i in seq_along(paths)) writeLines(paste0("api", i, " <- function(x) x"), paths[[i]])
    workspace <- policy_workspace(root)
    server <- PolicyServer$new(workspace)
    server$register_handlers()
    server$load_workspace(workspace)
    doc <- policy_open(server, paths[[1L]])
    policy_drain(server)
    index <- workspace$index
    server$handle_request(Request$new(1L, "textDocument/prepareTypeHierarchy", list(
        textDocument = list(uri = doc$uri), position = position(0L, 0L))))
    expect_identical(index$package_documents, "loading")
    expect_false(index$complete())
    expect_false(index$indexing_status()$done)
    expect_length(server$replies, 0L)
    cursor <- index$package_promotion
    expect_identical(cursor$next_file, 1L)
    server$process_workspace_documents(max_documents = 1L, time_budget_ms = Inf)
    expect_identical(cursor$next_file, 2L)
    server$handle_request(Request$new(2L, "textDocument/semanticTokens/full", list(textDocument = list(uri = doc$uri))))
    expect_identical(server$replies[[1L]]$id, 2L)
    expect_gt(length(server$replies[[1L]]$result$data), 0L)
    expect_identical(cursor$next_file, 2L)
    policy_drain(server)
    expect_null(index$package_promotion)
    expect_true(index$complete())
    expect_identical(server$replies[[2L]]$id, 1L)
})

test_that("catalog and full package Rename return the same complete edits and failures", {
    policy_settings(diagnostics = FALSE, index_persistent_cache = TRUE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: renamefixture", file.path(root, "DESCRIPTION"))
    writeLines('exportPattern("^[a-z]")', file.path(root, "NAMESPACE"))
    sources <- list(
        owner = c("api <- function(x) x", "masked_api <- function(x) x",
            "#' @param value An input.", "donor <- function(value) value", "dual_api <- function() 1"),
        ambiguous = "ambiguous <- function(data) with(data, dual_api)",
        escaped = "escaped <- function() `a\\x70i`(1)",
        glue = 'render <- function() glue::glue("{api(2)}")',
        inserted = "inserted <- function() 1",
        removed = "removed <- function() api(99)",
        masked = "masked <- function(data) with(data, masked_api)",
        conflict = "taken <- function() 3",
        capture = "capture <- function(local_name) api(local_name)",
        inherit = c("#' @inheritParams donor value", "wrapper <- function(value) donor(value = value)"),
        spare = "spare <- function() 7")
    paths <- stats::setNames(file.path(root, "R", paste0(names(sources), ".R")), names(sources))
    uris <- vapply(paths, path_to_uri, "")
    for (name in names(sources)) writeLines(sources[[name]], paths[[name]])

    replay <- function(mode, cache, warm) {
        lsp_settings$set("index_mode", mode)
        ws <- policy_workspace(root)
        ws$index <- WorkspaceIndex$new(root, cache_path = cache)
        server <- PolicyServer$new(ws)
        server$register_handlers()
        discover <- index_worker_discover
        cached_uris <- character()
        testthat::local_mocked_bindings(index_worker_discover = function(...) {
            page <- discover(...)
            restored <- Filter(Negate(is.null), page$summaries)
            cached_uris <<- c(cached_uris, vapply(restored, `[[`, "", "uri"))
            page
        }, .package = "languageserver")
        expect_identical(file.exists(cache), warm)
        server$load_workspace(ws)
        policy_drain(server)
        expect_identical(uris[["spare"]] %in% cached_uris, warm)
        if (!warm) ws$index$save_cache()
        expect_true(file.exists(cache))
        for (name in c("owner", "inserted", "removed")) {
            server$handle_raw(Notification$new("textDocument/didOpen", list(textDocument = list(
                uri = uris[[name]], languageId = "r", version = 1L, text = paste(sources[[name]], collapse = "\n"))))$to_json())
        }
        change <- function(name, version, text) {
            server$handle_raw(Notification$new("textDocument/didChange", list(textDocument = list(
                uri = uris[[name]], version = version), contentChanges = list(list(text = text))))$to_json())
        }
        change("inserted", 2L, paste0("inserted <- function() { '", intToUtf8(0x1f600), "'; api(3) }"))
        change("removed", 2L, "removed <- function() 0")
        policy_drain(server)
        expect_identical(ws$index$package_documents, if (mode == "auto") "catalog" else "full")
        expect_identical(ws$documents$has(uris[["spare"]]), mode == "full")

        ask <- function(row, col, new) {
            id <- length(server$replies) + 1L
            request <- Request$new(id, "textDocument/rename", list(textDocument = list(uri = uris[["owner"]]),
                    position = position(row, col), newName = new))
            server$handle_raw(request$to_json())
            policy_drain(server, reply_count = id)
            expect_length(server$replies, id)
            reply <- jsonlite::fromJSON(server$replies[[id]]$to_json(), simplifyVector = FALSE)
            expect_identical(reply$id, id)
            # JSON object keys are unordered. Preserve every edit in each URI's array.
            changes <- reply$result$changes
            if (length(changes)) reply$result$changes <- changes[order(names(changes))]
            reply
        }
        result <- list(simple = ask(0L, 1L, "fresh"), capture = ask(0L, 1L, "local_name"),
            occupied = ask(0L, 1L, "taken"), mask = ask(1L, 2L, "another"),
            dual = ask(4L, 1L, "taken"))
        expect_identical(ws$documents$has(uris[["spare"]]), mode == "full")
        # A new free use in an unsaved peer must block capture even if Rename
        # arrives in the same input batch, before a worker accepts the new text.
        change("inserted", 3L, "inserted <- function() future_name()")
        result$pending <- ask(0L, 1L, "future_name")
        result$invalid <- ask(0L, 1L, NULL)
        result$topic <- ask(3L, 1L, "new-topic")
        result$selector <- ask(3L, 20L, "amount")
        result
    }

    # Seed the cache from disk before opening overlays. A fresh server reads
    # that same snapshot on the warm run; each mode has its own cache.
    run_mode <- function(mode) {
        cache <- file.path(withr::local_tempdir(), "index.rds")
        list(cold = replay(mode, cache, FALSE), warm = replay(mode, cache, TRUE))
    }
    full <- run_mode("full")
    catalog <- run_mode("auto")
    expect_identical(full$cold, full$warm)
    expect_identical(catalog$cold, full$cold)
    expect_identical(catalog$warm, full$warm)

    changes <- full$cold$simple$result$changes
    expect_setequal(names(changes), unname(uris[c("owner", "inserted", "escaped", "glue", "capture")]))
    expect_identical(unname(lengths(changes)), rep(1L, 5L))
    expect_identical(changes[[uris[["escaped"]]]][[1L]]$newText, "fresh")
    expect_identical(changes[[uris[["inserted"]]]][[1L]]$range$start$character, 31L)
    expect_identical(changes[[uris[["glue"]]]][[1L]]$newText, "fresh")
    for (case in c("capture", "occupied", "pending", "mask", "selector")) {
        expect_null(full$cold[[case]]$result)
        expect_equal(full$cold[[case]]$error$code, ErrorCodes$RequestFailed)
    }
    expect_match(full$cold$mask$error$message, "data-mask")
    # Both ambiguous.R and conflict.R can reject dual_api -> taken.
    expect_match(full$cold$dual$error$message, "data-mask")
    topic <- full$cold$topic$result$changes
    expect_setequal(names(topic), unname(uris[c("owner", "inherit")]))
    expect_setequal(vapply(topic[[uris[["inherit"]]]], `[[`, "", "newText"), c("new-topic", "`new-topic`"))
    expect_match(full$cold$selector$error$message, "@inheritParams selector")
    expect_equal(full$cold$invalid$error$code, ErrorCodes$InvalidParams)
})

test_that("viewport parameter hints read ordinary callees and promote only their owners", {
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: inlaycatalog", file.path(root, "DESCRIPTION"))
    writeLines("exportPattern('^[a-z]')", file.path(root, "NAMESPACE"))
    paths <- file.path(root, "R", c("caller.R", "owner.R", "spare.R"))
    writeLines(c("caller <- function() {", '    base::grepl("needle", "haystack")',
            "    grepl(123L, 456L)", "}"), paths[[1L]])
    writeLines("grepl <- function(first_argument, second_argument) NULL", paths[[2L]])
    writeLines("spare <- function() 1L", paths[[3L]])
    run <- function(mode) {
        policy_settings(index_mode = mode, diagnostics = FALSE)
        w <- policy_workspace(root)
        server <- PolicyServer$new(w)
        server$register_handlers()
        server$load_workspace(w)
        caller <- policy_open(server, paths[[1L]])
        policy_drain(server)
        lapply(1:2, function(row) {
            request <- list(id = row, method = "textDocument/inlayHint", params = list(
                textDocument = list(uri = caller$uri), range = range(position(row, 0L), position(row + 1L, 0L))))
            before <- length(server$replies)
            server$handle_request(request)
            policy_drain(server, reply_count = before + 1L)
            reply <- utils::tail(server$replies, 1L)[[1L]]
            expect_identical(reply$id, row)
            expect_null(reply$error)
            if (mode == "auto") {
                expect_identical(w$index$package_documents, "catalog")
                expect_identical(w$documents$has(path_to_uri(paths[[2L]])), row == 2L)
                expect_false(w$documents$has(path_to_uri(paths[[3L]])))
            }
            reply$result
        })
    }
    full <- run("full")
    expect_identical(run("auto"), full)
    expect_identical(vapply(full[[1L]], `[[`, "", "label"), "pattern =")
    expect_identical(vapply(full[[2L]], `[[`, "", "label"), c("first_argument =", "second_argument ="))
})

test_that("S3 hints keep full context for a compacted factory and custom method", {
    policy_settings(index_mode = "auto", diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: inlaydispatch", file.path(root, "DESCRIPTION"))
    writeLines("exportPattern('^[a-z]')", file.path(root, "NAMESPACE"))
    paths <- file.path(root, "R", c("caller.R", "factory.R", "spare.R"))
    writeLines("duplicated(construct(), 42)", paths[[1L]])
    factory <- paste0('construct <- function(unused = "', strrep("z", 70000L), '") structure(1L, class = "demo")')
    writeLines(c(factory, "duplicated.demo <- function(x, custom_arg, ...) 11L"), paths[[2L]])
    writeLines("spare <- function() 1L", paths[[3L]])
    w <- policy_workspace(root)
    server <- PolicyServer$new(w)
    server$register_handlers()
    server$load_workspace(w)
    caller <- policy_open(server, paths[[1L]])
    policy_drain(server)
    request <- list(id = 42L, method = "textDocument/inlayHint", params = list(textDocument = list(uri = caller$uri),
            range = range(position(0L, 0L), position(1L, 0L))))
    before <- length(server$replies)
    server$handle_request(request)
    policy_drain(server, reply_count = before + 1L)
    reply <- utils::tail(server$replies, 1L)[[1L]]
    expect_identical(w$index$package_documents, "catalog")
    expect_true(w$documents$has(path_to_uri(paths[[2L]])))
    expect_identical(reply$id, 42L)
    expect_null(reply$error)
    expect_identical(vapply(reply$result, `[[`, "", "label"), "custom_arg =")
})

test_that("waiting inlay requests recheck the current argument threshold before delivery", {
    policy_settings(index_mode = "auto", diagnostics = FALSE, inlay_hints_minimum_arguments = 2L)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: inlaywait", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("caller.R", "owner.R", "spare.R"))
    writeLines("api(10)", paths[[1L]])
    writeLines("api <- function(expected) NULL", paths[[2L]])
    writeLines("spare <- function() NULL", paths[[3L]])
    w <- policy_workspace(root)
    server <- PolicyServer$new(w)
    server$register_handlers()
    server$load_workspace(w)
    caller <- policy_open(server, paths[[1L]])
    policy_drain(server)
    manager <- policy_manager()
    manager$has_work <- function() manager$tasks$size() > 0L
    manager$tasks$set(caller$uri, TRUE)
    server$member_task_manager <- manager
    server$handle_request(list(id = 7L, method = "textDocument/inlayHint", params = list(
        textDocument = list(uri = caller$uri), range = range(position(0L, 0L), position(1L, 0L)))))
    expect_length(server$replies, 0L)
    expect_false(w$documents$has(path_to_uri(paths[[2L]])))

    lsp_settings$set("inlay_hints_minimum_arguments", 1L)
    manager$tasks$remove(caller$uri)
    policy_drain(server, reply_count = 1L)
    reply <- server$replies[[1L]]
    expect_null(reply$error)
    expect_identical(vapply(reply$result, `[[`, "", "label"), "expected =")
    expect_identical(reply$result[[1L]]$position, position(0L, 4L))
    expect_true(w$documents$has(path_to_uri(paths[[2L]])))
    expect_false(w$documents$has(path_to_uri(paths[[3L]])))
})
