skip_on_cran()

workspace_loading_settings <- function(...) {
    values <- list(...)
    old <- stats::setNames(lapply(names(values), lsp_settings$get), names(values))
    withr::defer({
        for (name in names(old)) lsp_settings$set(name, old[[name]])
    }, envir = parent.frame())
    for (name in names(values)) lsp_settings$set(name, values[[name]])
}

workspace_loading_manager <- function() {
    manager <- new.env(parent = emptyenv())
    manager$tasks <- collections::dict()
    manager$cancelled <- character()
    manager$add_task <- function(id, task) manager$tasks$set(id, task)
    manager$cancel <- function(id) manager$cancelled <- c(manager$cancelled, id)
    manager
}

workspace_loading_result <- function(manager) {
    private <- tail(manager$tasks$values(), 1L)[[1L]]$.__enclos_env__$private
    list(private = private, result = do.call(private$target, private$args))
}

workspace_loading_drain <- function(index, manager) {
    for (i in seq_len(100L)) {
        if (!index$discovering) return(invisible(NULL))
        index$process_batch()
        if (index$worker_running) {
            completed <- workspace_loading_result(manager)
            completed$private$callback(completed$result)
        }
    }
    stop("discovery did not finish")
}

WorkspaceLoadingServer <- R6::R6Class("WorkspaceLoadingServer",
    inherit = LanguageServer,
    private = list(finalize = function() NULL),
    public = list(
        replies = NULL,
        initialize = function(workspace) {
            self$workspaces <- collections::dict()
            self$workspaces$set(DEFAULT_WORKSPACE, workspace)
            self$workspace_cache <- collections::dict()
            self$index_task_manager <- workspace_loading_manager()
            self$parse_task_manager <- workspace_loading_manager()
            self$pending_replies <- collections::dict()
            self$replies <- list()
        },
        deliver = function(response, ...) {
            self$replies[[length(self$replies) + 1L]] <- response
        }
    )
)

test_that("background package parsing avoids repeated workspace scans", {
    workspace_loading_settings(index_mode = "full", index_persistent_cache = FALSE, index_batch_size = 20L)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines(c("Package: loadingfixture", "Version: 0.0.1"), file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", paste0(seq_len(60L), ".R"))
    for (path in paths) writeLines("value <- function(x) x", path)
    workspace <- Workspace$new(root)
    server <- WorkspaceLoadingServer$new(workspace)
    server$resolve_task_manager <- list(add_task = function(...) NULL)
    scans <- 0L
    prune <- server$prune_index_documents
    unlockBinding("prune_index_documents", server)
    server$prune_index_documents <- function(workspace) {
        scans <<- scans + 1L
        prune(workspace)
    }
    server$load_workspace(workspace)
    workspace_loading_drain(workspace$index, server$index_task_manager)
    expect_identical(scans, 1L)
    for (i in seq_len(4L)) server$process_workspace_documents(time_budget_ms = Inf)
    expect_identical(workspace$documents$size(), 60L)
    for (task in server$parse_task_manager$tasks$values()) {
        private <- task$.__enclos_env__$private
        private$callback(do.call(private$target, private$args))
    }
    expect_identical(scans, 1L)
    expect_true(all(vapply(workspace$documents$values(), function(document) {
        !is.null(document$parse_data)
    }, logical(1L))))

    document <- workspace$documents$get(path_to_uri(paths[[1L]]))
    document$set_content(NULL, "source('2.R')")
    parse_callback(server, document$uri, NULL, parse_document(document$uri, document$content))
    expect_identical(scans, 2L)
    expect_setequal(workspace$index$source_closure(document$uri), vapply(paths[1:2], path_to_uri, ""))
})

test_that("initialized queues discovery and handles requests before scanning files", {
    workspace_loading_settings(index_mode = "full", index_persistent_cache = FALSE)
    root <- withr::local_tempdir()
    writeLines("value <- 1", file.path(root, "main.R"))
    workspace <- Workspace$new(root)
    server <- WorkspaceLoadingServer$new(workspace)
    testthat::local_mocked_bindings(
        index_worker_discover = function(...) stop("must run in the worker"),
        .package = "languageserver"
    )
    unlockBinding("load_cache", workspace$index)
    workspace$index$load_cache <- function(...) stop("must not read caches on the event loop")

    expect_no_error(on_initialized(server, list()))
    expect_true(workspace$index$discovering)
    expect_equal(workspace$index$files$size(), 0L)
    expect_equal(server$index_task_manager$tasks$size(), 0L)
    workspace_symbol(server, 1L, list(query = "value"))
    expect_length(server$replies, 0L)
    expect_identical(server$index_requests$size(), 1L)
    workspace$index$process_batch()
    expect_equal(server$index_task_manager$tasks$size(), 1L)
    expect_true(workspace$index$worker_running)
})

test_that("background discovery streams caches in bounded batches and honors settings", {
    # Test the file-count limit independently of the runner's wall-clock speed.
    workspace_loading_settings(index_persistent_cache = TRUE, index_batch_size = 2L,
        index_time_budget_ms = Inf, index_include = "**/*.R", index_max_files = 10000L)
    root <- withr::local_tempdir()
    paths <- file.path(root, paste0(seq_len(5L), ".R"))
    for (path in paths) writeLines("cached <- function(x) x", path)
    dir.create(file.path(root, "renv"))
    writeLines("ignored <- 1", file.path(root, "renv", "ignored.R"))
    cached <- lapply(paths, function(path) {
        index_shallow_summary(path, read_text_lines(path), root)
    })
    cache <- file.path(root, "cache.rds")
    saveRDS(list(version = index_cache_version, root = index_normalize_path(root), summaries = cached), cache)
    index <- WorkspaceIndex$new(root)
    unlockBinding("cache_file", index)
    index$cache_file <- function() cache
    manager <- workspace_loading_manager()
    index$attach_worker(manager)
    index$discover()
    index$process_batch()
    completed <- workspace_loading_result(manager)
    expect_length(completed$result$files, 2L)
    expect_false(completed$result$done)
    completed$private$callback(completed$result)
    expect_equal(index$files$size(), 0L)
    index$process_batch()
    expect_equal(index$files$size(), 2L)
    workspace_loading_drain(index, manager)
    expect_equal(index$files$size(), 5L)
    expect_equal(index$summaries$size(), 5L)
    expect_length(index$pending, 0L)
    expect_false(index$truncated)
    expect_true(all(vapply(index$summaries$values(), function(summary) {
        identical(names(summary$definitions), "cached")
    }, logical(1L))))

    index$.__enclos_env__$private$dirty_since <- -Inf
    repeat {
        index$process_batch()
        if (!index$worker_running) break
        completed <- workspace_loading_result(manager)
        expect_lte(length(completed$private$args$updates), 2L)
        completed$private$callback(completed$result)
        if (!index$cache_dirty) break
    }
    expect_equal(length(readRDS(cache)$summaries), 5L)
    reloaded <- WorkspaceIndex$new(root, cache_path = cache)
    reloaded$discover()
    expect_equal(reloaded$summaries$size(), 5L)
    expect_length(reloaded$pending, 0L)

    lsp_settings$set("index_max_files", 2L)
    index$discover()
    workspace_loading_drain(index, manager)
    expect_equal(index$files$size(), 2L)
    expect_equal(index$summaries$size(), 2L)
    expect_true(index$truncated)
})

test_that("discovery preserves newer buffers, file events and worker lifecycles", {
    workspace_loading_settings(index_persistent_cache = FALSE, index_batch_size = 20L)
    root <- withr::local_tempdir()
    paths <- file.path(root, c("buffer.R", "deleted.R", "changed.R"))
    for (path in paths) writeLines("disk <- 1", path)
    uris <- vapply(paths, path_to_uri, character(1L))
    index <- WorkspaceIndex$new(root)
    manager <- workspace_loading_manager()
    index$attach_worker(manager)
    index$discover()
    index$process_batch()
    completed <- workspace_loading_result(manager)
    index$update_content(uris[[1L]], "unsaved <- 2", cacheable = FALSE)
    unlink(paths[[2L]])
    index$remove(uris[[2L]])
    writeLines("changed <- 3", paths[[3L]])
    index$queue_path(paths[[3L]])
    completed$private$callback(completed$result)
    workspace_loading_drain(index, manager)
    expect_identical(names(index$summaries$get(uris[[1L]])$definitions), "unsaved")
    expect_false(index$files$has(uris[[2L]]))
    expect_false(uris[[1L]] %in% index$pending)
    expect_true(uris[[3L]] %in% index$pending)
    index$process_batch()
    completed <- workspace_loading_result(manager)
    completed$private$callback(completed$result)
    expect_identical(names(index$summaries$get(uris[[3L]])$definitions), "changed")

    index$discover()
    index$process_batch()
    completed <- workspace_loading_result(manager)
    index$detach_worker()
    completed$private$callback(completed$result)
    expect_false(index$discovering)
    expect_false(index$worker_running)
    expect_null(index$.__enclos_env__$private$discovery_result)
    expect_length(manager$cancelled, 1L)
})

test_that("discovery results yield to the event loop between cached files", {
    workspace_loading_settings(index_persistent_cache = FALSE, index_batch_size = 1L)
    root <- withr::local_tempdir()
    paths <- file.path(root, c("first.R", "second.R"))
    for (path in paths) writeLines("disk <- 1", path)
    index <- WorkspaceIndex$new(root)
    manager <- workspace_loading_manager()
    index$attach_worker(manager)
    index$discover()
    index$process_batch()
    private <- tail(manager$tasks$values(), 1L)[[1L]]$.__enclos_env__$private
    private$callback(list(files = lapply(paths, function(path) {
        summary <- index_shallow_summary(path, "disk <- 1", root)
        summary[c("uri", "path", "size", "mtime", "package_root")]
    }), summaries = list(NULL, NULL), done = TRUE, truncated = FALSE))
    index$process_batch()
    expect_equal(index$files$size(), 1L)
    expect_true(index$discovering)
    index$process_batch()
    expect_equal(index$files$size(), 2L)
    expect_true(index$discovering)
    index$process_batch()
    expect_false(index$discovering)
})

test_that("package files are read incrementally and removed workspaces discard queued reads", {
    workspace_loading_settings(index_mode = "full", index_persistent_cache = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines(c("Package: loadingfixture", "Version: 0.0.1"), file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("one.R", "two.R", "three.R"))
    for (path in paths) writeLines("value <- 1", path)
    workspace <- Workspace$new(root)
    server <- WorkspaceLoadingServer$new(workspace)
    server$load_workspace(workspace)
    workspace_loading_drain(workspace$index, server$index_task_manager)
    expect_equal(workspace$documents$size(), 0L)
    server$process_workspace_documents(max_documents = 1L)
    expect_equal(workspace$documents$size(), 1L)
    expect_equal(server$parse_task_manager$tasks$size(), 1L)
    server$workspaces$clear()
    expect_no_error(server$process_workspace_documents())
    expect_equal(workspace$documents$size(), 1L)
})

test_that("diagnostics and refactors respect pending discovery", {
    workspace_loading_settings(index_persistent_cache = FALSE)
    root <- withr::local_tempdir()
    path <- file.path(root, "main.R")
    writeLines("value <- 1", path)
    workspace <- Workspace$new(root)
    index <- workspace$index
    index$attach_worker(workspace_loading_manager())
    index$discover()
    unlockBinding("update_path", index)
    index$update_path <- function(...) stop("must not parse files on the event loop")
    expect_false(refactor_index_ready(workspace))
    expect_no_error(workspace$get_diagnostics_globals(path_to_uri(path)))
    expect_true(index$discovering)
})

test_that("cached source edges are revalidated after the discovery worker returns", {
    workspace_loading_settings(index_persistent_cache = TRUE)
    root <- withr::local_tempdir()
    main <- file.path(root, "main.R")
    helper <- file.path(root, "helper.R")
    writeLines("source('helper.R')", main)
    summary <- index_shallow_summary(main, "source('helper.R')", root)
    cache <- file.path(root, "cache.rds")
    saveRDS(list(version = index_cache_version, root = root, summaries = list(summary)), cache)
    index <- WorkspaceIndex$new(root)
    unlockBinding("cache_file", index)
    index$cache_file <- function() cache
    manager <- workspace_loading_manager()
    index$attach_worker(manager)
    index$discover()
    index$process_batch()
    completed <- workspace_loading_result(manager)
    writeLines("helper <- 1", helper)
    completed$private$callback(completed$result)
    workspace_loading_drain(index, manager)
    expect_false(index$summaries$has(summary$uri))
    expect_true(summary$uri %in% index$pending)
})

test_that("lost discovery worker state restarts and superseded scans cannot install results", {
    workspace_loading_settings(index_persistent_cache = FALSE, index_batch_size = 1L)
    root <- withr::local_tempdir()
    for (file in c("one.R", "two.R")) writeLines("value <- 1", file.path(root, file))
    index <- WorkspaceIndex$new(root)
    manager <- workspace_loading_manager()
    index$attach_worker(manager)
    index$discover()
    index$process_batch()
    # Keep a live worker cursor even though metadata transfers are larger than
    # the configured document acceptance batch.
    task <- tail(manager$tasks$values(), 1L)[[1L]]$.__enclos_env__$private
    task$args$batch_size <- 1L
    completed <- workspace_loading_result(manager)
    completed$private$callback(completed$result)
    index$process_batch()
    index$process_batch()
    private <- tail(manager$tasks$values(), 1L)[[1L]]$.__enclos_env__$private
    states <- get(".languageserver_workspace_discoveries", index_worker_state)
    states$remove(private$args$key)
    completed <- workspace_loading_result(manager)
    expect_true(completed$result$restart)
    completed$private$callback(completed$result)
    workspace_loading_drain(index, manager)
    expect_equal(index$files$size(), 2L)

    index$discover()
    index$process_batch()
    completed <- workspace_loading_result(manager)
    index$discover()
    completed$private$callback(completed$result)
    expect_null(index$.__enclos_env__$private$discovery_result)
    expect_false(index$worker_running)
    workspace_loading_drain(index, manager)
    expect_equal(index$files$size(), 2L)
})

test_that("legacy package loading yields and preserves editor buffers", {
    workspace_loading_settings(index_mode = "off", index_persistent_cache = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines(c("Package: legacyfixture", "Version: 0.0.1"), file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("one.R", "two.R"))
    for (path in paths) writeLines("disk <- 1", path)
    workspace <- Workspace$new(root)
    server <- WorkspaceLoadingServer$new(workspace)
    server$load_workspace(workspace)
    expect_equal(workspace$documents$size(), 0L)
    uri <- path_to_uri(paths[[1L]])
    doc <- Document$new(uri, version = 1L, content = "unsaved <- 2")
    doc$did_open()
    workspace$documents$set(uri, doc)
    server$process_workspace_documents(max_documents = 1L)
    expect_identical(workspace$documents$get(uri), doc)
    server$process_workspace_documents()
    expect_equal(workspace$documents$size(), 2L)
    expect_equal(server$parse_task_manager$tasks$size(), 1L)
})

test_that("reopen accepts unchanged snapshots without resaving or reindexing them", {
    workspace_loading_settings(index_mode = "full", index_persistent_cache = TRUE)
    local_mocked_bindings(index_now = function() as.numeric(Sys.time()) + 60)
    root <- withr::local_tempdir()
    path <- file.path(root, c("unchanged.R", "changed.R"))
    for (f in path) writeLines("first <- 1", f)
    cache <- file.path(root, "cache.rds")
    original <- WorkspaceIndex$new(root, cache_path = cache)
    for (f in path) original$update_path(f)
    original$checkpoint_cache()
    cold <- readRDS(cache)
    expect_identical(cold$version, index_cache_version)
    expect_false(original$cache_dirty)

    manager <- workspace_loading_manager()
    index <- WorkspaceIndex$new(root, cache_path = cache)
    index$attach_worker(manager)
    index$discover()
    workspace_loading_drain(index, manager)
    expect_identical(index$restored_count, 2L)
    expect_length(index$pending, 0L)
    expect_false(index$cache_dirty)
    old_tasks <- manager$tasks$size()
    index$process_batch()
    expect_identical(manager$tasks$size(), old_tasks)
    expect_false(index$worker_running)

    # Restoring an older cache must hash-check same-mtime, same-length edits.
    old <- cold
    old$version <- 29L
    old$settings <- NULL
    old$summaries <- lapply(old$summaries, function(s) {
        s$ctime <- NULL
        s
    })
    saveRDS(old, cache)
    stamp <- file.info(path[[2L]])$mtime
    writeLines("other <- 2", path[[2L]])
    Sys.setFileTime(path[[2L]], stamp)
    migrated <- WorkspaceIndex$new(root, cache_path = cache)
    migrated$discover()
    expect_identical(migrated$restored_count, 1L)
    expect_identical(unname(migrated$pending), path_to_uri(path[[2L]]))
    expect_true(migrated$cache_dirty)
    migrated$update_path(path[[2L]])
    migrated$checkpoint_cache()
    saved <- readRDS(cache)
    expect_identical(saved$version, index_cache_version)
    expect_true(all(vapply(saved$summaries, function(s) is.numeric(s$ctime), logical(1L))))
    expect_true(migrated$has_definition("other"))

    # A partially streamed reopen cannot truncate the preceding disk catalog.
    pending <- WorkspaceIndex$new(root, cache_path = cache)
    pending$attach_worker(workspace_loading_manager())
    pending$discover()
    pending$update_content(path_to_uri(path[[1L]]), "unsaved <- 100", cacheable = FALSE)
    pending$checkpoint_cache()
    expect_identical(readRDS(cache), saved)
})

test_that("persistent summaries are scoped to the hint configuration", {
    workspace_loading_settings(index_mode = "full", index_persistent_cache = TRUE, roxygen_type_hints = TRUE)
    root <- withr::local_tempdir()
    file <- file.path(root, "hints.R")
    writeLines(c("#' @param x A value", "f <- function(x) x"), file)
    cache <- file.path(root, "cache.rds")
    original <- WorkspaceIndex$new(root, cache_path = cache)
    original$update_path(file)
    original$checkpoint_cache()
    lsp_settings$set("roxygen_type_hints", FALSE)
    current <- WorkspaceIndex$new(root, cache_path = cache)
    current$discover()
    expect_identical(current$restored_count, 0L)
    expect_identical(unname(current$pending), path_to_uri(file))
})

test_that("restoring a disk summary detects an in-place edit with the original size and mtime", {
    workspace_loading_settings(index_mode = "full", index_persistent_cache = TRUE)
    root <- withr::local_tempdir()
    path <- file.path(root, c("stable.R", "edited.R"))
    stamp <- as.POSIXct("2024-01-01", tz = "UTC")
    cache <- file.path(root, "index.rds")
    index <- WorkspaceIndex$new(root, cache_path = cache)
    for (file in path) {
        writeLines("first <- 1", file)
        Sys.setFileTime(file, stamp)
        index$update_path(file)
    }
    index$save_cache()
    before <- file.info(path)[c("size", "mtime")]
    writeLines("other <- 2", path[[2L]])
    Sys.setFileTime(path[[2L]], stamp)
    expect_identical(file.info(path)[c("size", "mtime")], before)

    reopen <- function() {
        restored <- WorkspaceIndex$new(root, cache_path = cache)
        restored$discover()
        expect_identical(restored$restored_count, 1L)
        expect_identical(unname(restored$pending), path_to_uri(path[[2L]]))
        expect_null(restored$summaries$get(path_to_uri(path[[2L]]), NULL))
    }
    reopen()

    # Schema 30/31 entries could carry a creation time, delayed-parse stat, or
    # same-tick ctime. Only the content can certify them before upgrading.
    local({
        local_mocked_bindings(index_now = function() as.numeric(Sys.time()) + 60)
        for (legacy_version in c(30L, 31L)) {
            old <- readRDS(cache)
            old$version <- legacy_version
            old$summaries <- lapply(old$summaries, function(s) {
                s$ctime <- as.numeric(index_file_info(s$path)$ctime[[1L]])
                s
            })
            expect_true(all(vapply(old$summaries, function(s) is.finite(s$ctime), logical(1L))))
            saveRDS(old, cache)
            reopen()
        }
    })
})

test_that("files without a change time are verified by content at worker handoff", {
    workspace_loading_settings(index_mode = "full", index_persistent_cache = TRUE)
    stat <- index_file_info
    local_mocked_bindings(index_file_info = function(paths) {
        info <- stat(paths)
        info$ctime[] <- NA_real_
        info
    })
    root <- withr::local_tempdir()
    path <- file.path(root, "target.R")
    stamp <- as.POSIXct("2024-01-01", tz = "UTC")
    writeLines("first <- 1", path)
    Sys.setFileTime(path, stamp)
    cache <- file.path(root, "index.rds")
    original <- WorkspaceIndex$new(root, cache_path = cache)
    original$update_path(path)
    original$save_cache()
    manager <- workspace_loading_manager()
    reopened <- WorkspaceIndex$new(root, cache_path = cache)
    reopened$attach_worker(manager)
    reopened$discover()
    reopened$process_batch()
    completed <- workspace_loading_result(manager)
    expect_identical(names(completed$result$summaries[[1L]]$definitions), "first")
    writeLines("other <- 2", path)
    Sys.setFileTime(path, stamp)
    completed$private$callback(completed$result)
    workspace_loading_drain(reopened, manager)
    expect_identical(reopened$restored_count, 0L)
    expect_identical(unname(reopened$pending), path_to_uri(path))
    reopened$process_batch()
    fresh <- workspace_loading_result(manager)
    fresh$private$callback(fresh$result)
    expect_true(reopened$has_definition("other"))
    expect_false(reopened$has_definition("first"))
})

test_that("restoring a disk summary detects same-tick coarse ctime edits and promotes once aged", {
    workspace_loading_settings(index_mode = "full", index_persistent_cache = TRUE)
    frozen <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
    clock <- as.numeric(frozen)
    raw_stat <- index_raw_file_info
    local_mocked_bindings(
        index_now = function() clock,
        index_raw_file_info = function(paths) {
            info <- raw_stat(paths)
            info$ctime[] <- frozen
            info
        }
    )
    root <- withr::local_tempdir()
    path <- file.path(root, "target.R")
    stamp <- as.POSIXct("2024-01-01", tz = "UTC")
    cache <- file.path(root, "index.rds")
    writeLines("first <- 1", path)
    Sys.setFileTime(path, stamp)
    original <- WorkspaceIndex$new(root, cache_path = cache)
    original$update_path(path)
    original$save_cache()
    expect_true(is.na(original$summaries$get(path_to_uri(path))$ctime))

    # Same-tick edit with identical size and mtime is rejected even after clock ages.
    writeLines("other <- 2", path)
    Sys.setFileTime(path, stamp)
    clock <- as.numeric(frozen) + 60
    restored <- WorkspaceIndex$new(root, cache_path = cache)
    restored$discover()
    expect_identical(restored$restored_count, 0L)
    expect_identical(unname(restored$pending), path_to_uri(path))
    expect_null(restored$summaries$get(path_to_uri(path), NULL))

    # Save a fresh racy summary, advance the clock, and verify one-time promotion
    # persists finite ctime so subsequent clean reopens skip re-hashing.
    clock <- as.numeric(frozen)
    fresh <- WorkspaceIndex$new(root, cache_path = cache)
    fresh$update_path(path)
    fresh$save_cache()
    expect_true(is.na(readRDS(cache)$summaries[[1L]]$ctime))

    clock <- as.numeric(frozen) + 60
    promoted <- WorkspaceIndex$new(root, cache_path = cache)
    promoted$discover()
    expect_identical(promoted$restored_count, 1L)
    expect_true(promoted$cache_dirty)
    expect_true(is.finite(promoted$summaries$get(path_to_uri(path))$ctime))
    promoted$checkpoint_cache()
    expect_true(is.finite(readRDS(cache)$summaries[[1L]]$ctime))

    local_mocked_bindings(read_text_lines = function(...) stop("unexpected content read on aged cache"))
    warm <- WorkspaceIndex$new(root, cache_path = cache)
    warm$discover()
    expect_identical(warm$restored_count, 1L)
    expect_false(warm$cache_dirty)
})

test_that("index_worker_batch captures racy observation time before slow parsing", {
    workspace_loading_settings(index_mode = "full", index_persistent_cache = TRUE)
    frozen <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
    clock <- as.numeric(frozen)
    raw_stat <- index_raw_file_info
    shallow <- index_shallow_summary
    root <- withr::local_tempdir()
    path <- file.path(root, "target.R")
    stamp <- as.POSIXct("2024-01-01", tz = "UTC")
    writeLines("first <- 1", path)
    Sys.setFileTime(path, stamp)
    local_mocked_bindings(
        index_now = function() clock,
        index_raw_file_info = function(paths) {
            info <- raw_stat(paths)
            info$ctime[] <- frozen
            info
        },
        index_shallow_summary = function(...) {
            # Simulate a same-tick edit while parsing takes longer than 2 seconds.
            writeLines("other <- 2", path)
            Sys.setFileTime(path, stamp)
            clock <<- as.numeric(frozen) + 60
            shallow(...)
        }
    )
    key <- paste0("racy-worker-test-", basename(root))
    withr::defer(index_worker_release(key))
    res <- index_worker_batch(
        key = key,
        root = index_normalize_path(root),
        updates = list(),
        requests = list(list(uri = path_to_uri(path), path = index_normalize_path(path))),
        bootstrap = TRUE,
        max_file_bytes = 1024L * 1024L,
        time_budget_ms = Inf
    )
    expect_true(isTRUE(res$retry[[1L]]))
    expect_null(res$summaries[[1L]])
})

test_that("closed parse hits reuse their own validated summary and release the parse gate", {
    workspace_loading_settings(index_mode = "full", index_persistent_cache = TRUE)
    local_mocked_bindings(index_now = function() as.numeric(Sys.time()) + 60)
    root <- withr::local_tempdir()
    file <- file.path(root, "entry.R")
    lines <- "source('helper.R')"
    writeLines(lines, file)
    uri <- path_to_uri(file)
    cache <- file.path(root, "cache.rds")
    index <- WorkspaceIndex$new(root, cache_path = cache)
    parsed <- parse_document(uri, lines, include_xml = FALSE)
    parsed$full_cache_key <- "same-full-parse"
    index$update_content(uri, lines, parse_data = parsed)
    index$save_cache()

    reopened <- WorkspaceIndex$new(root, cache_path = cache)
    reopened$discover()
    reopened$await_parse(uri, cacheable = TRUE)
    expect_false(reopened$complete())
    parsed$closed_cache_hit <- TRUE
    updated <- reopened$update_content(uri, lines, parse_data = parsed)
    expect_true(reopened$complete())
    expect_false(reopened$cache_dirty)
    expect_identical(updated$full_cache_key, parsed$full_cache_key)

    # Creating a formerly missing target invalidates the graph even though
    # the caller's full syntax, disk identity and content are still current.
    writeLines("helper <- 1", file.path(root, "helper.R"))
    renewed <- reopened$update_content(uri, lines, parse_data = parsed)
    expect_true(reopened$cache_dirty)
    expect_identical(renewed$sources, list(path_to_uri(file.path(root, "helper.R"))))
    reopened$save_cache()
    parsed$full_cache_key <- "other-full-parse"
    reopened$update_content(uri, lines, parse_data = parsed)
    expect_true(reopened$cache_dirty)
    expect_identical(reopened$summaries$get(uri)$full_cache_key, "other-full-parse")
})

test_that("cache publication preserves the previous complete file on failure", {
    dir <- withr::local_tempdir()
    cache <- file.path(dir, "workspace.rds")
    temp <- file.path(dir, "next.rds")
    saveRDS("before", cache)
    expect_false(index_publish_cache(temp, cache))
    expect_identical(readRDS(cache), "before")
    saveRDS("after", temp)
    expect_true(index_publish_cache(temp, cache))
    expect_false(file.exists(temp))
    expect_identical(readRDS(cache), "after")
})

test_that("warm package discovery reuses a transfer across bounded editor turns", {
    workspace_loading_settings(index_persistent_cache = TRUE, index_mode = "auto",
        index_batch_size = 20L, index_time_budget_ms = Inf)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: cachedfixture", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", sprintf("file-%03d.R", 1:45))
    saved <- lapply(paths, function(path) {
        writeLines("old <- function() 1L", path)
        index_shallow_summary(path, read_text_lines(path), root)
    })
    cache <- file.path(root, "cache.rds")
    saveRDS(list(version = index_cache_version, root = index_normalize_path(root), summaries = saved), cache)
    workspace <- policy_workspace(root)
    index <- workspace$index <- WorkspaceIndex$new(root, cache_path = cache)
    server <- WorkspaceLoadingServer$new(workspace)
    manager <- server$index_task_manager
    server$load_workspace(workspace)
    index$process_batch()
    transfer <- workspace_loading_result(manager)
    withr::defer(index_worker_release(transfer$private$args$key))
    expect_true(transfer$result$done)
    expect_equal(server$input_wait_timeout(), 0.01)
    transfer$private$callback(transfer$result)
    index$process_batch()
    expect_equal(index$restored_count, 20L)
    expect_equal(server$input_wait_timeout(), 0)
    # An editor change between slices must still supersede the disk offer.
    last <- path_to_uri(paths[[45L]])
    index$update_content(last, "live <- function() 2L", cacheable = FALSE)
    workspace_loading_drain(index, manager)
    expect_equal(index$restored_count, 44L)
    expect_true(index$has_definition("live"))
    expect_false("old" %in% names(index$summaries$get(last)$definitions))
    expect_equal(server$input_wait_timeout(), 0.01)
})

test_that("only a workspace requiring disk discovery starts an index session at initialization", {
    workspace_loading_settings(index_mode = "auto")
    root <- withr::local_tempdir()
    scripts <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: startfixture", file.path(root, "DESCRIPTION"))
    server <- WorkspaceLoadingServer$new(policy_workspace(NULL))
    manager <- server$index_task_manager <- TaskManager$new("index", use_session = TRUE,
        min_idle_sessions = 0L, max_running_tasks = 1L)
    withr::defer(manager$stop())
    server$add_workspace(path_to_uri(scripts))
    lsp_settings$set("index_mode", "full")
    server$add_workspace("vscode-vfs://example/virtual")
    expect_length(manager$.__enclos_env__$private$sessions, 0L)
    lsp_settings$set("index_mode", "auto")
    server$add_workspace(path_to_uri(root))
    expect_length(manager$.__enclos_env__$private$sessions, 1L)
    expect_false(manager$has_work())
    expect_false(server$get_workspace(path_to_uri(root))$index$discovering)
})

test_that("initialized dispatches cached package discovery before the next editor message", {
    workspace_loading_settings(index_mode = "auto", index_persistent_cache = TRUE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: firstrequest", file.path(root, "DESCRIPTION"))
    source <- file.path(root, "R", "model.R")
    writeLines("model <- function() 1L", source)
    w <- policy_workspace(root)
    s <- WorkspaceLoadingServer$new(w)
    dispatched <- NULL
    manager <- s$index_task_manager
    manager$run_tasks <- function() {
        if (manager$tasks$size()) dispatched <<- manager$tasks$values()[[1L]]$.__enclos_env__$private
    }
    on_initialized(s, list())
    expect_true(w$index$worker_running)
    expect_equal(w$index$files$size(), 0L)
    expect_false(is.null(dispatched))
    # A didOpen between dispatch and the disk result owns the URI.
    uri <- path_to_uri(source)
    w$index$update_content(uri, "unsaved <- function() 2L", cacheable = FALSE)
    dispatched$callback(do.call(dispatched$target, dispatched$args))
    workspace_loading_drain(w$index, manager)
    expect_true(w$index$has_definition("unsaved"))
    expect_false(w$index$has_definition("model"))
    expect_false(uri %in% w$index$pending)
})
