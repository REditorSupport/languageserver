skip_on_cran()

finish_namespace_resolver <- function(server, uri) {
    task <- server$resolve_task_manager$tasks$pop(uri)$.__enclos_env__$private
    result <- callr::r(function(target, args) do.call(target, args),
        list(target = task$target, args = task$args), libpath = .libPaths())
    task$callback(result)
}

test_that("ordinary completion uses cached namespaces while its document is resolving attachments", {
    policy_settings(diagnostics = FALSE, member_completion = FALSE, s3_dispatch = FALSE,
        completion_label_details = TRUE, max_completions = 200L)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: startupfixture", file.path(root, "DESCRIPTION"))
    caller <- file.path(root, "R", "caller.R")
    peer <- file.path(root, "R", "peer.R")
    writeLines(c("library(tools)", "manual_local <- function(manual_arg) manual_arg", "manual_", "md5s",
            "unknown(manual_)", "manual_local(manual_)", "tools::md5s"), caller)
    writeLines("manual_closed <- function(peer_arg) peer_arg", peer)
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$ClientCapabilities <- list(textDocument = list(completion = list(completionItem = list(labelDetailsSupport = TRUE))))
    s$load_workspace(w)
    doc <- policy_open(s, caller)
    policy_drain(s)
    expect_true(s$resolve_task_manager$has(doc$uri))
    expect_false(w$namespaces$has("tools"))
    expect_false(w$documents$has(path_to_uri(peer)))
    w$imported_objects$set("md5sum", "tools")

    created <- character()
    constructor <- PackageNamespace
    testthat::local_mocked_bindings(PackageNamespace = list(new = function(pkgname) {
        created <<- c(created, pkgname)
        constructor$new(pkgname)
    }), .package = "languageserver")
    complete <- function(id, row, col = nchar(doc$line0(row))) {
        s$handle_request(Request$new(id, "textDocument/completion",
                list(textDocument = list(uri = doc$uri), position = position(row, col))))
        reply <- tail(s$replies, 1L)[[1L]]
        expect_identical(reply$id, id)
        expect_null(reply$error)
        reply$result
    }
    labels <- function(result) vapply(result$items, `[[`, "", "label")
    early <- complete(1L, 2L)
    expect_true(early$isIncomplete)
    expect_true(all(c("manual_local", "manual_closed") %in% labels(early)))
    closed <- early$items[[match("manual_closed", labels(early))]]
    expect_identical(closed$labelDetails$detail, "(peer_arg)")
    expect_false("md5sum" %in% labels(complete(2L, 3L)))
    expect_true(complete(3L, 4L, nchar(doc$line0(4L)) - 1L)$isIncomplete)
    expect_true("manual_arg" %in% labels(complete(4L, 5L, nchar(doc$line0(5L)) - 1L)))
    expect_length(created, 0L)

    # The worker's real callback publishes attached packages. A retrigger can
    # use the regular namespace even if only its attachment name was returned.
    finish_namespace_resolver(s, doc$uri)
    expect_true("tools" %in% w$loaded_packages_for_context(doc$uri))
    settled <- complete(5L, 3L)
    expect_false(settled$isIncomplete)
    expect_true("md5sum" %in% labels(settled))
    expect_identical(created, "tools")

    # Explicit qualification can still fetch its named package on demand.
    w$namespaces$remove("tools")
    s$resolve_task_manager$tasks$set(doc$uri, TRUE)
    qualified <- complete(6L, 6L)
    expect_true("md5sum" %in% labels(qualified))
    expect_identical(created, rep("tools", 2L))
})

test_that("a later script edit defers only its own pending namespace lookup", {
    policy_settings(diagnostics = FALSE, member_completion = FALSE, s3_dispatch = FALSE)
    root <- withr::local_tempdir()
    caller <- file.path(root, "caller.R")
    peer <- file.path(root, "peer.R")
    writeLines("md5s", caller)
    writeLines("library(grid)", peer)
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    doc <- policy_open(s, caller)
    policy_drain(s)
    while (s$resolve_task_manager$tasks$size()) s$resolve_task_manager$finish()
    expect_true(w$index$complete())
    expect_identical(w$index$package_documents, "full")
    other <- policy_open(s, peer)
    s$parse_task_manager$finish()
    change <- list(textDocument = list(uri = doc$uri, version = 2L),
        contentChanges = list(list(text = "library(tools)\nmd5s")))
    s$handle_notification(Notification$new("textDocument/didChange", change))
    s$parse_task_manager$finish()
    expect_identical(doc$parse_data$version, 2L)
    expect_s3_class(s$resolve_task_manager$tasks$get(doc$uri), "Task")
    expect_s3_class(s$resolve_task_manager$tasks$get(other$uri), "Task")

    complete <- function(id) {
        params <- list(textDocument = list(uri = doc$uri), position = position(1L, 4L))
        s$handle_request(Request$new(id, "textDocument/completion", params))
        reply <- tail(s$replies, 1L)[[1L]]
        expect_identical(reply$id, id)
        expect_null(reply$error)
        reply$result
    }
    early <- complete(1L)
    expect_true(early$isIncomplete)
    expect_false("md5sum" %in% vapply(early$items, `[[`, "", "label"))
    expect_false(w$namespaces$has("tools"))
    finish_namespace_resolver(s, doc$uri)
    expect_true(s$resolve_task_manager$has(other$uri))
    settled <- complete(2L)
    expect_false(settled$isIncomplete)
    expect_true("md5sum" %in% vapply(settled$items, `[[`, "", "label"))
})
