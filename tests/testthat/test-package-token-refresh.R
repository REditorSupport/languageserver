package_token_fixture <- function(supported = TRUE, lines = c('glue("bare {value}")', 'glue::glue("qualified {value}")')) {
    root <- withr::local_tempdir(.local_envir = parent.frame())
    writeLines("Package: startupfixtures", file.path(root, "DESCRIPTION"))
    dir.create(file.path(root, "R"))
    uri <- path_to_uri(file.path(root, "R", "caller.R"))
    workspace <- Workspace$new(root)
    doc <- Document$new(uri, version = 1L, content = lines)
    doc$did_open()
    workspace$documents$set(uri, doc)
    parsed <- parse_document(uri, lines, include_xml = FALSE)
    parsed$version <- 1L
    workspace$update_parse_data(uri, parsed)
    workspace$index$discovering <- TRUE
    server <- new.env(parent = emptyenv())
    server$ClientCapabilities <- list(workspace = list(semanticTokens = list(refreshSupport = supported)))
    server$get_workspace <- function(uri) workspace
    server$messages <- list()
    server$deliver <- function(message, callback = NULL) server$messages[[length(server$messages) + 1L]] <- message
    server$request <- function(method, params) Request$new("refresh", method, params)
    list(server = server, workspace = workspace, doc = doc, uri = uri,
        params = list(textDocument = list(uri = uri)), root = root)
}

test_that("early glue tokens refresh once when their own package scope settles", {
    f <- package_token_fixture()
    s <- f$server
    w <- f$workspace
    p <- f$params
    text_document_semantic_tokens_full(s, 1L, p)
    first <- s$messages[[1L]]$result
    expect_gt(length(first$data), 0L)
    text_document_semantic_tokens_range(s, 2L, c(p, list(range = range(position(0L, 0L), position(1L, 0L)))))
    expect_equal(s$semantic_refreshes$documents$size(), 1L)
    flush_package_token_refresh(s, 0)
    expect_length(s$messages, 2L)

    peer <- file.path(f$root, "R", "peer.R")
    writeLines("glue <- function(...) NULL", peer)
    w$index$update_path(peer)
    w$index$discovering <- FALSE
    expect_false(w$documents$has(path_to_uri(peer)))
    active <- path_to_uri(peer)
    s$resolve_task_manager <- list(has_work = function() TRUE, has = function(uri) uri %in% active)
    flush_package_token_refresh(s, 1)
    expect_length(s$messages, 2L)
    active <- "file:///unrelated/R/file.R"
    flush_package_token_refresh(s, 2)
    expect_length(s$messages, 3L)
    expect_identical(s$messages[[3L]]$method, "workspace/semanticTokens/refresh")
    flush_package_token_refresh(s, 3)
    expect_length(s$messages, 3L)

    text_document_semantic_tokens_delta(s, 3L, c(p, list(previousResultId = first$resultId)))
    delta <- tail(s$messages, 1L)[[1L]]$result
    text_document_semantic_tokens_full(s, 4L, p)
    final <- tail(s$messages, 1L)[[1L]]$result
    expect_false(identical(final$resultId, first$resultId))
    expect_identical(delta$resultId, final$resultId)
    restored <- delta$data
    if (is.null(restored)) {
        restored <- first$data
        for (edit in rev(delta$edits)) {
            restored <- c(head(restored, edit$start), edit$data,
                tail(restored, length(restored) - edit$start - edit$deleteCount))
        }
    }
    expect_identical(restored, final$data)
    expect_null(s$semantic_refreshes)
    native <- glue_highlight_fragments(w, f$doc, f$doc$parse_data)
    expect_identical(vapply(native, function(x) x$start$row, integer(1L)), 1L)
    writeLines("glue <- 42L", peer)
    w$index$update_path(peer)
    native <- glue_highlight_fragments(w, f$doc, f$doc$parse_data)
    expect_identical(vapply(native, function(x) x$start$row, integer(1L)), 0:1)
})

test_that("token refresh ignores unsupported clients, settled views and closed versions", {
    off <- package_token_fixture(FALSE)
    text_document_semantic_tokens_full(off$server, 1L, off$params)
    expect_null(off$server$semantic_refreshes)
    qualified <- package_token_fixture(lines = 'glue::glue("qualified {value}")')
    text_document_semantic_tokens_full(qualified$server, 1L, qualified$params)
    expect_null(qualified$server$semantic_refreshes)
    f <- package_token_fixture()
    text_document_semantic_tokens_full(f$server, 1L, f$params)
    f$workspace$index$discovering <- FALSE
    flush_package_token_refresh(f$server, 0)
    expect_null(f$server$semantic_refreshes)
    expect_length(f$server$messages, 1L)
    f$workspace$index$discovering <- TRUE
    text_document_semantic_tokens_full(f$server, 2L, f$params)
    f$doc$did_close()
    flush_package_token_refresh(f$server, 1)
    expect_null(f$server$semantic_refreshes)
    expect_length(f$server$messages, 2L)
})

test_that("a newer full token response supersedes a pending refresh", {
    f <- package_token_fixture()
    text_document_semantic_tokens_full(f$server, 1L, f$params)
    f$workspace$invalidate_s3_context()
    text_document_semantic_tokens_full(f$server, 2L, f$params)
    f$workspace$index$discovering <- FALSE
    flush_package_token_refresh(f$server, 1)
    expect_length(f$server$messages, 2L)
    expect_null(f$server$semantic_refreshes)
})
