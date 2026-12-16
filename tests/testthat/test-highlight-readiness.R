skip_on_cran()

test_that("one highlight request waits for its own open or shifted document", {
    policy_settings(index_mode = "full", diagnostics = FALSE)
    root <- withr::local_tempdir()
    path <- file.path(root, "click.R")
    original <- c("calculate <- function(timeout) {", "    timeout + timeout", "}")
    writeLines(original, path)
    ws <- policy_workspace(root)
    server <- PolicyServer$new(ws)
    server$register_handlers()
    doc <- policy_open(server, path)
    query <- function(id, row, col) {
        params <- list(textDocument = list(uri = doc$uri), position = position(row, col))
        server$handle_request(Request$new(id, "textDocument/documentHighlight", params))
    }
    ids <- function() vapply(server$replies, `[[`, integer(1L), "id")
    ranges <- function(id) lapply(server$replies[[match(id, ids())]]$result, `[[`, "range")
    expected <- list(range(position(0L, 22L), position(0L, 29L)),
        range(position(1L, 4L), position(1L, 11L)), range(position(1L, 14L), position(1L, 21L)))
    query(1L, 1L, 6L)
    expect_length(ids(), 0L)
    server$parse_task_manager$finish()
    server$process_pending_replies(time_budget_ms = Inf)
    expect_identical(ranges(1L), expected)

    change <- function(version, lines) {
        server$handle_notification(Notification$new("textDocument/didChange", list(
            textDocument = list(uri = doc$uri, version = version),
            contentChanges = list(list(text = paste(lines, collapse = "\n"))))))
    }
    change(2L, c("# first", original))
    query(2L, 2L, 6L)
    change(3L, c("# first", "# second", original))
    expect_identical(server$replies[[match(2L, ids())]]$error$code, ErrorCodes$RequestCancelled)
    query(3L, 3L, 6L)
    query(4L, 2L, 24L)
    query(5L, 3L, 15L)
    cancel_request(server, list(id = 4L))
    expect_identical(server$replies[[match(4L, ids())]]$error$code, ErrorCodes$RequestCancelled)
    expect_identical(ids(), c(1L, 2L, 4L))
    server$parse_task_manager$finish()
    server$process_pending_replies(time_budget_ms = Inf)
    shifted <- lapply(expected, function(r) {
        r$start$line <- r$start$line + 2L
        r$end$line <- r$end$line + 2L
        r
    })
    expect_identical(ranges(3L), shifted)
    expect_identical(ranges(5L), shifted)
    expect_identical(sort(ids()), 1:5)
})

highlight_package_fixture <- function(source, peer_source, r6 = FALSE) {
    root <- withr::local_tempdir(.local_envir = parent.frame())
    dir.create(file.path(root, "R"))
    writeLines(c("Package: clicks", if (r6) "Imports: R6"), file.path(root, "DESCRIPTION"))
    if (r6) writeLines("importFrom(R6,R6Class)", file.path(root, "NAMESPACE"))
    path <- file.path(root, "R", "active.R")
    peer <- file.path(root, "R", "peer.R")
    writeLines(source, path)
    writeLines(peer_source, peer)
    ws <- policy_workspace(root)
    server <- PolicyServer$new(ws)
    server$register_handlers()
    server$load_workspace(ws)
    click <- function(id, row, col) {
        server$handle_request(Request$new(id, "textDocument/documentHighlight",
                list(textDocument = list(uri = path_to_uri(path)), position = position(row, col))))
    }
    list(server = server, workspace = ws, path = path, peer = peer, click = click)
}

test_that("ordinary calls and formals highlight while package peers prepare", {
    policy_settings(diagnostics = FALSE)
    f <- highlight_package_fixture(c("helper <- function(arg) arg", "helper(arg = 2L)"),
        "other <- function(value) value")
    server <- f$server
    policy_open(server, f$path)
    server$parse_task_manager$finish()
    f$click(1L, 0L, 20L)
    f$click(2L, 1L, 2L)
    expect_length(server$replies, 2L)
    expect_identical(lapply(server$replies[[1L]]$result, `[[`, "range"), list(
        range(position(0L, 19L), position(0L, 22L)), range(position(0L, 24L), position(0L, 27L)),
        range(position(1L, 7L), position(1L, 10L))))
    expect_length(server$replies[[2L]]$result, 2L)
    expect_true(f$workspace$index$discovering)
})

test_that("the first method formal highlight includes local calls through a closed subclass", {
    policy_settings(diagnostics = FALSE)
    source <- c('Base <- R6::R6Class("Base", public = list(',
        "    run = function(payload) payload", "))", "worker <- Child$new()",
        "other <- function(payload) payload", "other(payload = 2L)")
    f <- highlight_package_fixture(source,
        'Child <- R6::R6Class("Child", inherit = Base)', r6 = TRUE)
    server <- f$server
    doc <- policy_open(server, f$path)
    server$parse_task_manager$finish()
    f$click(1L, 1L, 20L)
    lexical <- list(range(position(1L, 19L), position(1L, 26L)), range(position(1L, 28L), position(1L, 35L)))
    expect_identical(lapply(server$replies[[1L]]$result, `[[`, "range"), lexical)
    # A newly added partial tag invalidates the earlier document-local answer.
    server$handle_notification(Notification$new("textDocument/didChange", list(
        textDocument = list(uri = doc$uri, version = 2L),
        contentChanges = list(list(text = paste(c(source, "worker$run(pay = 1L)"), collapse = "\n"))))))
    f$click(2L, 1L, 20L)  # declaration, before the edit's parse
    expect_length(server$replies, 1L)
    server$parse_task_manager$finish()
    server$process_pending_replies(time_budget_ms = Inf)
    expect_true(f$workspace$index$discovering)
    expect_false(f$workspace$documents$has(path_to_uri(f$peer)))
    f$click(3L, 1L, 30L)  # read, with the editor parse current and the peer still pending
    expect_length(server$replies, 1L)
    policy_drain(server, reply_count = 3L)

    expected <- c(lexical, list(range(position(6L, 11L), position(6L, 14L))))
    expect_identical(sort(vapply(server$replies, `[[`, integer(1L), "id")), 1:3)
    for (reply in server$replies[2:3]) expect_identical(lapply(reply$result, `[[`, "range"), expected)
    f$click(4L, 1L, 20L)
    expect_identical(lapply(server$replies[[4L]]$result, `[[`, "range"), expected)
})

test_that("a formal highlight waits for a competing owner of an earlier direct call", {
    policy_settings(diagnostics = FALSE)
    f <- highlight_package_fixture(
        c("direct(payload = 1L)", "direct <- function(payload) payload", "direct(payload = 2L)"),
        "direct <- function(other) other")
    server <- f$server
    server$load_index_document(f$workspace, path_to_uri(f$peer))
    doc <- policy_open(server, f$path)
    # The editor parse overtakes the peer. Only the later call already has a lexical callee.
    task <- server$parse_task_manager$tasks$pop(doc$uri)$.__enclos_env__$private
    task$callback(do.call(task$target, task$args))
    expect_true(server$parse_task_manager$has(path_to_uri(f$peer)))
    f$click(1L, 1L, 21L)
    expect_length(server$replies, 0L)
    policy_drain(server, reply_count = 1L)
    expect_length(server$replies, 1L)
    expect_identical(lapply(server$replies[[1L]]$result, `[[`, "range"), list(
        range(position(1L, 19L), position(1L, 26L)), range(position(1L, 28L), position(1L, 35L)),
        range(position(2L, 7L), position(2L, 14L))))
})

test_that("only relevant glue highlights wait for a peer's data mask", {
    policy_settings(diagnostics = FALSE)
    f <- highlight_package_fixture(c("value <- 1L", 'glue::glue_data(peer_data, "{value}")',
            "unrelated <- 3L"), "peer_data <- list(other = 1L)")
    server <- f$server
    policy_open(server, f$path)
    server$parse_task_manager$finish()
    f$click(1L, 2L, 2L)
    expect_length(server$replies, 1L)
    expect_true(f$workspace$index$discovering)
    f$click(2L, 0L, 2L)
    expect_length(server$replies, 1L)
    policy_drain(server, reply_count = 2L)
    expect_length(server$replies, 2L)
    expect_identical(lapply(server$replies[[2L]]$result, `[[`, "range"), list(
        range(position(0L, 0L), position(0L, 5L)), range(position(1L, 29L), position(1L, 34L))))
    f$click(3L, 0L, 2L)
    expect_identical(server$replies[[2L]]$result, server$replies[[3L]]$result)
})

test_that("a stationary cursor receives current wire ranges without retrying", {
    skip_on_cran()
    client <- language_client()
    source <- c("helper <- function() {", "    generation <- 1L", "    generation + generation", "}")
    path <- withr::local_tempfile(fileext = ".R")
    writeLines(source, path)
    did_open(client, path)
    read <- function(line) {
        hits <- respond_document_highlight(client, path, c(line, 8L), retry = FALSE)
        vapply(hits, function(hit) as.integer(hit$range$start$line), integer(1L))
    }
    expect_identical(read(2L), c(1L, 2L, 2L))
    insertion <- list(range = range(position(0L, 0L), position(0L, 0L)), text = "# first\n# second\n")
    notify(client, "textDocument/didChange", list(
        textDocument = list(uri = path_to_uri(path), version = 2L), contentChanges = list(insertion)))
    expect_identical(read(4L), c(3L, 4L, 4L))
    expect_identical(read(4L), c(3L, 4L, 4L))
})
