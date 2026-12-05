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
    query <- function(id, row, col) server$handle_request(Request$new(id, "textDocument/documentHighlight",
        list(textDocument = list(uri = doc$uri), position = position(row, col))))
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

test_that("ordinary calls and formals highlight while package peers prepare", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: clicks", file.path(root, "DESCRIPTION"))
    path <- file.path(root, "R", "caller.R")
    writeLines(c("helper <- function(arg) arg", "helper(2L)"), path)
    writeLines("other <- function(value) value", file.path(root, "R", "peer.R"))
    ws <- policy_workspace(root)
    server <- PolicyServer$new(ws)
    server$register_handlers()
    server$load_workspace(ws)
    doc <- policy_open(server, path)
    server$parse_task_manager$finish()
    expect_true(ws$index$discovering)
    for (p in list(position(0L, 20L), position(1L, 2L))) {
        id <- length(server$replies) + 1L
        server$handle_request(Request$new(id, "textDocument/documentHighlight", list(
            textDocument = list(uri = doc$uri), position = p)))
        expect_length(server$replies, id)
        expect_length(server$replies[[id]]$result, 2L)
        expect_true(ws$index$discovering)
    }
})
