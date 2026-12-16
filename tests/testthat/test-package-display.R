skip_on_cran()

test_that("automatic code actions keep closed package sources on demand", {
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: actions", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("entry.R", "names.R", "spare.R"))
    writeLines(c("entry <- function(x) {", "    list(x)", "}", "output <- sqrt(2 + 3)",
            "inline <- function() {", "    chosen <- 42L", "    result <- chosen", "}"), paths[[1L]])
    writeLines("occupied <- function(extracted_value) 1L", paths[[2L]])
    writeLines("spare <- function(value) value", paths[[3L]])
    run <- function(mode) {
        policy_settings(index_mode = mode, diagnostics = FALSE)
        ws <- policy_workspace(root)
        server <- PolicyServer$new(ws)
        server$register_handlers()
        server$load_workspace(ws)
        doc <- policy_open(server, paths[[1L]])
        policy_drain(server)
        areas <- list(range(position(1, 9), position(1, 9)), range(position(6, 17), position(6, 17)),
            range(position(3, 15), position(3, 20)))
        lapply(areas, function(area) {
            id <- length(server$replies) + 1L
            server$handle_request(Request$new(id, "textDocument/codeAction", list(
                textDocument = list(uri = doc$uri), range = area, context = list(diagnostics = list(), triggerKind = 2L))))
            policy_drain(server, reply_count = id)
            expect_null(server$replies[[id]]$error)
            if (mode == "auto") {
                expect_identical(ws$index$package_documents, "catalog")
                expect_false(ws$documents$has(path_to_uri(paths[[3L]])))
                if (id == 1L) expect_false(ws$documents$has(path_to_uri(paths[[2L]])))
            }
            server$replies[[id]]$result
        })
    }
    full <- run("full")
    expect_length(full[[1L]], 0L)
    expect_true(any(vapply(full[[2L]], function(a) a$kind == "refactor.inline", logical(1L))))
    expect_true(any(grepl("extracted_value_2", as.character(full[[3L]]), fixed = TRUE)))
    expect_identical(run("auto"), full)
})

test_that("a failed package peer preserves quick fixes and independent local refactorings", {
    policy_settings(index_mode = "auto", diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: failedpeer", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("entry.R", "peer.R"))
    writeLines(c("out <- sqrt(2+3)", "fn <- function(x) {", "    chosen <- 2 + 3",
            "    book(x)", "    unknown(chosen)", "}", "other <- function(x) {",
            "    chosen <- 42L", "    book(x)", "    unknown(chosen)", "}"), paths[[1L]])
    writeLines("unrelated <- function() 1", paths[[2L]])
    outside <- file.path(root, "standalone.R")
    writeLines("standalone <- 1L", outside)
    ws <- policy_workspace(root)
    server <- PolicyServer$new(ws)
    server$register_handlers()
    server$load_workspace(ws)
    doc <- policy_open(server, paths[[1L]])
    policy_drain(server)

    actions <- function(line, start, end = start, diagnostics = list()) {
        id <- length(server$replies) + 1L
        server$handle_request(Request$new(id, "textDocument/codeAction", list(
            textDocument = list(uri = doc$uri), range = range(position(line, start), position(line, end)),
            context = list(diagnostics = diagnostics))))
        policy_drain(server, reply_count = id)
        reply <- server$replies[[id]]
        expect_null(reply$error)
        reply$result
    }
    kinds <- function(actions) vapply(actions, `[[`, "", "kind")
    diagnostic <- list(range = range(position(0L, 13L), position(0L, 14L)),
        source = "lintr", code = "infix_spaces_linter", message = "Put spaces around all infix operators.")
    expect_true("refactor.extract" %in% kinds(actions(0L, 12L, 15L, list(diagnostic))))
    expect_true("refactor.inline" %in% kinds(actions(4L, 15L)))

    ws$index$fail_parse(path_to_uri(paths[[2L]]), discard_summary = TRUE)
    mixed <- actions(0L, 12L, 15L, list(diagnostic))
    expect_true(any(vapply(mixed, function(a) identical(a$title, "Add spaces around `+`"), logical(1L))))
    expect_false("refactor.extract" %in% kinds(mixed))
    # An unknown binding of '+' can change when the arithmetic runs. The
    # literal-only inline is independent of the failed peer.
    expect_false("refactor.inline" %in% kinds(actions(4L, 15L)))
    expect_true("refactor.inline" %in% kinds(actions(9L, 15L)))
    ws$index$update_path(paths[[2L]])
    ws$index$fail_parse(path_to_uri(outside), discard_summary = TRUE)
    expect_true("refactor.inline" %in% kinds(actions(4L, 15L)))
})

test_that("an ordinary code lens reads call sites despite a duplicate declaration", {
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: lenses", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("owner.R", "also.R", "caller.R", "spare.R"))
    writeLines("api <- function() 1L", paths[[1L]])
    writeLines("api <- function() 2L", paths[[2L]])
    writeLines("caller <- function() api()", paths[[3L]])
    writeLines("spare <- function(x) 3L", paths[[4L]])
    run <- function(mode) {
        policy_settings(index_mode = mode, diagnostics = FALSE)
        ws <- policy_workspace(root)
        server <- PolicyServer$new(ws)
        server$register_handlers()
        server$load_workspace(ws)
        doc <- policy_open(server, paths[[1L]])
        policy_drain(server)
        lens <- code_lens_reply(0L, doc$uri, ws, doc)$result[[1L]]
        server$handle_request(Request$new(1L, "codeLens/resolve", lens))
        policy_drain(server, reply_count = 1L)
        reply <- server$replies[[1L]]
        expect_null(reply$error)
        if (mode == "auto") {
            expect_identical(ws$index$package_documents, "catalog")
            expect_false(ws$documents$has(path_to_uri(paths[[4L]])))
        }
        reply$result
    }
    full <- run("full")
    expect_identical(full$command$title, "1 call")
    expect_identical(run("auto"), full)
})

test_that("cancelling a broad display request stops source admission", {
    policy_settings(index_mode = "auto", diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: cancelled", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", paste0("fn", seq_len(32L), ".R"))
    for (i in seq_along(paths)) writeLines(sprintf("fn%d <- function(x) x", i), paths[[i]])
    writeLines("box <- list(method = function(x) x)", paths[[1L]])
    ws <- policy_workspace(root)
    server <- PolicyServer$new(ws)
    server$register_handlers()
    server$load_workspace(ws)
    doc <- policy_open(server, paths[[1L]])
    policy_drain(server)
    # Clients without lazy command resolution request counts with collection.
    server$ClientCapabilities <- list(textDocument = list(codeLens = list(
        resolveSupport = list(properties = character()))))
    server$handle_request(Request$new(9L, "textDocument/codeLens", list(textDocument = list(uri = doc$uri))))
    expect_identical(ws$index$package_documents, "catalog")
    expect_length(server$replies, 0L)
    cancel_request(server, list(id = 9L))
    expect_identical(server$replies[[1L]]$error$code, ErrorCodes$RequestCancelled)
    policy_drain(server)
    expect_lt(ws$documents$size(), length(paths))
    expect_false(ws$index$document_pending(path_to_uri(utils::tail(paths, 1L))))
})

test_that("inline refactoring waits for an operator override in an open path alias", {
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: aliasops", file.path(root, "DESCRIPTION"))
    entry <- file.path(root, "R", "entry.R")
    helper <- file.path(root, "R", "helper.R")
    writeLines(c("entry <- function(x) {", "    chosen <- 2 + 3",
            "    book(x)", "    unknown(chosen)", "}"), entry)
    writeLines("helper <- function(x) x", helper)

    run <- function(mode, override) {
        policy_settings(index_mode = mode, diagnostics = FALSE)
        ws <- policy_workspace(root)
        server <- PolicyServer$new(ws)
        server$register_handlers()
        server$load_workspace(ws)
        doc <- policy_open(server, entry)
        policy_drain(server)
        if (override) {
            alias <- file.path(dirname(helper), ".", basename(helper))
            opened <- policy_open(server, alias, "`+` <- function(a, b) 0")
            expect_false(identical(opened$uri, path_to_uri(helper)))
            if (mode == "full") policy_drain(server)
        }
        area <- range(position(3, 15), position(3, 15))
        server$handle_request(Request$new(1L, "textDocument/codeAction", list(
            textDocument = list(uri = doc$uri), range = area,
            context = list(only = list(CodeActionKind$RefactorInline), diagnostics = list()))))
        policy_drain(server, reply_count = 1L)
        expect_null(server$replies[[1L]]$error)
        server$replies[[1L]]$result
    }
    expect_length(run("full", FALSE), 1L)
    settled <- run("full", TRUE)
    expect_length(settled, 0L)
    expect_identical(run("auto", TRUE), settled)
})
