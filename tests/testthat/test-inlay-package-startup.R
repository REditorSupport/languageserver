skip_on_cran()

test_that("restored viewport hints load the owners of ordinary and member calls", {
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: viewportstartup", file.path(root, "DESCRIPTION"))
    writeLines("exportPattern('^[a-z]')", file.path(root, "NAMESPACE"))
    paths <- file.path(root, "R", c("caller.R", "owners.R", "spare.R", "r6.R"))
    lines <- c(
        rep("# padding", 110),
        "Record$new()$fit(111,",
        "    222)",
        "local({",
        "    local_helper <- function(first_arg, second_arg) NULL",
        "    local_helper(111, 222)",
        "})",
        "workspace_api(111, 222)",
        "utils::modifyList(list(), list())",
        "utils::head(123L, 3L)",
        "model$fit(111, 222)",
        "local_model <- base::list(fit = function(left_input, right_input) NULL)",
        "local_model$fit(111, 222)"
    )
    writeLines(c(lines, "Record$new(111L)$fit(111, 222)"), paths[[1L]])
    writeLines(c("workspace_api <- function(first_arg, second_arg) NULL",
            "model <- base::list(fit = function(first_value, second_value) NULL)"), paths[[2L]])
    writeLines("spare <- function(unrelated) NULL", paths[[3L]])
    writeLines(c('Record <- R6::R6Class("Record", public = list(',
            "    initialize = function(value = 0L) invisible(value),",
            "    fit = function(first_r6, second_r6) NULL))"), paths[[4L]])
    run <- function(mode) {
        policy_settings(index_mode = mode, diagnostics = FALSE)
        w <- policy_workspace(root)
        server <- PolicyServer$new(w)
        server$register_handlers()
        server$load_workspace(w)
        doc <- policy_open(server, paths[[1L]])
        policy_drain(server)
        area <- range(position(65L, 0L), position(length(lines), 0L))
        server$handle_request(list(id = 10L, method = "textDocument/inlayHint",
                params = list(textDocument = list(uri = doc$uri), range = area)))
        policy_drain(server, reply_count = 1L)
        result <- server$replies[[1L]]
        expect_null(result$error)
        if (mode == "auto") {
            expect_identical(w$index$package_documents, "catalog")
            expect_true(w$documents$has(path_to_uri(paths[[2L]])))
            expect_false(w$documents$has(path_to_uri(paths[[3L]])))
        }
        # A nonempty constructor can affect receiver inference. Preserve its
        # normal provider result when the direct zero-argument proof ends.
        server$handle_request(list(id = 11L, method = "textDocument/inlayHint", params = list(
            textDocument = list(uri = doc$uri), range = range(position(length(lines), 0L),
                position(length(lines) + 1L, 0L)))))
        policy_drain(server, reply_count = 2L)
        constructor <- server$replies[[2L]]
        expect_null(constructor$error)
        list(wide = result$result, constructor = constructor$result)
    }
    full <- run("full")
    expect_identical(run("auto"), full)
    labels <- vapply(full$wide, `[[`, "", "label")
    expected <- c("first_arg =", "second_arg =", "first_r6 =", "second_r6 =", "val =", "left_input =", "right_input =")
    expect_true(all(expected %in% labels))
    expect_identical(vapply(full$constructor, `[[`, "", "label"), c("first_r6 =", "second_r6 ="))
})

test_that("uncertified peer attachments are prepared independently of unrelated sources", {
    policy_settings(index_mode = "auto", diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: hintattachments", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("caller.R", "attach.R", "spare.R"))
    writeLines("grepl('one', 'two')", paths[[1L]])
    writeLines("library(stats)", paths[[2L]])
    writeLines("unrelated <- function() NULL", paths[[3L]])
    w <- policy_workspace(root)
    server <- PolicyServer$new(w)
    server$register_handlers()
    server$load_workspace(w)
    doc <- policy_open(server, paths[[1L]])
    policy_drain(server)
    server$handle_request(list(id = 11L, method = "textDocument/inlayHint", params = list(
        textDocument = list(uri = doc$uri), range = range(position(0L, 0L), position(1L, 0L)))))
    policy_drain(server, reply_count = 1L)
    expect_identical(w$index$package_documents, "catalog")
    expect_true(w$documents$has(path_to_uri(paths[[2L]])))
    expect_false(w$documents$has(path_to_uri(paths[[3L]])))
    expect_identical(vapply(server$replies[[1L]]$result, `[[`, "", "label"), "pattern =")
})

test_that("viewport hints resolve a valid owner after an unrelated package source fails", {
    policy_settings(index_mode = "auto", diagnostics = FALSE)
    root <- index_normalize_path(withr::local_tempdir())
    dir.create(file.path(root, "R"))
    writeLines("Package: hintfailure", file.path(root, "DESCRIPTION"))
    caller <- file.path(root, "R", "caller.R")
    owner <- file.path(root, "R", "owner.R")
    bad <- file.path(root, "R", "unrelated.R")
    writeLines("workspace_api(111, 222)", caller)
    writeLines("workspace_api <- function(first_arg, second_arg) NULL", owner)
    writeLines("unrelated <- 1L", bad)
    read <- read_text_lines
    local_mocked_bindings(read_text_lines = function(path, ...) {
        if (identical(index_normalize_path(path), bad)) stop("unreadable source")
        read(path, ...)
    })

    workspace <- policy_workspace(root)
    server <- PolicyServer$new(workspace)
    server$register_handlers()
    server$load_workspace(workspace)
    doc <- policy_open(server, caller)
    policy_drain(server)
    expect_false(workspace$documents$has(path_to_uri(owner)))
    server$handle_request(list(id = 12L, method = "textDocument/inlayHint", params = list(
        textDocument = list(uri = doc$uri), range = range(position(0L, 0L), position(1L, 0L)))))
    policy_drain(server, reply_count = 1L)

    expect_true(workspace$index$parse_failed(path_to_uri(bad)))
    expect_null(server$replies[[1L]]$error)
    expect_true(workspace$documents$has(path_to_uri(owner)))
    expect_identical(vapply(server$replies[[1L]]$result, `[[`, "", "label"), c("first_arg =", "second_arg ="))
})
