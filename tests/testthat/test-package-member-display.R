skip_on_cran()

test_that("cross-file R6 completion and hover load one owner while unrelated metadata waits", {
    policy_settings(diagnostics = FALSE, member_completion = TRUE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: memberdisplay", file.path(root, "DESCRIPTION"))
    writeLines("exportPattern('^[A-Z]')", file.path(root, "NAMESPACE"))
    paths <- file.path(root, "R", c("caller.R", "box.R", "other.R", "hints.R"))
    uris <- vapply(paths, path_to_uri, "", USE.NAMES = FALSE)
    writeLines('Box <- R6::R6Class("Box", public = list(value = 73L, gain = function(x) x))', paths[[2L]])
    writeLines("other <- function(path) tools::file_ext(path)", paths[[3L]])
    writeLines(c("#' @param x (`Box`) Unrelated hint.", "helper <- function(x) x"), paths[[4L]])
    check <- function(code, method, col, mode) {
        writeLines(code, paths[[1L]])
        lsp_settings$set("index_mode", mode)
        w <- policy_workspace(root)
        s <- PolicyServer$new(w)
        s$member_task_manager <- policy_manager()
        s$register_handlers()
        s$load_workspace(w)
        d <- policy_open(s, paths[[1L]])
        if (mode == "full") policy_drain(s)
        managers <- list(s$member_task_manager, s$resolve_task_manager)
        if (mode == "auto") {
            for (manager in managers) {
                manager$has_work <- function() TRUE
                manager$tasks$set(uris[[4L]], TRUE)
            }
        }
        params <- list(textDocument = list(uri = d$uri), position = position(length(code) - 1L, col))
        s$handle_request(Request$new(1L, paste0("textDocument/", method), params))
        policy_drain(s)
        expect_true(w$index$package_has_type_hints(d$uri))
        if (mode == "auto") {
            expect_identical(w$index$package_documents, "catalog")
            expect_setequal(w$documents$keys(), uris[1:2])
            for (manager in managers) {
                expect_true(manager$has(uris[[4L]]))
                expect_false(manager$has(uris[[3L]]))
            }
        }
        expect_length(s$replies, 1L)
        expect_null(s$replies[[1L]]$error)
        s$replies[[1L]]$result
    }
    query <- function(code, method, col) {
        auto <- check(code, method, col, "auto")
        full <- check(code, method, col, "full")
        expect_identical(auto, full)
        auto
    }
    hover <- query("Box$new()$value", "hover", 12L)
    expect_match(hover$contents[[1L]], "73L", fixed = TRUE)
    expect_equal(hover$range, range(position(0L, 10L), position(0L, 15L)))
    method <- query("Box$new()$gain(2L)", "hover", 11L)
    expect_match(method$contents[[1L]], "gain(x)", fixed = TRUE)
    for (access in c("box$val", "box$", "box$gain(2L)")) {
        prefix <- if (access == "box$gain(2L)") "gain" else "value"
        result <- query(c("box <- Box$new()", access), "completion", min(nchar(access), 7L))
        expect_true(prefix %in% vapply(result$items, `[[`, "", "label"))
    }
})

test_that("cross-file member display falls back on ambiguous or modified receivers", {
    policy_settings(diagnostics = FALSE, member_completion = TRUE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: memberdisplay", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("caller.R", "box.R", "other.R"))
    uri <- path_to_uri(paths[[1L]])
    w <- policy_workspace(root)
    owner <- 'Box <- R6::R6Class("Box", public = list(value = 73L))'
    writeLines(owner, paths[[2L]])
    w$index$update_path(paths[[2L]])
    candidate <- function(lines, edit = FALSE) {
        d <- Document$new(uri, "r", 1L, lines)
        d$did_open()
        p <- parse_document(uri, lines, include_xml = FALSE)
        p$version <- 1L
        d$update_parse_data(p)
        if (edit) d$set_content(2L, c("box <- something_else", "box$value"))
        package_r6_member_candidate(w$index, d, position(length(lines) - 1L, nchar(tail(lines, 1L))), display = TRUE)
    }
    direct <- c("box <- Box$new()", "box$value")
    expect_identical(candidate(direct), path_to_uri(paths[[2L]]))
    expect_null(candidate(direct, edit = TRUE))
    for (code in list(c("box <- Box$new(1L)", "box$value"), c("box <- Box$new()", "box$value <- 2L", "box$value"),
            c("box <- Box$new()", "f <- function(box) box$value"), c("box <- Box$new()", "box$new()$value"),
            c("Box <- other", direct), c("box <- Box$new()", "box <- unknown", "box$value"),
            c('Box$set("public", "value", 2L, overwrite = TRUE)', direct))) {
        expect_null(candidate(code))
    }
    writeLines(owner, paths[[3L]])
    w$index$update_path(paths[[3L]])
    expect_null(candidate(direct))
    w$index$remove(path_to_uri(paths[[3L]]))
    for (source in list(c(owner, "Box <- 1L"), c(owner, 'Box$set("public", "value", 2L, overwrite = TRUE)'),
            'Box <- R6::R6Class("Box", public = list(initialize = function() self$value <- make()))')) {
        writeLines(source, paths[[2L]])
        w$index$update_path(paths[[2L]])
        expect_null(candidate(direct))
    }
})
