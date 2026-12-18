test_that("formal lookup skips unrelated templates and dynamic calls only when argument labels rule them out", {
    policy_settings()
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: callerfixture", file.path(root, "DESCRIPTION"))
    index <- WorkspaceIndex$new(root)
    path <- file.path(root, "R", "owner.R")
    owner <- path_to_uri(path)
    writeLines("api <- function(long_arg) long_arg", path)
    index$update_path(path)
    peer <- path_to_uri(file.path(root, "R", "other.R"))
    lookup <- function(new = NULL) {
        index$lexical_candidates(index$root, c("api", new), owner, c("long_arg", new))
    }
    for (expr in c('glue::glue("width = {x}")', "dplyr::mutate(df, xx = x + 1)",
            "get('var')", "data.table::data.table(x = 1)[, x]")) {
        index$update_content(peer, paste("other <- function() ", expr))
        expect_identical(lookup(), owner, info = expr)
        expect_identical(lookup("next_arg"), owner, info = expr)
    }
    # A newer server may have to consume a summary without the optional
    # proof or one with invalid tag records. Both still need verification.
    for (tags in list(NULL, NA_character_, 1L)) {
        summary <- index$summaries$get(peer)
        summary$formal_tags <- tags
        index$set_summary(summary)
        expect_setequal(lookup("next_arg"), c(owner, peer))
    }
    index$update_content(peer, paste0("other <- function() {glue::glue('{x}'); api(",
            paste0("v", 1:2049, " = 1", collapse = ", "), ")}"))
    expect_setequal(lookup(), c(owner, peer))
    index$update_content(peer, c("other <- function() glue::glue('{x}')", rep("", 65536L)))
    expect_setequal(lookup(), c(owner, peer))
    # A full parse supplies the same proof as a shallow summary.
    update <- function(code) {
        parsed <- parse_document(peer, code, include_xml = FALSE)
        index$update_content(peer, code, parse_data = parsed)
    }
    update("other <- function() glue::glue('{x}')")
    expect_identical(lookup(), owner)
    update("other <- function() glue::glue('{api(lon=1)}')")
    expect_setequal(lookup(), c(owner, peer))
    # An argument-only edit can change both partial and exact matches.
    index$update_content(peer, "other <- function() {glue::glue('{x}'); api(zz = 1)}")
    expect_identical(lookup(), owner)
    index$update_content(peer, "other <- function() {glue::glue('{x}'); api(lon = 1)}")
    expect_setequal(lookup(), c(owner, peer))
    index$update_content(peer, "other <- function() {glue::glue('{x}'); api('ne' = 1)}")
    expect_identical(lookup(), owner)
    expect_setequal(lookup("next_arg"), c(owner, peer))
    for (expr in c("api(long_arg = 1)", "api(`\\x6cong_arg` = 1)", "api('\\x6cong_arg' = 1)")) {
        index$update_content(peer, paste("other <- function() {glue::glue('{x}');", expr, "}"))
        expect_setequal(lookup(), c(owner, peer))
    }
    for (expr in c('glue::glue("{api(long_arg = 1)}")', 'glue::glue("{api(long_arg \\u003d 1)}")',
            'glue::glue("{api(long_arg", " = 1)}")', 'glue::glue(r"({api(long_arg = 1)})")')) {
        index$update_content(peer, paste("other <- function() ", expr))
        expect_setequal(lookup(), c(owner, peer))
    }
})

test_that("indirect tag screening follows tag-only edits, unavailable proofs and membership", {
    policy_settings()
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: callerfixture", file.path(root, "DESCRIPTION"))
    index <- WorkspaceIndex$new(root)
    path <- file.path(root, "R", "owner.R")
    owner <- path_to_uri(path)
    writeLines("api <- function(long_arg) long_arg", path)
    index$update_path(path)
    lookup <- function(new = NULL) {
        index$lexical_candidates(index$root, c("api", new), owner, c("long_arg", new))
    }
    expect_identical(lookup(), owner)
    other <- file.path(root, "R", "other.R")
    peer <- path_to_uri(other)
    writeLines("other <- function() obj$run(unrelated = 1)", other)
    index$update_path(other)
    expect_identical(lookup(), owner)
    # No symbol names change, but indirect tags are matched by prefix on
    # both the original formal and its proposed replacement.
    index$update_content(peer, "other <- function() obj$run(long = 1)")
    expect_null(lookup())
    expect_identical(index$lexical_candidates(index$root, "api", owner), owner)
    index$update_content(peer, "other <- function() obj$run(ne = 1)")
    expect_identical(lookup(), owner)
    expect_null(lookup("new_arg"))
    index$update_content(peer, "other <- function() glue::glue('{api(long_arg = 1)}')")
    expect_setequal(lookup(), c(owner, peer))
    index$update_content(peer, "other <- function() { glue::glue('{x}'); obj$run(long = 1) }")
    expect_null(lookup())
    index$update_content(peer, "other <- function() obj$run(")
    expect_null(lookup())
    index$remove(peer)
    expect_identical(lookup("new_arg"), owner)
    legacy <- index$summaries$get(owner)
    legacy$reference_tags <- NULL
    index$set_summary(legacy)
    expect_null(lookup())
})

skip_on_cran()

test_that("catalog formal References and Rename match full analysis while skipping unrelated files", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: callerfixture", file.path(root, "DESCRIPTION"))
    lines <- list(
        owner = c("#' @param long_arg A number.", "api <- function(long_arg, ...) long_arg + 1L"),
        first = "call_one <- function() api(long_arg = 1L)",
        second = "call_two <- function() api(long = 2L)",
        template = 'render <- function() glue::glue("{api(1L)}")',
        spare = "spare <- function() another(long_arg = 3L)",
        member = "other <- function() obj$run(unrelated = 1)",
        masked = "local_api <- function() { api <- function(long_arg) 0; api(long_arg = 4L) }")
    paths <- stats::setNames(file.path(root, "R", paste0(names(lines), ".R")), names(lines))
    for (i in names(lines)) writeLines(lines[[i]], paths[[i]])
    uris <- vapply(paths, path_to_uri, "")
    replay <- function(mode, rename_first) {
        lsp_settings$set("index_mode", mode)
        w <- policy_workspace(root)
        s <- PolicyServer$new(w)
        s$register_handlers()
        s$load_workspace(w)
        doc <- policy_open(s, paths[["owner"]])
        policy_drain(s)
        if (mode == "auto") {
            s$resolve_task_manager$has_work <- function() TRUE
            s$resolve_task_manager$has <- function(...) TRUE
        }
        methods <- c("references", "rename")
        if (rename_first) methods <- rev(methods)
        results <- list()
        for (method in methods) {
            params <- list(textDocument = list(uri = doc$uri), position = position(1L, if (rename_first) 18L else 34L))
            if (method == "rename") params$newName <- "next_arg"
            else params$context <- list(includeDeclaration = TRUE)
            id <- length(results) + 1L
            s$handle_request(Request$new(id, paste0("textDocument/", method), params))
            policy_drain(s, reply_count = id)
            expect_null(s$replies[[id]]$error)
            results[[method]] <- s$replies[[id]]$result
            if (mode == "auto") {
                expect_identical(w$index$package_documents, "catalog")
                expect_false(w$documents$has(uris[["spare"]]))
                expect_false(w$documents$has(uris[["member"]]))
                expect_false(w$documents$has(uris[["template"]]))
            }
        }
        results$references <- sort(vapply(results$references, member_navigation_key, ""))
        results[sort(names(results))]
    }
    full <- replay("full", FALSE)
    expect_length(full$references, 4L)
    edits <- full$rename$changes
    expect_setequal(names(edits), uris[c("owner", "first", "second")])
    expect_length(edits[[uris[["owner"]]]], 3L)
    expect_identical(edits[[uris[["second"]]]][[1L]]$newText, "next_arg")
    expect_identical(replay("auto", FALSE), full)
    expect_identical(replay("auto", TRUE), full)
})

test_that("glue argument tags and the owner's template bindings use full package scope", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: callerfixture", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("owner.R", "render.R", "peer.R"))
    replay <- function(mode) {
        lsp_settings$set("index_mode", mode)
        w <- policy_workspace(root)
        s <- PolicyServer$new(w)
        s$register_handlers()
        s$load_workspace(w)
        doc <- policy_open(s, paths[[1L]])
        policy_drain(s)
        params <- list(textDocument = list(uri = doc$uri), position = position(0L, 17L), newName = "next_arg")
        s$handle_request(Request$new(1L, "textDocument/rename", params))
        policy_drain(s, reply_count = 1L)
        params$newName <- NULL
        s$handle_request(Request$new(2L, "textDocument/references", params))
        policy_drain(s, reply_count = 2L)
        list(edits = s$replies[[1L]]$result$changes, error = s$replies[[1L]]$error$message,
            references = sort(vapply(s$replies[[2L]]$result, member_navigation_key, "")))
    }
    owner <- "api <- function(long_arg, ...) long_arg + 1L"
    for (code in list(
        c(owner, 'render <- function() glue::glue_data(list(x=1), "{api(long_arg = 1)}")',
            "list <- function(...) base::list(api = function(long_arg) 3)"),
        c(owner, 'render <- function() glue::glue("{api(long_arg = 1)}", api = shadow)', "shadow <- 1L"),
        c('api <- function(long_arg) glue::glue("{long_arg}", .envir=environment())',
            "other <- function() NULL", "environment <- function() base::globalenv()"))) {
        for (i in seq_along(paths)) writeLines(code[[i]], paths[[i]])
        full <- replay("full")
        expect_true(length(full$references) > 0L)
        expect_identical(replay("auto"), full)
    }
})

test_that("a pending formal rename rechecks newly edited callers for capture", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: callerfixture", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("owner.R", "caller.R", "spare.R"))
    writeLines("api <- function(long_arg, ...) long_arg", paths[[1L]])
    writeLines("first <- function() api(long_arg = 1)", paths[[2L]])
    writeLines("spare <- function() NULL", paths[[3L]])
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    doc <- policy_open(s, paths[[1L]])
    policy_drain(s)
    params <- list(textDocument = list(uri = doc$uri), position = position(0L, 17L), newName = "next_arg")
    s$handle_request(Request$new(1L, "textDocument/rename", params))
    expect_length(s$replies, 0L)
    policy_open(s, paths[[3L]], "spare <- function() api(1, next_arg = 2)")
    policy_drain(s, reply_count = 1L)
    expect_match(s$replies[[1L]]$error$message, "named argument")
    expect_null(s$replies[[1L]]$result$changes)
})
