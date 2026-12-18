skip_on_cran()

test_that("cross-file class navigation and hierarchy match full mode with peers closed", {
    policy_settings(diagnostics = FALSE, member_completion = TRUE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: navigationfixture", file.path(root, "DESCRIPTION"))
    writeLines("export(Box)", file.path(root, "NAMESPACE"))
    files <- file.path(root, "R", c("caller.R", "box.R", "parent.R", "other.R"))
    uris <- vapply(files, path_to_uri, "", USE.NAMES = FALSE)
    box <- 'Box <- R6::R6Class("Parcel", inherit = Base, public = list(size = 1L))'
    writeLines(c("make <- function() Box$new()", "Box$new()", "Base$new()"), files[[1L]])
    writeLines(box, files[[2L]])
    writeLines('Base <- R6::R6Class("Parent")', files[[3L]])
    writeLines(c("#' @param x (`Box`) An unrelated hint.", "other <- function(x) x"), files[[4L]])

    replay <- function(mode) {
        lsp_settings$set("index_mode", mode)
        w <- policy_workspace(root)
        s <- PolicyServer$new(w)
        s$register_handlers()
        s$load_workspace(w)
        doc <- policy_open(s, files[[1L]])
        policy_drain(s)
        auto <- mode == "auto"
        if (auto) {
            # A background job on a different file must not hold these replies.
            s$resolve_task_manager$has_work <- function() TRUE
            s$resolve_task_manager$tasks$set(uris[[4L]], TRUE)
        }
        ask <- function(method, row = 1L, col = 1L, item = NULL) {
            params <- if (is.null(item)) list(textDocument = list(uri = doc$uri),
                position = position(row, col)) else list(item = item)
            id <- length(s$replies) + 1L
            s$handle_request(Request$new(id, method, params))
            policy_drain(s)
            expect_length(s$replies, id)
            expect_null(s$replies[[id]]$error)
            if (auto) {
                expect_identical(w$index$package_documents, "catalog")
                expect_false(w$documents$has(uris[[4L]]))
            }
            s$replies[[id]]$result
        }
        definition <- ask("textDocument/definition", 0L, 20L)
        expect_identical(definition$uri, uris[[2L]])
        expect_equal(definition$range, range(position(0L, 0L), position(0L, nchar(box))))
        cls <- ask("textDocument/prepareTypeHierarchy")[[1L]]
        expect_identical(cls$name, "Parcel")
        expect_equal(cls$selectionRange, range(position(0L, 0L), position(0L, 3L)))
        parent <- ask("typeHierarchy/supertypes", item = cls)[[1L]]
        expect_identical(parent$name, "Parent")
        expect_identical(parent$uri, uris[[3L]])
        child <- ask("typeHierarchy/subtypes", item = parent)[[1L]]
        expect_identical(child, cls)
        if (auto) expect_false(w$documents$has(uris[[3L]]))
        # The type provider still needs the ordinary declaration parser.
        type <- ask("textDocument/typeDefinition", 2L)
        expect_identical(type$uri, uris[[3L]])
        expect_equal(type$range, parent$selectionRange)
        if (auto) expect_true(w$documents$has(uris[[3L]]))
        list(definition, cls, parent, child, type)
    }
    expect_identical(replay("auto"), replay("full"))
})

test_that("class owner promotion rechecks edits, honors cancellation and keeps package scope", {
    policy_settings(diagnostics = FALSE, member_completion = TRUE)
    root <- withr::local_tempdir()
    dirs <- c(root, file.path(root, "nested"))
    for (dir in dirs) {
        dir.create(file.path(dir, "R"), recursive = TRUE)
        writeLines("Package: navigationfixture", file.path(dir, "DESCRIPTION"))
        writeLines('Box <- R6::R6Class("Parcel")', file.path(dir, "R", "box.R"))
    }
    path <- file.path(root, "R", "box.R")
    uri <- path_to_uri(path)
    caller <- file.path(root, "R", "caller.R")
    writeLines("Box$new()", caller)
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    doc <- policy_open(s, caller)
    policy_drain(s)
    expect_false(w$documents$has(uri))
    ask <- function(id) {
        s$handle_request(Request$new(id, "textDocument/definition", list(
            textDocument = list(uri = doc$uri), position = position(0L, 1L))))
    }
    ask(1L)
    expect_length(s$replies, 0L)
    expect_true(w$index$document_pending(uri))
    expect_equal(s$input_wait_timeout(), 0)
    cancel_request(s, list(id = 1L))
    policy_drain(s)
    expect_length(s$replies, 1L)
    expect_identical(s$replies[[1L]]$error$code, ErrorCodes$RequestCancelled)
    # A live buffer with a different URI spelling must win over the disk copy.
    alias <- sub("box[.]R$", "%62ox.R", uri)
    text_document_did_open(s, list(textDocument = list(uri = alias, languageId = "r",
                version = 2L, text = '\nBox <- R6::R6Class("Edited")')))
    ask(2L)
    policy_drain(s)
    expect_length(s$replies, 2L)
    expect_identical(s$replies[[2L]]$result$uri, alias)
    expect_equal(s$replies[[2L]]$result$range$start, position(1L, 0L))
    expect_identical(w$index$package_documents, "catalog")
})

test_that("qualified, shadowed and ambiguous class names keep the general lookup", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: navigationfixture", file.path(root, "DESCRIPTION"))
    idx <- WorkspaceIndex$new(root)
    path <- file.path(root, "R", "caller.R")
    owner <- file.path(root, "R", "box.R")
    writeLines('Box <- R6::R6Class("Parcel")', owner)
    idx$update_path(owner)
    candidate <- function(line) {
        d <- Document$new(path_to_uri(path), version = 1L, content = line)
        d$did_open()
        p <- parse_document(d$uri, line)
        p$version <- d$version
        d$update_parse_data(p)
        col <- max(gregexpr("Box", line, fixed = TRUE)[[1L]])
        package_class_candidate(idx, d, position(0L, col))
    }
    expect_identical(candidate("Box$new()"), path_to_uri(owner))
    idx$truncated <- TRUE
    expect_null(candidate("Box$new()"))
    idx$truncated <- FALSE
    for (line in c("pkg::Box$new()", "other$Box$new()", "with(tbl, Box$new())",
            "f <- function(Box) Box$new()", "Box <- other; Box$new()", "source('x.R'); Box$new()")) {
        expect_null(candidate(line), info = line)
    }
    other <- file.path(root, "R", "other.R")
    writeLines("Box <- another", other)
    idx$update_path(other)
    expect_null(candidate("Box$new()"))
    writeLines('methods::setGeneric("Box", function(x) standardGeneric("Box"))', other)
    idx$update_path(other)
    expect_null(candidate("Box$new()"))
})

test_that("Go to Definition follows generator bindings whose class names differ", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: navigationfixture", file.path(root, "DESCRIPTION"))
    files <- file.path(root, "R", c("caller.R", "classes.R", "other.R"))
    writeLines(c("Model()", "Store$new()", "Point()"), files[[1L]])
    writeLines(c('Model <- methods::setClass("Record")', 'Store <- methods::setRefClass("Cache")',
            'Point <- S7::new_class("Location")'), files[[2L]])
    writeLines("other <- function(x) x", files[[3L]])
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    doc <- policy_open(s, files[[1L]])
    policy_drain(s)
    for (line in 0:2) {
        s$handle_request(Request$new(line, "textDocument/definition", list(
            textDocument = list(uri = doc$uri), position = position(line, 2L))))
        policy_drain(s)
        result <- s$replies[[line + 1L]]$result
        expect_identical(result$uri, path_to_uri(files[[2L]]))
        expect_equal(result$range$start, position(line, 0L))
        expect_identical(w$index$package_documents, "catalog")
    }
    expect_false(w$documents$has(path_to_uri(files[[3L]])))
})

test_that("hierarchy traversals reuse closed catalog keys and honor a live alias", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: typesfixture", file.path(root, "DESCRIPTION"))
    w <- policy_workspace(root)
    register <- function(file, line) {
        path <- file.path(root, "R", file)
        writeLines(line, path)
        w$index$update_path(path)
        path_to_uri(path)
    }
    base <- register("base.R", 'Base <- R6::R6Class("Parent")')
    child <- register("child.R", 'Child <- R6::R6Class("Old", inherit = Base)')
    peers <- vapply(seq_len(20L), function(i) {
        register(paste0("unrelated ", i, ".R"), paste0("helper_", i, " <- function() 0"))
    }, "")
    parent <- class_hierarchy_item(class_workspace_declarations(w, base)[[1L]])
    alias <- sub("child[.]R$", "%63hild.R", child)
    doc <- Document$new(alias, version = 1L, content = 'Child <- R6::R6Class("Edited", inherit = Base)')
    doc$did_open()
    w$documents$set(alias, doc)
    parsed <- parse_document(alias, doc$content)
    parsed$version <- doc$version
    w$update_parse_data(alias, parsed)

    canonical <- index_canonical_uri
    conversions <- 0L
    testthat::local_mocked_bindings(index_canonical_uri = function(uri) {
        if (uri %in% peers) conversions <<- conversions + 1L
        canonical(uri)
    }, .package = "languageserver")
    children <- find_type_subtypes(w, parent)
    expect_length(children, 1L)
    expect_identical(children[[1L]]$name, "Edited")
    expect_identical(children[[1L]]$uri, alias)
    expect_identical(find_type_supertypes(w, children[[1L]]), list(parent))
    expect_identical(conversions, 0L)
    doc$set_content(2L, 'Child <- R6::R6Class("Edited")')
    expect_length(find_type_subtypes(w, parent), 0L)
})
