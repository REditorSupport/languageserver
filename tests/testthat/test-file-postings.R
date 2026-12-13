test_that("posting blocks preserve exact names, uncertainty and file order", {
    uris <- paste0("file:///posting", 1:139, ".R")
    records <- collections::dict()
    latin <- iconv("caf\u00e9", from = "UTF-8", to = "latin1")
    Encoding(latin) <- "latin1"
    for (i in seq_along(uris)) {
        shared <- c(if (i %% 7L == 0L) "old_name", if (i %% 9L == 0L) "new_name",
            if (i %in% c(1L, 64L, 65L, 128L, 139L)) latin)
        names <- c(sprintf("name_%d_%d", i, 1:24), shared, shared)
        proof <- if (i %% 11L) list(names = names, lexical_only = i %% 5L == 0L)
        records$set(uris[[i]], list(catalog_declarations = i %% 13L != 0L, reference_names = proof))
    }
    entry <- file_postings(uris)
    for (keys in list("old_name", c("old_name", "new_name"), "absent", "caf\u00e9")) {
        expected <- uris[vapply(seq_along(uris), function(i) {
            summary <- records$get(uris[[i]])
            proof <- summary$reference_names
            i == 17L || !summary$catalog_declarations || !is.character(proof$names) ||
                (length(keys) == 2L && !identical(proof$lexical_only, FALSE)) || any(keys %in% proof$names)
        }, logical(1L))]
        expect_identical(posting_files(entry, records, keys, uris[[17L]]), expected)
    }
    source <- records$get(uris[[65L]])
    source$source_candidates <- "file:///new/helper.R"
    records$set(uris[[65L]], source)
    invalidate_file_postings(entry, uris[[65L]])
    expect_null(posting_files(entry, records, "old_name"))
    source$source_candidates <- NULL
    source$catalog_declarations <- TRUE
    source$reference_names <- list(names = "restored", lexical_only = FALSE)
    records$set(uris[[65L]], source)
    invalidate_file_postings(entry, uris[[65L]])
    expect_true(uris[[65L]] %in% posting_files(entry, records, "restored"))
    expect_false(uris[[65L]] %in% posting_files(entry, records, "old_name"))
})

test_that("a Bloom collision still checks the exact name", {
    # These two strings choose the same three positions in a 64-bucket block.
    certificate <- list(names = "word88", lexical_only = FALSE)
    records <- collections::dict(list(list(catalog_declarations = TRUE, reference_names = certificate)), "file:///a.R")
    entry <- file_postings("file:///a.R")
    expect_identical(posting_files(entry, records, "word200"), character())
    expect_identical(posting_files(entry, records, "word88"), "file:///a.R")
    dense <- sprintf("term%04d", seq_len(2048L))
    block <- .Call("ls_posting_block", list(dense), TRUE, PACKAGE = "languageserver")
    expect_lte(length(block[[2L]]), 1024L + 16L)
    expect_identical(.Call("ls_posting_files", list(block), dense[[2048L]], NA_integer_,
            PACKAGE = "languageserver"), 1L)
    expect_identical(.Call("ls_posting_files", list(block), "absent_key", 2L, PACKAGE = "languageserver"), integer())
})

test_that("per-package postings follow root changes, failures and removed files", {
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: postings", file.path(root, "DESCRIPTION"))
    idx <- WorkspaceIndex$new(root)
    root <- idx$root
    other <- file.path(root, "nested")
    dir.create(other)
    dir.create(file.path(other, "R"))
    writeLines("Package: nested", file.path(other, "DESCRIPTION"))
    a <- file.path(root, "R", "a.R")
    b <- file.path(root, "R", "b.R")
    c <- file.path(other, "R", "c.R")
    writeLines("a <- function() query()", a)
    writeLines("b <- function() other()", b)
    writeLines("c <- function() query()", c)
    for (path in c(a, b, c)) idx$update_path(path)
    a_uri <- path_to_uri(a)
    b_uri <- path_to_uri(b)
    c_uri <- path_to_uri(c)
    find <- function(name) idx$lexical_candidates(root, name, a_uri)
    expect_identical(find("query"), a_uri)
    idx$update_content(b_uri, "b <- function() query()")
    expect_setequal(find("query"), c(a_uri, b_uri))
    expect_identical(idx$lexical_candidates(other, "query", c_uri), c_uri)
    idx$fail_parse(c_uri)
    expect_setequal(find("query"), c(a_uri, b_uri))
    idx$fail_parse(b_uri)
    expect_null(find("query"))
    idx$finish_document(b_uri)
    idx$update_content(b_uri, 'b <- function() source("c.R")')
    expect_null(find("query"))
    idx$remove(b_uri)
    expect_identical(find("query"), a_uri)
    idx$update_path(b)
    expect_identical(find("query"), a_uri)
})

test_that("exact symbol search reads current class, member and definition records", {
    root <- withr::local_tempdir()
    idx <- WorkspaceIndex$new(root)
    a <- file.path(root, "a.R")
    b <- file.path(root, "b.R")
    writeLines('Box <- R6::R6Class("Box", public = list(target = function() 1))', a)
    writeLines('target <- function() "old"', b)
    idx$update_path(a)
    idx$update_path(b)
    oracle <- function(name) {
        all <- unlist(lapply(idx$summaries$values(), function(s) {
            defs <- class_search_definitions(s$definitions, s$class_declarations)
            lapply(defs[names(defs) == name], function(def) c(uri = s$uri, def))
        }), recursive = FALSE, use.names = FALSE)
        if (is.null(all)) list() else all
    }
    check <- function() {
        for (name in c("Box", "target", "moved", "absent")) {
            expect_identical(idx$definitions_for_query(name, exact = TRUE), oracle(name))
        }
    }
    check()
    idx$update_content(path_to_uri(b), c("", "", "target <- function() 2L"))
    check()
    idx$update_content(path_to_uri(a), 'Box <- R6::R6Class("Box", public = list(moved = function() 1))')
    check()
    idx$remove(path_to_uri(b))
    check()
    idx$update_path(b)
    check()
})

test_that("candidate order matches a linear scan across alias overlays and certificate changes", {
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: aliasfixture", file.path(root, "DESCRIPTION"))
    idx <- WorkspaceIndex$new(root)
    root <- idx$root
    files <- file.path(root, "R", c("owner.R", "peer.R", "extra.R"))
    uris <- unname(vapply(files, path_to_uri, ""))
    writeLines("needle <- function() 1L", files[[1L]])
    writeLines("peer <- function() needle()", files[[2L]])
    writeLines("extra <- function() needle()", files[[3L]])
    for (path in files[1:2]) idx$update_path(path)
    docs <- collections::dict()
    ws <- list(index = idx, documents = docs)
    owner <- list(uri = uris[[1L]])
    alias <- sub("peer.R$", "p%65er.R", uris[[2L]])
    compare <- function() {
        scope <- as.character(unlist(idx$package_source_uris(root), use.names = FALSE))
        expected <- Filter(function(uri) {
            s <- idx$summaries$get(uri)
            identical(uri, owner$uri) || !isTRUE(s$catalog_declarations) ||
                !is.character(s$reference_names$names) || "needle" %in% s$reference_names$names
        }, scope)
        if (docs$has(alias)) expected <- setdiff(expected, uris[[2L]])
        expect_identical(package_lexical_source_candidates(ws, owner, root, "needle"), expected)
    }
    compare()
    overlay <- Document$new(alias, version = 1L, content = "peer <- function() 2L")
    overlay$did_open()
    parsed <- parse_document(alias, overlay$content, include_xml = FALSE)
    parsed$version <- overlay$version
    overlay$update_parse_data(parsed)
    docs$set(alias, overlay)
    compare()
    docs$remove(alias)
    idx$update_path(files[[3L]])
    compare()
    idx$update_content(uris[[2L]], "peer <- other(value)")
    compare()
    idx$update_content(uris[[2L]], "peer <- function() 2L")
    compare()
    idx$remove(uris[[3L]])
    compare()
})
