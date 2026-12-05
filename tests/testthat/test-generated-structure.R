test_that("generated statement boundaries are certified only for R source the parser accepts", {
    withr::local_seed(813L)
    atoms <- c("x", "1", "2L", "TRUE", "+", "-", "*", "/", "^", "<-", "(", ")", "{", "}", "function", ".")
    bodies <- unlist(lapply(2:9, function(n) {
        replicate(64L, paste(sample(atoms, n, replace = TRUE), collapse = sample(c("", " ", "\n"), 1L)))
    }), use.names = FALSE)
    bodies <- unique(c("x <- 1 y <- 2", "x <- 1\ny <- 2", "x + y; z <- 2", "x <- (2L)", bodies))
    accepted <- invalid <- 0L
    for (body in bodies) {
        code <- paste0("f <- function(x) { ", body, " }")
        tree <- .Call("ls_tree_new", code, PACKAGE = "languageserver")
        facts <- .Call("ls_tree_structure", tree, PACKAGE = "languageserver")
        .Call("ls_tree_release", tree, PACKAGE = "languageserver")
        valid <- tryCatch({
            suppressWarnings(parse(text = code, keep.source = FALSE))
            TRUE
        }, error = function(e) FALSE)
        if (!valid) invalid <- invalid + 1L
        if (!is.null(facts[[7L]])) {
            accepted <- accepted + 1L
            expect_true(valid, info = code)
        }
    }
    expect_gt(accepted, 0L)
    expect_gt(invalid, 0L)
})

test_that("generated current folds and both outline forms agree with settled providers", {
    uri <- "file:///generated-structure.R"
    caps <- list(hierarchicalDocumentSymbolSupport = TRUE)
    answered <- integer(3L)
    for (op in c("+", "*", "^")) for (sep in c("; ", "\n")) for (rhs in c("1L", "x", "-2")) {
        code <- paste0("f <- function(x) {\n  value <- x ", op, " ", rhs, sep, "  value + 1L\n}\ng <- 2")
        doc <- Document$new(uri, version = 1L, content = strsplit(code, "\n", fixed = TRUE)[[1L]])
        doc$did_open()
        document_tree_session(doc, 0L)
        ws <- list(get_parse_data = function(uri) doc$parse_data, get_definitions_for_uri = function(uri) doc$parse_data$definitions)
        query <- function() {
            list(document_folding_range_reply(1L, uri, ws, doc),
                document_symbol_reply(2L, uri, ws, doc, list()), document_symbol_reply(3L, uri, ws, doc, caps))
        }
        early <- query()
        parsed <- parse_document(uri, doc$content, include_xml = FALSE)
        parsed$version <- doc$version
        doc$structural_snapshot <- NULL
        doc$update_parse_data(parsed)
        settled <- query()
        for (i in seq_along(early)) if (!is.null(early[[i]])) {
            answered[[i]] <- answered[[i]] + 1L
            expect_identical(early[[i]]$result, settled[[i]]$result, info = code)
        }
        doc$did_close()
    }
    expect_true(all(answered > 0L))
})
