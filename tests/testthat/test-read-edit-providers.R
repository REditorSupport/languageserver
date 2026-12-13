test_that("a retained accessor edit supplies the same viewport results as current R analysis", {
    root <- withr::local_tempdir()
    file.create(file.path(root, "linked.R"))
    lines <- c("#' @param box A box", "f <- function(box) {", "  box$alpha", "  box", "}",
        'shade <- "#c0ffee"', 'source("linked.R")')
    f <- provider_fixture(lines)
    doc <- f$document
    doc$did_open()
    f$workspace$get_definitions_for_uri <- function(uri) doc$parse_data$definitions
    view <- range(position(0L, 0L), position(length(lines), 0L))
    results <- function() {
        list(tokens = semantic_tokens_full_reply(1L, f$uri, f$workspace, doc)$result,
            colors = document_color_reply(2L, f$uri, f$workspace, doc)$result,
            links = document_link_reply(3L, f$uri, f$workspace, doc, root)$result,
            variables = inline_value_reply(4L, f$uri, f$workspace, doc, view)$result,
            linked = linked_editing_range_reply(5L, f$uri, f$workspace, doc, position(0L, 12L))$result,
            symbols = document_symbol_reply(6L, f$uri, f$workspace, doc, list(hierarchicalDocumentSymbolSupport = TRUE))$result,
            folds = document_folding_range_reply(7L, f$uri, f$workspace, doc)$result)
    }
    accept <- function() {
        p <- parse_document(f$uri, doc$content, include_xml = FALSE)
        p$version <- doc$version
        doc$update_parse_data(p)
    }
    for (text in c("  box$alphabet", "  box$\u77ed")) {
        previous <- results()$tokens
        row <- 2L
        before <- doc$line0(row)
        doc$apply_content_changes(doc$version + 1L, list(list(
            range = range(position(row, 6L), doc$to_lsp_position(row, nchar(before))),
            text = substring(text, 7L))))
        pending <- results()
        expect_true(all(lengths(pending) > 0L))
        expect_length(pending$linked$ranges, 2L)
        expect_equal(pending$colors[[1L]]$range$start$line, 5L)
        expect_true(any(vapply(pending$variables, function(x) identical(x$variableName, "box"), logical(1L))))
        delta <- semantic_tokens_delta_reply(8L, f$uri, f$workspace, doc, previous$resultId)$result
        expect_identical(delta$edits, semantic_token_delta(previous$data, pending$tokens$data))
        windows <- list(view, range(position(row, 0L), position(row, 6L)),
            range(position(row, 7L), position(row, 11L)), range(position(row, 12L), position(row, 18L)),
            range(position(row, 9L), position(row, 9L)))
        ranges <- function() lapply(windows, function(r) semantic_tokens_range_reply(9L, f$uri, f$workspace, doc, r)$result)
        edited <- ranges()
        accept()
        expect_identical(pending, results())
        expect_identical(edited, ranges())
    }
})

test_that("verified reads distinguish name edits from changes in syntax and scope", {
    proof <- function(old, new, content = c("f <- function(x) {", old, "}", "x")) {
        f <- provider_fixture(content)
        doc <- f$document
        doc$did_open()
        row <- match(old, content) - 1L
        edit <- range(position(row, 0L), doc$to_lsp_position(row, nchar(old)))
        doc$apply_content_changes(2L, list(list(range = edit, text = new)))
        document_read_edit(doc, doc$parse_data)
    }
    for (pair in list(c("x$a", "y$a"), c("x$a", "x$a()"), c("pkg::alpha", "pkg::if"),
            c("pkg::a", "pkg:::b"), c("x$a <- 1", "x$b <- 1"), c("x$a", "x$"),
            c("x$a", "x$`field name`"), c("log(x$a)", "log(x$b)"), c("'x$a'", "'x$b'"))) {
        expect_null(proof(pair[[1L]], pair[[2L]]))
    }
    for (op in c("$", "@", "::", ":::")) {
        edit <- proof(paste0("x", op, "alpha"), paste0("x", op, "bravo"))
        expect_identical(edit$row, 1L)
        expect_identical(edit$width, 5L)
    }
    f <- provider_fixture(c("x$a", "y$b"))
    doc <- f$document
    doc$did_open()
    doc$apply_content_changes(2L, list(
        list(range = range(position(0L, 2L), position(0L, 3L)), text = "c"),
        list(range = range(position(1L, 2L), position(1L, 3L)), text = "d")))
    expect_null(document_read_edit(doc, doc$parse_data))
})

test_that("assignment RHS edits preserve lexical data and refresh binding-dependent ranges", {
    content <- c("f <- function(box) {", "  result <- box$a", "  result", "}", 'paint <- "#aa22ff"')
    f <- provider_fixture(content)
    f$document$did_open()
    doc <- f$document
    caret <- position(1L, 17L)
    doc$apply_content_changes(2L, list(list(range = range(caret, caret), text = "lphabet")))
    edit <- document_read_edit(doc, doc$parse_data)
    expect_false(edit$standalone)
    early_symbols <- document_symbol_reply(1L, f$uri, f$workspace, doc, list())$result
    expect_identical(vapply(early_symbols, `[[`, "", "name"), c("f", "paint"))
    expect_null(linked_editing_range_reply(2L, f$uri, f$workspace, doc, position(0L, 0L)))
    area <- range(position(0L, 0L), position(5L, 0L))
    results <- function() {
        list(tokens = semantic_tokens_range_reply(1L, f$uri, f$workspace, doc, area)$result,
            variables = inline_value_reply(2L, f$uri, f$workspace, doc, area)$result,
            colors = document_color_reply(3L, f$uri, f$workspace, doc)$result)
    }
    changed <- results()
    expect_true(all(lengths(changed) > 0L))
    parsed <- parse_document(f$uri, doc$content, include_xml = FALSE)
    parsed$version <- doc$version
    doc$update_parse_data(parsed)
    expect_identical(changed, results())
})
