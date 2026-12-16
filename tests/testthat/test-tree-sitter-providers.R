skip_on_cran()

tree_provider_server <- function(fixture) {
    server <- new.env(parent = emptyenv())
    server$get_workspace <- function(...) fixture$workspace
    server$deliver <- function(response) {
        server$response <- response
        invisible(response)
    }
    server$pending_replies <- collections::dict()
    server$pending_replies$set(fixture$uri, list(`textDocument/completion` = collections::queue()))
    server$ClientCapabilities <- list(textDocument = list(completion = list(completionItem = list(
        snippetSupport = TRUE, labelDetailsSupport = TRUE))))
    server
}

tree_provider_edit_line <- function(document, version, row, text) {
    end <- document$to_lsp_position(row, nchar(document$line0(row)))
    document$apply_content_changes(version, list(list(range = range(position(row, 0L), end), text = text)))
}

# Check every early reply against the ordinary worker on the same version.
tree_provider_check_structure <- function(f, ready = c(TRUE, TRUE, TRUE)) {
    doc <- f$document
    f$workspace$get_definitions_for_uri <- function(...) doc$parse_data$definitions
    replies <- function() list(
        document_symbol_reply(1L, f$uri, f$workspace, doc, list()),
        document_symbol_reply(2L, f$uri, f$workspace, doc, list(hierarchicalDocumentSymbolSupport = TRUE)),
        document_folding_range_reply(3L, f$uri, f$workspace, doc))
    before <- replies()
    expect_identical(!vapply(before, is.null, logical(1L)), ready)
    parsed <- parse_document(f$uri, doc$content, include_xml = FALSE)
    parsed$version <- doc$version
    # Compare against independently assembled answers, even when the
    # production cache can safely transfer the previous result.
    doc$structural_snapshot <- NULL
    doc$update_parse_data(parsed)
    after <- replies()
    for (i in which(ready)) expect_identical(before[[i]]$result, after[[i]]$result)
    invisible(after)
}

test_that("Qualified completion uses a current syntax tree and the shared namespace provider", {
    f <- provider_fixture(c("public_value <- 1", "example::public"))
    doc <- f$document
    doc$did_open()
    ns <- list(package_name = "example",
        get_symbols = function(want_functs, exported_only) {
            if (want_functs) c("public_fn", if (!exported_only) "private_fn") else "public_value"
        },
        get_lazydata = function() "public_data")
    f$workspace$namespaces <- collections::dict()
    f$workspace$namespaces$set("example", ns)
    f$workspace$get_namespace <- function(name, ...) f$workspace$namespaces$get(name, NULL)
    server <- tree_provider_server(f)
    capabilities <- server$ClientCapabilities$textDocument$completion
    for (text in c("example::", "example:::pri", "example :: public_fn()")) {
        tree_provider_edit_line(doc, doc$version + 1L, 1L, text)
        col <- nchar(sub("[(][)]$", "", text))
        point <- list(row = 1L, col = col)
        params <- list(textDocument = list(uri = f$uri), position = doc$to_lsp_position(1L, col))
        server$response <- NULL
        text_document_completion(server, 1L, params)
        early <- server$response$result
        expect_gt(length(early$items), 0L)
        labels <- vapply(early$items, `[[`, character(1), "label")
        expect_identical("private_fn" %in% labels, grepl(":::", text, fixed = TRUE))
        if (identical(text, "example::")) expect_true(all(c("public_fn", "public_value", "public_data") %in% labels))
        if (endsWith(text, "()")) expect_null(early$items[[match("public_fn", labels)]]$insertText)
        expect_identical(early$items[[1L]]$data$completion_version, doc$version)
        expect_identical(early$items[[1L]]$data$completion_position, point)
        parsed <- parse_document(f$uri, doc$content, include_xml = FALSE)
        parsed$version <- doc$version
        doc$update_parse_data(parsed)
        text_document_completion(server, 2L, params)
        expect_identical(early, server$response$result)
        if (!grepl(" ", text, fixed = TRUE)) {
            expect_identical(early, completion_reply(1L, f$uri, f$workspace, doc, point, capabilities)$result)
        }
    }
})

test_that("A changed receiver waits for current binding information", {
    f <- provider_fixture(c("box <- list(old_field = 1L)", "box"))
    doc <- f$document
    doc$did_open()
    tree_provider_edit_line(doc, 2L, 0L, "box <- list(new_field = 1L)")
    tree_provider_edit_line(doc, 3L, 1L, "box$")
    server <- tree_provider_server(f)
    params <- list(textDocument = list(uri = f$uri), position = position(1L, 4L))
    text_document_completion(server, 1L, params)
    expect_null(server$response)
    expect_equal(server$pending_replies$get(f$uri)[["textDocument/completion"]]$size(), 1L)
    parsed <- parse_document(f$uri, doc$content, include_xml = FALSE)
    parsed$version <- doc$version
    doc$update_parse_data(parsed)
    text_document_completion(server, 2L, params)
    expect_identical(vapply(server$response$result$items, `[[`, character(1), "label"), "new_field")
})

test_that("an expired foreground parse defers the outline to the current analysis", {
    f <- provider_fixture(c("before <- 1", "base::me"))
    doc <- f$document
    doc$did_open()
    f$workspace$get_definitions_for_uri <- function(...) doc$parse_data$definitions
    testthat::local_mocked_bindings(tree_sitter_foreground = function(lines) {
        .Call("ls_tree_new_bounded", paste(lines, collapse = "\n"), 1024L, 0L, PACKAGE = "languageserver")
    }, .package = "languageserver")
    tree_provider_edit_line(doc, 2L, 1L, "base::mean")
    query <- function() document_symbol_reply(1L, f$uri, f$workspace, doc, list())
    expect_null(query())
    parsed <- parse_document(f$uri, doc$content, include_xml = FALSE)
    parsed$version <- doc$version
    doc$update_parse_data(parsed)
    expect_true("before" %in% vapply(query()$result, `[[`, "", "name"))
})

test_that("Outlines and folds remain current while editing a trailing standalone access", {
    content <- c("# Region ----", "outer <- function(x) {", "  inner <- function(y) y",
        "  inner(x)", "}", "# a", "# b", "base::mean", "")
    f <- provider_fixture(content)
    doc <- f$document
    doc$did_open()
    f$workspace$get_definitions_for_uri <- function(...) doc$parse_data$definitions
    results <- function() {
        list(flat = document_symbol_reply(1L, f$uri, f$workspace, doc, list()),
            tree = document_symbol_reply(2L, f$uri, f$workspace, doc, list(hierarchicalDocumentSymbolSupport = TRUE)),
            folds = document_folding_range_reply(3L, f$uri, f$workspace, doc))
    }
    for (text in c("base::", "base::sum", "obj$")) {
        tree_provider_edit_line(doc, doc$version + 1L, 7L, text)
        early <- results()
        expect_true(all(vapply(early, function(reply) !is.null(reply), logical(1))))
        early <- lapply(early, function(reply) reply$result)
        parsed <- parse_document(f$uri, doc$content, include_xml = FALSE)
        parsed$version <- doc$version
        doc$update_parse_data(parsed)
        expect_identical(early, lapply(results(), function(reply) reply$result))
    }
    tree_provider_edit_line(doc, doc$version + 1L, 7L, "changed <- base::sum")
    tree_provider_check_structure(f, c(TRUE, FALSE, TRUE))
})

test_that("Structural replies never reuse deleted bindings or changed multiline scopes", {
    for (code in list(c("old <- 1", "removed <- 2"), c("old <- 1", "continued <-", "old"))) {
        f <- provider_fixture(code)
        f$document$did_open()
        tree_provider_edit_line(f$document, 2L, as.integer(length(code) - 1L), "base::mean")
        tree_provider_check_structure(f)
    }
})

test_that("Tree-sitter member cursors preserve replacement bounds and complex access fallbacks", {
    compare_cursor <- function(code, word) {
        row <- length(code) - 1L
        col <- nchar(word)
        doc <- Document$new("file:///tree-members.R", version = 1L, content = code)
        point <- list(row = row, col = col)
        expected <- member_cursor(doc, point)
        doc$did_open()
        expect_identical(member_cursor(doc, point), expected)
    }
    prefix <- '"\U0001f34e"; '
    compare_cursor(paste0(prefix, "box $  field"), paste0(prefix, "box $  fi"))
    compare_cursor("box @  field", "box @ ")
    compare_cursor("box @  field", "box @  ")
    compare_cursor("box @  field", "box @  fi")
    compare_cursor("box$\t", "box$\t")
    compare_cursor("box$outer$inner", "box$outer$in")
    compare_cursor("box$`my field`", "box$`my f")
    compare_cursor(c("box$", "  field"), "  fi")
})

test_that("Member completion edits replace a whole name after a Unicode prefix", {
    line <- '"\U0001f34e"; box$  fiother'
    f <- provider_fixture(c("box <- list(field = 1L)", line))
    point <- list(row = 1L, col = nchar('"\U0001f34e"; box$  fi'))
    reply <- function() completion_reply(1L, f$uri, f$workspace, f$document, point, list())$result
    expected <- reply()
    f$document$did_open()
    result <- reply()
    expect_identical(result, expected)
    expect_identical(vapply(result$items, `[[`, character(1), "label"), "field")
    edit <- result$items[[1L]]$textEdit
    expect_equal(edit$range$start, position(1L, nchar('"\U0001f34e"; box$  ') + 1L))
    expect_equal(edit$range$end, position(1L, nchar(line) + 1L))
    expect_identical(edit$newText, "field")
})

test_that("Only a single complete standalone middle access can reuse the accepted structural index", {
    lines <- c("# Group ----", "outer <- function(x) {", "  x", "}",
        "stats::med", "# newest", "# end", "later <- 1")
    row <- 4L
    f <- provider_fixture(lines)
    doc <- f$document
    doc$did_open()
    f$workspace$get_definitions_for_uri <- function(...) doc$parse_data$definitions
    query <- function() {
        list(document_symbol_reply(1L, f$uri, f$workspace, doc, list()),
            document_symbol_reply(2L, f$uri, f$workspace, doc, list(hierarchicalDocumentSymbolSupport = TRUE)),
            document_folding_range_reply(3L, f$uri, f$workspace, doc))
    }
    for (text in c("stats::median", "stats :: quantile", "box$field")) {
        tree_provider_edit_line(doc, doc$version + 1L, row, text)
        before <- query()
        expect_true(all(vapply(before, function(reply) !is.null(reply), logical(1))))
        tokens <- semantic_tokens_full_reply(4L, f$uri, f$workspace, doc)
        if (text != "stats::median") expect_null(tokens)
        parsed <- parse_document(f$uri, doc$content, include_xml = FALSE)
        parsed$version <- doc$version
        doc$update_parse_data(parsed)
        expect_identical(lapply(before, function(x) x$result), lapply(query(), function(x) x$result))
        if (text == "stats::median") expect_identical(tokens$result$data, parsed$semantic_data$encoded)
    }
    tree_provider_edit_line(doc, doc$version + 1L, row, "stats::")
    expect_true(all(vapply(query(), is.null, logical(1))))
    tree_provider_edit_line(doc, doc$version + 1L, row, "stats::median")
    # Current LSP change ranges are relative to each preceding edit in a batch.
    # Only the last one below looks like a harmless change to the middle read.
    doc$apply_content_changes(doc$version + 1L, list(
        list(range = range(position(7L, 0L), position(7L, 5L)), text = "replacement"),
        list(range = range(position(row, 7L), position(row, 13L)), text = "sd")))
    tree_provider_check_structure(f)
})

test_that("A physical middle line inside an earlier multiline expression cannot stand in for a root", {
    f <- provider_fixture(c("value <-", "stats::med", "later <- 1"))
    f$document$did_open()
    tree_provider_edit_line(f$document, 2L, 1L, "stats::median")
    tree_provider_check_structure(f)
})

test_that("fresh tree structure agrees with R for Unicode, sections, comments and nested delimiters", {
    code <- c("# Outer ----", "f <- function(", "    x", ") {", "    # block", "    # group",
        "    for (", "        i in x", "    ) {", "        x[[", "          i", "        ]]",
        "    }", "}", '\u03b1 <- "apple"', "out <- list(", "  f", ")")
    f <- provider_fixture(code)
    f$document$did_open()
    f$document$parse_data <- NULL
    tree_provider_check_structure(f)
    expect_null(f$document$structural_snapshot)
    tree_provider_edit_line(f$document, 2L, 14L, '\u03b2 <- "apple"')
    result <- tree_provider_check_structure(f)
    expect_true("\u03b2" %in% vapply(result[[1L]]$result, `[[`, "", "name"))
})

test_that("R-specific parse errors, class declarations and large structural replies defer safely", {
    for (code in list(c("f <- function(x, x) x", "value <- 1"), c("value <- 1", "stats::"),
            "x <- 1 y <- 2", "f <- function() { x <- 1 y <- 2 }",
            "x <- function(a) {a + a} y <- TRUE", "f <- function() { { a + 1 b } }",
            c("#line 35", "value <- 1"), rep("value <- 1", 520L))) {
        doc <- Document$new("file:///pending.R", version = 1L, content = code)
        doc$did_open()
        expect_null(current_tree_structure(doc))
    }
    f <- provider_fixture(c('Person <- R6::R6Class("Person", public = list(run = function() 1))',
        "f <- function(x) {", "    x", "}"))
    f$document$did_open()
    f$document$parse_data <- NULL
    tree_provider_check_structure(f, c(FALSE, FALSE, TRUE))
})

test_that("large documents can reuse cached structure after a bounded body read", {
    f <- provider_fixture(c(rep("", 65536L), "outer <- function(x) {", "    x + 1L", "}"))
    doc <- f$document
    doc$did_open()
    f$workspace$get_definitions_for_uri <- function(...) doc$parse_data$definitions
    query <- function() list(
        document_folding_range_reply(1L, f$uri, f$workspace, doc),
        document_symbol_reply(2L, f$uri, f$workspace, doc, list()))
    expected <- lapply(query(), function(r) r$result)
    sizes <- integer()
    foreground <- tree_sitter_foreground
    testthat::local_mocked_bindings(tree_sitter_foreground = function(lines) {
        sizes <<- c(sizes, length(lines))
        foreground(lines)
    }, .package = "languageserver")
    tree_provider_edit_line(doc, 2L, 65537L, "    y + 12L")
    actual <- query()
    expect_true(all(!vapply(actual, is.null, logical(1L))))
    expect_identical(lapply(actual, function(r) r$result), expected)
    expect_identical(sizes, 3L)
    expect_null(doc$tree_cache)
    # A second edit without acceptance must still be compared to the trusted
    # source and cannot turn a new declaration into a harmless read.
    tree_provider_edit_line(doc, 3L, 65537L, "    inner <- function() x")
    expect_true(all(vapply(query(), is.null, logical(1))))
})

test_that("canonical structural queries need no ordinary R parser", {
    doc <- Document$new("file:///canonical.R", version = 1L, content = c(
        "a <- 1L", "f <- function(x) {", "    y <- x * 2L", "    y + a", "}"))
    doc$did_open()
    testthat::local_mocked_bindings(tree_outline_bindings = function(...) stop("unexpected R syntax fallback"),
        .package = "languageserver")
    early <- current_tree_structure(doc)
    expect_identical(names(early$definitions), c("a", "f"))
    expect_identical(early$outline_data$blocks, list(2L, 4L))
})

test_that("folding defers symbol projection and reuses only the current source version", {
    uri <- "file:///lazy-outline.R"
    lines <- c("f <- function(x) {", '  print("# literal") # real comment', "  # second", "  sum(x)", "}")
    doc <- Document$new(uri, version = 1L, content = lines)
    doc$did_open()
    ws <- list(get_parse_data = function(...) doc$parse_data,
        get_definitions_for_uri = function(...) doc$parse_data$definitions)
    calls <- 0L
    original <- tree_outline_bindings
    testthat::local_mocked_bindings(tree_outline_bindings = function(...) {
        calls <<- calls + 1L
        original(...)
    }, .package = "languageserver")

    folded <- document_folding_range_reply(1L, uri, ws, doc)
    first <- doc$structural_snapshot
    expect_identical(calls, 0L)
    expect_null(first$definitions)
    expect_identical(first$outline_data$comments$text, c("# real comment", "# second"))
    expect_identical(first$outline_data$comments$line, 2:3)
    expect_length(folded$result, 1L)
    expect_identical(document_symbol_reply(2L, uri, ws, doc, list())$result[[1L]]$name, "f")
    expect_identical(document_symbol_reply(3L, uri, ws, doc, list())$result[[1L]]$name, "f")
    expect_identical(calls, 1L)
    expect_null(first$symbol_spans)
    tree_provider_edit_line(doc, 2L, 0L, "g <- function(x) {")
    expect_identical(document_folding_range_reply(4L, uri, ws, doc)$result, folded$result)
    expect_false(identical(first, doc$structural_snapshot))
    expect_identical(document_symbol_reply(5L, uri, ws, doc, list())$result[[1L]]$name, "g")
    expect_identical(calls, 2L)
    expected <- parse_document(uri, doc$content)
    expected$version <- doc$version
    doc$structural_snapshot <- NULL
    doc$update_parse_data(expected)
    expect_identical(document_folding_range_reply(6L, uri, ws, doc)$result, folded$result)
})

test_that("larger structural requests reuse a current CST and never force a dirty one", {
    uri <- "file:///retained-outline.R"
    lines <- c(rep("", 2300L), "old <- function(x) {", "    x + 1L", "}")
    doc <- Document$new(uri, version = 1L, content = lines)
    doc$did_open()
    ws <- list(get_parse_data = function(...) doc$parse_data,
        get_definitions_for_uri = function(...) doc$parse_data$definitions)
    folds <- function() document_folding_range_reply(1L, uri, ws, doc)
    symbols <- function() document_symbol_reply(2L, uri, ws, doc, list())
    expect_null(folds())
    expect_null(doc$tree_cache)
    tree <- document_tree_session(doc, 2300L)$tree
    expect_false(.Call("ls_tree_ready", tree, PACKAGE = "languageserver"))
    expect_null(symbols())
    make_current <- function() {
        expect_true(is.matrix(.Call("ls_tree_selection", tree, c(2300L, 1L), PACKAGE = "languageserver")))
    }
    make_current()
    expect_length(folds()$result, 1L)
    expect_identical(symbols()$result[[1L]]$name, "old")
    tree_provider_edit_line(doc, 2L, 2300L, "newer <- function(x) {")
    expect_null(folds())
    expect_false(.Call("ls_tree_ready", tree, PACKAGE = "languageserver"))
    make_current()
    early <- list(folds()$result, symbols()$result)
    expect_identical(early[[2L]][[1L]]$name, "newer")
    parsed <- parse_document(uri, doc$content, include_xml = FALSE)
    parsed$version <- doc$version
    doc$structural_snapshot <- NULL
    doc$update_parse_data(parsed)
    expect_identical(early, list(folds()$result, symbols()$result))

    # A new call can require R grammar validation. Larger documents keep
    # that work behind the normal semantic readiness boundary.
    tree_provider_edit_line(doc, 3L, 2301L, "    sum(x, 1L)")
    make_current()
    expect_null(folds())
    expect_null(symbols())
})
