test_that("current arithmetic reads match the worker before and after an edit", {
    uri <- "file:///current-viewport.R"
    lines <- c("first <- 1", "f <- function(arg) {", "    first + 123L", "    arg", "}")
    doc <- Document$new(uri, version = 1L, content = lines)
    doc$did_open()
    ws <- list(get_parse_data = function(uri) doc$parse_data)
    viewport <- range(position(2L, 6L), position(3L, 0L))
    wider <- range(position(0L, 0L), position(5L, 0L))
    query <- function(area) semantic_tokens_range_reply(1L, uri, ws, doc, area)$result$data
    parsed <- parse_document(uri, lines, include_xml = FALSE)
    expect_identical(query(viewport), semantic_data_for_range(parsed$semantic_data, viewport)$encoded)
    expect_null(query(wider))
    parsed$version <- 1L
    doc$update_parse_data(parsed)
    for (line in c("    arg * 9876L", "    arg + \u03b1", "    -arg + 2.5i", "   first ^ 0x30")) {
        doc$apply_content_changes(doc$version + 1L, list(list(
            range = range(position(2L, 0L), position(2L, nchar(doc$line0(2L)))), text = line)))
        expected <- parse_document(uri, doc$content, include_xml = FALSE)$semantic_data
        for (area in list(viewport, wider, range(position(3L, 0L), position(4L, 0L)))) {
            expect_identical(query(area), semantic_data_for_range(expected, area)$encoded, info = line)
        }
    }
})

test_that("semantic viewport fallback preserves scopes and unrelated token roles", {
    uri <- "file:///current-viewport.R"
    fixtures <- list(c("f <- function(x) {", "  for (x in 1:3) {", "    x + 1L", "  }", "}"),
        c("f <- function(x) {", "  function() {", "    x + 1L", "  }", "}"),
        c("f <- function(`x`) {", "    x + 1L", "}"),
        c("f <- function(x) {", "    x <- 1L", "}"),
        c("f <- function(x) {", "    x$y", "}"))
    for (lines in fixtures) {
        doc <- Document$new(uri, version = 1L, content = lines)
        doc$did_open()
        row <- length(lines) - if (length(lines) > 3L) 3L else 2L
        area <- range(position(row, 0L), position(row + 1L, 0L))
        expect_null(semantic_tree_range(doc, NULL, area))
    }
    f <- provider_fixture(c("f <- function(x) {", "   x <- 1L", "   x", "}"))
    f$document$did_open()
    f$document$apply_content_changes(2L, list(list(range = range(position(1L, 0L), position(1L, 10L)),
        text = "   x + 1L")))
    expect_null(semantic_tree_range(f$document, f$document$parse_data, range(position(0L, 0L), position(4L, 0L))))
})

test_that("a current read in a large file needs only the edited statement", {
    blank <- rep("", tree_sitter_foreground_max_lines)
    f <- provider_fixture(c(blank, "f <- function(x) {", "  x + 1L", "}"))
    doc <- f$document
    doc$did_open()
    row <- length(blank) + 1L
    doc$apply_content_changes(2L, list(list(range = range(position(row, 2L), position(row, 8L)), text = "y + 100L")))
    area <- range(position(row - 1L, 0L), position(row + 1L, 0L))
    actual <- semantic_tokens_range_reply(1L, f$uri, f$workspace, doc, area)
    expected <- parse_document(f$uri, doc$content, include_xml = FALSE)
    expect_identical(actual$result$data, semantic_data_for_range(expected$semantic_data, area)$encoded)
    expect_null(doc$tree_cache)
})

test_that("viewport answers agree with settled tokens through scope and incomplete edits", {
    uri <- "file:///viewport-scope.R"
    initial <- c("f <- function(x) {", "    x + 1L", "}")
    changes <- list(
        c(1L, "    x * 2L"),
        c(1L, "    x +"),
        c(0L, "f <- function(y) {"),
        c(1L, "    function(x) x + y"),
        c(1L, "    y * 3L"),
        c(1L, "    y <- 4L"),
        c(1L, "    y + 5L"))
    doc <- Document$new(uri, version = 1L, content = initial)
    doc$did_open()
    ws <- list(get_parse_data = function(uri) doc$parse_data)
    install <- function() {
        snapshot <- parse_document(uri, doc$content, include_xml = FALSE)
        snapshot$version <- doc$version
        doc$update_parse_data(snapshot)
        snapshot
    }
    install()
    area <- range(position(1L, 0L), position(2L, 0L))
    answered <- logical(length(changes))
    for (i in seq_along(changes)) {
        line <- as.integer(changes[[i]][[1L]])
        text <- changes[[i]][[2L]]
        doc$apply_content_changes(doc$version + 1L, list(list(
            range = range(position(line, 0L), position(line, nchar(doc$line0(line)))), text = text)))
        early <- semantic_tokens_range_reply(i, uri, ws, doc, area)
        settled <- install()
        expected <- semantic_data_for_range(settled$semantic_data, area)$encoded
        if (!is.null(early)) {
            answered[[i]] <- TRUE
            expect_identical(early$result$data, expected, info = text)
        }
        expect_identical(semantic_tokens_range_reply(i, uri, ws, doc, area)$result$data, expected, info = text)
    }
    expect_true(answered[[1L]])
    expect_false(all(answered))
})
