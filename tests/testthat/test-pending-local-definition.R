pending_definition_fixture <- function(content, row, replacement) {
    f <- provider_fixture(content)
    doc <- f$document
    doc$did_open()
    end <- doc$to_lsp_position(row, nchar(doc$line0(row)))
    doc$apply_content_changes(2L, list(list(range = range(position(row, 0L), end), text = replacement)))
    f
}

test_that("current reads select the exact local assignment or unshadowed formal", {
    content <- c("left <- 1L", "right <- 2L", "test <- function(arg) {", "    left + 100L", "}")
    for (text in c("    right + arg", "    arg + right", "    right+arg", "    arg+right")) {
        f <- pending_definition_fixture(content, 3L, text)
        doc <- f$document
        locate <- function(col) pending_local_definition(1L, f$workspace, doc, list(row = 3L, col = col))
        cols <- seq_len(nchar(text) + 1L) - 1L
        early <- lapply(cols, locate)
        expect_true(all(vapply(early[grep("[[:alpha:]]", strsplit(text, "", fixed = TRUE)[[1L]])],
            function(x) !is.null(x), logical(1))))
        current <- parse_document(f$uri, doc$content, include_xml = FALSE)
        current$version <- 2L
        doc$update_parse_data(current)
        for (i in which(!vapply(early, is.null, logical(1)))) {
            expected <- definition_reply(1L, f$uri, f$workspace, doc, list(row = 3L, col = cols[[i]]))
            expect_identical(early[[i]]$result, expected$result, info = paste(text, cols[[i]]))
        }
    }
})

test_that("Definition waits when current syntax or source binding is ambiguous", {
    current <- function(content, row, replacement, col = 2L) {
        f <- pending_definition_fixture(content, row, replacement)
        pending_local_definition(1L, f$workspace, f$document, list(row = row, col = col))
    }
    for (intervening in c("a <- 2L", "a[1] <- 3", "assign('a', 4)", "a <<- 3", "remove(a)",
            "with(df, a)", "if (a) a <- 2L", "g <- function() { a <- 3 }")) {
        expect_null(current(c("a <- 1L", intervening, "b + 1L"), 2L, "  a + 2L"))
    }
    for (text in c("  foo()", "  a$x", "  a <- 4", "  function(x) x")) {
        expect_null(current(c("a <- 1L", "b + 1L"), 1L, text))
    }
    expect_null(current(c("f <- function(a) {", " a <- 2L", " a", "}"), 2L, "  a + 2L"))
    expect_null(current(c("f <- function(a) {", " g <- function(a) {", "  a", " }", "}"), 2L, "  a + 2L"))
    expect_null(current(c("a <- 1L", "value <-", " b + 1L"), 2L, "  a + 2L"))
    f <- pending_definition_fixture(c("a <- 1L", "b + 1L"), 1L, "  a + 2L")
    f$workspace$documents$set("file:///other.R", Document$new("file:///other.R", content = "a <- 42"))
    expect_null(pending_local_definition(1L, f$workspace, f$document, list(row = 1L, col = 2L)))
    f$workspace$documents$remove("file:///other.R")
    previous <- f$document$parse_data
    attr(previous$navigation_data, "simple_bindings") <- NULL
    expect_null(pending_local_definition(1L, f$workspace, f$document, list(row = 1L, col = 2L)))
})

test_that("local Definition uses current Unicode spans and rejects obsolete source contexts", {
    f <- pending_definition_fixture(c("\u03b2 <- TRUE", "f <- function(\u03b1) {", "    a + 1L", "}"),
        2L, "    \u03b1 + \u03b2")
    doc <- f$document
    at <- function(col) pending_local_definition(1L, f$workspace, doc, list(row = 2L, col = col))
    f$workspace$documents$set("file:///peer.R", Document$new("file:///peer.R", content = "x <- 1"))
    formal <- at(4L)
    expect_equal(formal$result$range, range(position(1L, 14L), position(1L, 15L)))
    expect_null(at(8L))
    f$workspace$documents$remove("file:///peer.R")
    f$workspace$index <- list(enabled = TRUE, discovering = TRUE)
    expect_null(at(8L))
    f$workspace$index <- NULL
    expect_equal(at(8L)$result$range, range(position(0L, 0L), position(0L, 9L)))
    doc$apply_content_changes(3L, list(list(range = range(position(0L, 0L), position(0L, 1L)), text = "new")))
    expect_null(at(8L))
})
test_that("embedded Definition resolves a current formal without parsing dirty peers", {
    client <- embedded_client()
    uri <- "untitled:formal"
    peer <- "untitled:other"
    client$open(uri, "f <- function(arg) {\n  first + 1L\n}")
    client$ask("hover", uri, 0L, 15L)
    client$open(peer, "another <- 0")
    edit_range <- list(start = list(line = 1L, character = 2L), end = list(line = 1L, character = 7L))
    client$change(uri, 2L, list(list(range = edit_range, text = "arg")))
    local_mocked_bindings(parse_document = function(...) stop("unnecessary semantic parse"))
    reply <- client$ask("definition", uri, 1L, 3L)
    expect_null(reply$error)
    expect_identical(reply$result$uri, uri)
    expect_equal(reply$result$range$start, list(line = 0L, character = 14L))
})

test_that("plain-value shortcuts share the same scalar RHS boundary", {
    code <- c("number <- 1L", 'text <- "abc"', "empty <- NULL", "alias <- number",
        "signed <- -1L", "computed <- 1L + 2L", "invoked <- identity(1L)")
    f <- provider_fixture(code)
    parsed <- f$document$parse_data
    syntax <- parsed$syntax_data
    nav <- parsed$navigation_data
    names <- syntax$text[nav$name]
    rhs <- function(name) nav$value[[match(name, names)]]
    actual <- vapply(names, function(name) class_literal_row(syntax, rhs(name)), integer(1L))
    expect_identical(unname(syntax$token[actual[actual > 0L]]), c("NUM_CONST", "STR_CONST", "NULL_CONST"))
    expect_identical(names[actual == 0L], c("alias", "signed", "computed", "invoked"))
    expect_identical(class_literal_row(syntax, rhs("alias"), "SYMBOL"), syntax_children(syntax, rhs("alias"))[[1L]])
})
