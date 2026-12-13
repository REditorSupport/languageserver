test_that("foreground deadlines and byte limits decline syntax queries safely", {
    bounded <- function(text, bytes, ms) .Call("ls_tree_new_bounded", text, bytes, ms, PACKAGE = "languageserver")
    query <- function(tree) .Call("ls_tree_cursor", tree, c(0L, 8L), PACKAGE = "languageserver")
    expect_null(bounded("base::sum", 8L, 25L))
    expired <- bounded("base::sum", 100L, 0L)
    expect_null(query(expired))
    expect_null(query(expired))
    tree <- bounded("base::sum", 9L, 1000L)
    expect_identical(query(tree)$prefix, "su")
    expect_false(.Call("ls_tree_edit", tree, c(0L, 9L), c(0L, 9L), "x", PACKAGE = "languageserver"))
    expect_identical(query(tree)$prefix, "su")

    # A chunk boundary inside a multibyte character must preserve byte columns.
    text <- paste0("#", strrep(" ", 16382L), "\u00e9\nbase::sum")
    split <- bounded(text, 32768L, 1000L)
    expect_identical(.Call("ls_tree_cursor", split, c(1L, 8L), PACKAGE = "languageserver")$prefix, "su")
})

test_that("native syntax queries distinguish receivers, source text and statement owners", {
    tree <- function(x) .Call("ls_tree_new", x, PACKAGE = "languageserver")
    cursor <- function(x, row, byte) {
        .Call("ls_tree_cursor", x, as.integer(c(row, byte)), PACKAGE = "languageserver")
    }
    gap <- function(x, row) .Call("ls_tree_gap", x, as.integer(row), PACKAGE = "languageserver")

    x <- tree("base::median\nf <- function() {\n  box@\n}\n")
    expect_identical(cursor(x, 0, 8), list(receiver = "base", operator = "::",
            prefix = "me", standalone = TRUE))
    expect_identical(cursor(x, 2, 6), list(receiver = "box", operator = "@",
            prefix = "", standalone = FALSE, operator_col = 5L, name_start = 6L, name_end = 6L))
    member <- tree('"\U0001f34e"; box$  \u00e9field')
    expect_identical(cursor(member, 0, 13)[c("operator_col", "name_start", "name_end")],
        list(operator_col = 8L, name_start = 10L, name_end = 10L))
    expect_identical(cursor(member, 0, 17)[c("prefix", "operator_col", "name_start", "name_end")],
        list(prefix = "\u00e9f", operator_col = 8L, name_start = 11L, name_end = 17L))
    expect_identical(gap(x, 2), "braced_expression")
    expect_null(gap(x, 0))
    expect_identical(gap(tree("  base:::  "), 0), "program")
    expect_null(gap(tree("use(base::)"), 0))
    expect_null(gap(tree("box$ # note"), 0))
    expect_null(gap(tree("f <- function() {\nbox$"), 1))

    for (line in c("f()$name", "a$b$c", "`a`$name", "# base::a", '"base::a')) {
        expect_null(cursor(tree(line), 0, nchar(line, type = "bytes")))
    }
    expect_null(cursor(tree('x <- "base::x"'), 0, 13))
    expect_null(cursor(tree("base::x # note"), 0, 10))
    expect_false(cursor(tree("f(base::x"), 0, 9)$standalone)
})

test_that("edits update retained trees across rows, Unicode and unparsed versions", {
    new <- function(text) .Call("ls_tree_new", text, PACKAGE = "languageserver")
    edit <- function(x, from, to, replacement) {
        .Call("ls_tree_edit", x, as.integer(from), as.integer(to), replacement, PACKAGE = "languageserver")
    }
    cursor <- function(x, row, byte) {
        .Call("ls_tree_cursor", x, as.integer(c(row, byte)), PACKAGE = "languageserver")
    }

    prefix <- '"\U0001f34e"; '
    line <- paste0(prefix, "foo::bar")
    start <- nchar(prefix, type = "bytes")
    x <- new(paste("r", line, "end", sep = "\n"))
    expect_identical(cursor(x, 1, start + 8)$prefix, "bar")
    # Reject the middle of a UTF-8 code point, a reversed range and out-of-buffer coordinates.
    expect_false(edit(x, c(1, 2), c(1, 3), "oops"))
    expect_false(edit(x, c(1, start), c(0, 0), "oops"))
    expect_false(edit(x, c(0, 2), c(0, 2), "oops"))
    expect_false(edit(x, c(3, 0), c(3, 0), "oops"))
    expect_identical(cursor(x, 1, start + 8)$receiver, "foo")
    # Several edits arrive before the next tree query. Every edit uses the previous edit's rows.
    expect_true(edit(x, c(0, 1), c(1, start), "enamed\nx\n"))
    expect_true(edit(x, c(2, 0), c(2, 3), "stats"))
    expect_true(edit(x, c(2, 7), c(2, 10), ""))
    expected <- new("renamed\nx\nstats::\nend")
    expect_identical(cursor(x, 2, 7), cursor(expected, 2, 7))
    expect_identical(.Call("ls_tree_gap", x, 2L, PACKAGE = "languageserver"), "program")
    expect_true(edit(x, c(0, 0), c(3, 3), ""))
    expect_null(cursor(x, 0, 0))
    expect_true(edit(x, c(0, 0), c(0, 0), "\u00e9$\u00e9"))
    expect_identical(cursor(x, 0, 5), cursor(new("\u00e9$\u00e9"), 0, 5))
    expect_null(cursor(x, 0, 4))
})

test_that("serialized native syntax state cannot reuse pointers from another process", {
    tree <- .Call("ls_tree_new", "base::", PACKAGE = "languageserver")
    stale <- unserialize(serialize(tree, NULL))
    expect_null(.Call("ls_tree_cursor", stale, c(0L, 6L), PACKAGE = "languageserver"))
    expect_false(.Call("ls_tree_edit", stale, c(0L, 0L), c(0L, 0L), "x", PACKAGE = "languageserver"))
    expect_null(.Call("ls_tree_gap", new("externalptr"), 0L, PACKAGE = "languageserver"))
    expect_null(.Call("ls_tree_release", tree, PACKAGE = "languageserver"))
    expect_null(.Call("ls_tree_release", tree, PACKAGE = "languageserver"))
    expect_null(.Call("ls_tree_gap", tree, 0L, PACKAGE = "languageserver"))
})
