test_that("pending selection ranges match accepted R ranges at token boundaries", {
    lines <- c("# leading comment", "outer <- function(argument = 1L) {",
        "  inner <- function(x) x + argument", "  inner(x = pkg::f(box$field)) # comment", "}",
        'setClass("A\\nB")', paste0('"', intToUtf8(0x1F600), '"; `', intToUtf8(0x03B1), "` <- 1"),
        "for (i in x[[idx]]) fn(i)", "  ", "", "q <- NA_real_")
    doc <- Document$new("file:///pending.R", language = "r", version = 1L, content = lines)
    doc$did_open()
    parsed <- parse_document(doc$uri, lines, include_xml = FALSE)
    parsed$version <- doc$version
    query <- function(snapshot, points) {
        selection_range_reply(1L, doc$uri, list(get_parse_data = function(...) snapshot), doc, points)$result
    }
    for (row in seq_along(lines) - 1L) {
        points <- lapply(0:nchar(lines[[row + 1L]]), function(col) list(row = row, col = col))
        expect_equal(query(NULL, points), query(parsed, points), info = paste("row", row))
    }
})

test_that("selection uses the edited tree for multiple cursors in incomplete code", {
    lines <- c("fun <- function(x) {", "    x + 123", "}", "f(x)")
    doc <- Document$new("file:///edited.R", language = "r", version = 1L, content = lines)
    doc$did_open()
    points <- list(list(row = 1L, col = 9L), list(row = 3L, col = 0L))
    parsed <- parse_document(doc$uri, lines, include_xml = FALSE)
    parsed$version <- 1L
    ws <- list(get_parse_data = function(...) parsed)
    current <- function() selection_range_reply(1L, doc$uri, ws, doc, points)$result
    original <- current()
    doc$apply_content_changes(2L, list(
        list(range = range(position(1L, 8L), position(1L, 11L)), text = "45678"),
        list(range = range(position(3L, 0L), position(3L, 4L)), text = "stats::")
    ))
    result <- current()
    expect_length(result, 2L)
    expect_equal(result[[1L]]$range, range(position(1L, 8L), position(1L, 13L)))
    expect_false(identical(original[[1L]], result[[1L]]))
    expect_equal(result[[2L]]$range, range(position(3L, 0L), position(3L, 5L)))
    expect_equal(result[[2L]]$parent$range, range(position(3L, 0L), position(3L, 7L)))

    # This query edits a retained tree again while the same parse is pending.
    doc$apply_content_changes(3L, list(list(range = range(position(3L, 0L), position(3L, 7L)), text = "xy(")))
    expect_equal(current()[[2L]]$range, range(position(3L, 0L), position(3L, 2L)))
    doc$did_close()
    expect_null(current())
})

test_that("pending selection respects current cell boundaries and physical UTF-16 offsets", {
    lines <- c("outside", "```{r}", "#| label: first", "s <- 'unfinished", "```", "```{python}",
        "x + y", "```", "```{r}", paste0('"', intToUtf8(0x1F600), '"; fun(x)'), "```", "")
    doc <- Document$new("file:///pending.qmd", language = "quarto", version = 1L, content = lines)
    doc$did_open()
    positions <- list(position(0L, 2L), position(2L, 2L), position(6L, 0L),
        position(9L, 3L), position(9L, 10L), position(11L, 0L))
    points <- lapply(positions, doc$from_lsp_position)
    ws <- list(get_parse_data = function(...) NULL)
    result <- selection_range_reply(1L, doc$uri, ws, doc, points)$result
    for (i in c(1L, 2L, 3L, 6L)) expect_equal(result[[i]], list(range = range(positions[[i]], positions[[i]]), parent = NULL))
    expect_equal(result[[4L]]$range, range(position(9L, 0L), position(9L, 4L)))
    expect_equal(result[[5L]]$range, range(position(9L, 10L), position(9L, 11L)))
    expect_equal(result[[5L]]$parent$parent$range, range(position(9L, 6L), position(9L, 12L)))
})

test_that("pending ranges follow current token and block boundaries around semicolons", {
    doc <- Document$new("file:///semicolons.R", version = 1L, content = "{ x; y; }")
    doc$did_open()
    pending <- selection_range_reply(1L, doc$uri, list(get_parse_data = function(...) NULL), doc,
        list(list(row = 0L, col = 3L), list(row = 0L, col = 5L)))$result
    # R can introduce intermediate exprlist reductions ending at a trailing
    # semicolon. The pending CST supplies the terminal and enclosing block.
    block <- range(position(0L, 0L), position(0L, 9L))
    expect_equal(pending[[1L]]$range, range(position(0L, 3L), position(0L, 4L)))
    expect_equal(pending[[1L]]$parent$range, block)
    expect_equal(pending[[2L]]$range, range(position(0L, 5L), position(0L, 6L)))
    expect_equal(pending[[2L]]$parent$parent$range, block)
})
