test_that("document trees follow sequential UTF-16 edits and full replacements", {
    text <- "'\U0001f600'; base::ma"
    doc <- Document$new("file:///tree.R", version = 1L, content = text)
    cursor <- function(row) {
        document_tree_access(doc, list(row = row, col = nchar(doc$line0(row))))
    }
    expect_null(cursor(0L))
    doc$did_open()
    expect_identical(cursor(0L)$prefix, "ma")
    original <- doc$tree_cache$trees[["0"]]
    # LSP counts the emoji as two UTF-16 units. Use the actual wire offsets:
    # TRE match positions after a supplementary character vary on Windows.
    expect_equal(doc$from_lsp_position(position(0L, 6L))$col, 5L)
    expect_equal(doc$to_lsp_position(0L, 9L), position(0L, 10L))
    doc$apply_content_changes(2L, list(
        list(range = range(position(0L, 6L), position(0L, 10L)), text = "utils"),
        list(range = range(position(0L, 15L), position(0L, 15L)), text = "p\r\nbox@")))
    expect_identical(doc$content, c("'\U0001f600'; utils::map", "box@"))
    expect_identical(cursor(0L)$receiver, "utils")
    expect_identical(cursor(0L)$prefix, "map")
    expect_identical(cursor(1L)$operator, "@")
    expect_identical(doc$tree_cache$trees[["0"]], original)

    doc$set_content(2L, "stats::")
    expect_null(doc$tree_cache)
    expect_null(.Call("ls_tree_cursor", original, c(1L, 4L), PACKAGE = "languageserver"))
    expect_true(document_tree_gap(doc, 0L, top_level = TRUE))
    expect_false(identical(doc$tree_cache$trees[["0"]], original))
    reopened <- doc$tree_cache$trees[["0"]]
    doc$did_close()
    expect_null(doc$tree_cache)
    expect_null(.Call("ls_tree_gap", reopened, 0L, PACKAGE = "languageserver"))
    expect_false(document_tree_gap(doc, 0L))
    doc$did_open()
    expect_identical(cursor(0L)$receiver, "stats")
})

test_that("cloned snapshots never mutate the live document's syntax", {
    live <- Document$new("file:///clone.R", content = "old::")
    live$did_open()
    expect_true(document_tree_gap(live, 0L))
    tree <- live$tree_cache$trees[["0"]]
    snapshot <- live$clone(deep = FALSE)
    snapshot$apply_content_changes(2L, list(list(
        range = range(position(0L, 0L), position(0L, 3L)), text = "new")))
    access <- function(doc) document_tree_access(doc, list(row = 0L, col = 5L))$receiver
    expect_identical(access(snapshot), "new")
    expect_identical(access(live), "old")
    expect_identical(live$tree_cache$trees[["0"]], tree)
})

test_that("only actual standalone edit gaps are passed to the worker", {
    doc <- Document$new("file:///gaps.R", version = 1L,
        content = c("f <- function() {", "base", "}", "other"))
    doc$did_open()
    append_at <- function(row, text) {
        end <- doc$to_lsp_position(row, nchar(doc$line0(row)))
        doc$apply_content_changes(doc$version + 1L, list(list(range = range(end, end), text = text)))
    }
    append_at(3L, "1")
    expect_null(document_tree_edit_gap(doc))
    expect_null(doc$tree_cache)
    parsed <- parse_document(doc$uri, doc$content, include_xml = FALSE)
    parsed$version <- doc$version
    doc$update_parse_data(parsed)
    append_at(1L, "::")
    expect_identical(document_tree_edit_gap(doc), 1L)
    expect_false(document_tree_gap(doc, 1L, top_level = TRUE))
    append_at(1L, "mean")
    expect_null(document_tree_edit_gap(doc))
    doc$set_content(doc$version, "stats::")
    expect_null(document_tree_edit_gap(doc))
})

test_that("literate trees isolate cells and follow shifted fences and options", {
    lines <- c("~~~{r}", "#| label: one", "'unfinished", "~~~", "~~~{python}", "x$", "~~~",
        "~~~{r}", "stats::", "~~~")
    doc <- Document$new("file:///cells.qmd", version = 1L, content = lines)
    doc$did_open()
    cursor <- function(row) document_tree_access(doc, list(row = row, col = nchar(doc$line0(row))))
    expect_null(cursor(5L))
    expect_null(cursor(1L))
    expect_null(doc$tree_cache)
    expect_true(document_tree_gap(doc, 8L, top_level = TRUE))
    cell <- doc$tree_cache$trees[["8"]]
    expect_null(cursor(2L))

    doc$apply_content_changes(2L, list(list(
        range = range(position(2L, 0L), position(2L, 0L)), text = "# comment\n")))
    expect_true(document_tree_gap(doc, 9L, top_level = TRUE))
    expect_identical(doc$tree_cache$trees[["9"]], cell)

    doc$apply_content_changes(3L, list(list(
        range = range(position(9L, 7L), position(9L, 7L)), text = "mean\r\nutils::")))
    expect_identical(cursor(9L)$prefix, "mean")
    expect_true(document_tree_gap(doc, 10L, top_level = TRUE))
    expect_identical(doc$tree_cache$trees[["9"]], cell)

    doc$apply_content_changes(4L, list(list(
        range = range(position(8L, 0L), position(8L, 6L)), text = "~~~{python}")))
    expect_null(cursor(10L))
    expect_null(doc$tree_cache$trees[["9"]])
    expect_null(.Call("ls_tree_gap", cell, 1L, PACKAGE = "languageserver"))
})

test_that("oversized open files can regain foreground syntax after shrinking", {
    expect_null(tree_sitter_foreground(rep("", 65537L)))
    doc <- Document$new("file:///large.R", version = 1L, content = c("base::sum", strrep(" ", 1048577L)))
    doc$did_open()
    point <- list(row = 0L, col = 8L)
    expect_null(document_tree_access(doc, point))
    expect_identical(doc$tree_cache$trees[["0"]], FALSE)
    expect_null(document_tree_access(doc, point))
    doc$apply_content_changes(2L, list(list(range = range(position(1L, 0L), position(1L, 1048577L)), text = "")))
    expect_identical(document_tree_access(doc, point)$prefix, "su")
    retained <- doc$tree_cache$trees[["0"]]
    edit <- list(range = range(position(1L, 0L), position(1L, 0L)), text = strrep("\n", 65536L))
    doc$apply_content_changes(3L, list(edit))
    expect_null(document_tree_access(doc, point))
    expect_null(.Call("ls_tree_cursor", retained, c(0L, 8L), PACKAGE = "languageserver"))
})
