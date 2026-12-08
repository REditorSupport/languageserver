completion_edit_capabilities <- function(insert_replace = FALSE) {
    item <- list(insertReplaceSupport = insert_replace)
    list(textDocument = list(completion = list(completionItem = item)))
}

# Complete at `|` and return the item, ignoring words found in the document
completion_edit_item <- function(client, line, label, fileext) {
    file <- withr::local_tempfile(fileext = fileext)
    col <- regexpr("|", line, fixed = TRUE)[[1L]] - 1L
    line <- sub("|", "", line, fixed = TRUE)
    chunk <- if (fileext == ".Rmd") c("```{r}", line, "```") else line
    writeLines(chunk, file)
    client %>% did_open(file)
    result <- client %>% respond_completion(file, c(match(line, chunk) - 1L, col),
        retry_when = function(result) !label %in% vapply(result$items, `[[`, "", "label"))
    Filter(function(item) item$label == label && item$kind != CompletionItemKind$Text, result$items)[[1L]]
}

test_that("Completion replaces the whole name before the cursor", {
    skip_on_cran()
    client <- language_client(capabilities = completion_edit_capabilities())
    cases <- list(
        list("is.num|", "is.numeric", 0L, 6L),
        list(".Mac|", ".Machine", 0L, 4L),
        list("as.data.fr|", "as.data.frame", 0L, 10L),
        list("x-is.num|", "is.numeric", 2L, 8L),
        list("!is.num|", "is.numeric", 1L, 7L),
        list("stats::as.form|", "as.formula", 7L, 14L),
        list("data.frame(check.n|)", "check.names", 11L, 18L),
        list("lappl|", "lapply", 0L, 5L)
    )
    for (fileext in c(".R", ".Rmd")) {
        row <- if (fileext == ".Rmd") 1L else 0L
        for (case in cases) {
            item <- completion_edit_item(client, case[[1L]], case[[2L]], fileext)
            info <- paste(case[[1L]], fileext)
            expect_equal(item$textEdit$range, list(
                start = list(line = row, character = case[[3L]]),
                end = list(line = row, character = case[[4L]])), info = info)
            expect_equal(item$textEdit$newText,
                if (is.null(item$insertText)) item$label else item$insertText, info = info)
        }
    }
})

test_that("Completion in a name offers to keep or replace the rest of it", {
    skip_on_cran()
    for (insert_replace in c(FALSE, TRUE)) {
        client <- language_client(capabilities = completion_edit_capabilities(insert_replace))
        edit <- completion_edit_item(client, "is.num|ber(x)", "is.numeric", ".Rmd")$textEdit
        insert <- list(start = list(line = 1L, character = 0L), end = list(line = 1L, character = 6L))
        if (insert_replace) {
            expect_equal(edit$insert, insert)
            expect_equal(edit$replace, list(start = insert$start, end = list(line = 1L, character = 9L)))
            expect_null(edit$range)
        } else {
            expect_equal(edit$range, insert)
        }
    }
})

test_that("Completion without a name before the cursor has no edit", {
    skip_on_cran()
    client <- language_client(capabilities = completion_edit_capabilities())
    # A JSON null edit makes VS Code discard the entire completion list.
    expect_false("textEdit" %in% names(completion_edit_item(client, "stats::|", "as.formula", ".Rmd")))
    expect_false("textEdit" %in% names(completion_edit_item(client, "data.frame(|)", "check.names", ".Rmd")))
})

test_that("Completion edits count columns in UTF-16 code units", {
    document <- Document$new("file:///edits.R", "r", 1L, "'\U1F600'; is.number")
    edits <- function(insert_replace) {
        completion_token_edits(list(list(label = "is.numeric")), document, list(row = 0L, col = 11L),
            list(token = "is.num"), list(completionItem = list(insertReplaceSupport = insert_replace)))[[1L]]$textEdit
    }
    insert <- range(position(0L, 6L), position(0L, 12L))
    expect_equal(edits(FALSE), text_edit(insert, "is.numeric"))
    replace <- range(position(0L, 6L), position(0L, 15L))
    expect_equal(edits(TRUE), list(newText = "is.numeric", insert = insert, replace = replace))
})
