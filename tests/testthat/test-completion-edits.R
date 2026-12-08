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

# The line with the item accepted at `|`, keeping or replacing the text after the cursor
completion_edit_result <- function(line, item, replace = FALSE) {
    edit <- item$textEdit
    range <- if (!is.null(edit$range)) edit$range else if (replace) edit$replace else edit$insert
    line <- sub("|", "", line, fixed = TRUE)
    paste0(substr(line, 1L, range$start$character), edit$newText, substring(line, range$end$character + 1L))
}

test_that("Completing an operator replaces its opening percent sign", {
    skip_on_cran()
    cases <- list(
        list("x <- %in|", "%in%", "x <- `%in%`"),
        list("x <- 'a%' %in|", "%in%", "x <- 'a%' `%in%`"),
        list("x %in% y %in|", "%in%", "x %in% y `%in%`"),
        # These percent signs do not open an operator at the cursor.
        list("x%%is.num|", "is.numeric", "x%%is.numeric"),
        list("x %in%is.num|", "is.numeric", "x %in%is.numeric"),
        list("`a%`;is.num|", "is.numeric", "`a%`;is.numeric"),
        list("'50%';is.num|", "is.numeric", "'50%';is.numeric"),
        list("r'(a'%)';is.num|", "is.numeric", "r'(a'%)';is.numeric")
    )
    for (insert_replace in c(FALSE, TRUE)) {
        client <- language_client(capabilities = completion_edit_capabilities(insert_replace))
        for (fileext in c(".R", ".Rmd")) {
            for (case in cases) {
                item <- completion_edit_item(client, case[[1L]], case[[2L]], fileext)
                expect_identical(completion_edit_result(case[[1L]], item), case[[3L]], info = paste(case[[1L]], fileext))
            }
        }
    }
    item <- completion_edit_item(client, "x <- %in|%", "%in%", ".R")
    expect_identical(completion_edit_result("x <- %in|%", item), "x <- `%in%`%")
    expect_identical(completion_edit_result("x <- %in|%", item, replace = TRUE), "x <- `%in%`")
})

test_that("Completing an argument name keeps the spaces around the equals sign", {
    skip_on_cran()
    complete <- function(insert_replace) {
        client <- language_client(capabilities = completion_edit_capabilities(insert_replace))
        completion_edit_item(client, "data.frame(check.n|)", "check.names", ".Rmd")
    }
    # Neovim before 0.12 would insert a plain edit only up to the first space.
    item <- complete(FALSE)
    expect_false("textEdit" %in% names(item))
    expect_identical(item$insertText, "check.names = ")
    expect_identical(completion_edit_result("data.frame(check.n|)", complete(TRUE)), "data.frame(check.names = )")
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
