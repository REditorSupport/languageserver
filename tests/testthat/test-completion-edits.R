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

test_that("Completion uses the ordinary token range with an older native lexer", {
    testthat::local_mocked_bindings(
        document_open_bracket = function(...) list(c(-1L, -1L), " "),
        .package = "languageserver"
    )
    document <- Document$new("file:///edits.R", "r", 1L, "x %>% is.number")
    point <- list(row = 0L, col = 12L)
    items <- completion_token_edits(list(list(label = "is.numeric")), document, point,
        completion_token(document, point), list(completionItem = list(insertReplaceSupport = TRUE)))
    insert <- range(position(0L, 6L), position(0L, 12L))
    replace <- range(position(0L, 6L), position(0L, 15L))
    expect_equal(items[[1L]]$textEdit, list(newText = "is.numeric", insert = insert, replace = replace))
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
        list("r\"(a\"b)\"; x <- %in|", "%in%", "r\"(a\"b)\"; x <- `%in%`"),
        # These percent signs do not open an operator at the cursor.
        list("x%%is.num|", "is.numeric", "x%%is.numeric"),
        list("x %in%is.num|", "is.numeric", "x %in%is.numeric"),
        list("`a%`;is.num|", "is.numeric", "`a%`;is.numeric"),
        list("'50%';is.num|", "is.numeric", "'50%';is.numeric"),
        list("# 50%is.num|", "is.numeric", "# 50%is.numeric"),
        list("r'(a'%)';is.num|", "is.numeric", "r'(a'%)';is.numeric"),
        list("r\"(a\"%b)\"; x %%is.num|", "is.numeric", "r\"(a\"%b)\"; x %%is.numeric"),
        list("R'--[a]-'%]--'; x %%is.num|", "is.numeric", "R'--[a]-'%]--'; x %%is.numeric")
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
})

test_that("Replacing an operator includes its closing percent sign", {
    skip_on_cran()
    client <- language_client(capabilities = completion_edit_capabilities(TRUE))
    cases <- list(
        list("x <- %in|%", "x <- `%in%`%", "x <- `%in%`"),
        list("x <- %in|side%", "x <- `%in%`side%", "x <- `%in%`"),
        list("x <- %in|-foo%", "x <- `%in%`-foo%", "x <- `%in%`"),
        list("x <- %in|+a.b>%", "x <- `%in%`+a.b>%", "x <- `%in%`"),
        # These percent signs belong to other code.
        list("x <- %in|-foo", "x <- `%in%`-foo", "x <- `%in%`-foo"),
        list("x <- %in| y %% 2", "x <- `%in%` y %% 2", "x <- `%in%` y %% 2"),
        list("f(%in|)%>%g", "f(`%in%`)%>%g", "f(`%in%`)%>%g"),
        list("f(%in|,'50%')", "f(`%in%`,'50%')", "f(`%in%`,'50%')")
    )
    for (fileext in c(".R", ".Rmd")) {
        for (case in cases) {
            item <- completion_edit_item(client, case[[1L]], "%in%", fileext)
            info <- paste(case[[1L]], fileext)
            expect_identical(completion_edit_result(case[[1L]], item), case[[2L]], info = info)
            expect_identical(completion_edit_result(case[[1L]], item, replace = TRUE), case[[3L]], info = info)
        }
    }
})

test_that("Completing an operator accounts for strings from earlier lines", {
    operator <- function(..., fileext = ".R") {
        lines <- c(...)
        row <- grep("|", lines, fixed = TRUE) - 1L
        col <- regexpr("|", lines[[row + 1L]], fixed = TRUE)[[1L]] - 1L
        lines <- sub("|", "", lines, fixed = TRUE)
        document <- Document$new(paste0("file:///edits", fileext), if (fileext == ".R") "r" else "rmd", 1L, lines)
        completion_operator(document, list(row = row, col = col))
    }
    expect_null(operator("cat('It is", "50%is.num|"))
    expect_null(operator("cat(\"It is", "50%is.num|"))
    expect_null(operator("cat('It is", "50%'); x %%is.num|"))
    expect_null(operator("cat(r\"(a\"", "50%)\"); x %%is.num|"))
    expect_identical(operator("cat('It is", "50%'); x %in|"), c(9L, NA))
    # R reads `#` as part of an unfinished operator.
    expect_identical(operator("x %#in|"), c(2L, NA))
    expect_null(operator("x %#in y|"))
    # Quotes in comments and, in R Markdown, outside the chunk do not open a string.
    expect_identical(operator("# It's", "x %in|"), c(2L, NA))
    expect_identical(operator("It's", "```{r}", "x %in|-foo%", "```", fileext = ".Rmd"), c(2L, 10L))
})

test_that("Completions that contain a space are inserted in full", {
    skip_on_cran()
    cases <- list(
        list("data.frame(check.n|)", "check.names", "check.names = ", "data.frame(check.names = )"),
        list("f <- function(x = c('one way', 'b')) x; f(on|)", "one way", "\"one way\"",
            "f <- function(x = c('one way', 'b')) x; f(\"one way\")"),
        list("`my var` <- 1; my|", "my var", "`my var`", "`my var` <- 1; `my var`"),
        list("f <- function(`my arg`) 1; f(my|)", "`my arg`", "`my arg` = ", "f <- function(`my arg`) 1; f(`my arg` = )")
    )
    for (insert_replace in c(FALSE, TRUE)) {
        client <- language_client(capabilities = completion_edit_capabilities(insert_replace))
        for (case in cases) {
            item <- completion_edit_item(client, case[[1L]], case[[2L]], ".Rmd")
            expect_identical(item$insertText, case[[3L]], info = case[[1L]])
            # Neovim before 0.12 would insert a plain edit only up to the first space.
            expect_identical("textEdit" %in% names(item), insert_replace, info = case[[1L]])
            if (insert_replace) expect_identical(completion_edit_result(case[[1L]], item), case[[4L]], info = case[[1L]])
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
