test_that("pull diagnostics distinguish chunk boundaries with identical projected R text", {
    e <- embedded_client()
    uri <- "untitled:chunks.Rmd"
    together <- c("~~~{r}", "x <- (", "", "", "", "1)", "~~~")
    e$open(uri, paste(together, collapse = "\n"), language = "rmd")
    valid <- e$ask("diagnostic", uri)$result
    expect_identical(valid$items, list())

    apart <- together
    apart[3:5] <- c("~~~", "Prose", "~~~{r}")
    e$change(uri, 2L, list(list(text = paste(apart, collapse = "\n"))))
    report <- e$ask("diagnostic", uri, previousResultId = valid$resultId)$result
    expect_identical(report$kind, "full")
    expect_length(report$items, 2L)
    expect_identical(report$items[[1L]]$range$start, list(line = 1L, character = 6L))
    expect_identical(report$items[[2L]]$range$start, list(line = 5L, character = 1L))
    expect_identical(e$ask("diagnostic", uri, previousResultId = report$resultId)$result$kind, "unchanged")
})

test_that("pull diagnostics lint valid sibling chunks and preserve physical ranges", {
    skip_if_not_installed("lintr")
    e <- embedded_client()
    uri <- "untitled:chunks.qmd"
    lines <- c("~~~{r}", "x <- (", "~~~", "~~~{python}", ")", "~~~",
        "~~~{r}", "#| label: ok", "x <- (", "#| echo: false", "1)", '"\U0001f600"; y<-1', "~~~")
    e$open(uri, paste(lines, collapse = "\n"), language = "quarto")
    items <- e$ask("diagnostic", uri)$result$items
    expect_identical(vapply(items, "[[", "", "source"), c("R", "lintr"))
    expect_identical(items[[2L]]$range$start, list(line = 11L, character = 7L))
    expect_identical(items[[2L]]$range$end, list(line = 11L, character = 9L))
    e$change(uri, 2L, list(list(text = "Prose only")))
    expect_identical(e$ask("diagnostic", uri)$result$items, list())
})

test_that("structured syntax errors report the duplicate formal in UTF-16", {
    withr::local_envvar(LANGUAGE = "en")
    e <- embedded_client()
    uri <- "untitled:duplicate.R"
    text <- c("other <- 1", '"\U0001f600";\tx <- function(a,a) {}')
    e$open(uri, paste(text, collapse = "\n"))
    fault <- e$ask("diagnostic", uri)$result$items[[1L]]
    expect_identical(fault$source, "R")
    expect_false(grepl("<text>:", fault$message, fixed = TRUE))
    column <- if (getRversion() >= "4.3.0") 22L else 0L
    expect_identical(fault$range$start, list(line = 1L, character = column))
    expect_identical(fault$range$end, list(line = 1L, character = column + 1L))
})

test_that("syntax errors without structured coordinates can place the location at either end", {
    text <- c("a <- 1", "x <- function(a,a) {}")
    doc <- Document$new("untitled:script.R", "r", 1L, text)
    for (message in c("<text>:2:17: repeated formal", "repeated formal (<text>:2:17)")) {
        fault <- embedded_syntax_diagnostic(simpleError(message), doc, text, 0L)
        expect_equal(fault$range$start, position(1L, 16L))
        expect_identical(fault$message, "repeated formal")
    }
    legacy <- embedded_syntax_diagnostic(simpleError("repeated formal on line 2"), doc, text, 0L)
    expect_equal(legacy$range$start, position(1L, 0L))
})

test_that("full formatting skips failed chunks and returns valid sibling text edits", {
    skip_if_not_installed("styler")
    withr::local_options(styler.cache_name = NULL)
    e <- embedded_client()
    uri <- "untitled:format.Rmd"
    invalid <- c("~~~{r}", "x <- (1 +", "a <- 2", "~~~")
    e$open(uri, paste(invalid, collapse = "\n"), language = "rmd")
    format <- function() e$ask("formatting", uri, options = list(tabSize = 2L, insertSpaces = TRUE))$result
    expect_identical(format(), list())
    text <- c(invalid, "Text", "~~~{r}", "y<-3", "z<-4", "~~~")
    e$change(uri, 2L, list(list(text = paste(text, collapse = "\n"))))
    edits <- format()
    expect_length(edits, 1L)
    expect_identical(edits[[1L]]$newText, "y <- 3\nz <- 4")
    expect_identical(edits[[1L]]$range$start, list(line = 6L, character = 0L))
    expect_identical(edits[[1L]]$range$end, list(line = 7L, character = 4L))
})
