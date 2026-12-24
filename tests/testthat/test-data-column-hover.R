test_that("Hover previews the same constructor field as Go to Definition", {
    lines <- c("score <- 99L", "df <- data.frame(score = 1:3, other = 42)",
        "with(df, score)", "subset(df, score > 0)", "dplyr::filter(df, score > 0)",
        "DT <- data.table::data.table(score = 4L)", "DT[, score]",
        "dplyr::filter(tibble::tibble(score = 5L), .data$score > .env$score)")
    f <- provider_fixture(lines)
    check <- function(line, col, source, text) {
        p <- list(row = line, col = col)
        hover <- hover_reply(1L, f$uri, f$workspace, f$document, p)$result
        definition <- definition_reply(1L, f$uri, f$workspace, f$document, p)$result
        expect_identical(hover$contents, sprintf("```r\n%s\n```", text))
        expect_equal(hover$range, range(position(line, col), position(line, col + 5L)))
        expect_equal(definition$range$start, source)
    }
    check(2L, 9L, position(1L, 17L), "score = 1:3")
    check(3L, 11L, position(1L, 17L), "score = 1:3")
    check(4L, 18L, position(1L, 17L), "score = 1:3")
    check(6L, 5L, position(5L, 29L), "score = 4L")
    check(7L, 48L, position(7L, 29L), "score = 5L")
    check(7L, 61L, position(0L, 0L), "score <- 99L")
})

test_that("data-mask hover respects UTF-16, backticks and explicit lexical scope", {
    f <- provider_fixture(c("`my name` <- 4", "d <- tibble::tibble(`my name` = 2)",
            "'\U0001f600'; dplyr::filter(d, .data$`my name` > .env$`my name`)"))
    for (i in 1:2) {
        col <- c(29L, 46L)[[i]]
        result <- hover_reply(1L, f$uri, f$workspace, f$document, list(row = 2L, col = col + 2L))$result
        expect_equal(result$range, range(position(2L, col), position(2L, col + 9L)))
        expect_match(result$contents, c("`my name` = 2", "`my name` <- 4")[[i]], fixed = TRUE)
    }
})

test_that("ambiguous or stale columns cannot display unrelated help", {
    f <- provider_fixture(c("score <- 99L", "df <- data.frame(score = 1L)",
            "dplyr::filter(unknown, score > 0)", "df$score <- 9", "with(df, score)",
            "with(data.frame(score = 1L), score)", "with(data.frame(score = 2L), {score <- 0; score})"))
    f$workspace$get_help <- function(...) stop("unexpected package lookup")
    hover <- function(row, col) hover_reply(1L, f$uri, f$workspace, f$document, list(row = row, col = col))$result
    expect_null(hover(2L, 23L))
    expect_null(hover(4L, 10L))
    expect_null(hover(6L, 43L))
    expect_match(hover(5L, 30L)$contents, "score = 1L", fixed = TRUE)
    f$document$set_content(2L, sub("1L", "3L", f$document$content))
    expect_null(hover(5L, 30L))
})

test_that("a qualified package value inside a mask retains its own hover", {
    f <- provider_fixture("with(data.frame(pi = 1L), base::pi)")
    f$workspace$get_help <- function(name, package, ...) paste(package, name, sep = "::")
    result <- hover_reply(1L, f$uri, f$workspace, f$document, list(row = 0L, col = 33L))$result
    expect_identical(result$contents, "base::pi")

    for (op in c("::", ":::")) {
        f <- provider_fixture(c("pi <- 99", paste0('with(data.frame(pi = 1), "base"', op, "pi)")))
        for (indexed in c(TRUE, FALSE)) {
            if (!indexed) f$document$parse_data$reference_index <- NULL
            edits <- rename_reply(1L, f$uri, f$workspace, f$document, list(row = 0L, col = 1L), "changed")$result$changes
            expect_length(edits[[f$uri]], 1L)
            expect_equal(edits[[f$uri]][[1L]]$range$start, position(0L, 0L))
        }
    }
})

test_that("a write in a mask shadows only affected column reads", {
    for (expr in c("with(data.frame(score = 1L), {y <- 0; score})",
            "data.table::data.table(score = 1L)[, tmp := score + 1L]",
            "data.table::data.table(score = 1L)[, score := score + 1L]")) {
        f <- provider_fixture(c("score <- 99", expr))
        p <- list(row = 1L, col = max(gregexpr("score", expr, fixed = TRUE)[[1L]]))
        expect_match(hover_reply(1L, f$uri, f$workspace, f$document, p)$result$contents, "score = 1L", fixed = TRUE)
        expect_equal(definition_reply(1L, f$uri, f$workspace, f$document, p)$result$range$start$line, 1L)
        edits <- rename_reply(1L, f$uri, f$workspace, f$document, list(row = 0L, col = 1L), "outer")$result$changes
        expect_length(edits[[f$uri]], 1L)
    }
    for (expr in c("with(data.frame(score = 1L), {assign('score', 0L); score})",
            "with(data.frame(score = 1L), for (score in 1:5) print(score))")) {
        f <- provider_fixture(expr)
        p <- list(row = 0L, col = max(gregexpr("score", expr, fixed = TRUE)[[1L]]))
        expect_null(hover_reply(1L, f$uri, f$workspace, f$document, p)$result)
        expect_null(definition_reply(1L, f$uri, f$workspace, f$document, p)$result)
    }
})

test_that("a mask inside a glue expression takes precedence over host bindings", {
    f <- provider_fixture(c("score <- 99", "glue::glue('{dplyr::filter(data.frame(score = 2), score > .env$score)}')"))
    at <- function(col) list(row = 1L, col = col)
    for (col in c(50L, 63L)) {
        hover <- hover_reply(1L, f$uri, f$workspace, f$document, at(col))$result
        definition <- definition_reply(1L, f$uri, f$workspace, f$document, at(col))$result
        expect_equal(hover$range, range(position(1L, col), position(1L, col + 5L)))
        expect_match(hover$contents, if (col == 50L) "score = 2" else "score <- 99", fixed = TRUE)
        expect_equal(definition$range$start, if (col == 50L) position(1L, 38L) else position(0L, 0L))
    }
})

test_that("embedded Hover refreshes column previews after a source edit", {
    skip_on_cran()
    client <- embedded_client()
    uri <- "untitled:masked.R"
    code <- "score <- 99L\ndf <- data.frame(score = 1:3)\ndplyr::filter(df, score > .env$score)"
    client$open(uri, code)
    hover <- function(col) client$ask("hover", uri, 2L, col)$result$contents
    expect_match(hover(19L), "score = 1:3", fixed = TRUE)
    expect_match(hover(32L), "score <- 99L", fixed = TRUE)
    client$change(uri, 2L, list(list(text = sub("1:3", "2:4", code))))
    expect_match(hover(19L), "score = 2:4", fixed = TRUE)
    client$change(uri, 3L, list(list(text = paste0(code, "\nstats::"))))
    expect_null(hover(19L))
})
