test_that("decimal and plain comment edits patch viewport tokens with current UTF-16 extents", {
    lines <- c("#' @param x Input", "f <- function(x) {",
        '  "\U0001f600"; limit <- 100', "  mean(x, trim = 0.1)", "  x <- limit + 4 # note",
        '  shade <- "#112233"', "  x", "}")
    f <- provider_fixture(lines)
    d <- f$document
    d$did_open()
    full <- function() semantic_tokens_full_reply(1L, f$uri, f$workspace, d)$result
    view <- range(position(0L, 0L), position(length(lines), 0L))
    outputs <- function(row) {
        ranges <- list(view, range(position(row, 0L), position(row, 1L)),
            range(position(row, 12L), position(row, 29L)), range(position(row, 15L), position(row, 15L)))
        list(full = full(), ranges = lapply(ranges, function(r) semantic_tokens_range_reply(1L, f$uri, f$workspace, d, r)$result),
            values = inline_value_reply(1L, f$uri, f$workspace, d, view)$result,
            colors = document_color_reply(1L, f$uri, f$workspace, d)$result)
    }
    for (case in list(list(2L, '  "\U0001f600"; limit <- 1042'), list(3L, "  mean(x, trim = .25)"),
            list(4L, "  x <- limit + 4 # longer \U0001f600 comment"), list(4L, "  x <- limit + 4 #x"))) {
        row <- case[[1L]]
        previous <- full()
        d$apply_content_changes(d$version + 1L, list(list(
            range = range(position(row, 0L), d$to_lsp_position(row, nchar(d$line0(row)))), text = case[[2L]])))
        edit <- document_read_edit(d, d$parse_data)
        expect_identical(edit$standalone, FALSE)
        expect_null(read_range_parse_data(f$uri, f$workspace, d, standalone = TRUE))
        pending <- outputs(row)
        expect_gt(length(pending$full$data), 0L)
        expect_gt(length(pending$values), 0L)
        expect_length(pending$colors, 1L)
        delta <- semantic_tokens_delta_reply(1L, f$uri, f$workspace, d, previous$resultId)$result
        expect_identical(delta$edits, semantic_token_delta(previous$data, pending$full$data))
        parsed <- parse_document(f$uri, d$content, include_xml = FALSE)
        parsed$version <- d$version
        d$update_parse_data(parsed)
        expect_identical(pending, outputs(row))
    }
})

test_that("numeric and comment proofs require unchanged neighboring syntax and ordinary roles", {
    proof <- function(old, new) {
        f <- provider_fixture(c("f <- function(x) {", old, "}", "f(1)"))
        d <- f$document
        d$did_open()
        d$apply_content_changes(2L, list(list(range = range(position(1L, 0L), d$to_lsp_position(1L, nchar(old))),
                    text = new)))
        document_read_edit(d, d$parse_data)
    }
    for (pair in list(c("x <- NA_real_", "x <- 40"), c("x <- TRUE", "x <- 42"),
            c("x <- 42", "x <- NA"), c("x <- 42", "x <- 0x10"), c("x <- 42", "x <- 1L"),
            c("x <- 42", "x <- 8e+"), c("a <- 10", "b <- 20"), c("10 + x", "1400 + x"),
            c("x <- 40 # note", "x <- 4000 # note"), c("x <- 40 # note", "x <- 42 # fresh"),
            c("x <- 1", "x <- '42'"), c("'# note'", "'# newer note'"),
            c("x <- 3 # comment", "x <- 3 #' @param x modified"),
            c("# original", "#line 45 \"test.R\""), c("#' old", "# plain"))) {
        expect_null(proof(pair[[1L]], pair[[2L]]), info = paste(pair, collapse = " -> "))
    }
})

test_that("numeric edits preserve the semantic barrier for interpolated glue", {
    old <- lsp_settings$get("glue_highlighting")
    on.exit(lsp_settings$set("glue_highlighting", old))
    lsp_settings$set("glue_highlighting", TRUE)
    f <- provider_fixture(c('glue::glue("result {x}")', "x <- 3", "x"))
    d <- f$document
    d$did_open()
    d$apply_content_changes(2L, list(list(range = range(position(1L, 5L), position(1L, 6L)), text = "123")))
    expect_identical(document_read_edit(d, d$parse_data)$standalone, FALSE)
    expect_false(is.null(semantic_interpolation_config(d$parse_data)))
    expect_null(semantic_tokens_range_reply(1L, f$uri, f$workspace, d,
            range(position(0L, 0L), position(2L, 0L))))
    expect_null(semantic_tokens_full_reply(1L, f$uri, f$workspace, d))
})
