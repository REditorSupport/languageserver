get_color <- function(color) {
    rgba <- grDevices::col2rgb(color, alpha = TRUE) / 255
    as.list(rgba[, 1])
}

test_that("indexed colors preserve literals and cache against original content", {
    fixture <- provider_fixture(c('label <- "😀"; colors <- c("red", "#2a3b6af2", "not-a-color")',
        'raw <- r"(red)"; escaped <- "r\\145d"'))
    parsed <- fixture$document$parse_data
    indexed <- parsed$range_data
    actual <- document_color_reply(1L, fixture$uri, fixture$workspace, fixture$document)$result
    parsed$range_data <- NULL
    parsed$colors_cache <- NULL
    expected <- document_color_reply(2L, fixture$uri, fixture$workspace, fixture$document)$result
    expect_identical(actual, expected)
    parsed$range_data <- indexed
    parsed$colors_cache <- NULL
    parsed$xml_doc <- parsed$xml_data <- NULL
    expect_identical(document_color_reply(3L, fixture$uri, fixture$workspace, fixture$document)$result, expected)
    expect_identical(document_color_reply(4L, fixture$uri, fixture$workspace, fixture$document)$result, expected)
    expect_null(parsed$xml_doc)
})

test_that("color presentations preserve opaque and translucent alpha", {
    fixture <- provider_fixture("value <- 1")
    opaque <- color_presentation_reply(
        1L,
        fixture$uri,
        fixture$workspace,
        fixture$document,
        list(red = 1, green = 0, blue = 0, alpha = 1)
    )
    translucent <- color_presentation_reply(
        2L,
        fixture$uri,
        fixture$workspace,
        fixture$document,
        list(red = 1, green = 0, blue = 0, alpha = 0.5)
    )

    expect_equal(opaque$result[[1L]]$label, "#ff0000")
    expect_equal(translucent$result[[1L]]$label, "#ff000080")
})

test_that("document colors accept the case and spacing of R named colors", {
    fixture <- provider_fixture(c('border <- "light grey"', 'fill <- "Light Goldenrod Yellow"',
            'other <- c("sTEELbLUE", "TransParent", "not a color", r"(red)")'))
    for (indexed in c(TRUE, FALSE)) {
        if (!indexed) {
            fixture$document$parse_data$range_data <- NULL
            fixture$document$parse_data$colors_cache <- NULL
        }
        result <- document_color_reply(1L, fixture$uri, fixture$workspace, fixture$document)$result
        expect_equal(lapply(result, "[[", "color"),
            lapply(c("light grey", "Light Goldenrod Yellow", "sTEELbLUE"), get_color))
        expect_equal(result[[2L]]$range, range(position(1L, 9L), position(1L, 31L)))
    }
})

test_that("Document color works", {
    skip_on_cran()
    client <- language_client()

    temp_file <- withr::local_tempfile(fileext = ".R")
    writeLines(
        c(
            "plot(rnorm(100), col = \"red\")",
            "plot(rnorm(100), col = \"green\")",
            "plot(rnorm(100), main = \"color\")",
            "list(color1 = 'green', color2 = '#2a3b6a', color3 = '#2a3b6af2')"
        ),
        temp_file
    )

    client %>% did_open(temp_file)

    result <- client %>% respond_document_color(temp_file)
    expect_length(result, 5)

    expect_equal(result[[1]]$range$start, list(line = 0, character = 24))
    expect_equal(result[[1]]$range$end, list(line = 0, character = 27))
    expect_equal(result[[1]]$color, get_color("red"))

    expect_equal(result[[2]]$range$start, list(line = 1, character = 24))
    expect_equal(result[[2]]$range$end, list(line = 1, character = 29))
    expect_equal(result[[2]]$color, get_color("green"))

    expect_equal(result[[3]]$range$start, list(line = 3, character = 15))
    expect_equal(result[[3]]$range$end, list(line = 3, character = 20))
    expect_equal(result[[3]]$color, get_color("green"))

    expect_equal(result[[4]]$range$start, list(line = 3, character = 33))
    expect_equal(result[[4]]$range$end, list(line = 3, character = 40))
    expect_equal(result[[4]]$color, get_color("#2a3b6a"), tolerance = 1e-3)

    expect_equal(result[[5]]$range$start, list(line = 3, character = 53))
    expect_equal(result[[5]]$range$end, list(line = 3, character = 62))
    expect_equal(result[[5]]$color, get_color("#2a3b6af2"), tolerance = 1e-3)
})

test_that("Document color works in Rmarkdown", {
    skip_on_cran()
    client <- language_client()

    temp_file <- withr::local_tempfile(fileext = ".Rmd")
    writeLines(
        c(
            "---",
            "title: r markdown",
            "---",
            "some \"red\" color in text",
            "```{r}",
            "plot(rnorm(100), col = \"red\")",
            "plot(rnorm(100), col = \"green\")",
            "plot(rnorm(100), main = \"color\")",
            "list(color1 = 'green', color2 = '#2a3b6a', color3 = '#2a3b6af2')",
            "```"
        ),
        temp_file
    )

    client %>% did_open(temp_file)

    result <- client %>% respond_document_color(temp_file)
    expect_length(result, 5)

    expect_equal(result[[1]]$range$start, list(line = 5, character = 24))
    expect_equal(result[[1]]$range$end, list(line = 5, character = 27))
    expect_equal(result[[1]]$color, get_color("red"))

    expect_equal(result[[2]]$range$start, list(line = 6, character = 24))
    expect_equal(result[[2]]$range$end, list(line = 6, character = 29))
    expect_equal(result[[2]]$color, get_color("green"))

    expect_equal(result[[3]]$range$start, list(line = 8, character = 15))
    expect_equal(result[[3]]$range$end, list(line = 8, character = 20))
    expect_equal(result[[3]]$color, get_color("green"))

    expect_equal(result[[4]]$range$start, list(line = 8, character = 33))
    expect_equal(result[[4]]$range$end, list(line = 8, character = 40))
    expect_equal(result[[4]]$color, get_color("#2a3b6a"), tolerance = 1e-3)

    expect_equal(result[[5]]$range$start, list(line = 8, character = 53))
    expect_equal(result[[5]]$range$end, list(line = 8, character = 62))
    expect_equal(result[[5]]$color, get_color("#2a3b6af2"), tolerance = 1e-3)
})

test_that("settled R and retained Tree-sitter produce the same original literal color ranges", {
    skip_if(getRversion() < "4.0.0", "Raw string literals require R 4.0")
    lines <- c('x <- "😀";\tvalues <- c("red", "r\\145d", "#22aaff", r"(red)")',
        'expr <- f("light goldenrod yellow")', 'other <- "multi', 'line"')
    f <- provider_fixture(lines)
    doc <- f$document
    doc$did_open()
    indexed <- f$document$parse_data$range_data$strings
    settled <- color_query_document(doc, f$document$parse_data)
    expect_identical(settled, indexed)
    late <- document_color_reply(1L, f$uri, f$workspace, doc)$result
    # Opening a document schedules the worker. A color request alone leaves
    # the foreground tree cold. A different provider can make it available.
    pending <- list(get_parse_data = function(...) NULL)
    expect_null(document_color_reply(1L, f$uri, pending, doc))
    selection_range_reply(1L, doc$uri, list(get_parse_data = function(...) NULL), doc,
        list(list(row = 0L, col = 0L)))
    expect_identical(color_query_document(doc, NULL), settled)
    expect_identical(document_color_reply(2L, f$uri, pending, doc)$result, late)
    doc$apply_content_changes(2L, list(list(range = range(position(1L, 11L), position(1L, 17L)), text = "navy")))
    # An edited, dirty native tree cannot supply ranges for the old source.
    expect_null(document_color_reply(3L, f$uri, pending, doc))
    selection_range_reply(1L, doc$uri, list(get_parse_data = function(...) NULL), doc,
        list(list(row = 0L, col = 0L)))
    fresh <- provider_fixture(doc$content)
    expect_identical(document_color_reply(4L, f$uri, pending, doc)$result,
        document_color_reply(5L, fresh$uri, fresh$workspace, fresh$document)$result)
    doc$did_close()
    expect_null(document_color_reply(6L, f$uri, pending, doc))
})

test_that("pending document colors defer for R-invalid and literate source", {
    for (lines in list(c('f <- function(x, x) "red"'), c('value <- "red"', 'bad <- "unterminated'))) {
        doc <- Document$new("file:///colors.R", language = "r", version = 1L, content = lines)
        doc$did_open()
        selection_range_reply(1L, doc$uri, list(get_parse_data = function(...) NULL), doc,
            list(list(row = 0L, col = 0L)))
        expect_null(color_query_document(doc, NULL))
    }
    doc <- Document$new("file:///colors.qmd", language = "quarto", version = 1L,
        content = c('outside "red"', '```{r}', 'value <- "red"', '```'))
    doc$did_open()
    selection_range_reply(1L, doc$uri, list(get_parse_data = function(...) NULL), doc,
        list(list(row = 2L, col = 0L)))
    expect_null(color_query_document(doc, NULL))
})
