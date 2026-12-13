test_that("an unfinished accessor after a long function keeps its writes local", {
    content <- c("box <- list(outer_field = 1L)", "long <- function() {",
        rep("    # still inside long", 130L), "    box <- list(inner_field = 1L)", "}", "box$")
    fixture <- provider_fixture(content)
    doc <- fixture$document
    result <- member_completion(fixture$uri, fixture$workspace, doc,
        list(row = length(content) - 1L, col = 4L), TRUE, 200L)
    expect_identical(vapply(result, `[[`, "", "label"), "outer_field")
    expect_true(doc$parse_data$parse_error)
    expect_setequal(names(doc$parse_data$member_data$bindings), c("box", "long"))
})

test_that("a verified accessor gap preserves the enclosing function and later declarations", {
    prefix <- c("global <- 1", "work <- function() {", rep("    # padding", 130L),
        "    private <- list(field = 1L)")
    for (content in list(c(prefix, "}", "stats::", "0", "after <- 2"),
            c(prefix, "    stats::", "}", "after <- 2"))) {
        valid <- content
        valid[grepl("stats::", valid, fixed = TRUE)] <- ""
        uri <- "file:///recover.R"
        partial <- parse_document(uri, content, include_xml = FALSE)
        expected <- parse_document(uri, valid, include_xml = FALSE)
        expect_true(partial$parse_error)
        expect_identical(names(partial$member_data$bindings), names(expected$member_data$bindings))
        expect_identical(names(partial$definitions), names(expected$definitions))
        expect_identical(lapply(partial$member_data$items, `[[`, "start"),
            lapply(expected$member_data$items, `[[`, "start"))
        expect_identical(lapply(partial$member_data$items, `[[`, "end"),
            lapply(expected$member_data$items, `[[`, "end"))
    }
})

test_that("removing a line cannot join a call argument or conditional body", {
    for (content in list(c("f(", "  stats::", "  1)"),
            c("value <-", "stats::", "0"), c("if (TRUE)", "stats::", "0"),
            c("before <- 1", "stats::", "bad <- )"))) {
        src <- srcfilecopy("<text>", content)
        error <- tryCatch(parse(text = content, srcfile = src, keep.source = TRUE), error = identity)
        expect_s3_class(error, "error")
        recovered <- recover_partial_content(content, src, error)
        expect_false(member_projection_reusable(content, recovered, recovered$expr, recovered$incomplete_lines))
    }
})

test_that("a statement gap inside a long function preserves its lexical ownership", {
    before <- c("box <- list(global = 1L)", "work <- function() {",
        rep("    # padding", 130L), "    box <- list(local = 2L)")
    gap <- length(before)
    lines <- c(before, "    stats::", "    0", "    box$local", "}", "later <- 3L")
    valid <- lines
    valid[[gap + 1L]] <- ""
    uri <- "file:///work.R"
    expected <- parse_document(uri, valid, include_xml = FALSE)
    for (row in list(NULL, gap)) {
        parsed <- parse_document(uri, lines, include_xml = FALSE, tree_gap = row)
        expect_true(parsed$parse_error)
        expect_identical(names(parsed$member_data$bindings), names(expected$member_data$bindings))
        expect_identical(lapply(parsed$member_data$items, `[[`, "start"),
            lapply(expected$member_data$items, `[[`, "start"))
        expect_identical(lapply(parsed$member_data$items, `[[`, "end"),
            lapply(expected$member_data$items, `[[`, "end"))
    }
})

test_that("foreground interpolation recovery defers an unverified function-body gap", {
    inner <- c("work <- function() {", "    stats::", "    0", "}")
    host <- provider_fixture(c('glue::glue("{work <- function() {', inner[2:3], '}}")'))
    fragment <- glue_fragment_at(host$document$parse_data, list(row = 1L, col = 5L))
    expect_identical(fragment$content, inner)
    legacy <- provider_fixture(c('glue::glue("{value}")', inner))
    parsed <- legacy$document$parse_data
    parsed$semantic_data <- NULL

    requests <- list()
    testthat::local_mocked_bindings(
        tree_sitter_foreground = function(lines) {
            requests[[length(requests) + 1L]] <<- lines
            NULL
        },
        tree_sitter_new = function(...) stop("unbounded foreground recovery"))
    expect_true(glue_fragment_document(host$document, fragment)$parse_data$parse_error)
    tokens <- semantic_legacy_interpolation(legacy$workspace, legacy$document, parsed, NULL)
    expect_gt(length(tokens$encoded), 0L)
    expect_identical(requests, list(inner, legacy$document$content))
})
