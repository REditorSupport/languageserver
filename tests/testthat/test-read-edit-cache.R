test_that("standalone read caches survive acceptance and still honor settings and source resolution", {
    root <- withr::local_tempdir()
    path <- file.path(root, "linked.R")
    writeLines("1", path)
    f <- provider_fixture(c("f <- function() {", "  box$first", "}",
            'source(file.path("linked.R"))', 'shade <- "#112233"', "#' @param y a value", "g <- function(y) y"))
    doc <- f$document
    doc$did_open()
    f$workspace$get_definitions_for_uri <- function(...) doc$parse_data$definitions
    owner <- "base"
    f$workspace$guess_namespace <- function(...) owner
    providers <- function() {
        list(symbols = document_symbol_reply(1L, f$uri, f$workspace, doc, list())$result,
            folding = document_folding_range_reply(2L, f$uri, f$workspace, doc)$result,
            colors = document_color_reply(3L, f$uri, f$workspace, doc)$result,
            linked = linked_editing_range_reply(5L, f$uri, f$workspace, doc, position(5L, 10L))$result,
            links = document_link_reply(4L, f$uri, f$workspace, doc, root)$result)
    }
    original <- providers()
    expect_true(all(lengths(original) > 0L))
    doc$apply_content_changes(2L, list(list(range = range(position(1L, 6L), position(1L, 11L)),
                text = "second_name")))
    expect_identical(providers(), original)
    accept <- function() {
        p <- parse_document(f$uri, doc$content, include_xml = FALSE)
        p$version <- doc$version
        doc$update_parse_data(p)
    }
    accept()
    p <- doc$parse_data
    for (cache in list(p$document_symbols_cache$flat, p$folding_ranges_cache, p$colors_cache, p$link_strings_cache,
            p$linked_editing_cache)) {
        expect_identical(cache$content, doc$content)
    }
    expect_identical(providers(), original)
    old <- lsp_settings$get("nline_to_break_succession")
    withr::defer(lsp_settings$set("nline_to_break_succession", old))
    lsp_settings$set("nline_to_break_succession", old + 1L)
    providers()
    expect_equal(p$folding_ranges_cache$succession, old + 1L)
    expect_equal(p$document_symbols_cache$flat$succession, old + 1L)

    # A shadowed source() changes the link from its entire argument to the
    # literal. File deletion and recreation must take effect with the cache warm.
    owner <- "shadow"
    literal <- providers()$links
    expect_gt(literal[[1L]]$range$start$character, original$links[[1L]]$range$start$character)
    unlink(path)
    expect_length(providers()$links, 0L)
    writeLines("2", path)
    expect_identical(providers()$links, literal)
    owner <- "base"
    expect_identical(providers()$links, original$links)
    doc$apply_content_changes(3L, list(list(range = range(position(1L, 6L), position(1L, 17L)), text = "first")))
    expect_identical(providers(), original)
    accept()
    expect_identical(providers(), original)
})

test_that("section endpoints and class-dependent symbol summaries refresh after read edits", {
    f <- provider_fixture(c("# Details ----", "x <- 1", "box$field", "# Next ----", "z <- 3"))
    doc <- f$document
    doc$did_open()
    f$workspace$get_definitions_for_uri <- function(...) doc$parse_data$definitions
    symbols <- function() document_symbol_reply(1L, f$uri, f$workspace, doc, list())$result
    before <- symbols()
    doc$apply_content_changes(2L, list(list(range = range(position(2L, 4L), position(2L, 9L)), text = "longer_field")))
    current <- symbols()
    section <- function(items) Filter(function(x) identical(x$name, "Details"), items)[[1L]]
    expect_gt(section(current)$location$range$end$character, section(before)$location$range$end$character)
    after <- parse_document(f$uri, doc$content, include_xml = FALSE)
    after$version <- doc$version
    # The same source can acquire different class metadata in a new worker.
    after$class_data$bytes <- 1
    doc$update_parse_data(after)
    expect_null(doc$parse_data$document_symbols_cache)
    expect_identical(symbols(), current)

    doc$apply_content_changes(3L, list(list(range = range(position(1L, 0L), position(1L, 1L)), text = "y")))
    expect_true("y" %in% vapply(symbols(), `[[`, "", "name"))
    after <- parse_document(f$uri, doc$content, include_xml = FALSE)
    after$version <- doc$version
    doc$update_parse_data(after)
    expect_identical(after$document_symbols_cache$flat$content, doc$content)
    expect_true("y" %in% vapply(symbols(), `[[`, "", "name"))
})

test_that("warm document links check external ownership once per name", {
    f <- provider_fixture(rep('source("absent.R")', 40L))
    count <- new.env(parent = emptyenv())
    count$n <- 0L
    f$workspace$guess_namespace <- function(...) {
        count$n <- count$n + 1L
        "base"
    }
    link <- function() document_link_reply(1L, f$uri, f$workspace, f$document, tempdir())$result
    link()
    expect_identical(count$n, 1L)
    link()
    expect_identical(count$n, 2L)
})

test_that("pending class-dependent providers revalidate package exports on every request", {
    lines <- c("#' @param x input", "f <- function(x) {", "  x$field", "}", 'colour <- "#112233"')
    f <- provider_fixture(lines)
    doc <- f$document
    doc$did_open()
    p <- doc$parse_data
    f$workspace$get_definitions_for_uri <- function(...) doc$parse_data$definitions
    catalog <- new.env(parent = emptyenv())
    catalog$current <- TRUE
    testthat::local_mocked_bindings(class_s7_exports = function(...) c(new_class = catalog$current))
    attr(p$class_data$declarations, "source_exports") <- list(S7 = c(new_class = TRUE))
    p$semantic_result_id <- "accepted-class-exports"
    view <- range(position(0L, 0L), position(length(lines), 0L))
    doc$apply_content_changes(2L, list(list(range = range(position(2L, 4L), position(2L, 9L)), text = "changed")))
    replies <- function() {
        list(document_symbol_reply(1L, f$uri, f$workspace, doc, list()),
            linked_editing_range_reply(2L, f$uri, f$workspace, doc, position(0L, 10L)),
            semantic_tokens_full_reply(3L, f$uri, f$workspace, doc),
            semantic_tokens_range_reply(4L, f$uri, f$workspace, doc, view),
            semantic_tokens_delta_reply(5L, f$uri, f$workspace, doc, p$semantic_result_id))
    }
    expect_true(all(!vapply(replies(), is.null, logical(1L))))
    # Workspace catalog data can change while both editor and worker versions
    # stay fixed, even after a successful early reply was cached.
    catalog$current <- FALSE
    expect_true(all(vapply(replies(), is.null, logical(1L))))
    expect_length(document_color_reply(6L, f$uri, f$workspace, doc)$result, 1L)
    expect_true(length(document_folding_range_reply(7L, f$uri, f$workspace, doc)$result) > 0L)
})
