# Exercise the real VM budget on a small fixture. Select only the index
# under test so that independent queries still use their normal limits.
local_exhaust_queries <- function(select, env = parent.frame()) {
    run <- syntax_query_rows
    state <- new.env(parent = emptyenv())
    state$count <- 0L
    testthat::local_mocked_bindings(syntax_query_rows = function(syntax, text, params = list(), roots = NULL) {
        if (select(text, sys.function(-1L))) {
            result <- syntax_query_execute(syntax_query_plan(text), syntax_query_for_rows(syntax),
                params, roots = roots, budget = 0L)
            if (identical(result$status, "budget")) {
                state$count <- state$count + 1L
                return(NULL)
            }
        }
        run(syntax, text, params, roots)
    }, .package = "languageserver", .env = env)
    state
}

test_that("each viewport projection falls back to the same complete index", {
    lines <- c("'\U0001f642'; value <- 'sample'", "box[['run']](value,, tag = value)",
        "data %>% pkg::fun(., tag = value)",
        if (getRversion() >= "4.2.0") "data |> pkg::fun(tag = _)", "box$run(value)")
    data <- utils::getParseData(parse(text = lines, keep.source = TRUE))
    s <- syntax_parse_data(data)
    queries <- character()
    fail <- NULL
    state <- local_exhaust_queries(function(text, caller) {
        if (!identical(caller, viewport_query_matches) && !identical(caller, range_provider_strings)) return(FALSE)
        queries <<- union(queries, text)
        identical(text, fail)
    })
    complete <- range_provider_parse_data(data, lines, s)
    expect_gt(length(queries), 4L)
    expect_true(any(complete$calls$member))
    for (query in queries) {
        fail <- query
        before <- state$count
        expect_identical(range_provider_parse_data(data, lines, s), complete)
        expect_gt(state$count, before)
    }
})

test_that("exhausting just one assignment projection never loses the other direction", {
    lines <- c("left <- ((function(a) {", "  a", "}))", "target$member <- left",
        "9 -> right", "ordinary <- pkg::f(1)", "other = 2")
    data <- utils::getParseData(parse(text = lines, keep.source = TRUE))
    syntax <- syntax_parse_data(data)
    queries <- character()
    fail <- NULL
    state <- local_exhaust_queries(function(text, caller) {
        if (!identical(caller, symbol_assignment_rows)) return(FALSE)
        queries <<- union(queries, text)
        identical(text, fail)
    })
    expected <- symbol_assignment_rows(data, syntax)
    expect_setequal(syntax$text[expected$name], c("left", "right", "ordinary", "other"))
    expect_identical(syntax$text[expected$name[expected$function_row > 0L]], "left")
    for (query in queries) {
        fail <- query
        before <- state$count
        expect_identical(symbol_assignment_rows(data, syntax), expected)
        expect_gt(state$count, before)
    }
})

test_that("provider and parse-worker responses survive exhausted syntax projections", {
    root <- withr::local_tempdir()
    dir.create(file.path(root, "sub"))
    writeLines("# linked", file.path(root, "sub", "helper.R"))
    lines <- c("# Overview ----", "#' @param arg input", "entry <- function(arg) {",
        "  pkg::entry(arg)", "  entry(arg)", "  object$field", "}", "1 -> right",
        "source(file.path('sub', 'helper.R'))")
    read <- function() {
        fixture <- provider_fixture(lines)
        doc <- fixture$document
        parsed <- doc$parse_data
        link <- document_link_reply(1L, fixture$uri, fixture$workspace, doc, root)$result
        lens <- function_call_xml_locations(doc, parsed, "entry")
        list(outline = parsed$outline_data[c("comments", "blocks")], semantic = parsed$semantic_data$encoded,
            ranges = parsed$range_data, links = link, lens = lens,
            linked = linked_editing_range_reply(2L, fixture$uri, fixture$workspace, doc, position(1L, 11L))$result)
    }
    expected <- read()
    expect_length(expected$links, 1L)
    expect_length(expected$lens, 1L)
    expect_length(expected$linked$ranges, 2L)
    providers <- list(viewport_query_matches, outline_parse_data, range_provider_strings, symbol_assignment_rows,
        formal_parameter_symbol_ids, semantic_parse_data, function_call_xml_locations, linked_editing_range_reply,
        source_document_link_ranges, roxygen_function_row, roxygen_topic_declaration)
    state <- local_exhaust_queries(function(text, caller) any(vapply(providers, identical, logical(1L), caller)))
    expect_identical(read(), expected)
    expect_gt(state$count, 5L)
})

test_that("an exhausted child-pair reader preserves the viewport index", {
    lines <- "outer(inner(1L), name = 2L)"
    data <- utils::getParseData(parse(text = lines, keep.source = TRUE))
    syntax <- syntax_parse_data(data)
    expected <- range_provider_parse_data(data, lines, syntax)
    local_mocked_bindings(syntax_direct_parts = function(...) NULL)
    expect_identical(range_provider_parse_data(data, lines, syntax), expected)
})
