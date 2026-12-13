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

test_that("local inlay dispatch requires a verified default-free formal", {
    doc <- provider_fixture(c("plain <- function(value) dispatch(value, 1L)",
            "defaulted <- function(value = 5L) dispatch(value, 1L)"))$document
    calls <- doc$parse_data$range_data$calls
    ids <- which(calls$name == "dispatch")
    eligible <- function(id) {
        inlay_local_dispatch_input(doc, calls, id, list(), list(name = "dispatch", formal = "x"),
            formals(function(x, n) NULL))
    }
    expect_identical(vapply(ids, eligible, logical(1L)), c(TRUE, FALSE))

    state <- local_exhaust_queries(function(text, caller) {
        identical(caller, inlay_local_dispatch_input) && grepl("EQ_FORMALS", text, fixed = TRUE)
    })
    expect_identical(vapply(ids, eligible, logical(1L)), c(FALSE, FALSE))
    expect_identical(state$count, 2L)
})
