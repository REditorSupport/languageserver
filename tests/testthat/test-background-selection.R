test_that("large selections use compact current ranges and reject late worker results", {
    state <- new.env(parent = emptyenv())
    state$cancelled <- character()
    state$messages <- list()
    local_mocked_bindings(create_task = function(target, args, callback, error) {
        list(run = function() callback(do.call(selection_worker, args)), callback = callback)
    })
    uri <- "file:///large-selection.R"
    lines <- c(rep("", tree_sitter_foreground_max_lines), '"\U0001f600"; sum(42L)')
    row <- length(lines) - 1L
    doc <- Document$new(uri, version = 1L, content = lines)
    doc$did_open()
    documents <- collections::dict()
    documents$set(uri, doc)
    ws <- list(documents = documents, get_parse_data = function(uri) doc$parse_data)
    method <- "textDocument/selectionRange"
    queues <- collections::dict()
    queue <- collections::queue()
    queues$set(uri, stats::setNames(list(queue), method))
    manager <- list(add_task = function(key, task) state$task <- task, promote = function(key) NULL,
        cancel = function(key) state$cancelled <- c(state$cancelled, key))
    server <- list(parse_task_manager = manager, pending_replies = queues, get_workspace = function(uri) ws,
        deliver = function(response) state$messages <- c(state$messages, list(response)))
    params <- list(textDocument = list(uri = uri), positions = list(position(row, 11L)))
    text_document_selection_range(server, 1L, params)
    first <- state$task
    expect_equal(queue$size(), 1L)
    expect_length(state$messages, 0L)
    text_document_selection_range(server, 2L, params)
    first$run()
    expect_equal(queue$size(), 1L)
    expect_length(state$messages, 1L)
    expect_equal(state$messages[[1L]]$id, 1L)
    state$task$run()
    expect_equal(queue$size(), 0L)
    expect_equal(state$messages[[2L]]$result[[1L]]$range, range(position(row, 10L), position(row, 13L)))
    state$task$run()
    expect_length(state$messages, 2L)

    text_document_selection_range(server, 3L, params)
    cancel_request(server, list(id = 3L))
    state$task$run()
    expect_equal(state$messages[[3L]]$id, 3L)
    expect_equal(queue$size(), 0L)
    expect_length(state$messages, 3L)
    expect_true(length(state$cancelled) >= 2L)
})

test_that("background selections yield to the semantic worker on a source byte limit", {
    expect_null(selection_worker("alpha + beta", list(list(row = 0L, col = 1L)), byte_limit = 3L))
})

test_that("deep multi-cursor expansion stays inside the native JSON and traversal budgets", {
    nesting <- 125L
    last <- paste0(strrep("f(", nesting), "1", strrep(")", nesting))
    row <- tree_sitter_foreground_max_lines
    points <- rep(list(list(row = row, col = 2L * nesting)), 32L)
    spans <- selection_worker(c(rep("", row), last), points)
    expect_length(spans, 32L)
    expect_true(all(vapply(spans, ncol, integer(1L)) == selection_range_limit(points)))
    expect_identical(spans[[1L]][, 1L], c(row, 2L * nesting, row, 2L * nesting + 1L))
    expect_identical(spans[[1L]][, ncol(spans[[1L]])], c(row, 0L, row, nchar(last)))
    ranges <- lapply(spans, selection_tree_ranges)
    payload <- list(jsonrpc = "2.0", id = 1L, result = ranges)
    expect_type(.Call("response_json_c", payload, 1024L * 1024L, PACKAGE = "languageserver"), "character")

    # When R analysis wins the race, the same edit must not produce a much
    # deeper parent chain that pushes serialization onto the request loop.
    uri <- "file:///nested-selection.R"
    doc <- Document$new(uri, version = 1L, content = last)
    doc$did_open()
    # Construct the normal physical syntax index directly. R's parser can
    # impose a version-specific nesting limit lower than Tree-sitter's.
    n <- 130L
    syntax <- list(line1 = rep(1L, n), line2 = rep(1L, n),
        col1 = seq_len(n), col2 = nchar(last) - seq_len(n) + 1L, parent_row = 0:(n - 1L))
    local_mocked_bindings(navigation_token = function(...) n)
    ws <- list(get_parse_data = function(uri) list(version = 1L, syntax_data = syntax))
    points <- rep(list(list(row = 0L, col = 2L * nesting)), 32L)
    reply <- selection_range_reply(1L, uri, ws, doc, points)
    expect_length(reply$result, length(points))
    expect_type(.Call("response_json_c", list(jsonrpc = "2.0", id = 1L, result = reply$result),
        1024L * 1024L, PACKAGE = "languageserver"), "character")

    # More than 512 nested grammar nodes still yield an enclosing, bounded
    # selection and release the native cursor.
    deep <- paste0(strrep("f(", 360L), "x", strrep(")", 360L))
    q <- selection_worker(deep, list(list(row = 0L, col = 720L)))
    expect_true(ncol(q[[1L]]) <= selection_range_limit(1L))
    expect_true(q[[1L]][2L, 1L] <= 720L && q[[1L]][4L, 1L] >= 721L)
})

test_that("semantic selections bound distinct deep cursors during traversal", {
    tokens <- paste0("value", seq_len(64L))
    content <- paste0("x; ", strrep("(", 18L), "list(", paste(tokens, collapse = ", "), ")", strrep(")", 18L))
    fixture <- provider_fixture(content)
    syntax <- fixture$document$parse_data$syntax_data
    starts <- match(tokens, syntax$text)
    expect_false(anyNA(starts))
    points <- lapply(starts, function(i) list(row = 0L, col = syntax$col1[[i]]))
    limit <- selection_range_limit(points)
    expected <- lapply(starts, function(row) {
        parents <- integer()
        while (row) {
            parents <- c(parents, row)
            row <- syntax$parent_row[[row]]
        }
        expect_gt(length(parents), limit)
        chain <- NULL
        for (i in rev(c(head(parents, limit - 1L), tail(parents, 1L)))) {
            chain <- list(range = navigation_range(fixture$document, syntax, i), parent = chain)
        }
        chain
    })
    # An unrestricted ancestry query here would materialize all 64 paths.
    local_mocked_bindings(syntax_query_rows = function(...) stop("unexpected ancestry query"))
    reply <- selection_range_reply(1L, fixture$uri, fixture$workspace, fixture$document, points)
    expect_identical(reply$result, expected)
})

test_that("semantic selections retain their chain when a shallow ancestry query exhausts", {
    fixture <- provider_fixture(c("# header", "a + b"))
    points <- list(list(row = 0L, col = 1L), list(row = 1L, col = 4L))
    select <- function() selection_range_reply(1L, fixture$uri, fixture$workspace, fixture$document, points)$result
    expected <- select()
    local_mocked_bindings(syntax_query_rows = function(...) NULL)
    expect_identical(select(), expected)
})
