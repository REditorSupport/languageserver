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
