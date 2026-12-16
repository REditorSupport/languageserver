skip_on_cran()

LensInputServer <- R6::R6Class("LensInputServer", inherit = PolicyServer,
    public = list(
        input = NULL,
        fetch = function(...) if (!is.null(self$input) && self$input$size()) self$input$pop()
    ))

lens_package_fixture <- function(editing = c("#' @param value_hint A value to display.",
        "stat <- function(value_hint) value_hint", "stat(3L)"),
    owner = c("Counter <- R6::R6Class('Counter', public = list(", "    get = function(value) value", "))",
        "plain <- function(x) x + 1L", "plain(20L)", "Counter$new()$get(1L)", "Counter$new()$get(2L)")) {
    root <- withr::local_tempdir(.local_envir = parent.frame())
    dir.create(file.path(root, "R"))
    writeLines("Package: lensschedule", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("owner.R", "peer.R", "editing.R"))
    peer <- c("Other <- R6::R6Class('Other', public = list(get = function(...) NULL))",
        "Other$new()$get(3L)", "plain(4L)", "other <- list(get = function(...) NULL)",
        "other$get(5L)", "Other$new()$get(6L)", "Other$new()$get(7L)")
    for (i in seq_along(paths)) writeLines(list(owner, peer, editing)[[i]], paths[[i]])
    w <- policy_workspace(root)
    s <- LensInputServer$new(w)
    s$input <- collections::queue()
    s$register_handlers()
    s$load_workspace(w)
    doc <- policy_open(s, paths[[1L]])
    edit <- policy_open(s, paths[[3L]])
    policy_drain(s)
    while (s$resolve_task_manager$tasks$size()) s$resolve_task_manager$finish()
    expect_identical(w$index$package_documents, "full")
    expect_true(w$index$complete())
    expect_true(w$documents$has(path_to_uri(paths[[2L]])))
    list(server = s, doc = doc, edit = edit, peer = path_to_uri(paths[[2L]]))
}

lens_response <- function(server, id) {
    matches <- Filter(function(x) identical(x$id, id), server$replies)
    if (length(matches)) {
        expect_length(matches, 1L)
        matches[[1L]]
    }
}

# Count the actual receiver proofs. A zero budget still advances one unit and
# makes yielding deterministic on both fast machines and slow check workers.
lens_proof_counter <- function() {
    count <- new.env(parent = emptyenv())
    count$value <- 0L
    original <- member_navigation_access
    testthat::local_mocked_bindings(member_navigation_access = function(...) {
        count$value <- count$value + 1L
        original(...)
    }, .package = "languageserver", .env = parent.frame())
    count
}

# Control the elapsed time between real notifications and worker callbacks.
# The per-slice CPU budget remains independent of this test clock.
lens_test_clock <- function() {
    clock <- new.env(parent = emptyenv())
    clock$now <- 0
    ready <- code_lens_snapshot_ready
    testthat::local_mocked_bindings(code_lens_snapshot_ready = function(request) ready(request, now = clock$now),
        .package = "languageserver", .env = parent.frame())
    clock
}

lens_step <- function(server, count) {
    before <- count$value
    server$process_index_requests(time_budget_ms = 0)
    expect_lte(count$value - before, 1L)
}

lens_finish <- function(server, count, ids) {
    for (i in seq_len(500L)) {
        if (is.null(server$index_requests) || !server$index_requests$size()) break
        lens_step(server, count)
    }
    expect_true(is.null(server$index_requests) || !server$index_requests$size())
    lapply(ids, function(id) {
        reply <- lens_response(server, id)
        expect_false(is.null(reply))
        reply
    })
}

lens_commands <- function(f, lenses) {
    symbols <- vapply(lenses, function(lens) lens$data$symbol, "")
    expect_setequal(symbols, c("get", "plain"))
    expected <- list(get = list(uri = rep(f$doc$uri, 2L), lines = c(6L, 7L), col = 15L, end = 18L),
        plain = list(uri = c(f$doc$uri, f$peer), lines = c(5L, 3L), col = 1L, end = 6L))
    for (name in names(expected)) {
        data <- expected[[name]]
        command <- lenses[[match(name, symbols)]]$command
        expect_identical(command$title, "2 calls")
        expect_identical(command$command, "editor.action.peekLocations")
        sites <- command$arguments[[3L]]
        expect_length(sites, 2L)
        ranges <- lapply(sites, `[[`, "range")
        paths <- vapply(data$uri, function(uri) vscode_command_uri(uri)$path, "", USE.NAMES = FALSE)
        expect_equal(vapply(sites, function(x) x$uri$path, ""), paths)
        expect_equal(vapply(ranges, `[[`, integer(1L), "startLineNumber"), data$lines)
        expect_equal(vapply(ranges, `[[`, integer(1L), "endLineNumber"), data$lines)
        expect_equal(vapply(ranges, `[[`, integer(1L), "startColumn"), rep(data$col, 2L))
        expect_equal(vapply(ranges, `[[`, integer(1L), "endColumn"), rep(data$end, 2L))
    }
}

test_that("prepared R6 CodeLens resolves yield to another editor and keep exact call locations", {
    policy_settings(index_mode = "full", diagnostics = FALSE, member_completion = FALSE, s3_dispatch = FALSE)
    f <- lens_package_fixture()
    s <- f$server
    s$ClientCapabilities <- list(textDocument = list(codeLens = list(resolveSupport = list(properties = "command"))))
    request <- function(id, method, params) s$handle_request(Request$new(id, method, params))
    request(1L, "textDocument/codeLens", list(textDocument = list(uri = f$doc$uri)))
    lenses <- lens_response(s, 1L)$result
    expect_true(all(vapply(lenses, function(lens) is.null(lens$command), logical(1L))))
    member <- Filter(function(lens) !is.null(lens$data$memberDefinition), lenses)[[1L]]
    ordinary <- Filter(function(lens) is.null(lens$data$memberDefinition), lenses)[[1L]]
    count <- lens_proof_counter()
    steps <- 0L
    advance <- advance_code_lens_scan
    testthat::local_mocked_bindings(advance_code_lens_scan = function(...) {
        steps <<- steps + 1L
        advance(...)
    }, .package = "languageserver")
    enqueue <- function(id, method, params) s$input$push(Request$new(id, method, params)$to_json())
    for (id in 2:7) enqueue(id, "codeLens/resolve", member)
    enqueue(8L, "codeLens/resolve", ordinary)
    expect_identical(s$process_input(max_messages = 3L), 3L)
    expect_identical(count$value, 0L)
    lens_step(s, count)
    expect_identical(steps, 0L)
    expect_true(is.null(lens_response(s, 2L)))

    # The next input batch contains both previously queued CodeLens requests
    # and fresh interactive requests, just as when VS Code switches editors.
    edit <- list(textDocument = list(uri = f$edit$uri))
    enqueue(10L, "textDocument/semanticTokens/full", edit)
    enqueue(11L, "textDocument/hover", c(edit, list(position = position(1L, 31L))))
    before <- count$value
    expect_identical(s$process_input(), 6L)
    expect_identical(count$value, before)
    expect_gt(length(lens_response(s, 10L)$result$data), 0L)
    expect_match(paste(lens_response(s, 11L)$result$contents, collapse = " "), "A value to display", fixed = TRUE)
    expect_true(all(vapply(2:8, function(id) is.null(lens_response(s, id)), logical(1L))))
    lens_step(s, count)
    expect_identical(steps, 1L)
    for (id in 3:7) s$input$push(Notification$new("$/cancelRequest", list(id = id))$to_json())
    expect_identical(s$process_input(), 5L)
    expect_true(all(vapply(3:7, function(id) identical(lens_response(s, id)$error$code, ErrorCodes$RequestCancelled), logical(1L))))
    finished <- lens_finish(s, count, c(2L, 8L))
    expect_gt(count$value, 1L)
    lens_commands(f, lapply(finished, `[[`, "result"))
})

test_that("eager CodeLens requests yield and unfinished scans cancel once on cancellation or edit", {
    policy_settings(index_mode = "full", diagnostics = FALSE, member_completion = FALSE, s3_dispatch = FALSE)
    f <- lens_package_fixture()
    s <- f$server
    s$ClientCapabilities <- list(textDocument = list(codeLens = list(resolveSupport = list(properties = "range"))))
    params <- list(textDocument = list(uri = f$doc$uri))
    send <- function(id) s$handle_request(Request$new(id, "textDocument/codeLens", params))
    count <- lens_proof_counter()
    send(1L)
    expect_true(is.null(lens_response(s, 1L)))
    expect_identical(count$value, 0L)
    lens_commands(f, lens_finish(s, count, 1L)[[1L]]$result)
    expect_gt(count$value, 1L)

    send(2L)
    lens_step(s, count)
    cancel_request(s, list(id = 2L))
    expect_identical(lens_response(s, 2L)$error$code, ErrorCodes$RequestCancelled)
    send(3L)
    lens_step(s, count)
    expect_true(is.null(lens_response(s, 3L)))
    updated <- c(f$doc$content, "Counter$new()$get(8L)")
    change <- list(textDocument = list(uri = f$doc$uri, version = 2L),
        contentChanges = list(list(text = paste(updated, collapse = "\n"))))
    s$handle_notification(Notification$new("textDocument/didChange", change))
    expect_identical(f$doc$version, 2L)
    s$parse_task_manager$finish()
    expect_identical(f$doc$parse_data$version, 2L)
    stale <- lens_finish(s, count, 3L)[[1L]]
    expect_identical(stale$error$code, ErrorCodes$RequestCancelled)
    send(4L)
    current <- lens_finish(s, count, 4L)[[1L]]$result
    member <- Filter(function(lens) !is.null(lens$data$memberDefinition), current)[[1L]]
    expect_identical(member$data$version, 2L)
    expect_identical(member$command$title, "3 calls")
    expect_identical(anyDuplicated(vapply(s$replies, `[[`, integer(1L), "id")), 0L)
})

test_that("a peer edit replaces locations already copied by a pending call lens", {
    policy_settings(index_mode = "full", diagnostics = FALSE, member_completion = FALSE, s3_dispatch = FALSE)
    f <- lens_package_fixture(editing = rep("plain(8L)", 150L))
    s <- f$server
    s$handle_request(Request$new(1L, "textDocument/codeLens", list(textDocument = list(uri = f$doc$uri))))
    lens <- Filter(function(lens) identical(lens$data$symbol, "plain"), lens_response(s, 1L)$result)[[1L]]
    state <- new.env(parent = emptyenv())
    state$copied <- 0L
    original <- indexed_reference_locations
    testthat::local_mocked_bindings(indexed_reference_locations = function(index, uri, selected) {
        if (identical(uri, f$edit$uri)) state$copied <- state$copied + length(selected)
        original(index, uri, selected)
    }, .package = "languageserver")
    s$handle_request(Request$new(2L, "codeLens/resolve", lens))
    count <- lens_proof_counter()
    for (i in seq_len(100L)) {
        if (state$copied) break
        lens_step(s, count)
    }
    expect_gt(state$copied, 0L)
    expect_lt(state$copied, 150L)
    expect_true(is.null(lens_response(s, 2L)))
    change <- list(textDocument = list(uri = f$edit$uri, version = 2L),
        contentChanges = list(list(text = "# new line\nplain(999L)")))
    s$handle_notification(Notification$new("textDocument/didChange", change))
    expect_identical(f$doc$version, 1L)
    expect_identical(f$edit$version, 2L)
    # A busy parse worker must not allow a scan to publish the old offsets
    # or a partial count obtained by silently skipping the unparsed source.
    for (i in seq_len(12L)) lens_step(s, count)
    expect_true(is.null(lens_response(s, 2L)))
    s$parse_task_manager$finish()
    expect_identical(f$edit$parse_data$version, 2L)
    result <- lens_finish(s, count, 2L)[[1L]]$result
    expect_identical(result$command$title, "3 calls")
    sites <- result$command$arguments[[3L]]
    peer <- Filter(function(x) identical(x$uri$path, vscode_command_uri(f$edit$uri)$path), sites)
    expect_length(peer, 1L)
    expect_identical(peer[[1L]]$range$startLineNumber, 2L)
    for (name in c("doc", "peer")) {
        uri <- if (name == "doc") f$doc$uri else f$peer
        hit <- Filter(function(x) identical(x$uri$path, vscode_command_uri(uri)$path), sites)
        expect_length(hit, 1L)
        expect_identical(hit[[1L]]$range$startLineNumber, if (name == "doc") 5L else 3L)
    }
})

test_that("a newly parsed package owner releases Signature Help ahead of the CodeLens backlog", {
    policy_settings(index_mode = "auto", diagnostics = FALSE, member_completion = FALSE, s3_dispatch = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: lenspriority", file.path(root, "DESCRIPTION"))
    caller <- file.path(root, "R", "caller.R")
    helper <- file.path(root, "R", "helper.R")
    writeLines(c("plain <- function() 1L", "plain()", "closed_named_helper(4L)"), caller)
    writeLines("closed_named_helper <- function(from_owner, extra = 3L) from_owner", helper)
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    doc <- policy_open(s, caller)
    policy_drain(s)
    while (s$resolve_task_manager$tasks$size()) s$resolve_task_manager$finish()
    expect_identical(w$index$package_documents, "catalog")
    expect_false(w$documents$has(path_to_uri(helper)))

    params <- list(textDocument = list(uri = doc$uri))
    s$handle_request(Request$new(1L, "textDocument/codeLens", params))
    lens <- lens_response(s, 1L)$result[[1L]]
    expect_identical(lens$data$symbol, "plain")
    for (id in 2:7) s$handle_request(Request$new(id, "codeLens/resolve", lens))
    expect_true(all(vapply(s$index_requests$values(), function(request) !is.null(request$package_request), logical(1L))))
    s$process_index_requests(time_budget_ms = Inf)
    expect_true(all(vapply(s$index_requests$values(), function(request) !is.null(request$lens_scan), logical(1L))))
    s$handle_request(Request$new(8L, "textDocument/signatureHelp", c(params, list(position = position(2L, 21L)))))
    expect_true(is.null(lens_response(s, 8L)))
    expect_equal(s$index_requests$size(), 7L)
    s$process_workspace_documents(max_documents = 1L)
    s$parse_task_manager$finish()
    expect_false(w$index$document_pending(path_to_uri(helper)))

    # A zero budget admits one queued request. The six older lens scans are
    # runnable too, but the editor has been waiting just for this owner.
    s$process_index_requests(time_budget_ms = 0)
    signature <- lens_response(s, 8L)$result$signatures[[1L]]
    expect_identical(signature$label, "closed_named_helper(from_owner, extra = 3L)")
    expect_true(all(vapply(2:7, function(id) is.null(lens_response(s, id)), logical(1L))))
    expect_equal(s$index_requests$size(), 6L)
    for (id in 2:7) cancel_request(s, list(id = id))
    expect_equal(s$index_requests$size(), 0L)
})

test_that("ordinary call counts finish through metadata churn while repeated member invalidations cancel", {
    policy_settings(index_mode = "full", diagnostics = FALSE, member_completion = FALSE, s3_dispatch = FALSE)
    f <- lens_package_fixture(editing = rep("plain(8L)", 150L))
    s <- f$server
    w <- s$get_workspace(f$doc$uri)
    params <- list(textDocument = list(uri = f$doc$uri))
    s$handle_request(Request$new(1L, "textDocument/codeLens", params))
    lenses <- lens_response(s, 1L)$result
    named <- stats::setNames(lenses, vapply(lenses, function(lens) lens$data$symbol, ""))
    s$handle_request(Request$new(2L, "codeLens/resolve", named$plain))
    s$handle_request(Request$new(3L, "codeLens/resolve", named$get))
    snapshots <- list(member_index_freeze(member_generic_index("")),
        member_index_freeze(member_generic_index("added <- function() 1L")))
    clock <- lens_test_clock()
    for (tick in seq_len(50L)) {
        clock$now <- tick
        # The real callback updates attachments and S3 revisions even when
        # the file text stays current. Changing exclusions can also reapply
        # the accepted parse through text_sync() and update its disk summary.
        variant <- 1L + tick %% 2L
        resolve_callback(s, f$edit$uri, f$edit$version,
            list(requested = f$edit$requested_packages, packages = if (variant == 1L) "base" else c("base", "stats"),
                members = list(changing = snapshots[[variant]]),
                attachment_exclusions = if (variant == 2L) list(stats = "filter")))
        s$process_index_requests(time_budget_ms = 0)
        if (!s$index_requests$size()) break
    }
    expect_equal(s$index_requests$size(), 0L)
    expect_identical(lens_response(s, 2L)$result$command$title, "152 calls")
    expect_identical(lens_response(s, 3L)$error$code, ErrorCodes$RequestCancelled)
    expect_null(lens_response(s, 3L)$result)
    s$handle_request(Request$new(4L, "codeLens/resolve", named$get))
    reply <- lens_finish(s, lens_proof_counter(), 4L)[[1L]]
    expect_identical(reply$result$command$title, "2 calls")
})

test_that("eager lenses finish explicitly under sustained peer edits without publishing mixed locations", {
    policy_settings(index_mode = "full", diagnostics = FALSE, member_completion = FALSE, s3_dispatch = FALSE)
    f <- lens_package_fixture(editing = rep("plain(8L)", 150L))
    s <- f$server
    s$ClientCapabilities <- list(textDocument = list(codeLens = list(resolveSupport = list(properties = "range"))))
    params <- list(textDocument = list(uri = f$doc$uri))
    s$handle_request(Request$new(1L, "textDocument/codeLens", params))
    count <- lens_proof_counter()
    lens_step(s, count)
    clock <- lens_test_clock()
    before <- count$value
    for (version in 2:12) {
        clock$now <- version * 2
        change <- list(textDocument = list(uri = f$edit$uri, version = version),
            contentChanges = list(list(text = paste(rep("plain(1L)", version), collapse = "\n"))))
        s$input$push(Notification$new("textDocument/didChange", change)$to_json())
        expect_identical(s$process_input(max_messages = 1L), 1L)
        s$parse_task_manager$finish()
        s$process_index_requests(time_budget_ms = 0)
        if (!s$index_requests$size()) break
    }
    expect_equal(s$index_requests$size(), 0L)
    expect_gte(clock$now, 14)
    expect_lte(clock$now, 16)
    expect_identical(count$value, before)
    expect_identical(f$doc$version, 1L)
    expect_identical(lens_response(s, 1L)$error$code, ErrorCodes$RequestCancelled)
    expect_null(lens_response(s, 1L)$result)
    expect_identical(s$process_input(), 0L)
    s$handle_request(Request$new(2L, "textDocument/codeLens", params))
    result <- lens_finish(s, count, 2L)[[1L]]$result
    lens <- Filter(function(x) identical(x$data$symbol, "plain"), result)[[1L]]
    expect_identical(lens$command$title, sprintf("%d calls", f$edit$version + 2L))
    expect_identical(anyDuplicated(vapply(s$replies, `[[`, integer(1L), "id")), 0L)
})

test_that("ordinary lens epochs observe peer lifecycle even at the same version and file count", {
    policy_settings(index_mode = "full", diagnostics = FALSE, member_completion = FALSE, s3_dispatch = FALSE)
    f <- lens_package_fixture()
    s <- f$server
    w <- s$get_workspace(f$doc$uri)
    source <- function() code_lens_context(w, FALSE)
    peer <- f$edit
    first <- source()
    s$text_sync(peer$uri, peer, parse = TRUE)
    expect_identical(source(), first)
    peer$did_close()
    closed <- source()
    expect_false(identical(first, closed))
    peer$did_open()
    reopened <- source()
    expect_false(identical(closed, reopened))

    text <- list(uri = peer$uri, version = peer$version, languageId = "r", text = paste(peer$content, collapse = "\n"))
    size <- w$documents$size()
    s$handle_notification(Notification$new("textDocument/didOpen", list(textDocument = text)))
    expect_identical(w$documents$size(), size)
    expect_false(identical(reopened, source()))
    replaced <- source()
    # An old, detached document can no longer invalidate this workspace.
    peer$set_content(2L, "old_overlay <- 0L")
    expect_identical(source(), replaced)
    current <- w$documents$get(peer$uri)
    parsed <- parse_document(current$uri, current$content, include_xml = FALSE)
    parsed$version <- current$version
    w$update_parse_data(current$uri, parsed)
    expect_false(identical(source(), replaced))
})

test_that("six member lenses finish through opening and rapidly editing a prepared peer", {
    policy_settings(index_mode = "full", diagnostics = FALSE, member_completion = FALSE, s3_dispatch = FALSE)
    names <- c("get", "set", "has", "remove", "clear", "size")
    methods <- paste0("    ", names, " = function(value) value", c(rep(",", length(names) - 1L), ""))
    owner <- c("Counter <- R6::R6Class('Counter', public = list(", methods, "))",
        paste0("Counter$new()$", names, "(1L)"))
    f <- lens_package_fixture(owner = owner)
    s <- f$server
    s$handle_request(Request$new(1L, "textDocument/codeLens", list(textDocument = list(uri = f$doc$uri))))
    lenses <- Filter(function(lens) !is.null(lens$data$memberDefinition), lens_response(s, 1L)$result)
    expect_setequal(vapply(lenses, function(lens) lens$data$symbol, ""), names)
    ids <- seq_along(lenses) + 1L
    for (i in seq_along(lenses)) s$handle_request(Request$new(ids[[i]], "codeLens/resolve", lenses[[i]]))

    clock <- lens_test_clock()
    turn <- function(elapsed) {
        clock$now <- elapsed
        for (i in seq_along(ids)) s$process_index_requests(time_budget_ms = 0)
        expect_true(all(vapply(ids, function(id) is.null(lens_response(s, id)), logical(1L))))
    }
    turn(20)
    content <- read_text_lines(path_from_uri(f$peer))
    open <- list(uri = f$peer, languageId = "r", version = 1L, text = paste(content, collapse = "\n"))
    s$handle_notification(Notification$new("textDocument/didOpen", list(textDocument = open)))
    turn(20.01)
    for (version in 2:3) {
        text <- paste(c(content, sprintf("edited_value <- %dL", version)), collapse = "\n")
        change <- list(textDocument = list(uri = f$peer, version = version), contentChanges = list(list(text = text)))
        s$handle_notification(Notification$new("textDocument/didChange", change))
        turn(20 + version / 10)
        s$parse_task_manager$finish()
        turn(20 + version / 10 + 0.01)
    }
    w <- s$get_workspace(f$peer)
    peer <- w$documents$get(f$peer)
    expect_identical(peer$parse_data$version, 3L)
    # A slow package callback can land in a later restart window after the
    # entire open/edit burst. It still can't mix old and new locations.
    resolve_callback(s, peer$uri, peer$version,
        list(requested = peer$requested_packages, packages = "base", members = list(),
            attachment_exclusions = list(base = "mean")))
    turn(27)
    clock$now <- 1000  # A stable epoch can finish however long the lens takes.
    replies <- lens_finish(s, lens_proof_counter(), ids)
    for (i in seq_along(replies)) {
        reply <- replies[[i]]
        expect_null(reply$error)
        lens <- reply$result
        expect_identical(lens$command$title, "1 call")
        hit <- lens$command$arguments[[3L]][[1L]]
        expect_identical(hit$uri, vscode_command_uri(f$doc$uri))
        expect_identical(hit$range$startLineNumber, length(methods) + 2L + match(lens$data$symbol, names))
    }
    expect_identical(anyDuplicated(vapply(s$replies, `[[`, integer(1L), "id")), 0L)
})
