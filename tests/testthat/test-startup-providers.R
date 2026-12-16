skip_on_cran()

test_that("open-document providers remain available during package discovery and peer preparation", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: startupfixture", file.path(root, "DESCRIPTION"))
    caller <- file.path(root, "R", "caller.R")
    peers <- file.path(root, "R", c("first.R", "second.R"))
    writeLines("shared_target <- function(x) x", peers[[1L]])
    writeLines("shared_target <- function(y) y", peers[[2L]])
    lines <- c("#' @param startup_input Input used in this calculation.",
        "startup_calculate <- function(startup_input, adjustment = 2L) {",
        "  transformed <- sum(startup_input, na.rm = TRUE)", "  glue::glue('{startup_input}')",
        "  transformed + adjustment", "}", "startup_calculate(1L, 3L)", "startup_calc", "shared_target(1L)")
    writeLines(lines, caller)
    workspace <- policy_workspace(root)
    server <- PolicyServer$new(workspace)
    server$register_handlers()
    server$load_workspace(workspace)
    doc <- policy_open(server, caller)
    peer <- path_to_uri(peers[[1L]])
    server$member_task_manager <- policy_manager()
    managers <- list(server$resolve_task_manager, server$member_task_manager)
    for (manager in managers) {
        manager$has_work <- local({
            tasks <- manager$tasks
            function() tasks$size() > 0L
        })
        manager$tasks$set(peer, TRUE)
    }
    methods <- list(completion = list(position = position(7L, 12L)),
        hover = list(position = position(2L, 24L)), signatureHelp = list(position = position(6L, 24L)),
        `semanticTokens/full` = list(),
        `semanticTokens/range` = list(range = range(position(2L, 0L), position(5L, 0L))))
    submit <- function(first) {
        ids <- stats::setNames(first + seq_along(methods), names(methods))
        for (method in names(methods)) {
            params <- c(list(textDocument = list(uri = doc$uri)), methods[[method]])
            server$handle_request(Request$new(ids[[method]], paste0("textDocument/", method), params))
        }
        ids
    }
    delivered <- function() vapply(server$replies, `[[`, integer(1L), "id")
    collect <- function(ids) {
        expect_true(all(ids %in% delivered()), info = paste(names(ids)[!ids %in% delivered()], collapse = ", "))
        lapply(ids, function(id) {
            i <- match(id, delivered())
            if (!is.na(i)) {
                expect_null(server$replies[[i]]$error)
                server$replies[[i]]$result
            }
        })
    }
    labels <- function(result) vapply(result$items, `[[`, "", "label")

    # Dispatch the same way as the transport, before the first parse or disk discovery.
    early_ids <- submit(0L)
    expect_null(doc$parse_data)
    expect_true(early_ids[["completion"]] %in% delivered())
    server$parse_task_manager$finish()
    server$process_pending_replies(time_budget_ms = Inf)
    server$process_index_requests(time_budget_ms = Inf)
    early <- collect(early_ids)
    expect_true("startup_calculate" %in% labels(early$completion))
    expect_match(paste(early$hover$contents, collapse = " "), "Input used in this calculation", fixed = TRUE)
    expect_match(paste(early$signatureHelp$signatures[[1L]]$label, collapse = " "),
        "startup_calculate(startup_input, adjustment = 2L)", fixed = TRUE)
    expect_gt(length(early$`semanticTokens/full`$data), 0L)
    expect_gt(length(early$`semanticTokens/range`$data), 0L)
    expect_true(workspace$index$discovering)
    expect_false(workspace$documents$has(peer))

    # Two source definitions force a genuine whole-package request. Hold
    # those source workers and check that later local reads overtake it.
    policy_drain(server)
    server$handle_request(Request$new(100L, "textDocument/references", list(
        textDocument = list(uri = doc$uri), position = position(8L, 3L),
        context = list(includeDeclaration = TRUE))))
    expect_false(100L %in% delivered())
    expect_false(workspace$index$complete())
    loading <- collect(submit(10L))
    expect_false(100L %in% delivered())

    # Finish indexing while unrelated namespace and member jobs remain held.
    policy_drain(server)
    expect_true(workspace$index$complete())
    for (manager in managers) manager$tasks$set(peer, TRUE)
    metadata <- collect(submit(20L))
    expect_true(all(vapply(managers, function(manager) manager$has(peer), logical(1L))))
    for (manager in managers) {
        manager$tasks$remove(peer)
        while (manager$tasks$size()) manager$finish()
    }
    server$process_index_requests(time_budget_ms = Inf)
    prepared <- collect(submit(30L))
    expect_identical(anyDuplicated(delivered()), 0L)
    resolved <- setdiff(names(prepared), "completion")
    expect_identical(early[resolved], prepared[resolved])
    expect_identical(loading[resolved], prepared[resolved])
    expect_identical(loading$completion$items, prepared$completion$items)
    expect_identical(metadata[resolved], prepared[resolved])
    expect_identical(metadata$completion$items, prepared$completion$items)
    expect_true(metadata$completion$isIncomplete)
    expect_false(prepared$completion$isIncomplete)
})

test_that("superseding a package edit keeps providers on the newest open snapshot during preparation", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: editingfixture", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("active.R", "peer.R"))
    code <- function(name, argument, number) {
        c(paste("#' @param", argument, paste("Current", name)),
            sprintf("%s <- function(%s, adjustment = %dL) {", name, argument, number),
            sprintf("  sum(%s, adjustment)", argument), "}", paste0(name, "(1L, 2L)"), "startup_")
    }
    writeLines(code("startup_first", "original", 1L), paths[[1L]])
    writeLines("unrelated <- function() NULL", paths[[2L]])
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    doc <- policy_open(s, paths[[1L]])
    s$parse_task_manager$finish()
    peer <- path_to_uri(paths[[2L]])
    s$member_task_manager <- policy_manager()
    for (manager in list(s$resolve_task_manager, s$member_task_manager)) {
        manager$has_work <- function() TRUE
        manager$tasks$set(peer, TRUE)
    }
    edit <- function(version, lines) {
        changes <- list(list(text = paste(lines, collapse = "\n")))
        text_document_did_change(s, list(textDocument = list(uri = doc$uri, version = version), contentChanges = changes))
    }
    send <- function(id, method, ...) {
        params <- c(list(textDocument = list(uri = doc$uri)), list(...))
        s$handle_request(Request$new(id, paste0("textDocument/", method), params))
    }
    ids <- function() vapply(s$replies, `[[`, integer(1L), "id")

    edit(2L, code("startup_intermediate", "former", 2L))
    obsolete <- s$parse_task_manager$tasks$get(doc$uri)$.__enclos_env__$private
    send(1L, "semanticTokens/full")
    expect_length(s$replies, 0L)
    current <- code("startup_latest", "latest_input", 3L)
    edit(3L, current)
    send(2L, "completion", position = position(5L, 8L))
    send(3L, "hover", position = position(2L, 10L))
    send(4L, "signatureHelp", position = position(4L, nchar(current[[5L]]) - 2L))
    send(5L, "semanticTokens/full")
    area <- range(position(1L, 0L), position(3L, 0L))
    send(6L, "semanticTokens/range", range = area)
    s$parse_task_manager$finish()
    s$process_pending_replies(time_budget_ms = Inf)
    s$process_index_requests(time_budget_ms = Inf)
    expect_setequal(ids(), 1:6)
    replies <- s$replies[match(1:6, ids())]
    expect_equal(replies[[1L]]$error$code, ErrorCodes$RequestCancelled)
    names <- vapply(replies[[2L]]$result$items, `[[`, "", "label")
    expect_true("startup_latest" %in% names)
    expect_false(any(c("startup_first", "startup_intermediate") %in% names))
    expect_match(paste(replies[[3L]]$result$contents, collapse = " "), "Current startup_latest", fixed = TRUE)
    expect_match(replies[[4L]]$result$signatures[[1L]]$label, "startup_latest(latest_input, adjustment = 3L)", fixed = TRUE)
    expect_equal(replies[[4L]]$result$activeParameter, 1L)
    expected <- parse_document(doc$uri, current, include_xml = FALSE)$semantic_data
    expect_identical(replies[[5L]]$result$data, expected$encoded)
    expect_identical(replies[[6L]]$result$data, semantic_data_for_range(expected, area)$encoded)
    expect_true(w$index$discovering)
    expect_true(s$resolve_task_manager$has(peer) && s$member_task_manager$has(peer))

    # A stale worker can finish after cancellation. It cannot replace the
    # accepted version or answer its request a second time.
    obsolete$callback(do.call(obsolete$target, obsolete$args))
    s$process_pending_replies(time_budget_ms = Inf)
    s$process_index_requests(time_budget_ms = Inf)
    expect_identical(doc$parse_data$version, 3L)
    expect_identical(doc$parsed_content, current)
    expect_identical(sort(ids()), 1:6)
})

test_that("an actual editor request burst can displace a held closed-file parse", {
    skip_on_cran()
    withr::local_envvar(R_COVR = "false")
    policy_settings(diagnostics = FALSE, parse_delay = 60)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: heldfixture", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("active.R", "peer.R"))
    writeLines("worker_hot_old <- 1L", paths[[1L]])
    writeLines("closed_worker_value <- 42L", paths[[2L]])
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    doc <- policy_open(s, paths[[1L]])
    s$parse_task_manager$finish()
    manager <- TaskManager$new("parse", use_session = TRUE, min_idle_sessions = 0L,
        max_running_tasks = 1L, cancellation_grace = 0.1, reserve_editor = TRUE)
    s$parse_task_manager <- manager
    started <- file.path(root, "started")
    release <- file.path(root, "release")
    withr::defer({
        if (!file.exists(release)) file.create(release)
        manager$stop()
    })

    # Hold the actual disk parse at worker entry. Its normal target, arguments,
    # retry classification and installation callback all remain in use.
    peer <- path_to_uri(paths[[2L]])
    disk <- s$load_index_document(w, peer)
    task <- manager$get_task(peer)
    expect_true(task$background_parse)
    job <- task$.__enclos_env__$private
    job$args <- list(started = started, release = release, parse = job$target, args = job$args)
    hold <- function(started, release, parse, args) {
        cat("disk\n", file = started, append = TRUE)
        while (!file.exists(release)) Sys.sleep(0.02)
        do.call(parse, args)
    }
    environment(hold) <- baseenv()
    job$target <- hold
    results <- new.env(parent = emptyenv())
    results$disk <- 0L
    install <- job$callback
    job$callback <- function(value) {
        results$disk <- results$disk + 1L
        install(value)
    }
    pump <- function(done) {
        deadline <- Sys.time() + 30
        while (!done() && Sys.time() < deadline) {
            manager$check_tasks()
            manager$run_tasks()
            s$process_pending_replies(time_budget_ms = Inf)
            s$process_index_requests(time_budget_ms = Inf)
            if (manager$running_count() > 1L) stop("Exceeded the single parse worker limit")
            Sys.sleep(0.01)
        }
        expect_true(done())
    }
    pump(function() file.exists(started))
    edited <- c("#' @param latest_input Edited worker input.",
        "worker_hot_current <- function(latest_input, step = 4L) {", "  sum(latest_input, step)", "}",
        "worker_hot_current(1L, 2L)", "worker_hot_")
    changes <- list(list(text = paste(edited, collapse = "\n")))
    change <- list(textDocument = list(uri = doc$uri, version = 2L), contentChanges = changes)
    s$handle_notification(Notification$new("textDocument/didChange", change))
    area <- range(position(1L, 0L), position(3L, 0L))
    methods <- list(completion = list(position = position(5L, 11L)),
        hover = list(position = position(2L, 10L)), signatureHelp = list(position = position(4L, 25L)),
        `semanticTokens/full` = list(), `semanticTokens/range` = list(range = area))
    for (i in seq_along(methods)) {
        params <- c(list(textDocument = list(uri = doc$uri)), methods[[i]])
        s$handle_request(Request$new(i, paste0("textDocument/", names(methods)[[i]]), params))
    }
    pump(function() length(s$replies) == length(methods))
    expect_identical(results$disk, 0L)
    expect_null(disk$parse_data)
    expect_identical(doc$parse_data$version, 2L)
    ids <- vapply(s$replies, `[[`, integer(1L), "id")
    expect_setequal(ids, seq_along(methods))
    replies <- s$replies[match(seq_along(methods), ids)]
    labels <- vapply(replies[[1L]]$result$items, `[[`, "", "label")
    expect_true("worker_hot_current" %in% labels)
    expect_false("worker_hot_old" %in% labels)
    expect_match(paste(replies[[2L]]$result$contents, collapse = " "), "Edited worker input", fixed = TRUE)
    expect_match(replies[[3L]]$result$signatures[[1L]]$label, "worker_hot_current(latest_input, step = 4L)", fixed = TRUE)
    expect_equal(replies[[3L]]$result$activeParameter, 1L)
    expected <- parse_document(doc$uri, edited, include_xml = FALSE)$semantic_data
    expect_identical(replies[[4L]]$result$data, expected$encoded)
    expect_identical(replies[[5L]]$result$data, semantic_data_for_range(expected, area)$encoded)

    file.create(release)
    pump(function() !manager$has_work())
    expect_identical(results$disk, 1L)
    expect_identical(names(disk$parse_data$definitions), "closed_worker_value")
    expect_identical(readLines(started), rep("disk", 2L))
    expect_identical(vapply(s$replies, `[[`, integer(1L), "id"), ids)
})

test_that("package name completion adds closed declarations and resolves the selected owner", {
    policy_settings(diagnostics = FALSE, snippet_support = TRUE, completion_label_details = TRUE, max_completions = 200L)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: startupfixture", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("active.R", "peer.R", "other.R", "value.R"))
    writeLines(c("startup_local_match <- function() 1L", "startup_", "stats::startup_"), paths[[1L]])
    writeLines(c("#' Documented closed helper.", "startup_closed_helper <- function(from_peer) from_peer"), paths[[2L]])
    writeLines("other_function <- function() NULL", paths[[3L]])
    writeLines(c("#' Documented closed value.", "startup_value <- 4L"), paths[[4L]])
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$ClientCapabilities <- list(textDocument = list(completion = list(
        completionItem = list(snippetSupport = TRUE, labelDetailsSupport = TRUE))))
    s$load_workspace(w)
    doc <- policy_open(s, paths[[1L]])
    point <- list(textDocument = list(uri = doc$uri), position = position(1L, 8L))
    query <- function(id, params = point) {
        s$handle_request(Request$new(id, "textDocument/completion", params))
        reply <- s$replies[[length(s$replies)]]
        expect_identical(reply$id, id)
        expect_null(reply$error)
        reply$result
    }
    early <- query(1L)
    expect_true(early$isIncomplete)
    expect_true("startup_local_match" %in% vapply(early$items, `[[`, "", "label"))
    # After the open parse, discovery is still pending and clients need to
    # retrigger a partial list as the rest of the package becomes available.
    s$parse_task_manager$finish()
    expect_true(w$index$discovering)
    expect_true(query(2L)$isIncomplete)
    policy_drain(s)
    expect_true(s$resolve_task_manager$has(doc$uri))
    expect_true(query(3L)$isIncomplete)
    while (s$resolve_task_manager$tasks$size()) s$resolve_task_manager$finish()
    # A different document can still be preparing its namespaces.
    s$resolve_task_manager$tasks$set(path_to_uri(paths[[3L]]), TRUE)
    visible <- query(13L)
    expect_false(visible$isIncomplete)
    items <- stats::setNames(visible$items, vapply(visible$items, `[[`, "", "label"))
    expect_true(all(c("startup_local_match", "startup_closed_helper", "startup_value") %in% names(items)))
    expect_identical(items$startup_closed_helper$kind, CompletionItemKind$Function)
    expect_identical(items$startup_closed_helper$insertText, "startup_closed_helper($0)")
    expect_identical(items$startup_closed_helper$labelDetails$detail, "(from_peer)")
    expect_identical(items$startup_closed_helper$data$context_uri, doc$uri)
    expect_identical(items$startup_value$kind, CompletionItemKind$Field)
    expect_identical(w$index$package_documents, "catalog")
    expect_false(w$documents$has(path_to_uri(paths[[2L]])))
    qualified <- query(10L, list(textDocument = list(uri = doc$uri), position = position(2L, 15L)))
    expect_false(any(startsWith(vapply(qualified$items, `[[`, "", "label"), "startup_")))
    lsp_settings$set("max_completions", 2L)
    limited <- query(11L)
    expect_true(limited$isIncomplete)
    expect_length(limited$items, 2L)

    s$handle_request(Request$new(4L, "completionItem/resolve", items$startup_closed_helper))
    policy_drain(s)
    reply <- s$replies[[length(s$replies)]]
    expect_identical(reply$id, 4L)
    expect_match(reply$result$documentation$value, "Documented closed helper", fixed = TRUE)
    expect_false(w$documents$has(path_to_uri(paths[[3L]])))
    expect_false(w$documents$has(path_to_uri(paths[[4L]])))
    s$handle_request(Request$new(5L, "completionItem/resolve", items$startup_value))
    policy_drain(s)
    reply <- s$replies[[length(s$replies)]]
    expect_identical(reply$id, 5L)
    expect_match(paste(reply$result$documentation$value, collapse = " "), "Documented closed value", fixed = TRUE)
    expect_false(w$documents$has(path_to_uri(paths[[3L]])))
    materialized <- query(12L)
    expect_identical(vapply(limited$items, `[[`, "", "label"), vapply(materialized$items, `[[`, "", "label"))
})

test_that("queued workspace searches yield between ready responses for an open-file read", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: yieldingfixture", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("active.R", "peer.R"))
    writeLines(c("available_now <- 1L", "available_"), paths[[1L]])
    writeLines("closed_peer <- function() 2L", paths[[2L]])
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    doc <- policy_open(s, paths[[1L]])
    s$handle_request(Request$new(1L, "workspace/symbol", list(query = "available_now")))
    s$handle_request(Request$new(2L, "workspace/symbol", list(query = "closed_peer")))
    # Finish the source workers without running their queued client requests.
    for (i in seq_len(50L)) {
        w$index$process_batch()
        s$process_workspace_documents(time_budget_ms = Inf)
        s$index_task_manager$finish()
        s$parse_task_manager$finish()
        if (w$index$complete()) break
    }
    expect_true(w$index$complete())
    expect_length(s$replies, 0L)
    s$process_index_requests(time_budget_ms = 0L)
    expect_length(s$replies, 1L)
    params <- list(textDocument = list(uri = doc$uri), position = position(1L, 10L))
    s$handle_request(Request$new(3L, "textDocument/completion", params))
    expect_identical(s$replies[[2L]]$id, 3L)
    expect_true("available_now" %in% vapply(s$replies[[2L]]$result$items, `[[`, "", "label"))
    s$process_index_requests(time_budget_ms = Inf)
    expect_setequal(vapply(s$replies, `[[`, integer(1L), "id"), 1:3)
})

test_that("catalog completion follows file scope, redefinitions and editor overlays", {
    policy_settings()
    root <- withr::local_tempdir()
    dirs <- file.path(root, c("one", "two"))
    for (dir in dirs) {
        dir.create(file.path(dir, "R"), recursive = TRUE)
        writeLines(paste("Package:", basename(dir)), file.path(dir, "DESCRIPTION"))
    }
    paths <- c(file.path(dirs[[1L]], "R", c("a.R", "b.R")), file.path(dirs[[2L]], "R", "c.R"))
    for (path in paths[1:2]) writeLines("same <- function() NULL", path)
    writeLines("elsewhere <- 1L", paths[[3L]])
    idx <- WorkspaceIndex$new(root)
    idx$package_documents <- "catalog"
    for (path in paths) idx$update_path(path)
    labels <- function() idx$package_completion_labels(path_to_uri(paths[[1L]]))
    expect_identical(labels()$functions, "same")
    expect_length(labels()$fields, 0L)
    writeLines("same <- 1L", paths[[1L]])
    idx$update_path(paths[[1L]])
    expect_identical(labels()$functions, "same")
    expect_identical(labels()$fields, "same")
    idx$await_parse(path_to_uri(paths[[1L]]), cacheable = FALSE)
    expect_length(labels()$fields, 0L)
    idx$remove(path_to_uri(paths[[2L]]))
    expect_length(labels()$functions, 0L)
    expect_identical(idx$package_completion_labels(path_to_uri(paths[[3L]]))$fields, "elsewhere")
})

test_that("an unknown ordinary call waits for its closed package declaration", {
    policy_settings(diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: startupfixture", file.path(root, "DESCRIPTION"))
    paths <- file.path(root, "R", c("caller.R", "peer.R"))
    writeLines("startup_closed_helper(1L, 2L)", paths[[1L]])
    content <- c("#' A function from a closed source.",
        "startup_closed_helper <- function(from_peer, extra = 3L) from_peer + extra")
    writeLines(content, paths[[2L]])
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    doc <- policy_open(s, paths[[1L]])
    text_document <- list(uri = doc$uri)
    s$handle_request(Request$new(1L, "textDocument/hover", list(textDocument = text_document, position = position(0L, 6L))))
    s$handle_request(Request$new(2L, "textDocument/signatureHelp", list(textDocument = text_document, position = position(0L, 26L))))
    policy_drain(s)
    ids <- vapply(s$replies, `[[`, integer(1L), "id")
    expect_setequal(ids, 1:2)
    expect_match(paste(s$replies[[match(1L, ids)]]$result$contents, collapse = " "), "A function from a closed source", fixed = TRUE)
    signature <- s$replies[[match(2L, ids)]]$result
    expect_match(signature$signatures[[1L]]$label, "startup_closed_helper(from_peer, extra = 3L)", fixed = TRUE)
    expect_equal(signature$activeParameter, 1L)
})

test_that("a pending editor request promotes its closed source past unrelated reads and parses", {
    policy_settings(diagnostics = FALSE, member_completion = FALSE, s3_dispatch = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: priorityfixture", file.path(root, "DESCRIPTION"))
    names <- c("caller", "first", "already_read", "backlog", "required")
    paths <- file.path(root, "R", paste0(names, ".R"))
    writeLines(c("required(1)", "already_read(2)"), paths[[1L]])
    for (i in 2:5) writeLines(paste0(names[[i]], " <- function(value) value"), paths[[i]])
    w <- policy_workspace(root)
    s <- PolicyServer$new(w)
    s$register_handlers()
    s$load_workspace(w)
    doc <- policy_open(s, paths[[1L]])
    policy_drain(s)

    # A deep request has already put every peer into the disk queue in
    # deterministic order. Leave an unrelated completed read ahead of both
    # targets in the parse scheduler and the final target behind a disk read.
    manager <- TaskManager$new("parse", max_running_tasks = 2L, reserve_editor = TRUE)
    withr::defer(manager$stop())
    scheduler <- manager$.__enclos_env__$private
    scheduler$max_running_tasks <- 2L
    s$parse_task_manager <- manager
    uris <- unname(vapply(paths, path_to_uri, ""))
    w$index$package_documents <- "loading"
    for (uri in uris[-1L]) s$.__enclos_env__$private$queue_workspace_document(w, uri)
    s$process_workspace_documents(max_documents = 2L, time_budget_ms = Inf)
    expect_true(manager$has(uris[[2L]]) && manager$has(uris[[3L]]))
    request <- function(id, row) {
        params <- list(textDocument = list(uri = doc$uri), position = position(row, nchar(doc$line0(row)) - 1L))
        s$handle_request(Request$new(id, "textDocument/signatureHelp", params))
    }
    request(1L, 0L)
    s$process_index_requests(time_budget_ms = Inf)
    s$process_workspace_documents(max_documents = 1L)
    expect_true(manager$has(uris[[5L]]))
    expect_false(w$documents$has(uris[[4L]]))
    expect_true(manager$get_task(uris[[5L]])$background_parse)
    manager$add_task("open-editor", Task$new(identity, list(1L)))
    expect_identical(unlist(scheduler$schedule()$ids, use.names = FALSE), c("open-editor", uris[[5L]]))
    manager$cancel("open-editor")

    task <- manager$get_task(uris[[5L]])$.__enclos_env__$private
    manager$cancel(uris[[5L]])
    task$callback(do.call(task$target, task$args))
    s$process_index_requests(time_budget_ms = Inf)
    expect_identical(s$replies[[1L]]$result$signatures[[1L]]$label, "required(value)")
    expect_true(manager$has(uris[[2L]]) && manager$has(uris[[3L]]))
    generation <- w$documents$get(uris[[5L]])$parse_generation
    s$process_workspace_documents(time_budget_ms = Inf)
    expect_identical(w$documents$get(uris[[5L]])$parse_generation, generation)
    expect_false(manager$has(uris[[5L]]))

    # A source already submitted to the parse manager uses the same priority
    # without replacing its task or restarting the read.
    existing <- manager$get_task(uris[[3L]])
    request(2L, 1L)
    expect_identical(manager$get_task(uris[[3L]]), existing)
    expect_identical(unlist(scheduler$schedule()$ids, use.names = FALSE), uris[[3L]])

    # Preemption only counts live requests, including when a client reuses an
    # ID after cancellation. Poll the normal gate to capture its actual predicate.
    demand <- new.env(parent = emptyenv())
    s$parse_task_manager <- list(demand_source = function(uri, key, still_needed) demand$active <- still_needed)
    s$process_index_requests(time_budget_ms = Inf)
    original <- demand$active
    expect_true(original())
    cancel_request(s, list(id = 2L))
    expect_false(original())
    request(2L, 1L)
    expect_true(demand$active())
    expect_false(original())
})

test_that("members declared in the open source respond during package preparation", {
    policy_settings(diagnostics = FALSE, member_completion = TRUE)
    standard <- "run = function(first, second) first + second"
    r6 <- paste0('Widget <- R6::R6Class("Widget", public = list(', standard, "))")
    for (declaration in list(paste0("api <- base::list(", standard, ")"),
            paste0("api <- list(", standard, ")"), r6, c(r6, "api <- Widget$new()"))) {
        root <- withr::local_tempdir()
        dir.create(file.path(root, "R"))
        writeLines("Package: localmembers", file.path(root, "DESCRIPTION"))
        path <- file.path(root, "R", "caller.R")
        access <- if (identical(declaration, r6)) "Widget$new()$run(1L, 2L)" else "api$run(1L, 2L)"
        writeLines(c(declaration, access), path)
        peer <- file.path(root, "R", "peer.R")
        writeLines("peer <- function(other) other", peer)
        w <- policy_workspace(root)
        s <- PolicyServer$new(w)
        s$register_handlers()
        s$load_workspace(w)
        d <- policy_open(s, path)
        s$parse_task_manager$finish()
        bare <- grepl("^api <- list", declaration[[1L]])
        if (bare) policy_drain(s) else expect_true(w$index$discovering)
        s$member_task_manager <- policy_manager()
        for (manager in list(s$member_task_manager, s$resolve_task_manager)) {
            manager$has_work <- function() TRUE
            manager$tasks$set(path_to_uri(peer), TRUE)
        }
        query <- function(id, method, col) {
            params <- list(textDocument = list(uri = d$uri), position = position(length(declaration), col))
            s$handle_request(Request$new(id, method, params))
            response <- tail(s$replies, 1L)[[1L]]
            expect_identical(response$id, id)
            expect_null(response$error)
            response$result
        }
        member_col <- regexpr("run", access)[[1L]]
        completion <- query(1L, "textDocument/completion", member_col + 1L)
        method <- completion$items[[match("run", vapply(completion$items, `[[`, "", "label"))]]
        expect_identical(method$data$type, "member")
        expect_identical(method$kind, CompletionItemKind$Method)
        expect_match(method$detail, "run(first, second)", fixed = TRUE)
        hover <- query(2L, "textDocument/hover", member_col + 1L)
        expect_match(paste(hover$contents, collapse = " "), "run(first, second)", fixed = TRUE)
        signature <- query(3L, "textDocument/signatureHelp", regexpr("2L", access)[[1L]])
        expect_identical(signature$signatures[[1L]]$label, "run(first, second)")
        expect_equal(signature$activeParameter, 1L)
        expect_identical(w$index$package_documents, "catalog")
        expect_false(w$documents$has(path_to_uri(peer)))
    }
})

test_that("member admission defers opaque values, replacements and masked constructors", {
    policy_settings(member_completion = TRUE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: localmembers", file.path(root, "DESCRIPTION"))
    w <- policy_workspace(root)
    path <- file.path(root, "R", "caller.R")
    classify <- function(declaration, access = "api$field") {
        doc <- Document$new(path_to_uri(path), version = 1L, content = c(declaration, access))
        doc$did_open()
        p <- parse_document(doc$uri, doc$content, include_xml = FALSE)
        p$version <- 1L
        doc$update_parse_data(p)
        point <- list(row = as.integer(length(declaration)), col = nchar(access))
        package_local_member(w, doc, member_cursor(doc, point))
    }
    expect_false(classify("api <- make()"))
    expect_false(classify(c("api <- base::list(field = 1L)", "assign('api', other)")))
    expect_false(classify("api <- base::list(field = make())"))
    expect_false(classify(c("api <- base::list(field = 1L)", "api$field <- 2L")))
    expect_false(classify(c("api <- base::list(field = 1L)", "run <- function(api) {"), "  api$field"))
    peer <- file.path(root, "R", "peer.R")
    writeLines("list <- function(...) 42L", peer)
    w$index$update_path(peer)
    expect_false(classify("api <- list(field = 1L)"))
    expect_true(classify("api <- base::list(field = 1L)"))
    writeLines("library(unknown_masking_package)", peer)
    w$index$update_path(peer)
    expect_false(classify("api <- list(field = 1L)"))
    expect_true(classify("api <- base::list(field = 1L)"))
})
