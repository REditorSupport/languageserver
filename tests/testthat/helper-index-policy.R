policy_settings <- function(...) {
    values <- utils::modifyList(list(index_mode = "auto", index_persistent_cache = FALSE), list(...))
    old <- stats::setNames(lapply(names(values), lsp_settings$get), names(values))
    withr::defer(for (name in names(old)) lsp_settings$set(name, old[[name]]), envir = parent.frame())
    for (name in names(values)) lsp_settings$set(name, values[[name]])
}

policy_manager <- function() {
    manager <- new.env(parent = emptyenv())
    manager$tasks <- collections::ordered_dict()
    manager$add_task <- function(id, task) {
        if (is.null(task)) manager$tasks$pop(id, NULL) else manager$tasks$set(id, task)
    }
    manager$cancel <- function(id) manager$tasks$pop(id, NULL)
    manager$promote <- function(...) NULL
    manager$has <- function(id) manager$tasks$has(id)
    manager$finish <- function() {
        if (!manager$tasks$size()) return(invisible(NULL))
        task <- manager$tasks$pop(manager$tasks$keys()[[1L]])$.__enclos_env__$private
        result <- do.call(task$target, task$args)
        if (is.function(task$callback)) task$callback(result)
        invisible(NULL)
    }
    manager
}

PolicyServer <- R6::R6Class("PolicyServer", inherit = LanguageServer,
    private = list(finalize = function() NULL),
    public = list(
        replies = NULL,
        initialize = function(workspace) {
            self$workspaces <- collections::dict()
            self$workspaces$set(DEFAULT_WORKSPACE, workspace)
            self$workspace_cache <- collections::dict()
            self$index_task_manager <- policy_manager()
            self$parse_task_manager <- policy_manager()
            self$resolve_task_manager <- policy_manager()
            self$pending_replies <- collections::dict()
            self$replies <- list()
            self$request_handlers <- list(`textDocument/completion` = text_document_completion,
                `textDocument/hover` = text_document_hover, `textDocument/signatureHelp` = text_document_signature_help)
        },
        deliver = function(response, ...) {
            if (!is.null(response$id)) self$replies[[length(self$replies) + 1L]] <- response
        }
    ))

policy_workspace <- function(root) {
    testthat::with_mocked_bindings(Workspace$new(root),
        workspace_startup_packages = function() startup_packages,
        workspace_startup_s3 = provider_startup_s3, .package = "languageserver")
}

policy_open <- function(server, path, content = read_text_lines(path)) {
    workspace <- server$get_workspace(path_to_uri(path))
    doc <- Document$new(path_to_uri(path), "r", 1L, content)
    doc$did_open()
    workspace$documents$set(doc$uri, doc)
    server$text_sync(doc$uri, doc, parse = TRUE)
    doc
}

policy_drain <- function(server, limit = 500L, reply_count = 0L) {
    for (i in seq_len(limit)) {
        for (workspace in server$workspaces$values()) workspace$index$process_batch()
        server$process_workspace_documents(time_budget_ms = Inf)
        server$index_task_manager$finish()
        server$parse_task_manager$finish()
        server$process_context_replies()
        server$process_pending_replies(time_budget_ms = Inf)
        server$process_index_requests(time_budget_ms = Inf)
        scans <- if (!is.null(server$index_requests)) server$index_requests$values()
        ready_lens <- any(vapply(scans, function(request) {
            !is.null(request$lens_scan) && !isTRUE(request$lens_scan$waiting)
        }, logical(1L)))
        if (length(server$replies) >= reply_count &&
                server$index_task_manager$tasks$size() == 0L && server$parse_task_manager$tasks$size() == 0L &&
                !ready_lens && all(vapply(server$workspaces$values(), function(ws) ws$index$complete(), logical(1L)))) {
            for (workspace in server$workspaces$values()) server$prune_index_documents(workspace)
            return(invisible(NULL))
        }
    }
    stop("indexing did not settle")
}
