# A client caches semantic tokens for an unchanged document version. When
# its glue view used a developing package scope, record the context that
# produced the reply and revisit it after that scope settles.
deliver_package_tokens <- function(self, reply, workspace, document, full = TRUE) {
    self$deliver(reply)
    view <- document$glue_semantic_cache
    index <- workspace$index
    if (!isTRUE(self$ClientCapabilities$workspace$semanticTokens$refreshSupport) ||
            !isTRUE(document$is_open) || !isTRUE(view$uses_workspace) || !identical(view$parsed, document$parse_data) ||
            !isTRUE(index$enabled) || !is.function(index$package_root_for_uri)) return(invisible(NULL))
    root <- index$package_root_for_uri(document$uri)
    state <- self$semantic_refreshes
    previous <- if (!is.null(state)) state$documents$get(document$uri, NULL)
    if (identical(previous$document, document) && identical(previous$version, document$version)) {
        if (full && !identical(previous$context, view$context)) {
            previous$context <- view$context
            state$documents$set(document$uri, previous)
        }
        return(invisible(NULL))
    }
    if (is.null(root) || !package_token_context_pending(self, workspace, document$uri, root)) return(invisible(NULL))
    if (is.null(state)) {
        state <- new.env(parent = emptyenv())
        state$documents <- collections::dict()
        state$last_poll <- -Inf
        self$semantic_refreshes <- state
    }
    state$documents$set(document$uri, list(document = document, version = document$version,
            workspace = workspace, index = index, root = root, context = view$context))
    invisible(NULL)
}

package_token_context_pending <- function(self, workspace, uri, root) {
    index <- workspace$index
    complete <- index$complete()
    if (!complete && !index$catalog_complete()) return(TRUE)
    managers <- Filter(function(m) is.function(m$has_work) && m$has_work() && is.function(m$has),
        list(self$resolve_task_manager, self$member_task_manager))
    if (complete && !length(managers)) return(FALSE)
    # Catalog completeness can be reached while a promoted peer still has
    # a full parse queued. Related open documents can have URI aliases.
    peers <- unique(c(uri, unlist(index$package_source_uris(root), use.names = FALSE),
            workspace$document_uris_for_context(uri)))
    if (!complete && any(vapply(peers, index$document_pending, logical(1L)))) return(TRUE)
    any(vapply(managers, function(m) any(vapply(peers, m$has, logical(1L))), logical(1L)))
}

flush_package_token_refresh <- function(self, now = proc.time()[[3L]]) {
    state <- self$semantic_refreshes
    if (is.null(state) || now - state$last_poll < 0.25) return(invisible(NULL))
    state$last_poll <- now
    refresh <- FALSE
    scopes <- collections::dict()
    for (uri in state$documents$keys()) {
        pending <- state$documents$get(uri)
        workspace <- pending$workspace
        doc <- pending$document
        index <- pending$index
        if (identical(self$get_workspace(uri), workspace) && identical(workspace$index, index) &&
                identical(workspace$documents$get(uri, NULL), doc) && isTRUE(doc$is_open) &&
                identical(doc$version, pending$version) && isTRUE(self$ClientCapabilities$workspace$semanticTokens$refreshSupport)) {
            scope <- scopes$get(pending$root, NULL)
            if (!identical(scope$index, index)) {
                scope <- list(index = index, pending = package_token_context_pending(self, workspace, uri, pending$root))
                scopes$set(pending$root, scope)
            }
            if (scope$pending) next
            config <- semantic_interpolation_config(doc$parse_data)
            if (!is.null(config) && identical(config, pending$context[[1L]]) &&
                    !identical(pending$context, semantic_interpolation_context(workspace, doc, config))) {
                refresh <- TRUE
            }
        }
        state$documents$remove(uri)
    }
    if (!state$documents$size()) self$semantic_refreshes <- NULL
    if (refresh) self$deliver(self$request("workspace/semanticTokens/refresh", NULL),
        callback = function(self, result, error = NULL) invisible(NULL))
    invisible(NULL)
}
