#' Queue only the latest expensive range-style request for a version
#' @noRd
enqueue_latest_reply <- function(self, uri, method, item) {
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (!is.null(document) && reply_parse_failure(self, item$id, document)) return(invisible(NULL))
    queue <- self$pending_replies$get(uri)[[method]]
    retained <- list()
    while (queue$size()) {
        previous <- queue$pop()
        if (isTRUE(previous$version == item$version)) {
            if (!identical(request_id_key(previous$id), request_id_key(item$id))) {
                s3_forget_hint_waiters(workspace, uri, previous$id)
            }
            self$deliver(ResponseErrorMessage$new(
                previous$id,
                "RequestCancelled",
                "Request superseded by a newer request"
            ))
        } else {
            retained[[length(retained) + 1L]] <- previous
        }
    }
    for (previous in retained) queue$push(previous)
    queue$push(item)
    # Share the pending current-version parse and dispatch without debounce.
    if (is.function(self$parse_task_manager$promote)) self$parse_task_manager$promote(uri)
}

#' Wait for the current script's source graph, independently of unrelated files
#' @inheritParams server-objects
#' @noRd
source_context_waiting <- function(workspace, document) {
    index <- workspace$index
    if (is.null(index) || !isTRUE(index$enabled) || !is.null(index$package_root_for_uri(document$uri))) return(FALSE)
    related <- setdiff(index$source_closure(document$uri), index_canonical_uri(document$uri))
    any(vapply(related, function(uri) {
        path <- path_from_uri(uri)
        if (!index$should_index(path) || index$parse_failed(uri)) return(FALSE)
        doc <- workspace$documents$get(uri, NULL)
        if ((is.null(doc) || !isTRUE(doc$is_open)) && (!file.exists(path) || dir.exists(path))) return(FALSE)
        is.null(doc) || !identical(doc$version, doc$parse_data$version) || !identical(doc$content, doc$parsed_content)
    }, logical(1L)))
}

#' @inheritParams server-objects
#' @noRd
index_context_waiting <- function(self, workspace, document, point, hover = FALSE, call = NULL) {
    if (is.null(call)) {
        call <- document$detect_call(point)
        if (!is.null(document$detect_token(point)$package)) return(FALSE)
    }
    # Signature requests pass their callee explicitly; a namespace-shaped
    # token inside an argument does not determine where that callee is defined.
    if (!is.null(call$package) || !source_context_waiting(workspace, document)) return(FALSE)
    if (is.function(self$queue_context_reply)) self$queue_context_reply(document$uri, workspace)
    TRUE
}

# A bare object has no namespace in its receiver syntax. For a saved alias,
# search the attachments visible when the right-hand symbol was evaluated.
#' @inheritParams server-objects
#' @noRd
member_attached_receiver_waiting <- function(workspace, document, point, recovered) {
    data <- document$parse_data$member_data
    path <- recovered$path
    if (is.null(path)) path <- member_cursor_path(recovered$parsed, recovered$sentinel, "$")
    if (!length(path)) return(FALSE)
    # Recovery retains formals even when a dangling $ removed a whole
    # one-line function from the document's navigation index.
    access <- recovered$parsed
    formals <- character()
    for (child in path) {
        if (member_head(access, "function")) formals <- c(formals, names(access[[2L]]))
        access <- access[[child]]
    }
    if (!member_head(access, "$") || !is.symbol(access[[2L]])) return(FALSE)
    receiver <- as.character(access[[2L]])
    at <- c(point$row, point$col)
    view <- member_workspace_view(workspace, document)
    bindings <- if (is.null(view$bindings)) data$bindings else view$bindings
    parsed <- document$parse_data
    nav <- parsed$navigation_data
    syntax <- parsed$syntax_data
    token <- 0L
    for (depth in seq_len(16L)) {
        if (receiver %in% formals) return(FALSE)
        line <- at[[1L]] + 1L
        col <- at[[2L]] + 1L
        declaration <- navigation_definitions(parsed, line, col, receiver, token = token, last = TRUE)
        if (length(declaration) && syntax$line1[[declaration]] == line && syntax$col1[[declaration]] > col) {
            # Navigation includes declarations later on the same line.
            rows <- navigation_definitions(parsed, line, col, receiver, token = token)
            before <- syntax$line2[rows] < line | (syntax$line2[rows] == line & syntax$col2[rows] < col)
            declaration <- utils::tail(rows[before], 1L)
        }
        if (!length(declaration)) {
            if (member_history_position(bindings[[receiver]], at)) return(FALSE)
            break
        }
        candidates <- nav$by_name[[receiver]]
        record <- candidates[match(declaration, nav$node[candidates], nomatch = 0L)]
        token <- class_literal_row(syntax, nav$value[record], "SYMBOL")
        if (!token || depth == 16L) return(FALSE)
        at <- c(syntax$line1[[token]] - 1L, syntax$col1[[token]] - 1L)
        receiver <- class_token_text(syntax$text[[token]])
    }
    imports <- if (is.null(view$bindings)) data$imports else view$imports
    metadata <- workspace$member_metadata
    request <- document$requested_packages
    for (item in rev(imports)) {
        if (isTRUE(item$uncertain) || !member_import_visible(item, bindings, at)) next
        package <- member_name(item$expr[[2L]])
        if (!package %in% request$packages) next
        catalog <- if (is.function(metadata$catalog)) metadata$catalog(package) else if (is.function(metadata$get)) metadata$get(package, NULL)
        if (receiver %in% names(catalog$roots) && is.null(catalog$error)) return(FALSE)
        if (package %in% startup_packages && !package %in% request$namespace_packages) next
        if (is.null(catalog) || !is.null(catalog$error) ||
                (isTRUE(catalog$dataset_only) && !isTRUE(catalog$namespace_attempted))) return(TRUE)
        if (receiver %in% catalog$exports) return(FALSE)
    }
    FALSE
}

# Namespace member models run independently of S3 catalogs. Wait only for
# packages used by this receiver, never unrelated source-member requests.
#' @inheritParams server-objects
#' @noRd
member_metadata_waiting <- function(self, uri, document, point, cursor = NULL, name = NULL, call = NULL, request_id = NULL, inherited_only = FALSE) {
    if (!isTRUE(lsp_settings$get("member_completion"))) return(FALSE)
    manager <- if (is.null(self$member_task_manager)) self$resolve_task_manager else self$member_task_manager
    if (is.null(manager) || !is.function(manager$has)) return(FALSE)
    data <- document$parse_data$member_data
    if ((isTRUE(attr(data$type_hints, "has_inheritance", exact = TRUE)) || !is.null(data$document_package)) &&
            is.function(self$get_workspace)) {
        workspace <- self$get_workspace(uri)
        if (hint_package_inherits(workspace, document) &&
                ((!is.null(workspace$s3_hint_workers) && workspace$s3_hint_workers$size()) || hint_package_cold(self, workspace, document))) {
            target <- list(point = point, cursor = cursor %s3_or% member_cursor(document, point), name = name)
            if (is.null(target$cursor)) {
                location <- if (inherited_only) member_hover_location(document, point) else if (!is.null(call$opening)) {
                    member_call_location(document, point, call)
                }
                if (!is.null(location)) target <- list(point = location$point, cursor = location$cursor, name = location$cursor$token)
            }
            if (!is.null(target$cursor)) {
                if (!is.null(request_id)) s3_forget_hint_waiters(workspace, uri, request_id)
                wait <- new.env(parent = emptyenv())
                wait$manager <- manager
                wait$server <- self
                member_resolve_cursor(uri, workspace, document, target$point, target$cursor, target$name, hint_wait = wait)
                if (hint_request_blocked(wait, self, workspace, uri, document, request_id)) return(TRUE)
            }
        }
    }
    if (inherited_only || !manager$has(uri)) return(FALSE)
    if (is.null(cursor)) cursor <- member_cursor(document, point)
    request <- document$requested_packages
    request$namespace_packages <- member_request_namespaces(data, request$namespace_packages)
    uses_s7 <- "S7" %in% c(request$packages, request$namespace_packages)
    bare_call <- is.null(cursor)
    if (bare_call) {
        if (!uses_s7 || is.null(call$opening)) return(FALSE)
        location <- member_call_location(document, point, call, symbols = TRUE)
        if (is.null(location)) return(FALSE)
        point <- location$point
        cursor <- location$cursor
        name <- cursor$token
    }
    recovered <- tryCatch(member_recover_scope(document, point, cursor, document$parse_data$member_data),
        error = function(e) NULL)
    if (is.null(recovered)) return(FALSE)
    if (identical(cursor$accessor, "$") && length(request$packages) &&
            member_attached_receiver_waiting(self$get_workspace(uri), document, point, recovered)) return(TRUE)
    referenced <- member_source_names(recovered$parsed, recovered$source, recovered$path, name, cursor$accessor)
    referenced <- union(name, referenced)
    # A literal function already supplies its own formals. Keep walking
    # other functions when their return values may supply the constructor.
    # A direct RHS of := can still depend on S7's implicit name argument.
    callee <- if (bare_call && is.null(call$package) && is.null(cursor$accessor) && !":=" %in% referenced) name
    expressions <- list(recovered$parsed)
    seen <- character()
    for (pass in seq_len(16L)) {
        pending <- setdiff(referenced, seen)
        if (!length(pending) || length(seen) > 256L) break
        seen <- c(seen, pending)
        for (name in pending) {
            history <- document$parse_data$member_data$bindings[[name]]
            position <- member_history_position(history, recovered$start)
            if (position) {
                expression <- history[[position]]$expr
                if (identical(name, callee)) {
                    # A replacement registration stores the method body as its
                    # RHS, but the callee is still the preceding S7 generic.
                    setter <- history[[position]]$setter
                    if (member_head(setter, "method<-") ||
                            (is.call(setter) && identical(setter[[1L]], quote(S7::`method<-`)))) {
                        referenced <- union(referenced, "method<-")
                    }
                    if (member_head(expression, "function")) next
                    callee <- if (is.symbol(expression)) member_name(expression)
                }
                referenced <- union(referenced, member_syntax_names(expression))
                expressions[[length(expressions) + 1L]] <- expression
            }
        }
    }
    packages <- intersect(request$namespace_packages, referenced)
    hint_dependencies <- document$parse_data$member_data$type_hint_dependencies
    if (length(hint_dependencies) && roxygen_type_hints_enabled()) {
        types <- intersect(names(hint_dependencies), referenced)
        packages <- union(packages, roxygen_type_dependency_packages(data, types))
    }
    # An attached S7 factory is normally written without S7::. Its generated
    # formals still depend on the member worker, even when S3 is disabled.
    if (uses_s7 && any(c("new_class", "new_generic", "deprecated_class", "deprecated_generic", "method<-") %in% referenced)) {
        packages <- union(packages, "S7")
    } else if (bare_call) {
        return(FALSE)
    }
    if (!length(packages)) return(FALSE)
    metadata <- self$get_workspace(uri)$member_metadata
    if (is.null(metadata)) return(TRUE)
    requests <- new.env(parent = emptyenv())
    requests$ready <- FALSE
    requests$objects <- list()
    requests$private <- character()
    any(vapply(packages, function(package) {
        catalog <- if (is.function(metadata$catalog)) metadata$catalog(package) else metadata$get(package, NULL)
        if (is.null(catalog) || !is.null(catalog$error)) return(TRUE)
        if (!isTRUE(catalog$dataset_only) || isTRUE(catalog$namespace_attempted)) return(FALSE)
        # Startup catalogs contain only public datasets. A dataset already in
        # that catalog is usable, but regular or private objects must wait for
        # the pending namespace upgrade. Failed bounded upgrades are final.
        if (!requests$ready) {
            for (expression in expressions) member_walk(expression, function(node) {
                if (length(node) != 3L || !(member_head(node, "::") || member_head(node, ":::"))) return()
                name <- member_name(node[[2L]])
                object <- member_name(node[[3L]])
                if (is.null(name) || is.null(object)) return()
                requests$objects[[name]] <- union(requests$objects[[name]], object)
                if (member_head(node, ":::")) requests$private <- union(requests$private, name)
            })
            requests$ready <- TRUE
        }
        objects <- requests$objects[[package]]
        package %in% requests$private || !length(objects) || !all(objects %in% names(catalog$roots))
    }, logical(1L)))
}

#' `textDocument/completion` request handler
#'
#' Handler to the `textDocument/completion` [Request].
#' @noRd
text_document_completion  <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    if (reply_parse_failure(self, id, document)) return(invisible(NULL))
    point <- document$from_lsp_position(params$position)
    current <- identical(document$version, document$parse_data$version)
    capabilities <- completion_client_capabilities(self)
    namespace <- completion_namespace_access(document, point)
    if (is.null(namespace) &&
            glue_cursor_request(self, id, params, "textDocument/completion", workspace, document, point)) return(invisible(NULL))
    if (is.null(namespace) && length(lsp_settings$extension_providers) &&
            extension_completion_request(self, id, params, workspace, document, point)) return(invisible(NULL))
    if (is.null(namespace) && !isFALSE(lsp_settings$get("package_semantics")) &&
            spec_completion_request(self, id, params, workspace, document, point)) return(invisible(NULL))
    if (isTRUE(params$context$triggerCharacter %in% c("'", "\""))) {
        key <- if (isTRUE(lsp_settings$get("member_completion"))) member_bracket_cursor(document, point)
        if (is.null(key) || point$col != key$start + 1L) {
            if (!identical(document$version, document$parse_data$version) && check_r_region(document, point) &&
                    isTRUE(document$detect_call(point, signature = TRUE)$token %in% c("source", "sys.source"))) {
                enqueue_latest_reply(self, uri, "textDocument/completion", list(id = id, version = document$version, params = params))
                return(invisible(NULL))
            }
            packages <- completion_quoted_packages(document, point, workspace)
            if (!is.null(packages)) return(self$deliver(Response$new(id, result = packages)))
            paths <- source_path_completion(document, point, workspace)
            if (!is.null(paths)) return(self$deliver(Response$new(id, result = paths)))
            return(self$deliver(Response$new(id, result = list(isIncomplete = FALSE, items = list()))))
        }
    }
    # Qualified candidates belong to this package regardless of changes to the
    # document's lexical bindings. Reuse a warm namespace during a pending parse.
    if (!current && !is.null(namespace) && !is.null(workspace$namespaces) && workspace$namespaces$has(namespace$receiver)) {
        reply <- completion_reply(id, uri, workspace, document, point, capabilities, namespace = namespace)
        return(self$deliver(reply))
    }
    if ((isTRUE(lsp_settings$get("member_completion")) || isTRUE(lsp_settings$get("s3_dispatch"))) &&
            !current &&
            !member_ordinary_request(workspace, document)) {
        members <- tryCatch(pending_member_completion(self, id, uri, workspace, document, point, capabilities),
            error = function(e) {
                logger$info("pending member completion:", e)
                NULL
            })
        if (!is.null(members)) return(self$deliver(members))
        basic <- basic_name_completion_reply(id, workspace, document, point, capabilities)
        if (!is.null(basic)) return(self$deliver(basic))
    }
    if (current &&
            (index_context_waiting(self, workspace, document, point) ||
                    member_metadata_waiting(self, uri, document, point, call = document$detect_call(point), request_id = id) ||
                    s3_metadata_waiting(self, uri, document, point, hover = FALSE, request_id = id))) {
        enqueue_latest_reply(self, uri, "textDocument/completion", list(id = id, version = document$version, params = params))
        if (is.function(self$resolve_task_manager$promote)) self$resolve_task_manager$promote(uri)
        if (is.function(self$member_task_manager$promote)) self$member_task_manager$promote(uri)
        return(invisible(NULL))
    }
    # didChange schedules a debounced background parse. Scope and member
    # completion need current syntax; an immediate reply would omit new
    # context bindings and leave the client with that list until retriggered.
    if ((isTRUE(lsp_settings$get("member_completion")) || isTRUE(lsp_settings$get("s3_dispatch"))) &&
            !current &&
            !member_ordinary_request(workspace, document) &&
            ((check_scope(uri, document, point) &&
                        identical(completion_token(document, point)$accessor, "")) ||
                    !is.null(member_cursor(document, point)) ||
                    !is.null(member_call_location(document, point, symbols = TRUE)))) {
        enqueue_latest_reply(self, uri, "textDocument/completion", list(
            id = id, version = document$version, params = params
        ))
        return(invisible(NULL))
    }
    pending <- is.null(namespace) && (current || isTRUE(workspace$index$package_documents %in% c("catalog", "loading"))) &&
        is.function(self$resolve_task_manager$has) && self$resolve_task_manager$has(uri) &&
        check_scope(uri, document, point) && identical(completion_token(document, point)$accessor, "")
    reply <- completion_reply(id, uri, workspace, document, point, capabilities,
        namespace = namespace, pending_namespaces = current && pending, extensions = FALSE)
    if (pending && !isTRUE(reply$result$isIncomplete)) reply$result$isIncomplete <- TRUE
    self$deliver(reply)
}

#' `completionItem/resolve` request handler
#'
#' Handler to the `completionItem/resolve` [Request].
#' @noRd
completion_item_resolve  <- function(self, id, params) {
    # Resolve uri from completion item if possible
    uri <- params$data$uri
    if (is.null(uri)) uri <- params$data$context_uri
    if (is.null(uri)) uri <- params$data$textDocument$uri
    workspace <- self$get_workspace(uri)

    self$deliver(completion_item_resolve_reply(
        id, workspace, params,
        self$ClientCapabilities$textDocument$completion))
}
#' `textDocument/hover` request handler
#'
#' @param self (`LanguageServer`) Server handling the hover request.
#' @noRd
text_document_hover  <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    if (reply_parse_failure(self, id, document)) return(invisible(NULL))
    point <- document$from_lsp_position(params$position)
    if (glue_cursor_request(self, id, params, "textDocument/hover", workspace, document, point)) return(invisible(NULL))
    if (identical(document$version, document$parse_data$version) &&
            (index_context_waiting(self, workspace, document, point, hover = TRUE) ||
                    member_metadata_waiting(self, uri, document, point, request_id = id, inherited_only = TRUE) ||
                    s3_metadata_waiting(self, uri, document, point, hover = TRUE, request_id = id))) {
        enqueue_latest_reply(self, uri, "textDocument/hover", list(id = id, version = document$version, params = params))
        if (is.function(self$resolve_task_manager$promote)) self$resolve_task_manager$promote(uri)
        return(invisible(NULL))
    }
    if ((isTRUE(lsp_settings$get("member_completion")) || isTRUE(lsp_settings$get("s3_dispatch"))) &&
            !identical(document$version, document$parse_data$version) &&
            (!is.null(member_hover_location(document, point)) ||
                    !is.null(member_argument_location(document, point, symbols = TRUE)) ||
                    !is.null(member_symbol_location(document, point)))) {
        enqueue_latest_reply(self, uri, "textDocument/hover", list(
            id = id, version = document$version, params = params
        ))
        return(invisible(NULL))
    }
    reply <- hover_reply(id, uri, workspace, document, point)
    if (!length(reply$result$contents) && is.function(self$wait_missing_package_read) &&
            self$wait_missing_package_read(id, "textDocument/hover", params, document)) return(invisible(NULL))
    self$deliver(reply)
}

#' `textDocument/signatureHelp` request handler
#'
#' Handler to the `textDocument/signatureHelp` [Request].
#'
#' @noRd
text_document_signature_help  <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    if (reply_parse_failure(self, id, document)) return(invisible(NULL))
    point <- document$from_lsp_position(params$position)
    if (glue_cursor_request(self, id, params, "textDocument/signatureHelp", workspace, document, point)) return(invisible(NULL))
    call <- document$detect_call(point, signature = TRUE)
    if (identical(document$version, document$parse_data$version) &&
            (index_context_waiting(self, workspace, document, point, call = call) ||
                    member_metadata_waiting(self, uri, document, point, call = call, request_id = id) ||
                    s3_metadata_waiting(self, uri, document, point, hover = FALSE, call = call, request_id = id))) {
        enqueue_latest_reply(self, uri, "textDocument/signatureHelp", list(id = id, version = document$version, params = params))
        if (is.function(self$resolve_task_manager$promote)) self$resolve_task_manager$promote(uri)
        if (is.function(self$member_task_manager$promote)) self$member_task_manager$promote(uri)
        return(invisible(NULL))
    }
    if ((isTRUE(lsp_settings$get("member_completion")) || isTRUE(lsp_settings$get("s3_dispatch"))) &&
            !identical(document$version, document$parse_data$version) &&
            !is.null(member_call_location(document, point, call = call, symbols = TRUE))) {
        enqueue_latest_reply(self, uri, "textDocument/signatureHelp", list(
            id = id, version = document$version, params = params
        ))
        return(invisible(NULL))
    }
    reply <- signature_reply(id, uri, workspace, document, point, self$ClientCapabilities, call = call)
    if (!length(reply$result$signatures) && is.function(self$wait_missing_package_read) &&
            self$wait_missing_package_read(id, "textDocument/signatureHelp", params, document)) return(invisible(NULL))
    self$deliver(reply)
}

#' `textDocument/definition` request handler
#'
#' Handler to the `textDocument/definition` [Request].
#' @noRd
text_document_definition  <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    point <- document$from_lsp_position(params$position)
    if (glue_cursor_request(self, id, params, "textDocument/definition", workspace, document, point)) return(invisible(NULL))
    if (!identical(document$version, document$parse_data$version)) {
        early <- pending_local_definition(id, workspace, document, point)
        if (!is.null(early)) return(self$deliver(early))
    }
    member <- isTRUE(lsp_settings$get("member_completion")) && !is.null(member_hover_location(document, point))
    if (!identical(document$version, document$parse_data$version) ||
            index_context_waiting(self, workspace, document, point, hover = TRUE) ||
            (member && member_metadata_waiting(self, uri, document, point, request_id = id))) {
        enqueue_latest_reply(self, uri, "textDocument/definition", list(id = id, version = document$version, params = params))
        if (member && is.function(self$member_task_manager$promote)) self$member_task_manager$promote(uri)
        return(invisible(NULL))
    }
    rootPath <- get_root_path_for_uri(uri, workspace$root)
    reply <- definition_reply(id, uri, workspace, document, point, rootPath,
        text_document_content = self$text_document_content)
    deliver_definition(self, id, params, workspace, document, reply)
}

#' @inheritParams server-objects
#' @noRd
deliver_definition <- function(self, id, params, workspace, document, reply) {
    if (!length(reply$waiting_helpers)) return(self$deliver(reply))
    self$queue_context_reply(document$uri, workspace, helpers = reply$waiting_helpers)
    enqueue_latest_reply(self, document$uri, "textDocument/definition",
        list(id = id, version = document$version, params = params, helpers = reply$waiting_helpers))
}

#' `textDocument/typeDefinition` request handler
#'
#' Handler to the `textDocument/typeDefinition` [Request].
#'
#' @noRd
text_document_type_definition <- function(self, id, params) {
    class_navigation_request(self, id, params, "textDocument/typeDefinition")
}

#' `textDocument/implementation` request handler
#'
#' Handler to the `textDocument/implementation` [Request].
#' @noRd
text_document_implementation <- function(self, id, params) {
    class_navigation_request(self, id, params, "textDocument/implementation")
}

#' `textDocument/references` request handler
#'
#' Handler to the `textDocument/references` [Request].
#' @noRd
text_document_references  <- function(self, id, params) {
    reference_request(self, id, params, "textDocument/references")
}

# Full-index requests can be served immediately or after a workspace scan.
# The catalog dispatcher calls the same reply path once it has verified and
# materialized all possible sources for the request.
reference_request <- function(self, id, params, method) {
    uri <- uri_escape_unicode(params$textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    if (is.function(self$queue_index_request) &&
            self$queue_index_request(id, method, params, list(workspace), uri)) return(invisible(NULL))
    self$deliver(reference_request_reply(method, id, uri, workspace, document, params))
}

reference_request_reply <- function(method, id, uri, workspace, document, params, formal_uris = NULL) {
    point <- document$from_lsp_position(params$position)
    if (identical(method, "textDocument/rename")) return(rename_reply(id, uri, workspace, document, point, params$newName))
    references_reply(id, uri, workspace, document, point, include_declaration = !isFALSE(params$context$includeDeclaration),
        formal_uris = formal_uris)
}

#' `textDocument/documentHighlight` request handler
#'
#' Handler to the `textDocument/documentHighlight` [Request].
#' @noRd
text_document_document_highlight  <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    if (reply_parse_failure(self, id, document)) return(invisible(NULL))
    if (!highlight_parse_current(document)) {
        # The client may ask only once at this cursor position. Old ranges
        # and an empty answer from a missing parse both clear its decorations.
        queue <- self$pending_replies$get(uri)[["textDocument/documentHighlight"]]
        queue$push(list(id = id, version = document$version, params = params))
        if (is.function(self$parse_task_manager$promote)) self$parse_task_manager$promote(uri)
        return(invisible(NULL))
    }
    point <- document$from_lsp_position(params$position)
    self$deliver(document_highlight_reply(id, uri, workspace, document, point))
}

#' `textDocument/documentSymbol` request handler
#'
#' Handler to the `textDocument/documentSymbol` [Request].
#' @noRd
text_document_document_symbol  <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    if (reply_parse_failure(self, id, document)) return(invisible(NULL))
    reply <- document_symbol_reply(id, uri, workspace, document,
        self$ClientCapabilities$textDocument$documentSymbol)
    if (is.null(reply)) {
        queue <- self$pending_replies$get(uri)[["textDocument/documentSymbol"]]
        queue$push(list(
            id = id,
            version = document$version,
            params = params
        ))
        if (is.function(self$parse_task_manager$promote)) self$parse_task_manager$promote(uri)
    } else {
        self$deliver(reply)
    }
}

#' `textDocument/codeAction` request handler
#'
#' Handler to the `textDocument/codeAction` [Request].
#' @noRd
text_document_code_action  <- function(self, id, params) {
    logger$info("text_document_code_action: ", params)
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    range <- list(
        start = document$from_lsp_position(params$range$start),
        end = document$from_lsp_position(params$range$end)
    )
    context <- params$context
    self$deliver(document_code_action_reply(
        id, uri, workspace, document, range, context,
        self$ClientCapabilities))
}

#' `textDocument/codeLens` request handler
#'
#' Handler to the `textDocument/codeLens` [Request].
#' @noRd
text_document_code_lens  <- function(self, id, params) {
    uri <- uri_escape_unicode(params$textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))

    # Build the inexpensive descriptions first. Clients which require eager
    # commands use the same interruptible scan as codeLens/resolve.
    reply <- code_lens_reply(id, uri, workspace, document)
    if (is.null(reply)) {
        queue <- self$pending_replies$get(uri)[["textDocument/codeLens"]]
        queue$push(list(id = id, version = document$version, params = params))
    } else if (length(reply$result) && code_lens_eager(self$ClientCapabilities)) {
        queue_code_lens_scan(self, id, workspace, uri, reply$result, single = FALSE)
    } else {
        self$deliver(reply)
    }
}

#' `codeLens/resolve` request handler
#'
#' Handler to the `codeLens/resolve` [Request].
#' @noRd
code_lens_resolve  <- function(self, id, params) {
    uri <- params$data$uri
    workspace <- self$get_workspace(uri)
    queue_code_lens_scan(self, id, workspace, uri, list(params), single = TRUE)
}


#' `textDocument/documentLink` request handler
#'
#' @param self (`LanguageServer`) Server handling the document link request.
#' @noRd
text_document_document_link  <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    rootPath <- get_root_path_for_uri(uri, workspace$root)
    reply <- document_link_reply(id, uri, workspace, document, rootPath)
    if (is.null(reply)) {
        queue <- self$pending_replies$get(uri)[["textDocument/documentLink"]]
        queue$push(list(
            id = id,
            version = document$version,
            params = params
        ))
    } else {
        self$deliver(reply)
    }
}

#' `documentLink/resolve` request handler
#'
#' Handler to the `documentLink/resolve` [Request].
#' @noRd
document_link_resolve  <- function(self, id, params) {
    uri <- params$data$uri
    if (is.null(uri)) uri <- params$data$textDocument$uri
    workspace <- self$get_workspace(uri)

    reply <- document_link_resolve_reply(id, workspace, params)
    self$deliver(reply)

    if (!is.null(reply$error)) {
        self$deliver(
            Notification$new(
                method = "window/showMessage",
                params = list(
                    type = MessageType$Error,
                    message = reply$error$message
                )
            )
        )
    }
}

#' `textDocument/documentColor` request handler
#'
#' Handler to the `textDocument/documentColor` [Request].
#' @noRd
text_document_document_color  <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    reply <- document_color_reply(id, uri, workspace, document)
    if (is.null(reply)) {
        queue <- self$pending_replies$get(uri)[["textDocument/documentColor"]]
        queue$push(list(
            id = id,
            version = document$version,
            params = params
        ))
    } else {
        self$deliver(reply)
    }
}

#' `textDocument/colorPresentation` request handler
#'
#' Handler to the `textDocument/colorPresentation` [Request].
#' @noRd
text_document_color_presentation  <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    color <- params$color
    self$deliver(color_presentation_reply(id, uri, workspace, document, color))
}

#' `textDocument/formatting` request handler
#'
#' Handler to the `textDocument/formatting` [Request].
#' @noRd
text_document_formatting  <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    options <- params$options
    enqueue_formatting(self, id, uri, document, options)
}

#' `textDocument/rangeFormatting` request handler
#'
#' Handler to the `textDocument/rangeFormatting` [Request].
#' @noRd
text_document_range_formatting  <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    range <- list(
        start = document$from_lsp_position(params$range$start),
        end = document$from_lsp_position(params$range$end)
    )
    options <- params$options
    enqueue_formatting(self, id, uri, document, options, range = range)
}

#' `textDocument/rangesFormatting` request handler (LSP 3.18)
#' @noRd
text_document_ranges_formatting <- function(self, id, params) {
    uri <- uri_escape_unicode(params$textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))

    ranges <- lapply(params$ranges, function(item) {
        list(
            start = document$from_lsp_position(item$start),
            end = document$from_lsp_position(item$end)
        )
    })
    enqueue_formatting(self, id, uri, document, params$options, ranges = ranges)
}


#' `textDocument/onTypeFormatting` request handler
#'
#' Handler to the `textDocument/onTypeFormatting` [Request].
#' @noRd
text_document_on_type_formatting  <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    point <- document$from_lsp_position(params$position)
    ch <- params$ch
    options <- params$options
    self$deliver(on_type_formatting_reply(id, uri, document, point, ch, options))
}


#' `textDocument/rename` request handler
#'
#' Handler to the `textDocument/rename` [Request].
#' @noRd
text_document_rename <- function(self, id, params) {
    reference_request(self, id, params, "textDocument/rename")
}

#' `textDocument/prepareRename` request handler
#'
#' Handler to the `textDocument/prepareRename` [Request].
#' @noRd
text_document_prepare_rename  <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    point <- document$from_lsp_position(params$position)
    self$deliver(prepare_rename_reply(id, uri, workspace, document, point))
}

#' `textDocument/foldingRange` request handler
#'
#' Handler to the `textDocument/foldingRange` [Request].
#' @noRd
text_document_folding_range  <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    reply <- document_folding_range_reply(id, uri, workspace, document)
    if (is.null(reply)) {
        queue <- self$pending_replies$get(uri)[["textDocument/foldingRange"]]
        queue$push(list(
            id = id,
            version = document$version,
            params = params
        ))
    } else {
        self$deliver(reply)
    }
}

#' `textDocument/selectionRange` request handler
#'
#' Handler to the `textDocument/selectionRange` [Request].
#' @noRd
text_document_selection_range <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    points <- lapply(params$positions, document$from_lsp_position)
    can_defer <- !document$is_rmarkdown && is.function(self$parse_task_manager$promote) && !is.null(self$pending_replies) &&
        !is.null(self$pending_replies$get(uri, NULL)[["textDocument/selectionRange"]])
    reply <- selection_range_reply(id, uri, workspace, document, points, defer_large = can_defer)
    if (is.null(reply)) {
        if (reply_parse_failure(self, id, document)) return(invisible(NULL))
        return(queue_large_selection(self, id, params, workspace, document, points))
    }
    self$deliver(reply)
}

#' `textDocument/prepareCallHierarchy` request handler
#'
#' Handler to the `textDocument/prepareCallHierarchy` [Request].
#' @noRd
text_document_prepare_call_hierarchy <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    point <- document$from_lsp_position(params$position)
    self$deliver(prepare_call_hierarchy_reply(id, uri, workspace, document, point))
}

#' `callHierarchy/incomingCalls` request handler
#'
#' Handler to the `callHierarchy/incomingCalls` [Request].
#' @noRd
call_hierarchy_incoming_calls <- function(self, id, params) {
    uri <- params$item$uri
    workspace <- self$get_workspace(uri)
    self$deliver(
        call_hierarchy_incoming_calls_reply(id, workspace, params$item)
    )
}

#' `callHierarchy/outgoingCalls` request handler
#'
#' Handler to the `callHierarchy/outgoingCalls` [Request].
#' @noRd
call_hierarchy_outgoing_calls <- function(self, id, params) {
    uri <- params$item$uri
    workspace <- self$get_workspace(uri)
    self$deliver(
        call_hierarchy_outgoing_calls_reply(id, workspace, params$item)
    )
}

#' `textDocument/prepareTypeHierarchy` request handler
#'
#' Handler to the `textDocument/prepareTypeHierarchy` [Request].
#' @noRd
text_document_prepare_type_hierarchy <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    point <- document$from_lsp_position(params$position)
    self$deliver(prepare_type_hierarchy_reply(id, uri, workspace, document, point))
}

#' `typeHierarchy/supertypes` request handler
#'
#' Handler to the `typeHierarchy/supertypes` [Request].
#' @noRd
type_hierarchy_supertypes <- function(self, id, params) {
    uri <- params$item$uri
    workspace <- self$get_workspace(uri)
    self$deliver(
        type_hierarchy_supertypes_reply(id, workspace, params$item)
    )
}

#' `typeHierarchy/subtypes` request handler
#'
#' Handler to the `typeHierarchy/subtypes` [Request].
#' @noRd
type_hierarchy_subtypes <- function(self, id, params) {
    uri <- params$item$uri
    workspace <- self$get_workspace(uri)
    self$deliver(
        type_hierarchy_subtypes_reply(id, workspace, params$item)
    )
}

#' `textDocument/linkedEditingRange` request handler
#'
#' @param self (`LanguageServer`) Server handling the linked editing request.
#' @noRd
text_document_linked_editing_range <- function(self, id, params) {
    uri <- uri_escape_unicode(params$textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))

    reply <- linked_editing_range_reply(
        id, uri, workspace, document, params$position)
    if (is.null(reply)) {
        queue <- self$pending_replies$get(uri)[["textDocument/linkedEditingRange"]]
        queue$push(list(id = id, version = document$version, params = params))
    } else {
        self$deliver(reply)
    }
}

#' `textDocument/inlineValue` request handler
#' @noRd
text_document_inline_value <- function(self, id, params) {
    uri <- uri_escape_unicode(params$textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))

    reply <- inline_value_reply(id, uri, workspace, document, params$range)
    if (is.null(reply)) {
        enqueue_latest_reply(self, uri, "textDocument/inlineValue", list(
            id = id, version = document$version, params = params))
    } else {
        self$deliver(reply)
    }
}

#' `textDocument/inlayHint` request handler
#' @noRd
text_document_inlay_hint <- function(self, id, params) {
    uri <- uri_escape_unicode(params$textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))

    reply <- inlay_hint_reply(id, uri, workspace, document, params$range)
    if (is.null(reply)) {
        enqueue_latest_reply(self, uri, "textDocument/inlayHint", list(
            id = id, version = document$version, params = params))
    } else {
        self$deliver(reply)
    }
}

#' `inlayHint/resolve` request handler
#' @noRd
inlay_hint_resolve <- function(self, id, params) {
    workspace <- self$get_workspace(params$data$uri)
    self$deliver(inlay_hint_resolve_reply(id, workspace, params))
}

#' `textDocument/semanticTokens/full` request handler
#'
#' Handler to the `textDocument/semanticTokens/full` [Request].
#' @noRd
text_document_semantic_tokens_full <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    reply <- semantic_tokens_full_reply(id, uri, workspace, document)
    if (is.null(reply)) {
        enqueue_latest_reply(self, uri, "textDocument/semanticTokens/full", list(
            id = id,
            version = document$version,
            params = params
        ))
    } else {
        deliver_package_tokens(self, reply, workspace, document)
    }
}

#' `textDocument/semanticTokens/full/delta` request handler
#' @noRd
text_document_semantic_tokens_delta <- function(self, id, params) {
    uri <- uri_escape_unicode(params$textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) {
        return(self$deliver(Response$new(id = id, result = NULL)))
    }
    reply <- semantic_tokens_delta_reply(
        id, uri, workspace, document, params$previousResultId)
    if (is.null(reply)) {
        enqueue_latest_reply(
            self, uri, "textDocument/semanticTokens/full/delta", list(
                id = id,
                version = document$version,
                params = params
            ))
    } else {
        deliver_package_tokens(self, reply, workspace, document)
    }
}

#' `textDocument/semanticTokens/range` request handler
#'
#' Handler to the `textDocument/semanticTokens/range` [Request].
#' @noRd
text_document_semantic_tokens_range <- function(self, id, params) {
    textDocument <- params$textDocument
    uri <- uri_escape_unicode(textDocument$uri)
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri, NULL)
    if (is.null(document)) return(self$deliver(Response$new(id = id, result = NULL)))
    reply <- semantic_tokens_range_reply(id, uri, workspace, document, params$range)
    if (is.null(reply)) {
        enqueue_latest_reply(self, uri, "textDocument/semanticTokens/range", list(
            id = id,
            version = document$version,
            params = params
        ))
    } else {
        deliver_package_tokens(self, reply, workspace, document, full = FALSE)
    }
}
