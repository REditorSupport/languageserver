# R6 rebinds methods to the instance environment, which can discard their
# installed bytecode. Keep the large request handlers at namespace scope
# so the first request can use the bytecode without compiling them again.
server_package_request_ready <- function(self, private, request, workspace, document, reference_scan, missing_read) {
    index <- workspace$index
    if (is.null(document) && !is.null(request$params$textDocument$uri)) {
        # A client may address an indexed peer directly, without an
        # editor buffer. Materialize only that file for local reads.
        uri <- uri_escape_unicode(request$params$textDocument$uri)
        if (!index$catalog_complete()) return(FALSE)
        if (!is.null(package_open_alias(workspace, uri))) {
            self$deliver(ResponseErrorMessage$new(request$id, "RequestCancelled",
                    "File opened under a different document URI while indexing"))
            return(NULL)
        }
        if (!index$files$has(index_canonical_uri(uri)) || is.null(index$package_root_for_uri(uri)) ||
                index$parse_failed(uri)) return(TRUE)
        private$queue_workspace_document(workspace, uri, request)
        return(FALSE)
    }
    if (!request$method %in% package_context_methods) return(TRUE)
    # Ordinary open-buffer reads go through their own parse and
    # metadata waiters. The catalog can supply a known missing
    # owner in either state, even while a different request is
    # promoting the rest of the package.
    name <- package_open_read_name(request, document, workspace)
    current <- !is.null(document$parse_data) && identical(document$version, document$parse_data$version)
    if (isTRUE(document$is_open) && !current && identical(request$method, "textDocument/completion")) {
        # The normal handler can already complete names, namespaces
        # and verified member-prefix edits. It queues a document
        # retry if the new syntax needs a semantic lookup.
        return(TRUE)
    }
    if (!is.null(name)) {
        if (!nzchar(name)) return(TRUE)
        parsed <- document$parse_data
        if (!current && request$method %in% c("textDocument/hover", "textDocument/signatureHelp")) {
            if (reply_parse_failure(self, request$id, document)) return(NULL)
            enqueue_latest_reply(self, document$uri, request$method,
                list(id = request$id, version = document$version, params = request$params))
            return(NULL)
        }
        if (current && is.null(parsed$definitions[[name]]) &&
                index$has_definition(name)) {
            point <- request$params$position
            local <- if (!is.null(point)) {
                at <- document$from_lsp_position(point)
                navigation_definitions(parsed, at$row + 1L, at$col + 1L, name, last = TRUE)
            }
            if (length(local)) return(TRUE)
            function_only <- request$method %in% c("textDocument/signatureHelp", "textDocument/completion") ||
                identical(request$params$data$type, "function")
            owners <- package_named_sources(index, document, name, function_only)
            if (length(owners)) {
                ready <- TRUE
                for (owner in owners) {
                    available <- private$package_source_ready(request, workspace, owner)
                    if (is.null(available)) return(NULL)
                    ready <- ready && available
                }
                return(ready)
            }
        }
        if (!missing_read || !is.null(parsed$definitions[[name]])) return(TRUE)
        if (!index$catalog_complete()) return(FALSE)
        # A peer attachment can supply this name. Look up only sources
        # that could affect the binding while the request is pending.
        needed <- package_display_sources(workspace, document, name)
        return(private$wait_display_sources(request, workspace, document, needed, reference_scan))
    }
    context <- package_request_uses_context(request, document, self$ClientCapabilities, workspace)
    if (is.na(context)) {
        if (is.null(document$parse_failure)) return(FALSE)
    } else if (!context) {
        return(TRUE)
    }
    if (request$method %in% c("textDocument/references", "textDocument/rename")) {
        formal <- NULL
        if (!is.null(document) && !is.null(request$params$position)) {
            if (is.null(document$parse_failure) && !identical(document$version, document$parse_data$version)) return(FALSE)
            formal <- package_reference_formal_scope(document, request$params$position)
            if (identical(formal, "document")) return(TRUE)
        }
        if (!index$catalog_complete()) return(FALSE)
        # Avoid rescanning the catalog on every poll. Once the queued
        # sources settle, recompute from current overlays and summaries
        # before publishing, including any newly relevant files.
        if (!is.null(reference_scan) &&
                any(vapply(reference_scan$waiting, index$document_pending, logical(1L)))) return(FALSE)
        candidates <- package_reference_candidates(workspace, document, request$params, formal)
        if (is.null(candidates) && !is.null(formal) && request$method == "textDocument/references") {
            # The buffer-based caller scan can still finish before
            # unrelated metadata if the catalog cannot prove a miss.
            root <- index$package_root_for_uri(document$uri)
            if (!is.null(root)) {
                for (peer in index$package_source_uris(root)) private$queue_workspace_document(workspace, peer)
                return(TRUE)
            }
        }
        if (!is.null(candidates)) {
            for (uri in candidates) private$queue_workspace_document(workspace, uri)
            waiting <- candidates[vapply(candidates, index$document_pending, logical(1L))]
            if (length(waiting)) {
                if (!is.null(reference_scan)) reference_scan$waiting <- waiting
                return(FALSE)
            }
            if (any(vapply(candidates, index$parse_failed, logical(1L)))) {
                self$deliver(ResponseErrorMessage$new(request$id, "InternalError", "Could not parse a required reference source"))
                return(NULL)
            }
            reference_scan$verified <- TRUE
            return(TRUE)
        }
    }
    display <- request$method %in% c("textDocument/inlayHint", "textDocument/documentLink", "textDocument/codeAction",
        "textDocument/codeLens", "codeLens/resolve")
    if (display && identical(index$package_documents, "catalog") && !is.null(document)) {
        if (!index$catalog_complete()) return(FALSE)
        # Reclassify after outstanding work finishes: an edit, a new
        # attachment or a settings change can affect the dependency set.
        waiting <- reference_scan$display_waiting
        if (length(waiting) && (any(vapply(waiting, index$document_pending, logical(1L))) ||
                    private$package_metadata_pending(waiting))) return(FALSE)
        needed <- package_display_request_sources(request, workspace, document, self$ClientCapabilities)
        if (!is.null(needed)) {
            return(private$wait_display_sources(request, workspace, document, needed, reference_scan,
                    wait_metadata = !identical(request$method, "codeLens/resolve")))
        }
    }
    member_display <- request$method %in% c("textDocument/completion", "textDocument/hover") &&
        isTRUE(document$is_open) && isTRUE(lsp_settings$get("member_completion"))
    member_lookup <- member_display || request$method %in% c("textDocument/completion", "textDocument/definition")
    if (identical(index$package_documents, "catalog") || member_lookup) {
        if (request$method %in% c("textDocument/definition", "textDocument/typeDefinition") &&
                !is.null(document) && is.null(document$parse_failure) &&
                !identical(document$version, document$parse_data$version)) return(FALSE)
        if (!index$catalog_complete()) return(FALSE)
        target <- if (identical(request$method, "textDocument/definition")) {
            package_definition_candidate(index, document, request$params$position)
        }
        if (is.null(target) && request$method %in% c("textDocument/definition",
                "textDocument/typeDefinition", "textDocument/prepareTypeHierarchy")) {
            target <- package_class_candidate(index, document, request$params$position,
                definition = identical(request$method, "textDocument/definition"))
        }
        if (request$method %in% c("typeHierarchy/supertypes", "typeHierarchy/subtypes")) {
            target <- package_hierarchy_candidate(index, request$params$item,
                parents = identical(request$method, "typeHierarchy/supertypes"))
        }
        if (is.null(target) && member_lookup) {
            target <- package_r6_member_candidate(index, document, request$params$position, display = member_display)
        }
        if (!is.null(target)) {
            if (!length(target)) return(TRUE)
            return(private$package_source_ready(request, workspace, target))
        }
    }
    if (identical(index$package_documents, "catalog") && !is.null(document) &&
            request$method %in% package_display_methods) {
        return(private$wait_display_scope(request, workspace, document, reference_scan))
    }
    private$load_package_context(workspace, request)
    if (!index$complete()) return(FALSE)
    # A closed source can attach a package that supplies another
    # document's bare name or member. Finish those newly demanded
    # metadata jobs before replaying a semantic request.
    peers <- NULL
    for (manager in list(self$resolve_task_manager, self$member_task_manager)) {
        if (!is.function(manager$has_work) || !is.function(manager$has) || !manager$has_work()) next
        if (is.null(peers)) peers <- index$active_package_source_uris()
        if (any(vapply(peers, manager$has, logical(1L)))) return(FALSE)
    }
    index$package_documents <- "full"
    TRUE
}

server_process_workspace_documents <- function(self, private, max_documents, time_budget_ms) {
    if (is.null(private$workspace_document_queue)) return(invisible(NULL))
    started <- proc.time()[[3L]]
    processed <- 0L
    while (processed < max_documents && (private$demanded_documents$size() || private$workspace_document_queue$size())) {
        if (processed && (proc.time()[[3L]] - started) * 1000 >= time_budget_ms) break
        processed <- processed + 1L
        entry <- if (private$demanded_documents$size()) private$demanded_documents$pop() else private$workspace_document_queue$pop()
        workspace <- entry$workspace
        current <- identical(entry$index, workspace$index) &&
            any(vapply(self$workspaces$values(), identical, logical(1L), y = workspace))
        if (!is.null(entry$cursor)) {
            cursor <- entry$cursor
            if (identical(entry$index$package_promotion, cursor)) {
                if (current) {
                    private$queue_workspace_document(workspace, cursor$uris[[cursor$next_file]])
                    cursor$next_file <- cursor$next_file + 1L
                }
                if (current && cursor$next_file <= length(cursor$uris)) private$workspace_document_queue$push(entry)
                else entry$index$package_promotion <- NULL
            }
            next
        }
        queued <- private$workspace_document_keys$get(entry$key, NULL)
        if (identical(queued, entry)) {
            private$workspace_document_keys$remove(entry$key)
        }
        # Promotion leaves the old FIFO entry behind. It must never
        # re-read the file or finish a newer request for the same URI.
        if (current && !identical(queued, entry)) next
        if (current && (is.null(workspace$index) || !isTRUE(workspace$index$enabled) ||
                    workspace$index$should_index(path_from_uri(entry$uri)))) {
            loaded <- self$load_index_document(workspace, entry$uri, reload = entry$reload)
            if (!is.null(entry$request) && !is.null(loaded) && !isTRUE(loaded$is_open)) {
                private$demand_workspace_parse(entry$uri, entry$request)
            }
            if (is.null(workspace$index) || !workspace$index$parse_failed(entry$uri)) {
                if (isTRUE(loaded$is_open) && !identical(entry$uri, loaded$uri)) {
                    workspace$index$finish_document(entry$uri)
                } else if (!workspace$documents$has(entry$uri) && !is.null(workspace$index)) {
                    workspace$index$remove(entry$uri)
                } else if (is.null(loaded) && !is.null(workspace$index) &&
                        !isTRUE(workspace$documents$get(entry$uri)$is_open)) {
                    workspace$index$finish_document(entry$uri)
                }
            }
        } else if (!is.null(entry$index)) {
            entry$index$finish_document(entry$uri)
        }
    }
    invisible(NULL)
}

server_process_index_requests <- function(self, private, super, max_requests, time_budget_ms) {
    private$lens_scan_ready <- FALSE
    if (is.null(self$index_requests)) return(invisible(NULL))
    deadline <- proc.time()[[3L]] + time_budget_ms / 1000
    processed <- 0L
    keys <- utils::head(self$index_requests$keys(), max_requests)
    # A ready editor dependency should not wait one time slice per
    # visible lens. Rotate editor waiters too, including unresolved ones.
    editor <- self$editor_index_requests
    if (!is.null(editor) && editor$size()) {
        first <- utils::head(editor$keys(), min(4L, max_requests))
        keys <- utils::head(union(first, keys), max_requests)
    }
    for (key in keys) {
        if (processed && proc.time()[[3L]] >= deadline) break
        processed <- processed + 1L
        interactive <- !is.null(editor) && isTRUE(editor$pop(key, FALSE))
        # Rotate pending requests so a ready local parse is not held
        # behind an older batch of long-running workspace queries.
        request <- self$index_requests$pop(key, NULL)
        if (is.null(request)) next
        self$index_requests$set(key, request)
        current <- all(vapply(request$indexes, function(entry) {
            identical(entry$index, entry$workspace$index) &&
                any(vapply(self$workspaces$values(), identical, logical(1L), y = entry$workspace))
        }, logical(1L)))
        if (!is.null(request$uri)) {
            doc <- request$workspace$documents$get(request$uri, NULL)
            current <- current && identical(doc, request$document) &&
                any(vapply(self$workspaces$values(), identical, logical(1L), y = request$workspace)) &&
                identical(self$get_workspace(request$uri), request$workspace) &&
                identical(request$workspace$index, request$workspace_index) &&
                identical(doc$version, request$version) && identical(doc$content, request$content) &&
                identical(doc$is_open, request$open)
        } else if (request$method == "workspace/symbol") {
            workspaces <- self$workspaces$values()
            current <- current && length(workspaces) == length(request$workspaces) &&
                all(vapply(request$workspaces, function(workspace) {
                    any(vapply(workspaces, identical, logical(1L), y = workspace))
                }, logical(1L)))
        }
        if (!current) {
            self$index_requests$remove(key)
            if (!is.null(request$workspace) && is.null(request$lens_scan)) request$workspace$index$prune_pending <- TRUE
            self$deliver(ResponseErrorMessage$new(request$id, "RequestCancelled",
                    "Workspace or document changed while indexing"))
            next
        }
        if (!is.null(request$lens_scan)) {
            reply <- tryCatch({
                if (!code_lens_snapshot_ready(request)) {
                    ResponseErrorMessage$new(request$id, "RequestCancelled", "Workspace kept changing while computing code lenses")
                } else if (!private$input_batch_full) {
                    advance_code_lens_scan(request, deadline, self$parse_task_manager)
                }
            }, error = function(e) ResponseErrorMessage$new(request$id, "InternalError", conditionMessage(e)))
            if (is.null(reply)) {
                if (!private$input_batch_full && !isTRUE(request$lens_scan$waiting)) private$lens_scan_ready <- TRUE
            } else {
                self$index_requests$remove(key)
                self$deliver(reply)
            }
            next
        }
        if (private$input_batch_full && identical(request$method, "codeLens/resolve")) next
        if (!is.null(request$package_request)) {
            document <- request$workspace$documents$get(request$package_uri, NULL)
            if (is.null(request$document) && isTRUE(document$is_open)) {
                self$index_requests$remove(key)
                self$deliver(ResponseErrorMessage$new(request$id, "RequestCancelled",
                        "Document opened while its disk contents were being indexed"))
                next
            }
            ready <- tryCatch(private$check_package_request(request$package_request, request$workspace, document,
                    request$reference_scan, isTRUE(request$missing_read)),
                error = function(e) {
                    self$deliver(ResponseErrorMessage$new(request$id, "InternalError", conditionMessage(e)))
                    NULL
                })
            if (identical(ready, FALSE)) {
                if (interactive) editor$set(key, TRUE)
                next
            }
            self$index_requests$remove(key)
            if (isTRUE(ready)) super$handle_request(request$package_request)
            next
        }
        if (isTRUE(request$waiting_parse)) {
            doc <- request$document
            if (!is.null(doc$parse_failure) && identical(doc$parse_failure$version, doc$version)) {
                self$index_requests$remove(key)
                reply_parse_failure(self, request$id, doc)
                next
            }
            if (is.null(doc$parse_data) || !identical(doc$version, doc$parse_data$version) ||
                    !identical(doc$content, doc$parsed_content)) next
            # Only the accepted current parse can determine whether
            # this request needs a workspace scan or stays local.
            self$index_requests$remove(key)
            queued <- self$queue_index_request(request$id, request$method, request$params,
                request$workspaces, request$uri)
            if (!queued) private$deliver_index_request(request)
            next
        }
        complete <- all(vapply(request$indexes, function(entry) {
            if (request$method == "workspace/symbol") entry$index$catalog_complete() else entry$index$complete()
        }, logical(1L)))
        if (!is.null(request$formal_query)) {
            request$formal_uris <- reference_package_callers(self, request, complete)
        }
        if (!complete && is.null(request$formal_uris)) next
        if (request$method != "workspace/symbol" &&
                any(vapply(request$indexes, function(entry) entry$index$indexing_status()$failed > 0L, logical(1L)))) {
            self$index_requests$remove(key)
            self$deliver(ResponseErrorMessage$new(request$id, "InternalError", "Required workspace files could not be parsed"))
            next
        }
        if (!is.null(request$uri) && is.null(request$formal_uris)) {
            doc <- request$document
            if (!is.null(doc$parse_failure) && identical(doc$parse_failure$version, doc$version)) {
                self$index_requests$remove(key)
                reply_parse_failure(self, request$id, doc)
                next
            }
            if (!identical(doc$version, doc$parse_data$version) ||
                    !identical(doc$content, doc$parsed_content)) next
            point <- doc$from_lsp_position(request$params$position)
            # Source edges can change while closed callers are parsed.
            # Recompute their closure after each settled batch; queuing
            # an already-current document is a no-op.
            uris <- reference_request_documents(request$workspace, doc, point, request$params$newName)
            request$held_documents <- uris
            request$prepared <- TRUE
            self$index_requests$set(key, request)
            for (uri in uris) private$queue_workspace_document(request$workspace, uri)
            if (!request$workspace$index$complete()) next
        }
        self$index_requests$remove(key)
        if (!is.null(request$workspace)) request$workspace$index$prune_pending <- TRUE
        # Deliver directly after preparation, rather than requeueing
        # the same global request through its public handler.
        private$deliver_index_request(request)
    }
    invisible(NULL)
}
