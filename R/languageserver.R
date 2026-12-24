#' @useDynLib languageserver
#' @importFrom R6 R6Class
#' @import xml2
#' @importFrom parallel detectCores
#' @details
#' To try the editor features, open the installed walkthrough with
#' `vignette("quick-start", package = "languageserver")`.
#' Use [run()] for an editor that launches an R process, or [run_embedded()]
#' for an editor host that exchanges messages in a dedicated R runtime.
#' Use the help topics on
#' [server settings][languageserver-settings],
#' [diagnostics and formatting backends][languageserver-backends], and
#' [editor features][languageserver-capabilities] to configure your editor.
"_PACKAGE"

DEFAULT_WORKSPACE <- "_default_"

metadata_work_counts <- function(manager) {
    if (is.function(manager$work_counts)) manager$work_counts() else c(queued = 0L, running = 0L)
}

member_worker_limit <- function(system_memory = ps::ps_system_memory,
    available = tryCatch(system_memory()$avail, error = function(e) NULL)) {
    if (is.numeric(available) && length(available) == 1L &&
            is.finite(available) && available >= 4 * 1024^3) 3L else 2L
}

# Leave a core for the request loop when the OS reports multiple CPUs. The
# memory tiers apply to ordinary isolated package jobs. A provider explicitly
# waiting for metadata can still promote its job through TaskManager.
metadata_worker_budget <- function(cores, available) {
    cpu <- if (length(cores) == 1L && is.finite(cores) && cores > 0) max(1, cores - 1) else Inf
    memory <- Inf
    if (length(available) == 1L && is.finite(available) && available >= 0) {
        if (available < 2 * 1024^3) memory <- 1L
        else if (available < 4 * 1024^3) memory <- 2L
    }
    c(cpu = cpu, memory = memory)
}

running_workers <- function(manager) {
    if (is.function(manager$running_count)) manager$running_count() else metadata_work_counts(manager)[["running"]]
}

run_package_workers <- function(resolve, members, indexing, slots, member_first) {
    managers <- list(resolve, members)
    limits <- c(if (indexing) 2L else if (is.function(members$has_work) && members$has_work()) 4L else Inf,
        if (indexing) 1L else Inf)
    running <- vapply(managers, running_workers, numeric(1L))
    for (i in if (member_first) 2:1 else 1:2) {
        manager <- managers[[i]]
        if (is.null(manager)) next
        if (inherits(manager, "SharedTaskManager")) {
            limit <- min(limits[[i]], max(0, slots - running[[3L - i]]))
            manager$run_tasks(background_limit = limit)
        } else {
            manager$run_tasks()
        }
        after <- running_workers(manager)
        if (after > running[[i]]) member_first <- i == 1L
        running[[i]] <- after
    }
    member_first
}

#' The language server
#'
#' Describe the language server and how it interacts with clients.
#' @noRd
LanguageServer <- R6::R6Class("LanguageServer",
    inherit = LanguageBase,
    private = list(
        ready_reply_uris = NULL,
        lens_scan_ready = FALSE,
        input_batch_full = FALSE,
        ready_reply_methods = NULL,
        workspace_document_queue = NULL,
        demanded_documents = NULL,
        workspace_document_keys = NULL,
        workspace_progress = NULL,
        metadata_progress = NULL,
        metadata_progress_poll = -Inf,
        metadata_budget = NULL,
        members_first = FALSE,
        diagnostics_workspaces = NULL,
        parse_retries = NULL,
        init_document_queue = function() {
            if (is.null(private$workspace_document_queue)) {
                private$workspace_document_queue <- collections::queue()
                private$demanded_documents <- collections::queue()
                private$workspace_document_keys <- collections::dict()
            }
        },
        #' @inheritParams server-objects
        #' @noRd
        queue_workspace_document = function(workspace, uri, request = NULL) {
            if (!is.null(workspace$index) && workspace$index$parse_failed(uri)) return(invisible(NULL))
            key <- paste(workspace$root, uri)
            previous <- if (!is.null(private$workspace_document_keys)) private$workspace_document_keys$get(key, NULL)
            if (identical(previous$workspace, workspace) && identical(previous$index, workspace$index)) {
                if (!is.null(request) && is.null(previous$request)) {
                    previous$request <- request
                    private$workspace_document_keys$set(key, previous)
                    private$demanded_documents$push(previous)
                }
                return(invisible(NULL))
            }
            if (!is.null(request)) private$demand_workspace_parse(uri, request)
            document <- workspace$documents$get(uri, NULL)
            if (!is.null(document)) {
                if (isTRUE(document$is_open) ||
                        (!is.null(workspace$index) && workspace$index$document_pending(uri))) {
                    return(invisible(NULL))
                }
                summary <- if (is.null(workspace$index)) NULL else
                    workspace$index$summaries$get(index_canonical_uri(uri), NULL)
                if (!is.null(document$parse_data) &&
                        identical(document$content, document$parsed_content) &&
                        identical(document$version, document$parse_data$version) &&
                        (is.null(summary) || identical(document$index_content_hash, summary$content_hash))) {
                    return(invisible(NULL))
                }
            }
            if (!is.null(package_open_alias(workspace, uri))) return(invisible(NULL))
            private$init_document_queue()
            entry <- list(workspace = workspace, index = workspace$index, uri = uri, key = key,
                reload = !is.null(document), request = request)
            private$workspace_document_keys$set(key, entry)
            if (is.null(request)) private$workspace_document_queue$push(entry) else private$demanded_documents$push(entry)
            if (!is.null(workspace$index)) workspace$index$queue_document(uri)
            invisible(NULL)
        },
        demand_workspace_parse = function(uri, request) {
            manager <- self$parse_task_manager
            if (is.function(manager$demand_source)) {
                key <- request_id_key(request$id)
                manager$demand_source(uri, key, function() {
                    pending <- if (!is.null(self$index_requests)) self$index_requests$get(key, NULL)
                    if (!identical(pending$package_request, request) || !identical(pending$workspace$index, pending$workspace_index) ||
                            !identical(self$get_workspace(pending$package_uri), pending$workspace)) return(FALSE)
                    doc <- pending$document
                    is.null(doc) || (identical(doc$version, pending$version) && identical(doc$is_open, pending$open) &&
                            identical(pending$workspace$documents$get(pending$uri, NULL), doc))
                })
            } else if (is.function(manager$promote)) {
                manager$promote(uri)
            }
        },
        # The catalog can answer ordinary searches while exact cross-file
        # requests promote the semantic documents they need.
        package_source_ready = function(request, workspace, uri) {
            id <- request$id
            if (workspace$index$parse_failed(uri)) {
                self$deliver(ResponseErrorMessage$new(id, "InternalError", "Could not parse the requested source"))
                return(NULL)
            }
            editor <- workspace$documents$get(uri, NULL)
            if (!isTRUE(editor$is_open)) editor <- package_open_alias(workspace, uri)
            if (isTRUE(editor$is_open)) {
                if (identical(editor$version, editor$parse_data$version) && identical(editor$content, editor$parsed_content)) return(TRUE)
                if (reply_parse_failure(self, id, editor)) return(NULL)
                if (is.function(self$parse_task_manager$promote)) self$parse_task_manager$promote(editor$uri)
                return(FALSE)
            }
            private$queue_workspace_document(workspace, uri, request)
            !workspace$index$document_pending(uri)
        },
        load_package_context = function(workspace, request) {
            index <- workspace$index
            if (identical(index$package_documents, "catalog")) {
                index$package_documents <- "loading"
                peers <- index$active_package_source_uris()
                logger$info("Promoting package catalog:", list(method = request$method,
                        document = request$params$textDocument$uri %s3_or% request$params$data$uri, files = length(peers)))
                if (length(peers)) {
                    # Validating every file here would run on the request
                    # handler's stack. Admit peers in the normal loader slice.
                    cursor <- new.env(parent = emptyenv())
                    cursor$uris <- peers
                    cursor$next_file <- 1L
                    index$package_promotion <- cursor
                    private$init_document_queue()
                    private$workspace_document_queue$push(list(workspace = workspace, index = index, cursor = cursor))
                }
            }
        },
        package_metadata_pending = function(uris) {
            for (manager in list(self$resolve_task_manager, self$member_task_manager)) {
                if (is.function(manager$has_work) && manager$has_work() && is.function(manager$has) &&
                        any(vapply(uris, manager$has, logical(1L)))) return(TRUE)
            }
            FALSE
        },
        wait_display_sources = function(request, workspace, document, needed, reference_scan, wait_metadata = TRUE) {
            recheck <- isTRUE(attr(needed, "recheck"))
            # Display candidates can be speculative. An unrelated failed
            # peer must not consume the reply for the requested document.
            if (length(needed) && length(workspace$index$failed_parse_uris())) {
                needed <- needed[!vapply(needed, workspace$index$parse_failed, logical(1L))]
            }
            pending <- character()
            for (peer in needed) {
                available <- private$package_source_ready(request, workspace, peer)
                if (is.null(available)) return(NULL)
                if (!available) {
                    pending <- c(pending, peer)
                    if (length(pending) >= 8L) break
                }
            }
            if (length(pending)) {
                reference_scan$display_waiting <- pending
                return(FALSE)
            }
            sources <- unique(c(document$uri, needed))
            if (wait_metadata && length(needed)) {
                aliases <- workspace_s4_open_uris(workspace, document$uri, workspace$documents$keys())
                sources <- union(sources, unname(aliases[names(aliases) %in% needed]))
            }
            if ((wait_metadata && private$package_metadata_pending(sources)) || recheck) {
                reference_scan$display_waiting <- sources
                return(FALSE)
            }
            # A top-level extract reserves a name across the workspace. The
            # provider checks for a settled index before offering that edit.
            if (identical(request$method, "textDocument/codeAction") &&
                    !identical(request$params$range$start, request$params$range$end) &&
                    code_action_kind_requested(CodeActionKind$RefactorExtract, request$params$context$only) &&
                    (!workspace$index$complete() || isTRUE(workspace$index$worker_running))) return(FALSE)
            TRUE
        },
        # A presentation request with ambiguous bindings can need its whole
        # package. Admit a bounded batch only while this request is alive.
        # A cancelled viewport must not switch how the workspace indexes
        # subsequent sources or continue scheduling the rest of the package.
        wait_display_scope = function(request, workspace, document, scan) {
            index <- workspace$index
            if (!index$catalog_complete() || any(vapply(scan$scope_waiting, index$document_pending, logical(1L)))) return(FALSE)
            peers <- package_display_scope(index, document$uri, references = TRUE)
            loaded <- workspace$documents$keys()
            open <- workspace_s4_open_uris(workspace, document$uri, loaded)
            missing <- setdiff(peers, c(loaded, names(open)))
            if (length(missing)) {
                missing <- missing[!vapply(missing, index$parse_failed, logical(1L))]
                batch <- utils::head(missing, 8L)
                if (length(batch)) {
                    if (is.null(scan$scope_waiting)) {
                        logger$info("Preparing package sources for request:", list(method = request$method,
                                uri = document$uri, range = request$params$range, remaining = length(missing)))
                    }
                    for (peer in batch) private$queue_workspace_document(workspace, peer)
                    scan$scope_waiting <- batch
                    return(FALSE)
                }
            }
            index$complete() && !private$package_metadata_pending(c(document$uri, peers, unname(open[names(open) %in% peers])))
        },
        package_request_ready = function(request, workspace, document, reference_scan = NULL, missing_read = FALSE) {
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
        },

        check_package_request = function(request, workspace, document, reference_scan, ...) {
            ready <- private$package_request_ready(request, workspace, document, reference_scan, ...)
            if (!isTRUE(ready) || !isTRUE(reference_scan$verified)) return(ready)
            self$deliver(reference_request_reply(request$method, request$id, document$uri, workspace, document, request$params))
            NULL
        },

        wait_package_request = function(request, missing_read = FALSE) {
            semantic <- request$method %in% package_context_methods
            if (!semantic && !startsWith(request$method, "textDocument/")) return(FALSE)
            params <- request$params
            uri <- params$textDocument$uri
            if (is.null(uri)) uri <- params$item$uri
            if (is.null(uri) && is.list(params$data)) {
                uri <- params$data$uri
                if (is.null(uri)) uri <- params$data$context_uri
                if (is.null(uri)) uri <- params$data$textDocument$uri
            }
            if (!is.character(uri) || length(uri) != 1L || !nzchar(uri)) return(FALSE)
            uri <- uri_escape_unicode(uri)
            workspace <- self$get_workspace(uri)
            index <- workspace$index
            if (!identical(index$package_documents, "catalog") && !identical(index$package_documents, "loading")) return(FALSE)
            document <- workspace$documents$get(uri, NULL)
            if (!semantic && !is.null(document)) return(FALSE)
            if (identical(request$method, "textDocument/definition") && !is.null(document) &&
                    !identical(document$version, document$parse_data$version)) {
                early <- pending_local_definition(request$id, workspace, document,
                    document$from_lsp_position(params$position))
                if (!is.null(early)) {
                    self$deliver(early)
                    return(TRUE)
                }
            }
            if (is.null(document) && !is.null(params$textDocument)) {
                alias <- package_open_alias(workspace, uri)
                if (!is.null(alias)) {
                    request$params$textDocument$uri <- alias$uri
                    self$handle_request(request)
                    return(TRUE)
                }
            }
            reference_scan <- if (request$method %in% c("textDocument/references", "textDocument/rename", package_display_methods)) {
                new.env(parent = emptyenv())
            }
            # Visible lenses can arrive in a burst. Their package-candidate
            # checks also belong in the work queue, after buffered edits.
            ready <- if (identical(request$method, "codeLens/resolve")) FALSE else
                private$check_package_request(request, workspace, document, reference_scan, missing_read)
            if (is.null(ready)) return(TRUE)
            if (ready) return(FALSE)

            if (is.null(self$index_requests)) self$index_requests <- collections::ordered_dict()
            # Reuse the existing cancellation, document-generation and workspace
            # identity checks. Only open buffers carry versioned editor state.
            editor <- if (isTRUE(document$is_open)) document
            key <- request_id_key(request$id)
            self$index_requests$set(key, list(
                id = request$id, method = request$method, package_request = request, reference_scan = reference_scan,
                missing_read = missing_read,
                indexes = list(list(index = index, workspace = workspace)), workspace = workspace,
                workspace_index = index, package_uri = uri, uri = editor$uri, document = editor, version = editor$version,
                open = editor$is_open, content = editor$content))
            if (!is.null(editor) && request$method %in% c("textDocument/completion", "completionItem/resolve",
                    "textDocument/hover", "textDocument/signatureHelp", "textDocument/definition", "textDocument/documentHighlight")) {
                if (is.null(self$editor_index_requests)) self$editor_index_requests <- collections::ordered_dict()
                self$editor_index_requests$set(key, TRUE)
            }
            if (!is.null(editor) && !identical(editor$version, editor$parse_data$version) &&
                    is.function(self$parse_task_manager$promote)) self$parse_task_manager$promote(uri)
            TRUE
        },

        deliver_index_request = function(request) {
            if (request$method == "workspace/symbol") {
                self$deliver(workspace_symbol_reply(request$id, request$workspaces, request$params$query))
            } else {
                self$deliver(reference_request_reply(request$method, request$id, request$uri, request$workspace,
                        request$document, request$params, request$formal_uris))
            }
            invisible(NULL)
        },
        send_progress = function(state, value) {
            self$deliver(Notification$new("$/progress", list(token = state$token, value = value)))
            invisible(NULL)
        },
        create_progress = function(state, prefix, title, on_error = NULL) {
            state$token <- paste0(prefix, self$get_ticket())
            state$active <- FALSE
            self$deliver(self$request("window/workDoneProgress/create", list(token = state$token)),
                callback = function(self, result, error = NULL) {
                    if (!is.null(error)) {
                        if (!is.null(on_error)) on_error()
                        return(invisible(NULL))
                    }
                    state$active <- TRUE
                    private$send_progress(state, list(kind = "begin", title = title,
                            cancellable = FALSE, message = state$message))
                    if (!is.null(state$end_message)) {
                        private$send_progress(state, list(kind = "end", message = state$end_message))
                    }
                })
            invisible(NULL)
        },
        finish_progress = function(state, message) {
            state$end_message <- message
            if (isTRUE(state$active)) private$send_progress(state, list(kind = "end", message = message))
            invisible(NULL)
        },
        end_metadata_progress = function(message) {
            state <- private$metadata_progress
            private$metadata_progress <- NULL
            if (!is.null(state$token)) private$finish_progress(state, message)
            invisible(NULL)
        },
        #' @inheritParams server-objects
        #' @noRd
        start_workspace_progress = function(workspace) {
            if (!isTRUE(self$ClientCapabilities$window$workDoneProgress)) return(invisible(NULL))
            if (is.null(private$workspace_progress)) private$workspace_progress <- collections::dict()
            self$end_workspace_progress(workspace, "Indexing restarted")
            state <- new.env(parent = emptyenv())
            state$workspace <- workspace
            state$index <- workspace$index
            state$message <- "Discovering R files"
            state$last_report <- -Inf
            state$last_value <- NULL
            state$percentage <- 0L
            private$workspace_progress$set(workspace$root, state)
            private$create_progress(state, "r-workspace-index-",
                paste0("Indexing R workspace: ", basename(workspace$root)), on_error = function() {
                    if (identical(private$workspace_progress$get(workspace$root, NULL), state)) {
                        private$workspace_progress$remove(workspace$root)
                    }
                })
            invisible(NULL)
        },
        #' @param source (`Workspace`) Workspace currently holding the document.
        #' @param target (`Workspace`) Workspace that will take over the document.
        transfer_document = function(source, target, uri) {
            doc <- source$documents$get(uri)
            parsed <- doc$parse_data
            parsed_current <- !is.null(parsed) && identical(parsed$version, doc$version) &&
                identical(doc$parsed_content, doc$content)
            # Deferred resolution must be replaced in the new workspace even
            # when recovery retains the last successful package request.
            if (!parsed_current || isTRUE(parsed$parse_error)) doc$member_refresh <- TRUE
            waiting <- s3_forget_hint_waiters(source, uri)
            workspace_remove_document(self, source, uri)
            workspace_track_source(target$documents$get(uri, NULL))
            target$documents$set(uri, doc)
            if (!is.null(source$index) && isTRUE(source$index$enabled)) {
                source$index$remove(uri)
                if (file.exists(path_from_uri(uri))) source$index$queue_path(path_from_uri(uri))
            }
            for (workspace in list(source, target)) {
                workspace$diagnostics_globals_cache <- NULL
                workspace$type_hierarchy_cache$clear()
                workspace$update_loaded_packages()
            }
            if (parsed_current) {
                target$update_parse_data(uri, parsed)
                if (!isTRUE(parsed$parse_error) && !is.null(self$resolve_task_manager)) {
                    doc$requested_packages <- member_package_request(parsed)
                    self$resolve_task_manager$add_task(uri,
                        resolve_task(self, uri, doc, doc$requested_packages$packages,
                            namespace_packages = doc$requested_packages$namespace_packages))
                    doc$member_refresh <- FALSE
                }
                if (isTRUE(parsed$parse_error) && !is.null(self$parse_task_manager)) {
                    # Replay the current recovery index without a parse worker
                    # so qualified receivers can prepare metadata immediately.
                    self$text_sync(uri, doc, run_diagnostics = isTRUE(doc$is_open) &&
                            !is.null(self$diagnostics_task_manager), parse = TRUE)
                } else if (isTRUE(doc$is_open) && !is.null(self$diagnostics_task_manager)) {
                    self$text_sync(uri, doc, run_diagnostics = TRUE)
                }
            } else if (!is.null(self$parse_task_manager)) {
                # Parse retries belong to the workspace that queued them. A
                # moved buffer needs its own task even when its old worker is
                # still running, so a late failure cannot strand providers.
                self$text_sync(uri, doc, run_diagnostics = isTRUE(doc$is_open), parse = TRUE)
            }
            if (s3_pending_hint_request(self, uri, waiting, doc$version)) s3_queue_ready_document(self, target, uri)
        },
        finalize = function() {
            close(self$inputcon)
            super$finalize()
        }
    ),
    public = list(
        tcp = FALSE,
        inputcon = NULL,
        outputcon = NULL,
        exit_flag = NULL,
        shutdown_requested = FALSE,
        documents = NULL,
        workspaces = NULL,
        workspace_cache = NULL,
        processId = NULL,
        rootUri = NULL,
        rootPath = NULL,
        initializationOptions = NULL,
        ClientInfo = NULL,
        ClientCapabilities = NULL,
        ServerCapabilities = NULL,
        documentation_command = NULL,
        diagnostics_task_manager = NULL,
        parse_task_manager = NULL,
        resolve_task_manager = NULL,
        member_task_manager = NULL,
        formatting_task_manager = NULL,
        index_task_manager = NULL,
        formatting_requests = NULL,
        implementation_requests = NULL,
        formatting_capability_state = NULL,
        backend_generations = NULL,
        backend_documents = NULL,
        backend_messages = NULL,
        backend_poll_time = -Inf,
        backend_poll_queue = NULL,
        pending_replies = NULL,
        semantic_refreshes = NULL,
        index_requests = NULL,
        editor_index_requests = NULL,
        context_replies = NULL,
        text_document_content = NULL,
        initialize = function(host, port) {
            if (is.null(port)) {
                logger$info("connection type: stdio")
                outputcon <- stdout()
                # note: windows doesn't support `blocking = FALSE`
                # we use `PeekNamedPipe` in c to mimic non-blocking reading
                inputcon <- file("stdin", open = "rb", blocking = FALSE)
            } else {
                self$tcp <- TRUE
                logger$info("connection type: tcp at ", port)
                inputcon <- socketConnection(host = host, port = port, open = "r+b", blocking = FALSE)
                logger$info("connected")
                outputcon <- inputcon
            }

            self$inputcon <- inputcon
            self$outputcon <- outputcon

            # Yield between expensive callbacks so the event loop can serve editor requests.
            callback_budget_ms <- 5
            resources <- worker_resources()
            self$parse_task_manager <- TaskManager$new(
                "parse", worker_cores = resources$cores,
                use_session = TRUE, process_recent_first = TRUE,
                cpu_load = 0.5, max_running_tasks = 4,
                cancellation_grace = 0.1,
                session_init = quote(loadNamespace("languageserver")), reserve_editor = TRUE,
                callback_budget_ms = callback_budget_ms
            )
            self$diagnostics_task_manager <- TaskManager$new(
                "diagnostics", worker_cores = resources$cores,
                use_session = TRUE, process_recent_first = TRUE,
                cpu_load = 0.25, max_running_tasks = 2, min_idle_sessions = 0,
                callback_budget_ms = callback_budget_ms
            )

            # Share equivalent package requests; each cache miss still runs in
            # an isolated process so package hooks cannot leak between jobs.
            self$resolve_task_manager <- SharedTaskManager$new("resolve", worker_cores = resources$cores, cache_ttl = 600, serialize_cache = TRUE, callback_budget_ms = callback_budget_ms)
            # Member models can be much slower than namespace/S3 metadata.
            # Keep their workers out of the latency-sensitive resolve queue.
            private$metadata_budget <- metadata_worker_budget(resources$cores, resources$available)
            self$member_task_manager <- SharedTaskManager$new("members", worker_cores = resources$cores,
                process_recent_first = TRUE, cpu_load = 0.25, max_running_tasks = member_worker_limit(available = resources$available),
                cache_ttl = 600, serialize_cache = TRUE, callback_budget_ms = callback_budget_ms)

            self$formatting_task_manager <- TaskManager$new(
                "formatting", use_session = TRUE, worker_cores = resources$cores,
                max_running_tasks = 1, min_idle_sessions = 0, callback_budget_ms = callback_budget_ms
            )
            self$index_task_manager <- TaskManager$new(
                "index", use_session = TRUE, worker_cores = resources$cores,
                session_init = quote(loadNamespace("languageserver")),
                max_running_tasks = 1, min_idle_sessions = 0, callback_budget_ms = callback_budget_ms
            )
            self$formatting_requests <- collections::dict()
            self$implementation_requests <- collections::dict()

            self$pending_replies <- collections::dict()
            self$index_requests <- collections::ordered_dict()
            self$workspaces <- collections::dict()
            self$workspace_cache <- collections::dict()
            super$initialize()
        },
        handle_request = function(request) {
            if (isTRUE(self$shutdown_requested)) {
                self$deliver(ResponseErrorMessage$new(request$id,
                        "InvalidRequest", "Server has shut down"))
                return(invisible(NULL))
            }
            waiting <- tryCatch(private$wait_package_request(request), error = function(e) {
                self$deliver(ResponseErrorMessage$new(request$id, "InternalError", conditionMessage(e)))
                TRUE
            })
            if (!waiting) super$handle_request(request)
        },
        # Retry an empty ordinary Hover/Signature result against its current
        # document first. Only an unresolved name needs wider package work.
        wait_missing_package_read = function(id, method, params, document) {
            workspace <- self$get_workspace(document$uri)
            if (!isTRUE(document$is_open) || !isTRUE(workspace$index$package_documents %in% c("catalog", "loading"))) {
                return(FALSE)
            }
            request <- Request$new(id, method, params)
            name <- package_open_read_name(request, document, workspace)
            if (is.null(name) || !nzchar(name)) return(FALSE)
            if (!identical(document$version, document$parse_data$version)) {
                enqueue_latest_reply(self, document$uri, method, list(id = id, version = document$version, params = params))
                return(TRUE)
            }
            private$wait_package_request(request, missing_read = TRUE)
        },
        handle_notification = function(notification) {
            if (isTRUE(self$shutdown_requested) && !identical(notification$method, "exit")) {
                return(invisible(NULL))
            }
            super$handle_notification(notification)
        },
        handle_response = function(response) {
            if (isTRUE(self$shutdown_requested)) return(invisible(NULL))
            super$handle_response(response)
        },
        stop_task_managers = function() {
            for (manager in list(self$parse_task_manager, self$diagnostics_task_manager,
                    self$resolve_task_manager, self$member_task_manager,
                    self$formatting_task_manager, self$index_task_manager)) {
                if (is.function(manager$stop)) manager$stop()
            }
            invisible(NULL)
        },
        process_events = function() {
            self$parse_task_manager$check_tasks()
            # A current editor snapshot can release several requests. Serve
            # those and start ready parses before unpacking background results.
            self$process_parse_retries()
            self$process_pending_replies()
            self$parse_task_manager$run_tasks()
            self$diagnostics_task_manager$check_tasks()
            check_implementation_requests(self)
            self$resolve_task_manager$check_tasks()
            if (!is.null(self$member_task_manager)) self$member_task_manager$check_tasks()
            self$formatting_task_manager$check_tasks()
            if (!is.null(self$index_task_manager)) self$index_task_manager$check_tasks()
            for (workspace in self$workspaces$values()) {
                if (!is.null(workspace$index) && isTRUE(workspace$index$enabled)) {
                    # Disk parsing and cache compression use one bounded worker
                    # and can progress while the parse pool handles edits.
                    if (!is.null(self$index_task_manager) ||
                            !self$parse_task_manager$has_work()) {
                        workspace$index$process_batch()
                    }
                }
            }
            self$process_workspace_documents()
            self$process_context_replies()
            indexing <- FALSE
            for (workspace in self$workspaces$values()) {
                index <- workspace$index
                if (!isTRUE(index$enabled) && !isTRUE(index$prune_pending)) next
                if (!index$complete()) {
                    indexing <- TRUE
                } else if (isTRUE(index$prune_pending)) {
                    self$prune_index_documents(workspace)
                }
            }
            self$process_index_requests()
            if (!is.null(self$index_task_manager)) self$index_task_manager$run_tasks()
            self$diagnostics_task_manager$run_tasks()
            self$formatting_task_manager$run_tasks()
            if (!inherits(self$resolve_task_manager, "SharedTaskManager") ||
                    !inherits(self$member_task_manager, "SharedTaskManager") ||
                    self$resolve_task_manager$has_work() || self$member_task_manager$has_work()) {
                slots <- Inf
                if (!is.null(private$metadata_budget)) {
                    active <- list(self$parse_task_manager, self$index_task_manager, self$diagnostics_task_manager,
                        self$formatting_task_manager)
                    busy <- sum(vapply(active, running_workers, numeric(1L)))
                    slots <- min(private$metadata_budget[["memory"]], max(0, private$metadata_budget[["cpu"]] - busy))
                }
                private$members_first <- run_package_workers(self$resolve_task_manager, self$member_task_manager,
                    indexing, slots, private$members_first)
            }
            self$refresh_workspace_diagnostics()
            poll_backend_configuration(self)
            self$report_workspace_progress()
            self$report_metadata_progress()
            for (workspace in self$workspaces$values()) {
                if (!isTRUE(workspace$poll_namespace_file(throttle = TRUE))) next
                self$refresh_closed_catalog(workspace, workspace$root)
                for (doc in workspace$documents$values()) {
                    refresh_namespace_document(self, doc, isTRUE(doc$is_open) && diagnostics_needs_workspace_globals())
                }
            }
            flush_package_token_refresh(self)
        },
        add_workspace = function(uri) {
            key <- if (length(uri) == 0) DEFAULT_WORKSPACE else uri
            if (!self$workspaces$has(key)) {
                path <- if (length(uri) == 0) NULL else path_from_uri(uri)
                # Overlap worker startup with the initial package metadata
                # lookup. Wait for the initialized notification to scan files.
                if (length(path) && nzchar(path) && is.function(self$index_task_manager$prepare_session) &&
                        identical(index_mode(path), "full")) self$index_task_manager$prepare_session()
                if (!self$workspaces$has(DEFAULT_WORKSPACE)) {
                    self$workspaces$set(DEFAULT_WORKSPACE, Workspace$new(NULL))
                    if (key == DEFAULT_WORKSPACE) return(invisible(NULL))
                }
                new_workspace <- Workspace$new(path)
                new_workspace$workspace_for_uri <- self$get_workspace
                self$workspaces$set(key, new_workspace)
                self$workspace_cache$clear()

                # Transfer buffers whose workspace changed, including nested roots.
                if (!is.null(path)) {
                    for (workspace in self$workspaces$values()) {
                        if (identical(workspace, new_workspace)) next
                        for (doc_uri in workspace$documents$keys()) {
                            if (identical(self$get_workspace(doc_uri), new_workspace)) {
                                private$transfer_document(workspace, new_workspace, doc_uri)
                            }
                        }
                    }
                }
            }
        },
        remove_workspace = function(uri) {
            key <- if (length(uri) == 0) DEFAULT_WORKSPACE else uri
            if (key == DEFAULT_WORKSPACE) {
                return(invisible(NULL))
            }
            if (self$workspaces$has(key)) {
                workspace <- self$workspaces$get(key)
                self$end_workspace_progress(workspace, "Workspace removed")
                if (!is.null(workspace$index)) workspace$index$detach_worker()
                for (doc_uri in workspace$documents$keys()) {
                    if (!is.null(self$resolve_task_manager)) self$resolve_task_manager$cancel(doc_uri)
                    if (!is.null(self$member_task_manager)) self$member_task_manager$cancel(doc_uri)
                    diagnostics_callback(self, doc_uri, NULL, list())
                }
                self$workspaces$remove(key)
                self$workspace_cache$clear()
                for (doc_uri in workspace$documents$keys()) {
                    if (isTRUE(workspace$documents$get(doc_uri)$is_open)) {
                        private$transfer_document(workspace, self$get_workspace(doc_uri), doc_uri)
                    }
                }
                self$workspace_cache$clear()
            }
        },
        #' @returns (`Workspace`) The closest enclosing workspace, or the default workspace.
        get_workspace = function(uri) {
            if (!self$workspaces$size()) self$add_workspace(NULL)
            # Determine the default workspace to use as a fallback
            default_key <- if (length(self$rootUri) == 0) DEFAULT_WORKSPACE else self$rootUri
            fallback <- self$workspaces$get(default_key, self$workspaces$get(DEFAULT_WORKSPACE))

            if (length(uri) == 0) {
                return(fallback)
            }

            if (self$workspace_cache$has(uri)) {
                return(self$workspace_cache$get(uri))
            }

            path <- path_from_uri(uri)
            if (!nzchar(path)) return(fallback)
            best_match <- NULL
            max_len <- -1

            for (workspace in self$workspaces$values()) {
                root <- workspace$root
                if (length(root) > 0 && path_has_parent(path, root)) {
                    root_len <- nchar(root)
                    if (root_len > max_len) {
                        max_len <- root_len
                        best_match <- workspace
                    }
                }
            }

            # Clients can generate a fresh external URI for every request.
            if (is.null(best_match)) return(fallback)

            self$workspace_cache$set(uri, best_match)
            best_match
        },
        #' @inheritParams server-objects
        #' @returns (`Document | NULL`) The cached or newly loaded document, or `NULL`
        #'   if the file could not be loaded.
        load_index_document = function(workspace, uri, reload = FALSE) {
            existing <- workspace$documents$get(uri, NULL)
            if (isTRUE(existing$is_open)) return(invisible(existing))
            alias <- package_open_alias(workspace, uri)
            if (!is.null(alias)) return(invisible(alias))
            if (!is.null(existing) && !reload) return(invisible(existing))
            path <- path_from_uri(uri)
            metadata <- index_file_info(path)
            if (is.na(metadata$size[[1L]]) || isTRUE(metadata$isdir[[1L]])) {
                if (!is.null(workspace$index)) workspace$index$remove(uri)
                if (!is.null(existing)) {
                    workspace_remove_document(self, workspace, uri)
                    workspace$diagnostics_globals_cache <- NULL
                    workspace$type_hierarchy_cache$clear()
                    workspace$update_loaded_packages()
                }
                return(invisible(NULL))
            }
            content <- tryCatch(read_text_lines(path),
                error = function(e) NULL)
            if (is.null(content)) {
                index <- workspace$index
                if (!is.null(index) && isTRUE(index$enabled) && index$should_index(path)) {
                    if (!is.null(existing)) {
                        workspace_remove_document(self, workspace, uri)
                        workspace$diagnostics_globals_cache <- NULL
                        workspace$type_hierarchy_cache$clear()
                        workspace$update_loaded_packages()
                    }
                    # Keep eligible files in the catalog, but settle failed reads
                    # so context waiters can respond. A file event or open buffer
                    # starts a new attempt and releases this terminal state.
                    index$await_parse(uri, cacheable = TRUE)
                    index$fail_parse(uri, discard_summary = TRUE)
                    index$prune_pending <- TRUE
                }
                return(invisible(NULL))
            }
            doc <- Document$new(
                uri, language = "r", version = NULL, content = content)
            # A delayed parse must retain the identity observed before reading its source.
            doc$disk_metadata <- metadata
            workspace_track_source(existing)
            workspace$documents$set(uri, doc)
            if (!is.null(existing)) s3_release_hint_document(self, workspace, uri, existing)
            if (!is.null(workspace$index)) {
                summary <- workspace$index$summaries$get(index_canonical_uri(uri), NULL)
                workspace$index$queue_document(uri, catalog_current = isTRUE(summary$catalog_declarations) &&
                        identical(summary$content_hash, get_content_hash(content)))
            }
            if (!is.null(workspace$index$task_manager)) {
                workspace$index$await_parse(uri, cacheable = TRUE)
            }
            self$text_sync(uri, document = doc, parse = TRUE)
            invisible(doc)
        },

        #' @inheritParams server-objects
        #' @noRd
        refresh_index_documents = function(workspace, entry_uri = NULL, refresh = TRUE) {
            index <- workspace$index
            if (is.null(index) || !isTRUE(index$enabled)) return(invisible(NULL))
            if (is.null(private$diagnostics_workspaces)) private$diagnostics_workspaces <- collections::dict()
            private$diagnostics_workspaces$set(workspace$root,
                list(workspace = workspace, ready_at = proc.time()[[3L]] + 0.25))
            if (!refresh) return(invisible(NULL))
            entries <- if (is.null(entry_uri)) {
                open <- Filter(function(uri) {
                    doc <- workspace$documents$get(uri, NULL)
                    !is.null(doc) && isTRUE(doc$is_open)
                }, workspace$documents$keys())
                sourced <- Filter(function(uri) length(index$source_edges$get(uri, character())) > 0L,
                    index$active_package_source_uris())
                union(open, sourced)
            } else {
                entry_uri
            }
            for (entry in entries) {
                entry_key <- index_canonical_uri(entry)
                queue <- collections::queue()
                queue$push(entry_key)
                visited <- new.env(hash = TRUE, parent = emptyenv())
                while (queue$size()) {
                    uri <- queue$pop()
                    if (exists(uri, envir = visited, inherits = FALSE)) next
                    assign(uri, TRUE, envir = visited)
                    if (!index$summaries$has(uri)) {
                        if (is.null(index$task_manager)) index$update_path(path_from_uri(uri))
                        else index$queue_path(path_from_uri(uri), invalidate = FALSE)
                    }
                    if (!identical(uri, entry_key)) {
                        if (is.null(index$task_manager)) self$load_index_document(workspace, uri)
                        else private$queue_workspace_document(workspace, uri)
                    }
                    for (target in index$source_edges$get(uri, character())) {
                        queue$push(target)
                    }
                }
            }
            self$prune_index_documents(workspace)
            invisible(NULL)
        },

        #' @inheritParams server-objects
        #' @noRd
        prune_index_documents = function(workspace) {
            index <- workspace$index
            if (is.null(index) || !isTRUE(index$enabled)) return(invisible(NULL))
            # The streamed file catalog is incomplete until discovery ends.
            # Pruning now can discard package documents not delivered yet.
            if (index$discovering) return(invisible(NULL))
            index$prune_pending <- FALSE
            document_uris <- workspace$documents$keys()
            open_uris <- Filter(function(uri) {
                isTRUE(workspace$documents$get(uri)$is_open)
            }, document_uris)
            package_uris <- index$active_package_source_uris()
            sourced <- Filter(function(uri) length(index$source_edges$get(uri, character())) > 0L, package_uris)
            keep <- union(package_uris, open_uris)
            for (uri in union(open_uris, sourced)) keep <- union(keep, index$source_closure(uri))
            if (!is.null(self$index_requests)) {
                for (request in self$index_requests$values()) {
                    if (identical(request$workspace, workspace)) keep <- union(keep, request$held_documents)
                }
            }
            keep <- unique(vapply(keep, index_canonical_uri, character(1L)))
            # Wait only for reachable graphs whose edges are still unknown.
            # An in-flight parse that lost its last source edge can be pruned
            # immediately instead of keeping itself alive indefinitely.
            if (index$is_lazy() && any(vapply(keep, function(uri) {
                index$should_index(path_from_uri(uri)) && !index$summaries$has(uri) &&
                    !index$parse_failed(uri)
            }, logical(1L)))) {
                index$prune_pending <- TRUE
                return(invisible(NULL))
            }
            remove <- document_uris[!vapply(document_uris, function(uri) {
                index_canonical_uri(uri) %in% keep
            }, logical(1L))]
            remove <- Filter(function(uri) {
                index$contains_path(path_from_uri(uri))
            }, remove)
            for (uri in remove) {
                if (!is.null(self$resolve_task_manager)) self$resolve_task_manager$cancel(uri)
                if (!is.null(self$member_task_manager)) self$member_task_manager$cancel(uri)
                diagnostics_callback(self, uri, NULL, list())
                workspace_remove_document(self, workspace, uri)
                if (index$document_pending(uri) || index$parse_failed(uri)) {
                    if (index$document_pending(uri) && !is.null(self$parse_task_manager)) {
                        self$parse_task_manager$cancel(uri)
                    }
                    index$finish_document(uri)
                    if (file.exists(path_from_uri(uri))) index$queue_path(path_from_uri(uri), force = TRUE)
                    else index$remove(uri)
                }
            }
            if (length(remove)) {
                workspace$diagnostics_globals_cache <- NULL
                workspace$type_hierarchy_cache$clear()
                workspace$update_loaded_packages()
            }
            index$prune_inactive(keep)
            invisible(NULL)
        },

        #' @inheritParams server-objects
        #' @noRd
        prune_legacy_documents = function(workspace) {
            source_dir <- if (is_package(workspace$root)) {
                index_normalize_path(file.path(workspace$root, "R"))
            } else {
                NULL
            }
            remove <- Filter(function(uri) {
                doc <- workspace$documents$get(uri)
                if (isTRUE(doc$is_open)) return(FALSE)
                path <- index_normalize_path(path_from_uri(uri))
                is.null(source_dir) || !identical(dirname(path), source_dir)
            }, workspace$documents$keys())
            for (uri in remove) {
                diagnostics_callback(self, uri, NULL, list())
                workspace_remove_document(self, workspace, uri)
            }
            if (length(remove)) {
                workspace$diagnostics_globals_cache <- NULL
                workspace$type_hierarchy_cache$clear()
                workspace$update_loaded_packages()
            }
            invisible(NULL)
        },

        #' @inheritParams server-objects
        #' @noRd
        load_workspace = function(workspace) {
            self$end_workspace_progress(workspace, "Indexing restarted")
            if (is.null(workspace$index) || !isTRUE(workspace$index$enabled)) {
                if (is_package(workspace$root)) {
                    source_dir <- file.path(workspace$root, "R")
                    files <- list.files(
                        source_dir, pattern = "\\.r$", ignore.case = TRUE)
                    for (file in files) {
                        uri <- path_to_uri(file.path(source_dir, file))
                        if (is.null(self$index_task_manager)) self$load_index_document(workspace, uri)
                        else private$queue_workspace_document(workspace, uri)
                    }
                    workspace$import_from_namespace_file()
                }
                return(invisible(NULL))
            }
            logger$info("load workspace:", workspace$root)
            if (!is.null(self$index_task_manager)) {
                topology <- workspace$index$topology_revision
                workspace$index$attach_worker(self$index_task_manager,
                    on_update = function(uris) {
                        for (uri in uris) {
                            if (workspace$index$loads_package_sources(workspace$index$package_root_for_uri(uri)) &&
                                    package_load_document(workspace, uri)) {
                                private$queue_workspace_document(workspace, uri)
                            }
                        }
                        changed <- !identical(topology, workspace$index$topology_revision)
                        topology <<- workspace$index$topology_revision
                        self$refresh_index_documents(workspace,
                            refresh = changed || !length(uris))
                    })
            }
            workspace$index$discover(full = FALSE)
            if (workspace$index$discovering) private$start_workspace_progress(workspace)
            # Discovery can load disk caches or drop files that only exist in
            # the editor. Restore open buffers before loading package files.
            for (doc in workspace$documents$values()) {
                if (isTRUE(doc$is_open)) {
                    refresh_index_summary(workspace, workspace$index, doc$uri)
                }
            }
            for (uri in workspace$index$active_package_source_uris()) {
                if (!package_load_document(workspace, uri)) next
                logger$info("load package file:", path_from_uri(uri))
                if (!workspace$index$summaries$has(uri)) {
                    if (is.null(workspace$index$task_manager)) {
                        workspace$index$update_path(path_from_uri(uri))
                    } else {
                        workspace$index$await_parse(uri, cacheable = TRUE)
                    }
                }
                self$load_index_document(workspace, uri)
            }
            if (is_package(workspace$root)) workspace$import_from_namespace_file()
        },
        # A NAMESPACE or configuration change can invalidate a certified
        # closed source without any event for that file. Revalidate only
        # previously deferred documents and use the ordinary promotion queue.
        refresh_closed_catalog = function(workspace, package_root = NULL) {
            index <- workspace$index
            if (!identical(index$package_documents, "catalog") || !isTRUE(index$enabled)) return(invisible(NULL))
            for (uri in index$package_source_uris(package_root)) {
                if (workspace$documents$has(uri)) next
                summary <- index$summaries$get(uri, NULL)
                if (!is.null(summary$closed_catalog) && !index$revalidate_closed_catalog(uri)) {
                    private$queue_workspace_document(workspace, uri)
                }
            }
            invisible(NULL)
        },
        load_workspaces = function() {
            for (workspace in self$workspaces$values()) {
                self$load_workspace(workspace)
            }
        },
        #' @inheritParams server-objects
        #' @noRd
        start_index_progress = function(workspace) private$start_workspace_progress(workspace),

        #' @inheritParams server-objects
        #' @noRd
        queue_context_reply = function(uri, workspace, helpers = NULL, topic_root = NULL, request_id = NULL, version = NULL) {
            if (is.null(self$context_replies)) self$context_replies <- collections::dict()
            key <- if (is.null(topic_root)) {
                paste0(if (length(helpers)) "helpers:" else "sources:", uri)
            } else {
                paste("topics", uri, topic_root, if (is.null(request_id)) "" else request_id_key(request_id), sep = "\n")
            }
            self$context_replies$set(key, list(uri = uri, workspace = workspace, helpers = helpers,
                    topic_root = topic_root, request_id = request_id, version = version))
            invisible(NULL)
        },

        process_context_replies = function() {
            if (is.null(self$context_replies)) return(invisible(NULL))
            for (key in self$context_replies$keys()) {
                pending <- self$context_replies$get(key)
                workspace <- pending$workspace
                uri <- pending$uri
                document <- workspace$documents$get(uri, NULL)
                if (is.null(document) || !identical(self$get_workspace(uri), workspace)) {
                    self$context_replies$remove(key)
                    next
                }
                if (!is.null(pending$request_id) && !s3_pending_hint_request(self, uri, request_id_key(pending$request_id), pending$version)) {
                    self$context_replies$remove(key)
                    next
                }
                waiting <- if (!is.null(pending$topic_root)) {
                    workspace$index$package_topics_pending(pending$topic_root)
                } else if (length(pending$helpers)) {
                    isTRUE(workspace$index$enabled) && workspace$index$helpers_pending(pending$helpers)
                } else {
                    source_context_waiting(workspace, document)
                }
                if (waiting) next
                self$context_replies$remove(key)
                self$queue_pending_replies(uri)
            }
            invisible(NULL)
        },
        queue_parse_retry = function(uri, callback) {
            if (is.null(private$parse_retries)) private$parse_retries <- collections::ordered_dict()
            private$parse_retries$set(uri, callback)
            invisible(NULL)
        },
        process_parse_retries = function(max_documents = 20L) {
            if (is.null(private$parse_retries)) return(invisible(NULL))
            for (uri in utils::head(private$parse_retries$keys(), max_documents)) {
                retry <- private$parse_retries$pop(uri)
                retry()
            }
            invisible(NULL)
        },
        process_workspace_documents = function(max_documents = 20L, time_budget_ms = 5) {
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
        },
        #' @inheritParams server-objects
        #' @noRd
        end_workspace_progress = function(workspace, message = "Indexing complete") {
            if (is.null(private$workspace_progress)) return(invisible(NULL))
            state <- private$workspace_progress$get(workspace$root, NULL)
            if (is.null(state) || !identical(state$workspace, workspace)) return(invisible(NULL))
            private$workspace_progress$remove(workspace$root)
            private$finish_progress(state, message)
        },
        end_all_progress = function() {
            for (workspace in self$workspaces$values()) self$end_workspace_progress(workspace, "Server stopped")
            private$end_metadata_progress("Server stopped")
            invisible(NULL)
        },
        refresh_workspace_diagnostics = function(now = proc.time()[[3L]]) {
            if (is.null(private$diagnostics_workspaces)) return(invisible(NULL))
            for (root in private$diagnostics_workspaces$keys()) {
                entry <- private$diagnostics_workspaces$get(root)
                workspace <- entry$workspace
                current <- any(vapply(self$workspaces$values(), identical, logical(1L), y = workspace))
                if (!current || !lsp_settings$get("diagnostics") ||
                        !diagnostics_needs_workspace_globals()) {
                    private$diagnostics_workspaces$remove(root)
                    next
                }
                if (now < entry$ready_at || !isTRUE(workspace$index$indexing_status()$done)) next
                # Coalesce the whole indexing burst, then refresh only documents
                # whose package or source globals changed since their last lint.
                private$diagnostics_workspaces$remove(root)
                for (document in workspace$documents$values()) {
                    if (!isTRUE(document$is_open) ||
                            !identical(document$content, document$parsed_content) ||
                            !identical(document$version, document$parse_data$version)) next
                    generation <- diagnostics_workspace_generation(workspace, document$uri)
                    if (identical(document$diagnostics_generation, generation)) next
                    schedule_diagnostics(self, document$uri, document,
                        delay = lsp_settings$get("diagnostics_delay"))
                }
            }
            invisible(NULL)
        },
        report_workspace_progress = function(now = proc.time()[[3L]], interval = 0.25) {
            if (is.null(private$workspace_progress)) return(invisible(NULL))
            for (state in private$workspace_progress$values()) {
                if (!state$active || now - state$last_report < interval) next
                workspace <- state$workspace
                if (!identical(workspace$index, state$index)) {
                    self$end_workspace_progress(workspace, "Indexing restarted")
                    next
                }
                queued <- if (is.null(private$workspace_document_keys)) list() else
                    Filter(function(entry) identical(entry$workspace, workspace),
                        private$workspace_document_keys$values())
                status <- state$index$indexing_status(vapply(queued, `[[`, character(1L), "uri"))
                state$last_report <- now
                restored <- state$index$restored_count
                cache_note <- if (length(restored) && restored > 0L) {
                    sprintf(" (%d %s from cache)", restored, if (restored == 1L) "summary" else "summaries")
                } else ""
                if (status$done) {
                    message <- if (status$failed) {
                        sprintf("Indexing finished (%d R files failed)", status$failed)
                    } else if (status$truncated) {
                        sprintf("Indexed %d R files (file limit reached)", status$total)
                    } else {
                        sprintf("Indexed %d R files", status$total)
                    }
                    self$end_workspace_progress(workspace, paste0(message, cache_note))
                    next
                }
                value <- list(kind = "report", cancellable = FALSE)
                if (status$discovering) {
                    value$message <- if (status$total) sprintf("Discovered %d R files", status$total) else
                        "Discovering R files"
                } else {
                    state$percentage <- max(state$percentage, min(99L,
                            as.integer(floor(100 * status$completed / max(status$total, 1L)))))
                    value$percentage <- state$percentage
                    value$message <- sprintf("Indexed %d of %d R files", status$completed, status$total)
                }
                value$message <- paste0(value$message, cache_note)
                if (!identical(value, state$last_value)) {
                    private$send_progress(state, value)
                    state$last_value <- value
                }
            }
            invisible(NULL)
        },
        report_metadata_progress = function(now = proc.time()[[3L]], interval = 0.25, delay = 1) {
            if (!isTRUE(self$ClientCapabilities$window$workDoneProgress) ||
                    now - private$metadata_progress_poll < interval) return(invisible(NULL))
            private$metadata_progress_poll <- now
            remaining <- sum(metadata_work_counts(self$resolve_task_manager),
                metadata_work_counts(self$member_task_manager))
            state <- private$metadata_progress
            if (remaining == 0L) {
                if (!is.null(state)) private$end_metadata_progress("Package metadata jobs finished")
                return(invisible(NULL))
            }
            if (is.null(state)) {
                state <- new.env(parent = emptyenv())
                state$started <- now
                private$metadata_progress <- state
            }
            # Avoid flashing progress for short edits. Jobs are shared across
            # workspace folders and new jobs can arrive while files are parsed.
            if (now - state$started < delay) return(invisible(NULL))
            if (identical(state$remaining, remaining)) return(invisible(NULL))
            state$remaining <- remaining
            state$message <- sprintf("%d left", remaining)
            if (is.null(state$token)) {
                private$create_progress(state, "r-package-metadata-", "R package metadata")
            } else if (state$active) {
                private$send_progress(state, list(kind = "report", cancellable = FALSE, message = state$message))
            }
            invisible(NULL)
        },
        #' @inheritParams server-objects
        text_sync = function(uri, document, run_diagnostics = FALSE, parse = FALSE,
            delay = 0, parse_delay = delay,
            diagnostics_delay = delay) {
            workspace <- self$get_workspace(uri)
            workspace_track_source(document, workspace$source_clock)
            if (!is.null(workspace$index) && workspace$index$activate_package(uri)) {
                private$start_workspace_progress(workspace)
            }
            # A peer's last parse becomes stale before its replacement arrives.
            # Stop using its imports as soon as an edit or reload is scheduled.
            if (is.function(workspace$invalidate_s3_context)) workspace$invalidate_s3_context(uri)
            if (!self$pending_replies$has(uri)) {
                self$pending_replies$set(uri, list(
                    `textDocument/completion` = collections::queue(),
                    `textDocument/hover` = collections::queue(),
                    `textDocument/definition` = collections::queue(),
                    `textDocument/typeDefinition` = collections::queue(),
                    `textDocument/implementation` = collections::queue(),
                    `textDocument/signatureHelp` = collections::queue(),
                    `textDocument/documentSymbol` = collections::queue(),
                    `textDocument/documentHighlight` = collections::queue(),
                    `textDocument/foldingRange` = collections::queue(),
                    `textDocument/selectionRange` = collections::queue(),
                    `textDocument/documentLink` = collections::queue(),
                    `textDocument/documentColor` = collections::queue(),
                    `textDocument/codeLens` = collections::queue(),
                    `textDocument/linkedEditingRange` = collections::queue(),
                    `textDocument/inlineValue` = collections::queue(),
                    `textDocument/inlayHint` = collections::queue(),
                    `textDocument/semanticTokens/full` = collections::queue(),
                    `textDocument/semanticTokens/full/delta` = collections::queue(),
                    `textDocument/semanticTokens/range` = collections::queue()
                ))
            }

            if (run_diagnostics && lsp_settings$get("diagnostics")) {
                if (parse) {
                    self$diagnostics_task_manager$cancel(uri)
                    document$pending_diagnostics <- TRUE
                    document$diagnostics_delay <- diagnostics_delay
                } else {
                    schedule_diagnostics(
                        self, uri, document, delay = diagnostics_delay)
                }
            }

            if (parse) {
                if (isTRUE(document$is_open) && !is.null(workspace$index) &&
                        isTRUE(workspace$index$enabled)) {
                    workspace$index$await_parse(uri, cacheable = FALSE)
                }
                self$parse_task_manager$add_task(
                    uri,
                    parse_task(self, uri, document, delay = parse_delay)
                )
            }
        },
        check_connection = function() {
            if (!isOpen(self$inputcon)) {
                self$exit_flag <- TRUE
            }

            if (.Platform$OS.type == "unix" && process_is_detached()) {
                # exit if the current process becomes orphan
                self$exit_flag <- TRUE
            }
        },
        write_text = function(text) {
            # we have made effort to ensure that text is utf-8
            # so text is printed as is
            writeLines(text, self$outputcon, sep = "", useBytes = TRUE)
        },
        read_line = function() {
            if (self$tcp) {
                if (socketSelect(list(self$inputcon), timeout = 0)) {
                    readLines(self$inputcon, n = 1, encoding = "UTF-8")
                } else {
                    character(0)
                }
            } else {
                stdin_read_line()
            }
        },
        read_char = function(n) {
            if (self$tcp) {
                out <- readChar(self$inputcon, n, useBytes = TRUE)
                Encoding(out) <- "UTF-8"
                out
            } else {
                stdin_read_char(n)
            }
        },
        read_raw = function(n) {
            self$check_connection()
            if (isTRUE(self$exit_flag)) return(structure(raw(), eof = TRUE))
            if (self$tcp) {
                if (!socketSelect(list(self$inputcon), timeout = 0)) return(raw())
                data <- readBin(self$inputcon, what = "raw", n = n)
                if (!length(data)) attr(data, "eof") <- TRUE
                data
            } else {
                .Call("stdin_read_raw", as.integer(n), PACKAGE = "languageserver")
            }
        },
        wait_input = function(timeout) {
            if (!isOpen(self$inputcon)) return(TRUE)
            if (self$tcp) {
                socketSelect(list(self$inputcon), timeout = timeout)[[1L]]
            } else {
                .Call("stdin_wait", timeout * 1000, PACKAGE = "languageserver")
            }
        },
        on_input_eof = function() {
            self$exit_flag <- TRUE
            invisible(NULL)
        },
        input_wait_timeout = function(max_timeout = 0.01) {
            if (isTRUE(self$shutdown_requested)) return(max_timeout)
            if (!is.null(private$ready_reply_uris) && private$ready_reply_uris$size()) return(0)
            if (private$lens_scan_ready) return(0)
            if (!is.null(private$demanded_documents) && private$demanded_documents$size()) return(0)
            # A cached transfer can span many bounded foreground slices.
            # Poll input between slices, without sleeping on ready work.
            for (workspace in self$workspaces$values()) {
                index <- workspace$index
                if (isTRUE(index$discovering) && !isTRUE(index$worker_running) &&
                        !is.null(index$task_manager)) return(0)
            }
            timeout <- max_timeout
            for (manager in list(self$parse_task_manager, self$diagnostics_task_manager,
                    self$resolve_task_manager, self$member_task_manager, self$formatting_task_manager, self$index_task_manager)) {
                if (is.function(manager$wait_timeout)) timeout <- min(timeout, manager$wait_timeout(max_timeout))
            }
            timeout
        },
        queue_pending_replies = function(uri) {
            if (is.null(private$ready_reply_uris)) {
                private$ready_reply_uris <- collections::queue()
                private$ready_reply_methods <- collections::dict()
            }
            if (!private$ready_reply_methods$has(uri)) {
                private$ready_reply_methods$set(uri, 1L)
                private$ready_reply_uris$push(uri)
            }
            invisible(NULL)
        },

        queue_index_request = function(id, method, params, workspaces, uri = NULL) {
            document <- if (is.null(uri)) NULL else self$get_workspace(uri)$documents$get(uri, NULL)
            waiting_parse <- !is.null(document) && (is.null(document$parse_data) ||
                    !identical(document$version, document$parse_data$version) ||
                    !identical(document$content, document$parsed_content))
            formal_query <- NULL
            if (!is.null(document) && !waiting_parse) {
                point <- document$from_lsp_position(params$position)
                if (!check_scope(uri, document, point) && !reference_literal_needs_workspace(document, point)) return(FALSE)
                parsed <- document$parse_data
                mask <- data_mask_site(parsed, point)
                if (!is.null(mask) && !mask$env) return(FALSE)
                token <- if (isTRUE(mask$env)) reference_token_at(document, parsed, point, mask) else document$detect_token(point)
                index <- parsed$reference_index
                i <- reference_index_at(index, point, token$token)
                if (i && !startsWith(index$definition_key[[i]], "global:")) {
                    if (index$definition_kind[[i]] != "formal") return(FALSE)
                    formal <- member_navigation_formal_owner(parsed, uri, token$token, index$definition_key[[i]])
                    if (is.null(formal) || !identical(reference_formal_call_scope(parsed, document, formal), "workspace")) return(FALSE)
                    if (method == "textDocument/references" && !is.null(self$index_task_manager)) {
                        formal_query <- reference_package_formal(document, formal, token$token)
                    }
                }
            }
            indexes <- list()
            pending <- waiting_parse
            for (workspace in if (waiting_parse) list() else workspaces) {
                index <- workspace$index
                if (is.null(index) || !isTRUE(index$enabled) || !dir.exists(index$root)) next
                if (!index$full_started) {
                    if (is.null(index$task_manager) && !is.null(self$index_task_manager)) self$load_workspace(workspace)
                    index$discover()
                    private$start_workspace_progress(workspace)
                    for (doc in workspace$documents$values()) {
                        if (isTRUE(doc$is_open)) refresh_index_summary(workspace, index, doc$uri)
                    }
                }
                indexes[[length(indexes) + 1L]] <- list(workspace = workspace, index = index)
                complete <- if (method == "workspace/symbol") index$catalog_complete() else index$complete()
                pending <- pending || !complete
            }
            # Global references also need closed callers parsed after their
            # source edges have been discovered. Queue that second phase below.
            if (!is.null(uri) && length(indexes)) pending <- TRUE
            if (!pending) return(FALSE)
            if (is.null(self$index_requests)) self$index_requests <- collections::ordered_dict()
            key <- request_id_key(id)
            self$index_requests$set(key, list(id = id, method = method, params = params,
                    indexes = indexes, workspaces = workspaces, uri = uri,
                    workspace = if (is.null(uri)) NULL else self$get_workspace(uri),
                    workspace_index = if (is.null(uri)) NULL else self$get_workspace(uri)$index,
                    document = document, version = document$version, content = document$content, open = document$is_open,
                    formal_query = formal_query,
                    held_documents = character(), prepared = is.null(uri), waiting_parse = waiting_parse))
            if (waiting_parse && is.function(self$parse_task_manager$promote)) self$parse_task_manager$promote(uri)
            TRUE
        },

        process_index_requests = function(max_requests = 20L, time_budget_ms = 5) {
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
        },
        process_pending_replies = function(max_replies = 20L, time_budget_ms = 5) {
            processed <- 0L
            if (is.null(private$ready_reply_uris)) return(processed)
            started <- proc.time()[[3L]]
            while (private$ready_reply_uris$size() && processed < max_replies) {
                uri <- private$ready_reply_uris$pop()
                first <- private$ready_reply_methods$pop(uri)
                document <- self$get_workspace(uri)$documents$get(uri, NULL)
                if (!is.null(document$parse_data) &&
                        identical(document$version, document$parse_data$version) &&
                        identical(document$content, document$parsed_content)) {
                    result <- drain_pending_replies(self, uri, document$version, 1L, first)
                    processed <- processed + result$processed
                    if (result$ready) {
                        private$ready_reply_methods$set(uri, result$first)
                        private$ready_reply_uris$push(uri)
                    }
                }
                if ((proc.time()[[3L]] - started) * 1000 >= time_budget_ms) break
            }
            processed
        },
        process_input = function(max_messages = 20L) {
            processed <- 0L
            # Apply queued edits and serve their requests before installing
            # background results. Limit the batch so parsing and diagnostics
            # also progress while a client is sending a stream of messages.
            while (processed < max_messages && !isTRUE(self$exit_flag)) {
                data <- self$fetch(blocking = FALSE)
                if (is.null(data)) break
                self$handle_raw(data)
                processed <- processed + 1L
            }
            private$input_batch_full <- processed == max_messages
            processed
        },
        run = function() {
            on.exit(self$stop_task_managers(), add = TRUE)
            while (TRUE) {
                ret <- tryCatchStack(
                    {
                        if (isTRUE(self$exit_flag)) {
                            logger$info("exiting")
                            break
                        }

                        processed <- self$process_input()
                        if (isTRUE(self$exit_flag)) next
                        if (!isTRUE(self$shutdown_requested)) self$process_events()
                        if (!processed && !(is.function(self$input_read_pending) && self$input_read_pending())) {
                            timeout <- self$input_wait_timeout()
                            if (timeout > 0) self$wait_input(timeout)
                        }
                    },
                    error = function(e) e
                )
                if (inherits(ret, "error")) {
                    logger$error(ret)
                    logger$error("exiting")
                    break
                }
            }
        }
    )
)

LanguageServer$set("public", "register_handlers", function() {
    self$request_handlers <- list(
        initialize = on_initialize,
        shutdown = on_shutdown,
        `textDocument/completion` = text_document_completion,
        `completionItem/resolve` = completion_item_resolve,
        `textDocument/definition` = text_document_definition,
        `textDocument/typeDefinition` = text_document_type_definition,
        `textDocument/implementation` = text_document_implementation,
        `textDocument/hover` = text_document_hover,
        `textDocument/signatureHelp` = text_document_signature_help,
        `textDocument/formatting` = text_document_formatting,
        `textDocument/rangeFormatting` = text_document_range_formatting,
        `textDocument/rangesFormatting` = text_document_ranges_formatting,
        `textDocument/onTypeFormatting` = text_document_on_type_formatting,
        `textDocument/documentSymbol` = text_document_document_symbol,
        `textDocument/documentHighlight` = text_document_document_highlight,
        `textDocument/documentLink` = text_document_document_link,
        `documentLink/resolve` = document_link_resolve,
        `textDocument/documentColor` = text_document_document_color,
        `textDocument/codeAction` = text_document_code_action,
        `textDocument/codeLens` = text_document_code_lens,
        `codeLens/resolve` = code_lens_resolve,
        `textDocument/colorPresentation` = text_document_color_presentation,
        `textDocument/foldingRange` = text_document_folding_range,
        `textDocument/references` = text_document_references,
        `textDocument/rename` = text_document_rename,
        `textDocument/prepareRename` = text_document_prepare_rename,
        `textDocument/selectionRange` = text_document_selection_range,
        `textDocument/prepareCallHierarchy` = text_document_prepare_call_hierarchy,
        `callHierarchy/incomingCalls` = call_hierarchy_incoming_calls,
        `callHierarchy/outgoingCalls` = call_hierarchy_outgoing_calls,
        `textDocument/prepareTypeHierarchy` = text_document_prepare_type_hierarchy,
        `typeHierarchy/supertypes` = type_hierarchy_supertypes,
        `typeHierarchy/subtypes` = type_hierarchy_subtypes,
        `textDocument/linkedEditingRange` = text_document_linked_editing_range,
        `textDocument/inlineValue` = text_document_inline_value,
        `textDocument/inlayHint` = text_document_inlay_hint,
        `inlayHint/resolve` = inlay_hint_resolve,
        `textDocument/semanticTokens/full` = text_document_semantic_tokens_full,
        `textDocument/semanticTokens/full/delta` = text_document_semantic_tokens_delta,
        `textDocument/semanticTokens/range` = text_document_semantic_tokens_range,
        `workspace/symbol` = workspace_symbol,
        `workspace/textDocumentContent` = workspace_text_document_content,
        `workspace/executeCommand` = workspace_execute_command
    )

    self$notification_handlers <- list(
        initialized = on_initialized,
        exit = on_exit,
        `textDocument/didOpen` = text_document_did_open,
        `textDocument/didChange` = text_document_did_change,
        `textDocument/didSave` = text_document_did_save,
        `textDocument/didClose` = text_document_did_close,
        `workspace/didChangeConfiguration` = workspace_did_change_configuration,
        `workspace/didChangeWatchedFiles` = workspace_did_change_watched_files,
        `workspace/didChangeWorkspaceFolders` = workspace_did_change_workspace_folders,
        `$/cancelRequest` = cancel_request,
        `$/setTrace` = protocol_set_trace
    )
})


#' Run the R language server
#'
#' Start a language server for an editor that supports the Language Server
#' Protocol. The running server processes editor requests until the client
#' shuts it down.
#'
#' @param debug (`logical | character`) With the default `FALSE`, use the configured logging settings.
#'   `TRUE` enables diagnostic logging to standard error. A character file path
#'   enables diagnostic logging and appends messages to that file.
#' @param host (`character`) Host of the client's listening TCP socket when `port` is set.
#' @param port (`numeric | NULL`) With the default `NULL`, read messages from standard input and
#'   write replies to standard output. Supply a port number to connect to a
#'   TCP listener that the client has already opened on `host`.
#'
#' @details
#' An editor extension normally starts the R process. To configure a generic
#' client for standard input and output (stdio), select an R installation
#' that has access to this package and give the client this launch command.
#'
#' ```sh
#' R --no-echo -e "languageserver::run()"
#' ```
#'
#' For separate command and argument fields, use `R` as the executable and
#' pass `--no-echo`, `-e`, and `languageserver::run()` as three arguments.
#'
#' @seealso [run_embedded()] for hosts that pass complete JSON-RPC messages,
#'   [server settings][languageserver-settings],
#'   [editor features][languageserver-capabilities], and
#'   `vignette("quick-start", package = "languageserver")`.
#' @examples
#' \dontrun{
#' # Standard input and output
#' languageserver::run()
#'
#' # Connect to a client already listening on localhost, port 8888
#' languageserver::run(port = 8888)
#' }
#' @export
run <- function(debug = FALSE, host = "localhost", port = NULL) {
    tools::Rd2txt_options(underline_titles = FALSE)
    tools::Rd2txt_options(itemBullet = "* ")
    lsp_settings$update_from_options()
    if (isTRUE(debug)) {
        lsp_settings$set("debug", TRUE)
        lsp_settings$set("log_file", NULL)
    } else if (is.character(debug)) {
        lsp_settings$set("debug", TRUE)
        lsp_settings$set("log_file", debug)
    }
    langserver <- LanguageServer$new(host, port)
    langserver$run()
}
