FileChangeType <- list(
    Created = 1,
    Changed = 2,
    Deleted = 3
)

#' Refresh a shallow summary without overwriting an open editor buffer
#' @inheritParams server-objects
#' @noRd
refresh_index_summary <- function(workspace, index, uri) {
    document_uri <- Filter(function(candidate) {
        identical(index_canonical_uri(candidate), index_canonical_uri(uri))
    }, workspace$documents$keys())
    if (length(document_uri)) {
        doc <- workspace$documents$get(document_uri[[1L]])
        if (isTRUE(doc$is_open)) {
            if (index$parse_failed(uri)) return(invisible(NULL))
            if (!is.null(index$task_manager)) {
                parsed <- if (identical(doc$content, doc$parsed_content)) doc$parse_data else NULL
                if (!is.null(parsed$source_specs)) {
                    return(index$update_content(document_uri[[1L]], doc$content,
                            parse_data = parsed, cacheable = FALSE))
                }
                return(index$await_parse(document_uri[[1L]], cacheable = FALSE))
            }
            return(index$update_content(document_uri[[1L]], doc$content, cacheable = FALSE))
        }
    }
    if (is.null(index$task_manager)) index$update_path(path_from_uri(uri))
    else index$queue_path(path_from_uri(uri))
}

#' Rebuild index policy while retaining open editor buffers
#' @inheritParams server-objects
#' @noRd
reset_workspace_index <- function(self, workspace) {
    open <- Filter(function(doc) isTRUE(doc$is_open), workspace$documents$values())
    if (!is.null(workspace$index)) workspace$index$detach_worker()
    workspace$index <- WorkspaceIndex$new(workspace$root)
    self$load_workspace(workspace)
    if (workspace$index$enabled) {
        for (doc in open) {
            if (!is.null(doc$parse_failure) && identical(doc$parse_failure$version, doc$version)) {
                workspace$index$fail_parse(doc$uri)
            } else if (identical(doc$version, doc$parse_data$version) && identical(doc$content, doc$parsed_content)) {
                workspace$index$update_content(doc$uri, doc$content, cacheable = FALSE, parse_data = doc$parse_data)
            } else {
                self$text_sync(doc$uri, doc, parse = TRUE)
            }
            if (workspace$index$activate_package(doc$uri) && is.function(self$start_index_progress)) {
                self$start_index_progress(workspace)
            }
        }
        self$refresh_index_documents(workspace)
    } else {
        self$prune_legacy_documents(workspace)
    }
    invisible(NULL)
}

#' `workspace/didChangeWorkspaceFolders` notification handler
#'
#' Handler to the `workspace/didChangeWorkspaceFolders` [Notification]
#' @noRd
workspace_did_change_workspace_folders <- function(self, params) {
    event <- params$event
    for (folder in event$added) {
        uri <- uri_escape_unicode(folder$uri)
        self$add_workspace(uri)
        workspace <- self$get_workspace(uri)
        self$load_workspace(workspace)
    }
    for (folder in event$removed) {
        self$remove_workspace(uri_escape_unicode(folder$uri))
    }
}

#' `workspace/didChangeConfiguration` notification handler
#'
#' Handler to the `workspace/didChangeConfiguration` [Notification]
#' @noRd
workspace_did_change_configuration <- function(self, params) {
    settings <- params$settings

    # flatten vscode r-lsp settings
    vscode_settings <- settings[["r"]][["lsp"]]
    settings <- if (is.null(vscode_settings)) settings else vscode_settings

    logger$info("settings ", settings)

    index_settings <- intersect(names(settings), c(
        "index_mode", "index_include", "index_exclude",
        "index_max_files", "index_max_file_size_mb", "index_batch_size",
        "index_time_budget_ms", "index_persistent_cache"
    ))
    previous_semantics <- lsp_settings$get("package_semantics")
    previous_helpers <- lsp_settings$get("project_helpers")
    previous_backends <- backend_settings_identity()
    previous_s3 <- isTRUE(lsp_settings$get("s3_dispatch"))
    previous_members <- isTRUE(lsp_settings$get("member_completion"))
    previous_hints <- roxygen_hint_mode()
    previous_highlighting <- glue_highlight_config()
    lsp_settings$update_from_workspace(settings)
    if (!identical(previous_highlighting, glue_highlight_config()) &&
            isTRUE(self$ClientCapabilities$workspace$semanticTokens$refreshSupport)) {
        self$deliver(self$request("workspace/semanticTokens/refresh", NULL),
            callback = function(self, result, error = NULL) invisible(NULL))
    }

    if (!previous_members && isTRUE(lsp_settings$get("member_completion"))) {
        for (workspace in self$workspaces$values()) {
            if (is.function(workspace$load_startup_members)) workspace$load_startup_members()
        }
    }

    providers_changed <- previous_s3 != isTRUE(lsp_settings$get("s3_dispatch")) ||
        previous_members != isTRUE(lsp_settings$get("member_completion"))
    current_hints <- roxygen_hint_mode()
    hints_changed <- previous_hints != current_hints
    advisory_changed <- hints_changed && previous_hints != "off" && current_hints != "off"
    if (hints_changed && is.function(self$refresh_closed_catalog)) {
        for (workspace in self$workspaces$values()) self$refresh_closed_catalog(workspace)
    }
    if ((providers_changed || hints_changed) && !is.null(self$resolve_task_manager)) {
        for (workspace in self$workspaces$values()) {
            if (!is.null(workspace$s3_hint_workers)) {
                disabled <- !roxygen_type_hints_enabled() ||
                    (!isTRUE(lsp_settings$get("s3_dispatch")) && !isTRUE(lsp_settings$get("member_completion")))
                for (owner in workspace$s3_hint_workers$keys()) {
                    s3_wake_hint_dependents(self, workspace, owner, forget = disabled, recheck = TRUE)
                }
            }
            for (document in workspace$documents$values()) {
                data <- document$parse_data$member_data
                if (!providers_changed && !isTRUE(data$has_type_hints)) next
                if (!providers_changed && advisory_changed && is.null(data$s3_hint_packages)) next
                # Remember changed preparation modes while an in-flight or
                # failed parse prevents immediate resolution replacement.
                document$member_refresh <- TRUE
                parsed <- document$parse_data
                if (is.null(parsed) || !identical(document$version, parsed$version) || isTRUE(parsed$parse_error)) next
                document$requested_packages <- member_package_request(parsed)
                self$resolve_task_manager$add_task(document$uri,
                    resolve_task(self, document$uri, document, document$requested_packages$packages,
                        namespace_packages = document$requested_packages$namespace_packages))
                document$member_refresh <- FALSE
            }
        }
    }

    if (length(index_settings)) {
        for (workspace in self$workspaces$values()) {
            reset_workspace_index(self, workspace)
        }
    } else if (!identical(previous_helpers, lsp_settings$get("project_helpers"))) {
        for (workspace in self$workspaces$values()) {
            if (isTRUE(workspace$index$enabled)) workspace$index$set_project_helpers(lsp_settings$get("project_helpers"))
        }
    }

    if (!identical(previous_semantics, lsp_settings$get("package_semantics"))) {
        for (workspace in self$workspaces$values()) spec_refresh_diagnostics(self, workspace)
    }
    backend_settings_changed(self, previous_backends)
    sync_formatting_capabilities(self)

    if (!lsp_settings$get("diagnostics") &&
            identical(previous_backends[[1L]]$enabled, lsp_settings$get("diagnostics"))) {
        for (workspace in self$workspaces$values()) {
            for (uri in workspace$documents$keys()) {
                if (!is.null(self$diagnostics_task_manager)) {
                    self$diagnostics_task_manager$cancel(uri)
                }
                diagnostics_callback(self, uri, NULL, list(), clear = TRUE)
            }
        }
    }
}

#' @inheritParams server-objects
#' @noRd
refresh_namespace_document <- function(self, doc, diagnostics = FALSE) {
    if (!is.null(doc$parse_data) && !identical(doc$parse_data$member_data$namespace_imports,
            member_namespace_imports(doc$uri, isTRUE(doc$parse_data$member_data$use_hint_imports)))) {
        self$text_sync(doc$uri, doc, parse = TRUE, run_diagnostics = diagnostics)
    } else if (diagnostics) {
        schedule_diagnostics(self, doc$uri, doc, delay = 0)
    }
}

#' `workspace/didChangeWatchedFiles` notification handler
#'
#' Handler to the `workspace/didChangeWatchedFiles` [Notification].
#' @noRd
workspace_did_change_watched_files <- function(self, params) {
    # An external sidecar can be shared by several workspace roots.
    if (!is.null(self$workspaces)) {
        paths <- vapply(params$changes, function(event) path_from_uri(uri_escape_unicode(event$uri)), "")
        for (candidate in self$workspaces$values()) {
            changed <- vapply(paths, function(path) spec_registry_changed(candidate, path), logical(1L))
            if (any(changed)) spec_refresh_diagnostics(self, candidate)
        }
    }
    for (file_event in params$changes) {
        uri <- uri_escape_unicode(file_event$uri)
        path <- path_from_uri(uri)
        backend_watched_configuration(self, path)
        workspace <- self$get_workspace(uri)
        # The workspace root has a NAMESPACE poller; nested packages receive
        # their manifest changes through the client's file watcher.
        if (basename(path) == "NAMESPACE" && !identical(dirname(path), workspace$root)) {
            if (is.function(self$refresh_closed_catalog)) self$refresh_closed_catalog(workspace, dirname(path))
            directory <- index_normalize_path(file.path(dirname(path), "R"))
            for (doc in workspace$documents$values()) {
                if (identical(index_normalize_path(dirname(path_from_uri(doc$uri))), directory)) {
                    refresh_namespace_document(self, doc, isTRUE(doc$is_open) && diagnostics_needs_workspace_globals())
                }
            }
            next
        }

        if (workspace$documents$has(uri)) {
            doc <- workspace$documents$get(uri)
            if (doc$is_open) {
                # skip open documents
                next
            }
        }

        if (!is.null(package_open_alias(workspace, uri))) next
        type <- file_event$type
        index <- workspace$index
        if (!is.null(index) && isTRUE(index$enabled)) {
            if (basename(path) == "DESCRIPTION" && index$should_index(dirname(path), directory = TRUE)) {
                root <- index_normalize_path(dirname(path))
                relevant <- identical(root, index$root) || !index$is_lazy() || index$watches_package(root) ||
                    any(vapply(workspace$documents$values(), function(doc) {
                        isTRUE(doc$is_open) && path_has_parent(path_from_uri(doc$uri), file.path(root, "R"))
                    }, logical(1L)))
                if (relevant) reset_workspace_index(self, workspace)
                next
            }
            if (!index$should_index(path) && type != FileChangeType$Deleted) next
            if (index$is_lazy() && !index$watches_path(path)) next

            dependents <- index$dependents(
                uri, include_candidates = type == FileChangeType$Created)
            if (type == FileChangeType$Created ||
                    type == FileChangeType$Changed) {
                logger$info("index", path)
                if (is.null(index$task_manager)) index$update_path(path)
                else index$queue_path(path)
                # A newly created file can make a previously unresolved
                # static source call resolvable.
                for (dependent in dependents) {
                    refresh_index_summary(workspace, index, dependent)
                }
                package_root <- index$package_root_for_uri(uri)
                if ((index$loads_package_sources(package_root) && !identical(index$package_documents, "catalog")) ||
                        workspace$documents$has(uri)) {
                    if (workspace$documents$has(uri)) {
                        workspace_remove_document(self, workspace, uri)
                    }
                    if (is.function(self$load_index_document)) {
                        self$load_index_document(workspace, uri)
                    }
                }
            } else if (type == FileChangeType$Deleted) {
                logger$info("remove", path)
                index$remove(uri)
                if (workspace$documents$has(uri)) {
                    workspace_remove_document(self, workspace, uri)
                    workspace$diagnostics_globals_cache <- NULL
                    workspace$type_hierarchy_cache$clear()
                }
                for (dependent in dependents) {
                    refresh_index_summary(workspace, index, dependent)
                }
            }
            if (is.function(self$refresh_index_documents)) {
                self$refresh_index_documents(workspace)
            }
            workspace$update_loaded_packages()
            next
        }

        # Compatibility path when project indexing is disabled.
        if (!is_package(workspace$root)) next
        source_dir <- file.path(workspace$root, "R")
        if (dirname(path) != source_dir) next

        if (type == FileChangeType$Created || type == FileChangeType$Changed) {
            logger$info("load", path)
            doc <- Document$new(uri, language = "r", version = NULL, content = read_text_lines(path))
            existing <- workspace$documents$get(uri, NULL)
            workspace_track_source(existing)
            workspace$documents$set(uri, doc)
            if (!is.null(existing)) s3_release_hint_document(self, workspace, uri, existing)
            self$text_sync(uri, document = doc, parse = TRUE)
        } else if (type == FileChangeType$Deleted) {
            logger$info("remove", path)
            workspace_remove_document(self, workspace, uri)
            workspace$diagnostics_globals_cache <- NULL
            workspace$type_hierarchy_cache$clear()
        }
        workspace$update_loaded_packages()
    }
}

#' `workspace/symbol` request handler
#'
#' Handler to the `workspace/symbol` [Request].
#' @noRd
workspace_symbol <- function(self, id, params) {
    if (is.function(self$queue_index_request) &&
            self$queue_index_request(id, "workspace/symbol", params, self$workspaces$values())) return(invisible(NULL))
    self$deliver(workspace_symbol_reply(
        id, self$workspaces$values(), params$query))
}
