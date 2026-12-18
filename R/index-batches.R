# R6 rebinds methods to the instance environment, which can discard their
# installed bytecode. Keep the large index batches at namespace scope
# so the first request can use the bytecode without compiling them again.
index_finish_discovery <- function(self, private, batch_size, budget) {
    result <- private$discovery_result
    if (isTRUE(result$restart)) {
        private$discovery_start <- TRUE
        private$discovery_result <- NULL
        private$worker_seed <- NULL
        return(invisible(NULL))
    }
    if (!identical(private$worker_seed$seed, result$seed)) {
        private$worker_seed <- if (!is.null(result$seed)) list(seed = result$seed, accepted = collections::dict())
    }
    started <- proc.time()[[3L]]
    changed <- character()
    processed <- 0L
    first <- private$discovery_position
    last <- min(length(result$files), first + batch_size - 1L)
    info <- if (first <= last) index_file_info(vapply(result$files[seq.int(first, last)],
            `[[`, "", "path"))
    while (private$discovery_position <= last) {
        i <- private$discovery_position
        private$discovery_position <- i + 1L
        processed <- processed + 1L
        file <- result$files[[i]]
        uri <- file$uri
        if (!private$discovery_is_current(uri)) next
        at <- i - first + 1L
        if (is.na(info$size[[at]]) || isTRUE(info$isdir[[at]])) next
        self$files$set(uri, file)
        if (!private$discovery_known_set$has(uri) && !private$required_file(uri)) {
            private$discovered_files$set(uri, TRUE)
        }
        private$discovery_seen$set(uri, TRUE)
        summary <- result$summaries[[i]]
        buffer <- isFALSE(self$summaries$get(uri, NULL)$cacheable)
        if (!buffer && !private$parse_blocked(uri) && !is.null(summary) &&
                index_summary_current(summary, info$size[[at]], info$mtime[[at]], info$ctime[[at]]) &&
                index_source_candidates_current(summary)) {
            self$restored_count <- self$restored_count + 1L
            accepted <- self$set_summary(summary, restored = TRUE)
            if (!is.null(private$worker_seed)) {
                # This bit is local to the current foreground session.
                # A migrated or enriched summary must travel in full.
                accepted$closed_catalog_admitted <- NULL
                if (identical(accepted, summary)) private$worker_seed$accepted$set(uri, TRUE)
            }
        } else if (!buffer && !private$parse_blocked(uri)) {
            self$pending <- union(self$pending, uri)
        }
        changed <- c(changed, uri)
        if ((proc.time()[[3L]] - started) * 1000 >= budget) break
    }
    if (length(changed)) {
        private$invalidate_package_files()
        self$revision <- self$revision + 1
        if (is.function(self$on_update)) self$on_update(changed)
    }
    if (private$discovery_position > length(result$files)) {
        private$discovery_result <- NULL
        if (isTRUE(result$done)) {
            if (!is.null(result$seed)) private$worker_bootstrap <- TRUE
            self$truncated <- isTRUE(result$truncated) ||
                (private$discovery_incremental && self$truncated)
            candidates <- if (private$discovery_incremental) {
                Filter(function(uri) {
                    any(vapply(private$discovery_roots, function(root) {
                        path_has_parent(path_from_uri(uri), root)
                    }, logical(1L)))
                }, union(self$summaries$keys(), self$files$keys()))
            } else {
                self$summaries$keys()
            }
            private$discovery_stale <- private$discovery_stale_files(candidates, result$truncated)
        }
    }
    invisible(NULL)
}

index_set_summary <- function(self, private, summary, restored) {
    # This field belongs to the current foreground session. Recompute
    # it when accepting persisted data and discard it for editor input.
    summary$closed_catalog_admitted <- NULL
    dirty <- !restored || isTRUE(summary$cache_upgrade)
    summary$cache_upgrade <- NULL
    if (restored && isTRUE(lsp_settings$get("index_mode") == "auto") && closed_catalog_admissible(summary)) {
        summary$closed_catalog_admitted <- TRUE
    }
    uri <- summary$uri
    if (!is.null(private$worker_seed)) private$worker_seed$accepted$pop(uri, NULL)
    previous <- self$summaries$get(uri, NULL)
    if (is.null(summary$catalog_declarations) && identical(previous$content_hash, summary$content_hash)) {
        summary$catalog_declarations <- previous$catalog_declarations
        summary$reference_names <- previous$reference_names
    }
    if (private$awaiting_parses$has(uri)) summary$cacheable <- private$awaiting_parses$get(uri)
    if (isTRUE(summary$parse_error) && !is.null(previous)) {
        # Recovery can prove new source() calls while hiding others in
        # an unfinished expression. Retain edges from the last valid
        # parse, never the cumulative edges from earlier broken edits.
        baseline <- if (isTRUE(previous$parse_error)) previous$last_good_sources else
            previous[c("sources", "source_candidates", "source_candidate_exists")]
        if (!is.null(baseline)) {
            summary$last_good_sources <- baseline
            summary$sources <- unique(c(summary$sources, baseline$sources))
            extra <- !baseline$source_candidates %in% summary$source_candidates
            summary$source_candidates <- c(summary$source_candidates, baseline$source_candidates[extra])
            summary$source_candidate_exists <- c(summary$source_candidate_exists,
                baseline$source_candidate_exists[extra])
        }
    }
    old_sources <- self$source_edges$get(uri, character())
    sources <- as.character(unlist(summary$sources, use.names = FALSE))
    old_sources <- as.character(unlist(old_sources, use.names = FALSE))
    topology_changed <- !identical(old_sources, sources)
    if (!identical(names(previous$definitions), names(summary$definitions)) ||
            !identical(previous$functions, summary$functions) ||
            !identical(previous$package_root, summary$package_root) || topology_changed) {
        private$invalidate_diagnostics(uri, list(previous$package_root, summary$package_root))
    }
    if (topology_changed) {
        contexts <- self$dependent_closure(uri)
        references <- self$source_closure(uri)
        for (target in setdiff(old_sources, sources)) {
            reverse <- setdiff(self$reverse_edges$get(target, character()), uri)
            if (length(reverse) == 1L) self$shared_source_count <- self$shared_source_count - 1L
            if (length(reverse)) self$reverse_edges$set(target, reverse)
            else if (self$reverse_edges$has(target)) self$reverse_edges$remove(target)
        }
        for (target in setdiff(sources, old_sources)) {
            reverse <- union(self$reverse_edges$get(target, character()), uri)
            if (length(reverse) == 2L) self$shared_source_count <- self$shared_source_count + 1L
            self$reverse_edges$set(target, reverse)
        }
        self$source_edges$set(uri, sources)
        # Traverse the new graph after clearing only the closure at
        # this root, then invalidate all affected old/new reachability.
        if (private$source_closures$has(uri)) private$source_closures$remove(uri)
        if (private$dependent_closures$has(uri)) private$dependent_closures$remove(uri)
        contexts <- union(contexts, self$dependent_closure(uri))
        references <- union(references, self$source_closure(uri))
        private$invalidate_scopes(contexts, references)
        self$topology_revision <- self$topology_revision + 1L
    } else if (!self$source_edges$has(uri)) {
        self$source_edges$set(uri, sources)
    }
    old_candidates <- previous$source_candidates
    candidates <- summary$source_candidates
    for (target in setdiff(old_candidates, candidates)) {
        reverse <- setdiff(self$candidate_reverse_edges$get(target, character()), uri)
        if (length(reverse)) self$candidate_reverse_edges$set(target, reverse)
        else if (self$candidate_reverse_edges$has(target)) self$candidate_reverse_edges$remove(target)
    }
    for (target in setdiff(candidates, old_candidates)) {
        self$candidate_reverse_edges$set(target,
            union(self$candidate_reverse_edges$get(target, character()), uri))
    }
    if (!identical(previous$package_root, summary$package_root)) {
        private$invalidate_package_files()
    }
    self$summaries$set(uri, summary)
    if (!is.null(private$catalog) && (is.null(previous) || !identical(previous$definitions, summary$definitions) ||
                !identical(previous$class_declarations, summary$class_declarations))) private$catalog <- NULL
    if (!is.null(private$exact_postings)) {
        if (is.null(previous)) {
            private$exact_postings <- NULL
        } else if (!identical(names(previous$definitions), names(summary$definitions)) ||
                !identical(previous$class_declarations, summary$class_declarations) ||
                (length(summary$class_declarations) && !identical(previous$definitions, summary$definitions))) {
            invalidate_file_postings(private$exact_postings, uri)
        }
    }
    if (!is.null(private$reference_blocks) && !is.null(summary$package_root)) {
        entry <- private$reference_blocks$get(summary$package_root, NULL)
        tags_changed <- !is.null(entry$tags) && (!identical(previous$reference_tags, summary$reference_tags) ||
                !identical(previous$indirect_tags, summary$indirect_tags))
        if (!is.null(entry) && (tags_changed || !identical(previous$reference_names, summary$reference_names) ||
                    !identical(isTRUE(previous$catalog_declarations), isTRUE(summary$catalog_declarations)) ||
                    (length(previous$sources) + length(previous$source_candidates) > 0L) !=
                        (length(summary$sources) + length(summary$source_candidates) > 0L))) {
            invalidate_file_postings(entry, uri)
        }
    }
    private$update_definition_names(names(previous$definitions), names(summary$definitions))
    private$update_package_definitions(previous, summary)
    roxygen_update_uri_membership(private$topic_sources, uri, names(previous$roxygen_topics), names(summary$roxygen_topics))
    roxygen_update_uri_membership(private$inherit_consumers, uri, names(previous$inherit_uses), names(summary$inherit_uses))
    if (length(previous$hint_names) || length(summary$hint_names)) {
        for (name in setdiff(previous$hint_names, summary$hint_names)) {
            others <- setdiff(private$hint_sources$get(name, character()), uri)
            if (length(others)) private$hint_sources$set(name, others) else private$hint_sources$remove(name)
        }
        for (name in setdiff(summary$hint_names, previous$hint_names)) {
            private$hint_sources$set(name, c(private$hint_sources$get(name, character()), uri))
        }
    }
    old <- names(previous$s4_declarations)
    new <- names(summary$s4_declarations)
    for (name in setdiff(old, new)) {
        others <- setdiff(private$s4_sources$get(name), uri)
        if (length(others)) private$s4_sources$set(name, others)
        else private$s4_sources$remove(name)
    }
    for (name in setdiff(new, old)) {
        private$s4_sources$set(name, c(private$s4_sources$get(name, character()), uri))
    }
    private$failed_parses$pop(uri, NULL)
    if (private$awaiting_parses$has(uri)) private$awaiting_parses$remove(uri)
    if (dirty) private$mark_dirty(uri)
    self$revision <- self$revision + 1
    invisible(summary)
}

index_process_batch <- function(self, private) {
    if (!self$worker_running && !self$discovering && length(private$pending_package_roots)) {
        directory <- private$pending_package_roots[[1L]]
        private$pending_package_roots <- private$pending_package_roots[-1L]
        self$discover(full = FALSE, directory = directory)
    }
    if (!is.null(self$task_manager)) {
        if (self$worker_running) return(character())
        batch_size <- suppressWarnings(as.integer(lsp_settings$get("index_batch_size")))
        if (length(batch_size) != 1L || is.na(batch_size) || batch_size < 1L) batch_size <- 20L
        budget <- suppressWarnings(as.numeric(lsp_settings$get("index_time_budget_ms")))
        if (length(budget) != 1L || is.na(budget) || budget <= 0) budget <- 25
        # A navigation request can arrive during full discovery.
        # Schedule its explicit helper reads ahead of the next batch.
        priority <- if (length(self$pending) && length(private$helper_readers)) {
            intersect(unlist(private$helper_readers, use.names = FALSE), self$pending)
        }
        if (self$discovering && !length(priority)) {
            if (!is.null(private$discovery_result)) {
                private$finish_discovery(batch_size, budget)
                return(character())
            }
            if (!is.null(private$discovery_stale)) {
                started <- proc.time()[[3L]]
                consumed <- 0L
                for (uri in utils::head(private$discovery_stale, batch_size)) {
                    consumed <- consumed + 1L
                    summary <- self$summaries$get(uri, NULL)
                    if (private$discovery_is_current(uri) &&
                            !isFALSE(summary$cacheable) &&
                            !private$parse_blocked(uri)) self$remove(uri)
                    if ((proc.time()[[3L]] - started) * 1000 >= budget) break
                }
                if (consumed) private$discovery_stale <- private$discovery_stale[-seq_len(consumed)]
                if (!length(private$discovery_stale)) {
                    self$discovering <- FALSE
                    private$diagnostics_discovery <- private$diagnostics_discovery + 1L
                    private$discovery_stale <- NULL
                    private$discovery_generations <- NULL
                    if (is.function(self$on_update)) self$on_update(character())
                }
                return(character())
            }
            settings <- if (private$discovery_start) {
                setting_names <- c("index_mode", "index_include", "index_exclude",
                    "index_max_files", "index_max_file_size_mb", "roxygen_type_hints", "roxygen_advisory_type_hints")
                stats::setNames(lapply(setting_names, lsp_settings$get), setting_names)
            } else {
                NULL
            }
            private$discovery_start <- FALSE
            self$worker_running <- TRUE
            lifecycle <- private$worker_lifecycle
            self$task_manager$add_task(private$worker_key, create_task(
                package_call(index_worker_discover),
                list(key = private$worker_key, root = self$root, settings = settings,
                    cache_file = if (private$discovery_incremental) NULL else self$cache_file(),
                    # Transport metadata in larger chunks; accepting it
                    # still uses the configured file and time budgets.
                    batch_size = 512L,
                    summary_batch_size = if (batch_size >= 20L && identical(self$package_documents, "catalog")) {
                        160L
                    } else {
                        min(batch_size, 20L)
                    },
                    directory = if (private$discovery_incremental) private$discovery_roots[[1L]] else NULL,
                    known_uris = if (!is.null(settings)) private$discovery_known else character(),
                    checkpoint_pending = self$cache_dirty || length(self$pending) > 0L ||
                        any(vapply(private$awaiting_parses$values(), isFALSE, logical(1L))),
                    file_limit = private$discovery_limit),
                callback = function(result) {
                    if (!identical(lifecycle, private$worker_lifecycle)) return(NULL)
                    self$worker_running <- FALSE
                    private$discovery_result <- result
                    private$discovery_position <- 1L
                },
                error = function(e) {
                    if (!identical(lifecycle, private$worker_lifecycle)) return(NULL)
                    self$worker_running <- FALSE
                    private$discovery_start <- TRUE
                    logger$info("workspace discovery task: ", e)
                }, profiles = FALSE
            ))
            return(character())
        }
        candidates <- utils::head(if (length(priority)) priority else self$pending, batch_size)
        requests <- lapply(candidates, function(uri) {
            list(uri = uri, path = path_from_uri(uri),
                generation = private$generations$get(uri, 0L))
        })
        cache_file <- if (!length(requests) && self$cache_dirty &&
                !is.null(private$dirty_since) &&
                proc.time()[[3L]] - private$dirty_since >= 1) self$cache_file() else NULL
        if (!length(requests) && private$dirty_updates$size() == 0L &&
                !length(private$worker_sync_uris) &&
                is.null(cache_file)) return(character())
        bootstrap <- private$worker_bootstrap
        discovery <- NULL
        if (bootstrap) {
            private$worker_sync_uris <- self$summaries$keys()
            if (!self$discovering && !is.null(private$worker_seed)) {
                discovery <- list(seed = private$worker_seed$seed,
                    accepted = as.character(private$worker_seed$accepted$keys()))
                private$worker_sync_uris <- setdiff(private$worker_sync_uris, discovery$accepted)
                private$worker_seed <- NULL
            }
        }
        sync_uris <- utils::head(private$worker_sync_uris, batch_size)
        if (length(sync_uris)) private$worker_sync_uris <- private$worker_sync_uris[-seq_along(sync_uris)]
        remaining <- max(batch_size - length(sync_uris), 0L)
        update_uris <- unique(c(sync_uris, utils::head(private$dirty_updates$keys(), remaining)))
        updates <- stats::setNames(lapply(update_uris, function(uri) {
            private$dirty_updates$pop(uri, NULL)
            summary <- self$summaries$get(uri, NULL)
            if (!isFALSE(summary$cacheable)) summary
        }), update_uris)
        if (private$dirty_updates$size() || length(private$worker_sync_uris)) cache_file <- NULL
        self$pending <- setdiff(self$pending, candidates)
        self$worker_running <- TRUE
        private$worker_requests <- requests
        lifecycle <- private$worker_lifecycle
        self$task_manager$add_task(private$worker_key, create_task(
            package_call(index_worker_batch),
            list(key = private$worker_key, root = self$root,
                updates = updates, requests = requests, bootstrap = bootstrap, discovery = discovery,
                cache_file = cache_file, revision = self$revision, settings = index_cache_settings(),
                time_budget_ms = budget, max_file_bytes = self$max_file_bytes()),
            callback = function(result) {
                if (!identical(lifecycle, private$worker_lifecycle)) {
                    if (!is.null(result$temp_file)) unlink(result$temp_file)
                    return(invisible(NULL))
                }
                private$finish_batch(result, requests)
            },
            error = function(e) {
                if (!identical(lifecycle, private$worker_lifecycle)) return(NULL)
                self$worker_running <- FALSE
                private$worker_requests <- list()
                private$worker_bootstrap <- TRUE
                current <- vapply(requests, private$request_is_current, logical(1L))
                self$pending <- union(self$pending, candidates[current])
                logger$info("workspace index task: ", e)
            }, profiles = FALSE
        ))
        return(character())
    }
    if (!length(self$pending)) {
        self$save_cache()
        return(character())
    }
    batch_size <- suppressWarnings(as.integer(
        lsp_settings$get("index_batch_size")))
    if (length(batch_size) != 1L || is.na(batch_size) || batch_size < 1L) {
        batch_size <- 20L
    }
    budget <- suppressWarnings(as.numeric(
        lsp_settings$get("index_time_budget_ms")))
    if (length(budget) != 1L || is.na(budget) || budget <= 0) budget <- 25
    started <- proc.time()[[3L]]
    processed <- character()
    candidates <- utils::head(self$pending, batch_size)
    consumed <- 0L
    self$processing_batch <- TRUE
    on.exit({
        self$processing_batch <- FALSE
    }, add = TRUE)
    for (uri in candidates) {
        consumed <- consumed + 1L
        summary <- self$update_path(path_from_uri(uri))
        if (!is.null(summary)) processed <- c(processed, uri)
        elapsed_ms <- (proc.time()[[3L]] - started) * 1000
        if (elapsed_ms >= budget) break
    }
    if (consumed) self$pending <- self$pending[-seq_len(consumed)]
    self$processing_batch <- FALSE
    if (!length(self$pending)) self$save_cache()
    processed
}
