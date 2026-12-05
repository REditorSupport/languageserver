index_worker_state <- new.env(parent = emptyenv())

#' Discover files and restore cached summaries outside the server event loop
#' @noRd
index_worker_discover <- function(key, root, settings = NULL, cache_file = NULL,
    batch_size = 20L, directory = NULL, summary_batch_size = min(batch_size, 20L),
    known_uris = character(), file_limit = NULL) {
    state_name <- ".languageserver_workspace_discoveries"
    states <- get0(state_name, envir = index_worker_state, inherits = FALSE)
    if (!is.environment(states) || !identical(states$.__class__, "ordered_dict")) {
        states <- collections::ordered_dict()
        assign(state_name, states, envir = index_worker_state)
    }
    state <- states$pop(key, NULL)
    if (!is.null(settings)) {
        for (name in names(settings)) lsp_settings$set(name, settings[[name]])
        lsp_settings$set("index_persistent_cache", !is.null(cache_file))
        index <- WorkspaceIndex$new(root, cache_path = cache_file)
        index$discover(full = is.null(directory), directory = directory,
            known_uris = known_uris, file_limit = file_limit)
        state <- list(files = index$files$values(), summaries = index$summaries,
            position = 1L, truncated = index$truncated)
    }
    if (is.null(state)) return(list(restart = TRUE))
    last <- min(state$position + batch_size - 1L, length(state$files))
    files <- if (last >= state$position) state$files[seq.int(state$position, last)] else list()
    summaries <- lapply(files, function(file) state$summaries$get(file$uri, NULL))
    # Metadata is small, but cached summaries can be large. Keep their count at
    # the previous transport limit while allowing more uncached file entries.
    cached <- which(!vapply(summaries, is.null, logical(1L)))
    if (length(cached) > summary_batch_size) {
        count <- cached[[summary_batch_size + 1L]] - 1L
        files <- files[seq_len(count)]
        summaries <- summaries[seq_len(count)]
        last <- state$position + count - 1L
    }
    state$position <- last + 1L
    done <- state$position > length(state$files)
    # These are live cursors, not reusable cache entries. Evicting an
    # unfinished scan makes sessions with many roots restart indefinitely.
    if (!done) states$set(key, state)
    list(files = files, summaries = summaries, done = done,
        truncated = state$truncated, restart = FALSE)
}

#' Release worker state when a workspace index is detached
#' @noRd
index_worker_release <- function(key) {
    for (name in c(".languageserver_workspace_discoveries", ".languageserver_workspace_indexes")) {
        states <- get0(name, envir = index_worker_state, inherits = FALSE)
        if (is.environment(states) && identical(states$.__class__, "ordered_dict") && states$has(key)) {
            states$remove(key)
        }
    }
    invisible(NULL)
}

# A second native parser is confined to the index worker. Leave small or
# constrained hosts a single lane and never let disk scans fill a CPU pool.
index_worker_lanes <- local({
    count <- NULL
    function() {
        if (is.null(count)) {
            cores <- suppressWarnings(parallel::detectCores())
            count <<- if (length(cores) == 1L && !is.na(cores) && cores >= 4L) 2L else 1L
        }
        count
    }
})

index_worker_read <- function(request, max_file_bytes) {
    info <- file.info(request$path)
    if (!nrow(info) || isTRUE(info$isdir[[1L]]) || is.na(info$size[[1L]]) ||
            info$size[[1L]] > max_file_bytes) return(NULL)
    content <- tryCatch(read_text_lines(request$path), error = function(e) NULL)
    if (!is.null(content)) list(info = info, content = content)
}

index_worker_records <- function(files, lanes) {
    text <- vapply(files, function(file) {
        if (is.null(file) || file$info$size[[1L]] > 131072L ||
                any(grepl("#'|^#line|\\t", file$content)) ||
                any(grepl(index_class_pattern, file$content))) return(NA_character_)
        if (length(file$content) > 131073L ||
                sum(nchar(file$content, type = "bytes"), length(file$content) - 1) > 131072L) return(NA_character_)
        paste(file$content, collapse = "\n")
    }, character(1L))
    .Call("ls_source_index_batch", text, lanes, PACKAGE = "languageserver")
}

#' Read shallow disk summaries and maintain an inert persistent cache in a worker
#' @noRd
index_worker_batch <- function(key, root, updates, requests, bootstrap = FALSE,
    cache_file = NULL, revision = NULL, time_budget_ms = 25,
    max_file_bytes = 2 * 1024^2) {
    state_name <- ".languageserver_workspace_indexes"
    states <- get0(state_name, envir = index_worker_state, inherits = FALSE)
    if (!is.environment(states) || !identical(states$.__class__, "ordered_dict")) {
        states <- collections::ordered_dict()
        assign(state_name, states, envir = index_worker_state)
    }
    state <- states$pop(key, NULL)
    sync_needed <- is.null(state) && !isTRUE(bootstrap)
    if (is.null(state) || isTRUE(bootstrap)) {
        state <- new.env(hash = TRUE, parent = emptyenv())
    }
    states$set(key, state)
    # Catalog synchronization can span batches too. Retain attached workspace
    # state until index_worker_release(), just like discovery cursors above.
    for (uri in names(updates)) {
        summary <- updates[[uri]]
        if (is.null(summary) || isFALSE(summary$cacheable)) {
            if (exists(uri, envir = state, inherits = FALSE)) rm(list = uri, envir = state)
        } else {
            assign(uri, summary, envir = state)
        }
    }
    summaries <- vector("list", length(requests))
    retry <- logical(length(requests))
    processed <- 0L
    started <- proc.time()[[3L]]
    lanes <- if (length(requests) > 1L && time_budget_ms > 0) index_worker_lanes() else 1L
    while (processed < length(requests)) {
        ids <- seq.int(processed + 1L, min(processed + lanes, length(requests)))
        files <- lapply(requests[ids], index_worker_read, max_file_bytes)
        records <- index_worker_records(files, lanes)
        for (j in seq_along(ids)) {
            i <- ids[[j]]
            processed <- i
            file <- files[[j]]
            if (!is.null(file)) {
                path <- requests[[i]]$path
                parsed <- if (!is.null(records[[j]])) index_tree_parse(file$content, records[[j]])
                summary <- index_shallow_summary(path, file$content, root, file$info, parse_data = parsed)
                after <- file.info(path)
                if (nrow(after) &&
                        identical(as.numeric(after$size[[1L]]), summary$size) &&
                        identical(as.numeric(after$mtime[[1L]]), summary$mtime)) {
                    summaries[[i]] <- summary
                } else {
                    retry[[i]] <- TRUE
                }
            }
            if ((proc.time()[[3L]] - started) * 1000 >= time_budget_ms) break
        }
        if ((proc.time()[[3L]] - started) * 1000 >= time_budget_ms) break
    }
    # Only accepted main-process updates enter the persistent catalog. Disk
    # results above remain tentative until their generations are checked.
    temp_file <- NULL
    if (!is.null(cache_file) && !sync_needed) {
        dir.create(dirname(cache_file), recursive = TRUE, showWarnings = FALSE)
        temp_file <- tempfile("index-", tmpdir = dirname(cache_file))
        saved <- tryCatch({
            suppressWarnings(saveRDS(list(version = index_cache_version, root = root,
                        summaries = unname(as.list(state))), temp_file))
            TRUE
        }, error = function(e) FALSE)
        if (!saved) {
            unlink(temp_file)
            temp_file <- NULL
        }
    }
    list(summaries = summaries, retry = retry, processed = processed, temp_file = temp_file,
        revision = revision, sync_needed = sync_needed)
}
