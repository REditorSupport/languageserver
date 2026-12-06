# Resolve the commands outside the input dispatcher. One server turn has a
# shared deadline across all requests, including the eager list a client may
# request instead of resolving individual lenses.
queue_code_lens_scan <- function(server, id, workspace, uri, lenses, single) {
    if (is.null(uri)) return(server$deliver(Response$new(id, result = if (single) lenses[[1L]] else lenses)))
    if (is.null(server$index_requests)) server$index_requests <- collections::ordered_dict()
    doc <- workspace$documents$get(uri, NULL)
    scan <- new.env(parent = emptyenv())
    scan$lenses <- lenses
    scan$single <- single
    scan$members <- any(vapply(lenses, function(lens) !is.null(lens$data$memberDefinition), logical(1L)))
    scan$restarts <- 0L
    request <- list(id = id, method = if (single) "codeLens/resolve" else "textDocument/codeLens",
        indexes = list(list(index = workspace$index, workspace = workspace)),
        workspace = workspace, workspace_index = workspace$index, uri = uri, document = doc,
        version = doc$version, open = doc$is_open, content = doc$content, lens_scan = scan)
    server$index_requests$set(request_id_key(id), request)
    invisible(NULL)
}

code_lens_context <- function(workspace, members) {
    if (!members && !is.null(workspace$source_clock)) {
        index <- workspace$index
        return(list(workspace$source_clock$revision, workspace$documents$size(),
                index$enabled, index$topology_revision, index$package_revision))
    }
    source <- list(workspace$s3_revision, workspace$index$revision, workspace$documents$size())
    if (!members) return(source)
    metadata <- workspace$member_metadata
    s3 <- workspace$s3_metadata
    c(source, list(metadata, if (is.function(metadata$revision)) metadata$revision(),
            s3, if (is.function(s3$revision)) s3$revision(), roxygen_hint_mode(), lsp_settings$get("s3_dispatch")))
}

# Opening and editing a peer can yield several incompatible snapshots as its
# parse and package callbacks arrive. Discard stale work on every change, but
# charge at most one restart per five seconds. Two such restart windows cover
# a short edit burst and a later callback; a third cancels sustained churn.
code_lens_snapshot_ready <- function(request, now = proc.time()[[3L]]) {
    scan <- request$lens_scan
    context <- code_lens_context(request$workspace, scan$members)
    if (identical(scan$context, context)) return(TRUE)
    if (!is.null(scan$context) && (is.null(scan$restart_window_end) || now >= scan$restart_window_end)) {
        if (scan$restarts >= 2L) return(FALSE)
        scan$restarts <- scan$restarts + 1L
        scan$restart_window_end <- now + 5
    }
    scan$context <- context
    scan$result <- scan$lenses
    scan$i <- 1L
    scan$file <- NULL
    scan$parts <- NULL
    scan$next_uri <- NULL
    TRUE
}

# Keep the call order used by Peek Locations. Convert bounded chunks here
# so building a command with many matches does not monopolize its last turn.
code_lens_file_step <- function(workspace, doc, lens, uri, file, parts, deadline) {
    if (is.null(file$next_hit)) {
        definition <- lens$data$memberDefinition
        name <- lens$data$symbol
        if (!is.null(definition)) {
            hits <- member_lens_calls_step(workspace, doc, definition, name, file, deadline)
            if (is.null(hits)) return(FALSE)
        } else {
            parsed <- workspace$get_parse_data(uri)
            file$index <- parsed$reference_index
            hits <- if (is.null(file$index)) function_call_xml_locations(doc, parsed, name) else
                function_call_indices(file$index, name, paste0("global:", name))
        }
        if (!length(hits)) return(TRUE)
        file$hits <- hits
        file$next_hit <- 1L
        file$command_uri <- vscode_command_uri(uri)
    }
    last <- min(file$next_hit + 63L, length(file$hits))
    batch <- file$hits[seq.int(file$next_hit, last)]
    if (!is.null(file$index)) batch <- indexed_reference_locations(file$index, uri, batch)
    parts$push(lapply(batch, function(hit) {
        list(uri = file$command_uri, range = vscode_command_range(hit$range))
    }))
    file$next_hit <- last + 1L
    last == length(file$hits)
}

advance_code_lens_scan <- function(request, deadline, parse_manager) {
    workspace <- request$workspace
    scan <- request$lens_scan
    scan$waiting <- FALSE
    repeat {
        lens <- scan$lenses[[scan$i]]
        if (is.null(scan$next_uri)) {
            definition <- lens$data$memberDefinition
            uri <- lens$data$uri
            valid <- !is.null(lens$data$symbol) && !is.null(uri) &&
                (is.null(definition) || identical(workspace$documents$get(uri, NULL)$version, lens$data$version))
            scan$parts <- if (valid) collections::queue()
            scan$uris <- if (valid) {
                if (is.null(definition)) workspace_reference_document_uris(workspace, uri, uri)
                else member_navigation_uris(workspace, definition, uri)
            }
            scan$next_uri <- 1L
        }
        if (scan$next_uri <= length(scan$uris)) {
            uri <- scan$uris[[scan$next_uri]]
            doc <- workspace$documents$get(uri, NULL)
            parsed <- doc$parse_data
            stale <- is.null(parsed) || (!is.null(parsed$version) && !identical(parsed$version, doc$version))
            if (!is.null(doc) && stale) {
                if (!is.null(doc$parse_failure) && identical(doc$version, doc$parse_failure$version)) {
                    stop("Could not parse a source needed by the code lens", call. = FALSE)
                }
                if ((is.function(parse_manager$has) && parse_manager$has(uri)) ||
                        (is.function(workspace$index$document_pending) && workspace$index$document_pending(uri))) {
                    scan$waiting <- TRUE
                    return(NULL)
                }
            }
            if (is.null(scan$file)) scan$file <- new.env(parent = emptyenv())
            if (stale || code_lens_file_step(workspace, doc, lens, uri, scan$file, scan$parts, deadline)) {
                scan$next_uri <- scan$next_uri + 1L
                scan$file <- NULL
            }
        }
        if (scan$next_uri > length(scan$uris)) {
            if (!is.null(scan$parts)) {
                hits <- unlist(scan$parts$as_list(), recursive = FALSE, use.names = FALSE)
                scan$result[[scan$i]] <- code_lens_command(lens, hits)
            }
            scan$i <- scan$i + 1L
            scan$next_uri <- NULL
            if (scan$i > length(scan$lenses)) {
                return(Response$new(request$id, result = if (scan$single) scan$result[[1L]] else scan$result))
            }
        }
        if (proc.time()[[3L]] >= deadline) return(NULL)
    }
}
