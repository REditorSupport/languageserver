# A bit in a posting mask denotes a file, so a changed certificate rebuilds
# at most 64 files. The directory and masks live only in the current server.
file_postings <- function(uris) {
    entry <- new.env(parent = emptyenv())
    entry$uris <- enc2utf8(as.character(unlist(uris, use.names = FALSE)))
    entry$positions <- .Call("ls_posting_directory", entry$uris, PACKAGE = "languageserver")
    entry$blocks <- vector("list", ceiling(length(entry$uris) / 64L))
    entry$dirty <- seq_along(entry$blocks)
    entry
}

invalidate_file_postings <- function(entry, uri) {
    file <- .Call("ls_posting_file", entry$uris, entry$positions, enc2utf8(uri), PACKAGE = "languageserver")
    if (!is.na(file)) {
        block <- (file - 1L) %/% 64L + 1L
        entry$blocks[block] <- list(NULL)
        if (!is.null(entry$tags)) entry$tags[block] <- list(NULL)
        entry$dirty <- union(entry$dirty, block)
    }
    if (!is.null(entry$class_records)) entry$class_records$pop(uri, NULL)
}

# A computed call such as obj$run(arg = 1) can reach a package function
# without spelling its name. Cache indirect argument tags only on demand,
# sharing the posting block boundaries and their invalidation on edits.
posting_indirect_tags <- function(entry, summaries, parameters) {
    if (is.null(entry$tags)) entry$tags <- vector("list", length(entry$blocks))
    for (b in seq_along(entry$tags)) {
        tags <- entry$tags[[b]]
        if (is.null(tags)) {
            rows <- seq.int((b - 1L) * 64L + 1L, min(b * 64L, length(entry$uris)))
            records <- lapply(entry$uris[rows], function(uri) {
                summary <- summaries$get(uri, NULL)
                # A template can contain additional argument tags. Only use
                # its outer calls if this file must be examined in full.
                if (isFALSE(summary$reference_tags) && is.null(summary$reference_names)) summary$indirect_tags
                else summary$reference_tags
            })
            tags <- if (all(vapply(records, is.character, logical(1L)))) {
                unique(as.character(unlist(records, use.names = FALSE)))
            } else {
                FALSE
            }
            entry$tags[[b]] <- tags
        }
        # Unavailable tags, partial matches and a rename that could capture
        # another argument all need the complete package lookup.
        if (isFALSE(tags) || anyNA(tags)) return(TRUE)
        if (length(tags)) {
            for (parameter in parameters) if (any(startsWith(parameter, tags))) return(TRUE)
        }
    }
    FALSE
}

posting_definitions <- function(entry, summary) {
    if (!length(summary$class_declarations)) return(summary$definitions)
    if (is.null(entry$class_records)) entry$class_records <- collections::dict()
    records <- entry$class_records$get(summary$uri, NULL)
    if (is.null(records)) {
        records <- class_search_definitions(summary$definitions, summary$class_declarations)
        entry$class_records$set(summary$uri, records)
    }
    records
}

posting_files <- function(entry, summaries, keys, owner = NULL, symbols = FALSE) {
    for (b in entry$dirty) {
        rows <- seq.int((b - 1L) * 64L + 1L, min(b * 64L, length(entry$uris)))
        records <- lapply(entry$uris[rows], summaries$get, NULL)
        if (symbols) records <- lapply(records, function(s) {
            as.character(names(posting_definitions(entry, s)))
        })
        entry$blocks[b] <- list(.Call("ls_posting_block", records, symbols, PACKAGE = "languageserver"))
    }
    entry$dirty <- integer()
    file <- if (is.null(owner)) NA_integer_ else
        .Call("ls_posting_file", entry$uris, entry$positions, enc2utf8(owner), PACKAGE = "languageserver")
    matches <- .Call("ls_posting_files", entry$blocks, keys, file, PACKAGE = "languageserver")
    if (!is.null(matches)) entry$uris[matches]
}
