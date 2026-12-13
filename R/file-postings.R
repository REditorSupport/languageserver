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
        entry$dirty <- union(entry$dirty, block)
    }
    if (!is.null(entry$class_records)) entry$class_records$pop(uri, NULL)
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
