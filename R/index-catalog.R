# A discovery worker walks the disk while the foreground processes batches.
# Keep the walk and first symbol lookup compiled across fresh R6 instances.
index_discover_files <- function(self, private, restore_cache) {
    old_files <- self$files$values()
    restored_uris <- character()
    if (!private$discovery_incremental) {
        self$files$clear()
        private$discovered_files$clear()
        self$pending <- character()
        self$truncated <- FALSE
        if (restore_cache) restored_uris <- self$load_cache()
    }
    queue <- collections::queue()
    for (root in private$discovery_roots) queue$push(root)
    visited <- new.env(hash = TRUE, parent = emptyenv())
    known <- new.env(hash = TRUE, parent = emptyenv())
    for (uri in private$discovery_known) assign(uri, TRUE, envir = known)
    count <- 0L
    max_files <- private$discovery_limit
    max_bytes <- self$max_file_bytes()
    include_regex <- self$compiled_globs()
    exclude_regex <- self$compiled_globs(TRUE)
    pending <- character(max_files + length(private$discovery_known))
    pending_count <- 0L
    limit_reached <- FALSE
    real_root <- normalizePath(
        self$root, winslash = "/", mustWork = FALSE)

    while (queue$size() && !limit_reached) {
        directory <- queue$pop()
        canonical <- normalizePath(
            directory, winslash = "/", mustWork = FALSE)
        if (exists(canonical, envir = visited, inherits = FALSE)) next
        assign(canonical, TRUE, envir = visited)
        entries <- tryCatch(list.files(
            directory, all.files = TRUE, no.. = TRUE,
            full.names = TRUE), error = function(e) character())
        if (!length(entries)) next
        entries <- sort(enc2utf8(entries), method = "radix")
        info <- index_file_info(entries)
        # Discovery roots are absolute, so list.files() returns absolute
        # paths too. Batch the fs calculations instead of repeatedly
        # expanding the working directory and platform for every entry.
        paths <- path.expand(entries)
        if (.Platform$OS.type == "windows") {
            paths <- gsub("\\", "/", paths, fixed = TRUE)
        }
        is_dirs <- !is.na(info$isdir) & info$isdir
        rel <- gsub("\\", "/", fs::path_rel(paths, start = self$root), fixed = TRUE)
        directory_paths <- rel
        directory_paths[is_dirs] <- paste0(sub("/+$", "", rel[is_dirs]), "/")
        eligible <- (paths == self$root | path_has_parent(paths, self$root)) &
            !index_glob_matches(directory_paths, exclude_regex) &
            (is_dirs | (index_glob_matches(rel, include_regex) &
                        !is.na(info$size) & info$size <= max_bytes))
        candidates <- which(!is.na(eligible) & eligible)
        if (!length(candidates)) next
        # Exclusions save real-path work, but every file accepted and
        # every directory traversed must still stay inside the root.
        package_checked <- FALSE
        package_root <- NULL
        # Bound real-path work as well: a low file limit should not
        # resolve every entry in a directory containing many files.
        for (first in seq.int(1L, length(candidates), 512L)) {
            chunk <- candidates[seq.int(first, min(first + 511L, length(candidates)))]
            real_paths <- normalizePath(paths[chunk], winslash = "/", mustWork = FALSE)
            contained <- real_paths == real_root | path_has_parent(real_paths, real_root)
            for (i in chunk[which(!is.na(contained) & contained)]) {
                path <- paths[[i]]
                if (is_dirs[[i]]) {
                    queue$push(path)
                    next
                }
                uri <- path_to_uri(path)
                if (!exists(uri, envir = known, inherits = FALSE)) {
                    if (count >= max_files) {
                        limit_reached <- TRUE
                        break
                    }
                    count <- count + 1L
                }
                # Direct files in this directory share package membership.
                # Recompute it for every directory on each discovery run.
                if (!package_checked) {
                    package_root <- index_package_root(path, self$root)
                    package_checked <- TRUE
                }
                metadata <- list(
                    uri = uri,
                    path = path,
                    size = as.numeric(info$size[[i]]),
                    mtime = as.numeric(info$mtime[[i]]),
                    ctime = as.numeric(info$ctime[[i]]),
                    package_root = package_root
                )
                self$files$set(uri, metadata)
                if (!exists(uri, envir = known, inherits = FALSE) && !private$required_file(uri)) {
                    private$discovered_files$set(uri, TRUE)
                }
                private$discovery_seen$set(uri, TRUE)
                if (!self$summaries$has(uri) && !private$parse_blocked(uri)) {
                    pending_count <- pending_count + 1L
                    pending[[pending_count]] <- uri
                }
            }
            if (limit_reached) break
        }
    }
    pending <- if (pending_count) {
        pending[seq_len(pending_count)]
    } else {
        character()
    }
    self$pending <- union(self$pending, pending)
    if (!private$discovery_incremental && length(restored_uris)) {
        self$restored_count <- length(intersect(restored_uris, private$discovery_seen$keys()))
    }
    candidates <- if (private$discovery_incremental) {
        Filter(function(uri) {
            any(vapply(private$discovery_roots, function(root) {
                path_has_parent(path_from_uri(uri), root)
            }, logical(1L)))
        }, union(self$summaries$keys(), self$files$keys()))
    } else {
        self$summaries$keys()
    }
    truncated <- limit_reached || queue$size() > 0L || (max_files > 0L && count >= max_files)
    stale <- private$discovery_stale_files(candidates, truncated)
    for (uri in stale) {
        if (!isFALSE(self$summaries$get(uri, NULL)$cacheable) && !private$parse_blocked(uri)) self$remove(uri)
    }
    self$truncated <- truncated || (private$discovery_incremental && self$truncated)
    package <- vapply(self$pending, function(uri) {
        !is.null(self$files$get(uri)$package_root)
    }, logical(1L))
    self$pending <- c(self$pending[package], self$pending[!package])
    package_files <- function(files) {
        lapply(Filter(function(file) !is.null(file$package_root), files),
            function(file) file[c("uri", "package_root")])
    }
    if (!identical(package_files(old_files), package_files(self$files$values()))) {
        private$invalidate_package_files()
    }
    self$revision <- self$revision + 1
    invisible(NULL)
}

index_query_definitions <- function(self, private, pattern, exact) {
    if (isTRUE(exact) && is.character(pattern) && length(pattern) == 1L && !is.na(pattern)) {
        if (is.null(private$exact_postings)) private$exact_postings <- file_postings(self$summaries$keys())
        uris <- posting_files(private$exact_postings, self$summaries, pattern, symbols = TRUE)
        if (!length(uris)) return(list())
        # For dense output, the existing flat catalog traverses
        # matching rows without repeatedly reentering each file.
        if (length(uris) <= 64L) {
            matches <- lapply(uris, function(uri) {
                summary <- self$summaries$get(uri)
                defs <- posting_definitions(private$exact_postings, summary)
                lapply(which(names(defs) == pattern), function(i) c(uri = summary$uri, defs[[i]]))
            })
            return(unlist(matches, recursive = FALSE, use.names = FALSE))
        }
    }
    if (is.null(private$catalog)) {
        summaries <- lapply(self$summaries$values(), function(summary) {
            defs <- if (is.null(private$exact_postings)) {
                class_search_definitions(summary$definitions, summary$class_declarations)
            } else {
                posting_definitions(private$exact_postings, summary)
            }
            list(uri = summary$uri, definitions = defs)
        })
        sizes <- vapply(summaries, function(summary) length(names(summary$definitions)), integer(1L))
        private$catalog <- list(
            summaries = summaries,
            names = unlist(lapply(summaries, function(summary) names(summary$definitions)), use.names = FALSE),
            source = rep.int(seq_along(summaries), sizes),
            row = sequence(sizes),
            ascii = rep.int(vapply(summaries, function(summary) {
                is_ascii_vector(names(summary$definitions))
            }, logical(1L)), sizes)
        )
    }
    catalog <- private$catalog
    # A mixed Unicode document takes the regex fallback even for its
    # ASCII names. Keep that established per-document fuzzy behavior.
    if (exact) {
        matches <- catalog$names == pattern
    } else {
        matches <- logical(length(catalog$names))
        if (any(catalog$ascii)) matches[catalog$ascii] <-
            fuzzy_find(catalog$names[catalog$ascii], pattern)
        if (any(!catalog$ascii)) matches[!catalog$ascii] <-
            fuzzy_find(catalog$names[!catalog$ascii], pattern)
    }
    selected <- which(matches)
    lapply(selected, function(i) {
        summary <- catalog$summaries[[catalog$source[[i]]]]
        c(uri = summary$uri, summary$definitions[[catalog$row[[i]]]])
    })
}
