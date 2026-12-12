# Closed package sources can require full semantic indexes even after their
# shallow workspace summaries were restored. Save the worker's serializable
# result before any editor request adds workspace-specific mutable state.
closed_parse_cache_path <- function(index, uri, open, literate) {
    if (isTRUE(open) || isTRUE(literate) || !isTRUE(index$enabled) ||
            !is.function(index$cache_file) || !is.null(getOption("languageserver.parser_hooks"))) return(NULL)
    cache <- index$cache_file()
    if (is.null(cache) || !grepl("/R/[^/]+\\.[rR]$", uri) ||
            is.null(index$package_root_for_uri(uri))) return(NULL)
    dir <- file.path(dirname(cache), paste0(tools::file_path_sans_ext(basename(cache)), "-parses"))
    file.path(dir, paste0(digest::digest(uri, algo = "xxhash64"), ".rds"))
}

closed_parse_context <- function(uri, content, exclusions) {
    # Snapshot provenance covers the parser, compiled provider code, library
    # search order, imports and options used when formatting signatures.
    list(format = 1L, server = package_metadata_server_load_state$files,
        r = R.version.string, locale = Sys.getlocale(), libraries = .libPaths(),
        options = options()[c("width", "digits", "scipen", "deparse.cutoff", "OutDec", "useFancyQuotes")],
        hints = c(roxygen_type_hints_enabled(), isTRUE(lsp_settings$get("roxygen_advisory_type_hints"))),
        imports = member_namespace_imports(uri, TRUE), exclusions = exclusions,
        uri = uri, source = get_content_hash(content))
}

closed_parse_prune <- function(path, size, max_bytes = 128 * 1024^2) {
    directory <- dirname(path)
    entries <- setdiff(list.files(directory, pattern = "^[a-f0-9]+[.]rds$"), basename(path))
    if (!length(entries)) return(invisible(NULL))
    paths <- file.path(directory, entries)
    info <- file.info(paths, extra_cols = FALSE)
    present <- which(!is.na(info$size))
    newest <- present[order(info$mtime[present], decreasing = TRUE)]
    stale <- newest[cumsum(info$size[newest]) + size > max_bytes]
    if (length(stale)) unlink(paths[stale])
    invisible(NULL)
}

# Use the fast codec when the running R supports it. Older R installations
# write gzip; readRDS detects either stream on compatible versions.
closed_parse_connection <- local({
    zstd <- get0("zstdfile", envir = baseenv(), inherits = FALSE)
    if (is.function(zstd) && "zstd" %in% names(extSoftVersion())) {
        function(path) zstd(path, "wb", compression = 1L)
    } else {
        function(path) gzfile(path, "wb", compression = 1L)
    }
})

closed_parse_write <- function(path, context, value) {
    # Low compression keeps cold indexing responsive. Bound the per-file
    # payload and retained per-workspace disk use independently of the RAM LRU.
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE, mode = "0700")
    tmp <- tempfile(".parse-", tmpdir = dirname(path))
    on.exit(unlink(tmp))
    con <- closed_parse_connection(tmp)
    tryCatch(saveRDS(list(context = context, value = value), con), finally = close(con))
    size <- file.size(tmp)
    if (is.na(size) || size > 16 * 1024^2) return(FALSE)
    if (!index_publish_cache(tmp, path)) return(FALSE)
    closed_parse_prune(path, size)
    TRUE
}

# Called in the ordinary parse worker. Read and write failures are cache
# misses; the main process still verifies the document generation and content.
parse_closed_document <- function(uri, content, is_rmarkdown, content_hash, include_xml, attachment_exclusions,
    tree_gap, defer_documentation, cache_path) {
    parse <- function(candidates = FALSE) {
        parse_document(uri, content, is_rmarkdown, content_hash, include_xml, attachment_exclusions, tree_gap,
            defer_documentation, keep_package_candidates = candidates)
    }
    if (!identical(parser_hooks, standard_parser_hooks) || !is.null(getOption("languageserver.parser_hooks")) ||
            !isTRUE(defer_documentation) || is_rmarkdown || include_xml || !is.null(tree_gap)) return(parse())
    context <- closed_parse_context(uri, content, attachment_exclusions)
    hit <- if (file.exists(cache_path)) tryCatch({
        size <- file.size(cache_path)
        record <- if (!is.na(size) && size <= 16 * 1024^2) suppressWarnings(readRDS(cache_path))
        if (is.list(record) && identical(record$context, context) && is.environment(record$value) &&
                identical(record$value$content_hash, content_hash) && !isTRUE(record$value$parse_error) &&
                identical(record$value$packages, basename(find.package(record$value$package_candidates, quiet = TRUE))) &&
                class_s7_exports_current(record$value$class_data$declarations)) record$value
    }, error = function(e) NULL)
    if (!is.null(hit)) {
        hit$package_candidates <- NULL
        hit$full_cache_key <- digest::digest(context, algo = "xxhash64")
        hit$closed_cache_hit <- TRUE
        logger$info("parse_task: restored closed document from disk", uri)
        return(hit)
    }
    result <- parse(TRUE)
    if (!isTRUE(result$parse_error)) {
        saved <- tryCatch(suppressWarnings(closed_parse_write(cache_path, context, result)), error = function(e) {
            logger$info("Closed parse cache write:", conditionMessage(e))
            FALSE
        })
        if (isTRUE(saved)) result$full_cache_key <- digest::digest(context, algo = "xxhash64")
    }
    result$package_candidates <- NULL
    result
}
