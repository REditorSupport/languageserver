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

closed_parse_context <- function(uri, source_hash, exclusions) {
    # Snapshot provenance covers the parser, compiled provider code, library
    # search order, imports and options used when formatting signatures.
    list(format = 1L, server = package_metadata_server_load_state$files,
        r = R.version.string, locale = Sys.getlocale(), libraries = .libPaths(),
        options = options()[c("width", "digits", "scipen", "deparse.cutoff", "OutDec", "useFancyQuotes")],
        hints = c(roxygen_type_hints_enabled(), isTRUE(lsp_settings$get("roxygen_advisory_type_hints"))),
        imports = member_namespace_imports(uri, TRUE), exclusions = exclusions,
        uri = uri, source = source_hash)
}

# A full-derived symbol catalog can be served without reading its entire
# snapshot. The discovery path has already checked the source identity and
# external source/namespace dependencies. Use the same key as a real worker
# restore before allowing a closed semantic document to remain on demand.
closed_parse_catalog_valid <- function(summary) {
    if (!is.list(summary) || !isTRUE(summary$cacheable) || isTRUE(summary$parse_error) ||
            !is.character(summary$full_cache_key) || length(summary$full_cache_key) != 1L ||
            !is.character(summary$content_hash) || length(summary$content_hash) != 1L ||
            !identical(parser_hooks, standard_parser_hooks) ||
            !is.null(getOption("languageserver.parser_hooks"))) return(FALSE)
    facts <- summary$closed_catalog
    if (!is.character(facts$package_candidates) || !is.character(facts$packages)) return(FALSE)
    context <- closed_parse_context(summary$uri, summary$content_hash, NULL)
    identical(summary$full_cache_key, digest::digest(context, algo = "xxhash64")) &&
        identical(facts$packages, basename(find.package(facts$package_candidates, quiet = TRUE))) &&
        class_s7_exports_current(summary$class_declarations)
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

closed_parse_write <- function(path, context, value) {
    # Low compression keeps cold indexing responsive. Bound the per-file
    # payload and retained per-workspace disk use independently of the RAM LRU.
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE, mode = "0700")
    tmp <- tempfile(".parse-", tmpdir = dirname(path))
    on.exit(unlink(tmp))
    index_write_snapshot(list(context = context, value = value), tmp)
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
    context <- closed_parse_context(uri, get_content_hash(content), attachment_exclusions)
    hit <- if (file.exists(cache_path)) tryCatch({
        size <- file.size(cache_path)
        record <- if (!is.na(size) && size <= 16 * 1024^2) suppressWarnings(readRDS(cache_path))
        if (is.list(record) && identical(record$context, context) && is.environment(record$value) &&
                identical(record$value$content_hash, content_hash) && !isTRUE(record$value$parse_error) &&
                identical(record$value$packages, basename(find.package(record$value$package_candidates, quiet = TRUE))) &&
                class_s7_exports_current(record$value$class_data$declarations)) record$value
    }, error = function(e) NULL)
    if (!is.null(hit)) {
        hit$closed_catalog <- closed_catalog_facts(hit)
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
        if (isTRUE(saved)) {
            result$full_cache_key <- digest::digest(context, algo = "xxhash64")
            result$closed_catalog <- closed_catalog_facts(result)
        }
    }
    result$package_candidates <- NULL
    result
}
