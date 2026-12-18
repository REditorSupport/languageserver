# Schema 32 records only non-racy status-change times on Windows and POSIX.
index_cache_version <- 32L

index_now <- function() as.numeric(Sys.time())

index_raw_file_info <- function(paths) {
    info <- file.info(paths, extra_cols = FALSE)
    if (.Platform$OS.type == "windows" && length(paths)) {
        # Keep base R's exact mtime for callers comparing workspace and disk
        # records. On Windows only ctime needs replacing: base reports creation
        # time, while libuv reads the filesystem's independent ChangeTime.
        native <- fs::file_info(paths, fail = FALSE)
        ctime <- as.numeric(native$change_time)
        # libuv stats the link itself. Verify the target content by hash when
        # its change time is unavailable.
        ctime[!is.finite(ctime) | ctime <= 0 | native$type %in% "symlink"] <- NA_real_
        info$ctime <- .POSIXct(ctime)
    }
    info
}

# Status-change timestamps cannot distinguish two writes inside the same
# filesystem clock tick (for example ~15.6 ms on Windows NTFS or 1-2 s on
# coarse filesystems). Mask recently changed ctime values to NA_real_ so
# callers verify content until the timestamp has aged past a tick window.
index_file_info <- function(paths) {
    observed_at <- index_now()
    info <- index_raw_file_info(paths)
    if (nrow(info)) {
        ctime <- as.numeric(info$ctime)
        valid_now <- is.numeric(observed_at) && length(observed_at) == 1L && is.finite(observed_at)
        racy <- if (valid_now) is.finite(ctime) & (observed_at - ctime) < 2 else is.finite(ctime)
        if (any(racy)) info$ctime[racy] <- .POSIXct(NA_real_)
    }
    info
}

# Use the fast codec when the running R supports it. Older R installations
# write gzip; readRDS detects either stream on compatible versions.
workspace_cache_connection <- local({
    zstd <- get0("zstdfile", envir = baseenv(), inherits = FALSE)
    if (is.function(zstd) && "zstd" %in% names(extSoftVersion())) {
        function(path) zstd(path, "wb", compression = 1L)
    } else {
        function(path) gzfile(path, "wb", compression = 1L)
    }
})

# Shallow catalogs and full document entries use the same fast codec.
# Finalize the compressed stream before the caller publishes the file.
index_write_snapshot <- function(object, path) {
    con <- workspace_cache_connection(path)
    tryCatch(saveRDS(object, con), finally = close(con))
}

# A disk summary can only be restored for the same root, parser/runtime
# format and file identity. Names in the lookup come from validated summary
# URIs, and the current directory scan decides which paths are eligible.
index_cache_settings <- function() {
    list(r_version = as.character(getRversion()), roxygen_type_hints = roxygen_type_hints_enabled(),
        advisory_hints = lsp_settings$get("roxygen_advisory_type_hints"))
}

index_cache_entries <- function(path, root) {
    if (is.null(path) || !file.exists(path)) return(NULL)
    saved <- tryCatch(readRDS(path), error = function(e) NULL)
    if (!is.list(saved) || !is.integer(saved$version) ||
            !isTRUE(saved$version %in% c(29L, 30L, 31L, index_cache_version)) ||
            !identical(saved$root, root) || !is.list(saved$summaries)) return(NULL)
    if (!is.null(saved$settings) && !identical(saved$settings, index_cache_settings())) return(NULL)
    # Older caches have no setting provenance. Migrate only default hint
    # semantics and recompute nondefault configurations from source.
    if (is.null(saved$settings) && (!roxygen_type_hints_enabled() ||
                isTRUE(lsp_settings$get("roxygen_advisory_type_hints")))) return(NULL)
    scalar_text <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
    scalar_number <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)
    keep <- vapply(saved$summaries, function(s) {
        is.list(s) && scalar_text(s$uri) && scalar_text(s$path) && scalar_text(s$content_hash) &&
            scalar_number(s$mtime) && scalar_number(s$size) && s$size >= 0 &&
            (is.null(s$ctime) || scalar_number(s$ctime) || identical(s$ctime, NA_real_)) &&
            identical(path_to_uri(s$path), s$uri) &&
            is.list(s$definitions) && is.list(s$functions) && !isFALSE(s$cacheable) &&
            !isTRUE(attr(s$class_declarations, "attachment_rules", exact = TRUE))
    }, logical(1L))
    entries <- saved$summaries[keep]
    if (!identical(saved$version, index_cache_version)) {
        # Older snapshots may carry a creation time, a stat taken after a
        # delayed parse, or a same-tick status-change time. Verify the source
        # before adopting today's stamp.
        entries <- lapply(entries, function(s) {
            s$ctime <- NULL
            s
        })
    }
    list2env(stats::setNames(entries, vapply(entries, `[[`, "", "uri")), hash = TRUE, parent = emptyenv())
}

index_summary_current <- function(summary, size, mtime, ctime) {
    if (is.na(size) || !identical(as.numeric(size), summary$size)) return(FALSE)
    if (!is.null(summary$ctime)) {
        if (!identical(as.numeric(mtime), summary$mtime)) return(FALSE)
        if (is.finite(summary$ctime) && is.finite(ctime)) return(identical(as.numeric(ctime), summary$ctime))
    }
    content <- tryCatch(read_text_lines(summary$path), error = function(e) NULL)
    !is.null(content) && identical(get_content_hash(content), summary$content_hash)
}

index_cache_match <- function(summary, file) {
    if (is.null(summary) || !identical(file$path, summary$path) ||
            !index_summary_current(summary, file$size, file$mtime, file$ctime)) return(NULL)
    if (!identical(summary$ctime, file$ctime)) {
        summary$mtime <- file$mtime
        summary$ctime <- file$ctime
        summary$cache_upgrade <- TRUE
    }
    summary
}

# Both files are in the same directory. fs uses libuv's atomic replacement
# on Windows as well. A locked destination remains the last complete cache.
index_publish_cache <- function(temp_file, path) {
    tryCatch({
        fs::file_move(temp_file, path)
        TRUE
    }, error = function(e) FALSE)
}

#' Recognize a package without recursively searching a workspace
#' @noRd
index_is_package <- local({
    cached <- new.env(hash = TRUE, parent = emptyenv())
    function(root) {
        if (!length(root) || !nzchar(root) || !dir.exists(file.path(root, "R"))) return(FALSE)
        path <- file.path(root, "DESCRIPTION")
        info <- index_file_info(path)
        if (is.na(info$size) || isTRUE(info$isdir) || info$size > 65536L) return(FALSE)
        identity <- info[c("size", "mtime", "ctime")]
        previous <- get0(root, cached, inherits = FALSE)
        if (is.finite(info$ctime[[1L]]) && identical(previous$identity, identity)) return(previous$package)
        value <- tryCatch(read.dcf(path, fields = "Package"), error = function(e) NULL)
        package <- !is.null(value) && nrow(value) == 1L && !is.na(value[[1L]]) && nzchar(value[[1L]])
        if (length(cached) >= 64L) rm(list = ls(cached, all.names = TRUE), envir = cached)
        assign(root, list(identity = identity, package = package), envir = cached)
        package
    }
})

#' Resolve the automatic indexing policy for one workspace root
#' @noRd
index_mode <- function(root) {
    mode <- lsp_settings$get("index_mode")
    if (!is.character(mode) || length(mode) != 1L || is.na(mode) ||
            !tolower(mode) %in% c("auto", "full", "lazy", "off")) mode <- "auto"
    mode <- tolower(mode)
    if (mode == "auto") {
        if (index_is_package(root)) "full" else "lazy"
    } else {
        mode
    }
}

#' Convert a workspace-index glob to a regular expression
#' @noRd
index_glob_regex <- function(pattern) {
    pattern <- gsub("\\", "/", pattern, fixed = TRUE)
    output <- character()
    i <- 1L
    n <- nchar(pattern)
    while (i <= n) {
        remaining <- substr(pattern, i, n)
        if (startsWith(remaining, "**/")) {
            output <- c(output, "(?:.*/)?")
            i <- i + 3L
        } else if (startsWith(remaining, "**")) {
            output <- c(output, ".*")
            i <- i + 2L
        } else {
            char <- substr(pattern, i, i)
            if (identical(char, "*")) {
                output <- c(output, "[^/]*")
            } else if (identical(char, "?")) {
                output <- c(output, "[^/]")
            } else if (char %in% strsplit(".\\+()[]{}^$|", "", fixed = TRUE)[[1L]]) {
                output <- c(output, paste0("\\", char))
            } else {
                output <- c(output, char)
            }
            i <- i + 1L
        }
    }
    paste0("^", paste0(output, collapse = ""), "$")
}

#' Match a workspace-relative path against index globs
#' @noRd
index_glob_match <- function(path, patterns, directory = FALSE, regex = NULL) {
    if (is.null(regex)) {
        patterns <- patterns[!is.na(patterns) & nzchar(patterns)]
        regex <- vapply(patterns, index_glob_regex, character(1L))
    }
    if (!length(regex)) return(FALSE)
    path <- gsub("\\", "/", path, fixed = TRUE)
    if (directory) path <- paste0(sub("/+$", "", path), "/")
    any(vapply(regex, function(pattern) {
        grepl(pattern, path, ignore.case = TRUE, perl = TRUE)
    }, logical(1L)))
}

#' Match a directory's entries against compiled index globs in one pass
#' @noRd
index_glob_matches <- function(paths, regex) {
    matched <- rep(FALSE, length(paths))
    for (pattern in regex) {
        matched <- matched | grepl(pattern, paths, ignore.case = TRUE, perl = TRUE)
    }
    matched
}

#' Normalize a path without requiring it to exist
#' @noRd
index_normalize_path <- function(path) {
    path <- path.expand(path)
    absolute <- grepl(r"(^(?:/|[[:alpha:]]:[/\\]))", path)
    if (!absolute) path <- file.path(getwd(), path)
    if (.Platform$OS.type == "windows") {
        path <- gsub("\\", "/", path, fixed = TRUE)
    }
    path
}

#' Canonical file URI used internally by the workspace index
#' @noRd
index_canonical_uri <- function(uri) {
    path <- path_from_uri(uri)
    if (!length(path) || !nzchar(path)) return(uri)
    path_to_uri(index_normalize_path(path))
}

#' Return the nearest package root containing an R source file
#' @noRd
index_package_root <- function(path, workspace_root = NULL) {
    if (!length(path) || !nzchar(path)) return(NULL)
    path <- index_normalize_path(path)
    workspace_root <- if (length(workspace_root) && nzchar(workspace_root)) {
        index_normalize_path(workspace_root)
    } else {
        NULL
    }
    current <- dirname(path)
    repeat {
        source_dir <- file.path(current, "R")
        if (path_has_parent(path, source_dir) && index_is_package(current)) {
            return(current)
        }
        if (!is.null(workspace_root) && identical(current, workspace_root)) break
        parent <- dirname(current)
        if (identical(parent, current)) break
        if (!is.null(workspace_root) && !path_has_parent(parent, workspace_root) &&
                !identical(parent, workspace_root)) break
        current <- parent
    }
    NULL
}

#' Evaluate the small, static path language supported by source indexing
#' @noRd
index_static_path <- function(expr) {
    if (is.character(expr) && length(expr) == 1L && !is.na(expr)) {
        return(list(path = expr, project_relative = FALSE))
    }
    if (!is.call(expr)) return(NULL)

    fun <- deparse(expr[[1L]], nlines = 1L)
    if (fun %in% c("file.path", "base::file.path")) {
        parts <- as.list(expr)[-1L]
        if (!length(parts) || !all(vapply(parts, function(part) {
            is.character(part) && length(part) == 1L && !is.na(part)
        }, logical(1L)))) return(NULL)
        path <- tryCatch(do.call(base::file.path, parts), error = function(e) NULL)
        if (length(path) != 1L) return(NULL)
        return(list(path = path, project_relative = FALSE))
    }
    if (fun %in% c("here::here", "here:::here")) {
        parts <- as.list(expr)[-1L]
        if (!all(vapply(parts, function(part) {
            is.character(part) && length(part) == 1L && !is.na(part)
        }, logical(1L)))) return(NULL)
        return(list(
            path = if (length(parts)) do.call(file.path, unname(parts)) else "",
            project_relative = TRUE
        ))
    }
    NULL
}

#' Find statically resolvable source calls in an expression
#' @noRd
index_source_specs <- function(expr) {
    result <- list()
    calls <- index_source_calls(expr)
    for (node in calls) {
        head <- node[[1L]]
        name <- member_name(if (is.call(head)) head[[3L]] else head)
        fn <- if (identical(name, "sys.source")) base::sys.source else base::source
        args <- tryCatch(match.call(fn, node), error = function(e) NULL)
        file_arg <- args$file
        if (identical(file_arg, quote(expr = ))) next
        spec <- index_static_path(file_arg)
        if (!is.null(spec)) result[[length(result) + 1L]] <- spec
    }
    result
}

# Tags on indirect calls may need other source files to resolve the callee.
# An empty vector certifies no indirect tags. FALSE leaves glue, partial
# parses and other unavailable syntax on the full reference lookup path.
# Older shallow summaries may have no reference_tags field at all.
index_reference_tags <- function(expressions) {
    if (!is.expression(expressions) && !is.call(expressions)) return(FALSE)
    templates <- syntax_language_select(expressions, "
        select(r_node(c('call','qualified_call','indirect_call'),
            .text=c('glue','glue_data','str_glue','str_glue_data'))@site, site=row(site))")
    if (length(templates)) return(FALSE)
    index_indirect_tags(expressions)
}

# The lexical posting filter always loads a template host, so it can still
# use the ordinary calls outside the strings to check indirect argument tags.
index_indirect_tags <- function(expressions) {
    calls <- syntax_language_select(expressions, "
        select(r_node(c('qualified_call','indirect_call'))@site, site=row(site))")
    tags <- unlist(lapply(calls, names), use.names = FALSE)
    unique(c(character(), tags[nzchar(tags)]))
}

# A package formal can be referenced outside its own file only by a named
# call. Keep a bounded set of argument tags for sources that the lexical
# filter cannot rule out, including templates with no embedded arguments.
index_formal_tags <- function(syntax, fragments, unmapped) {
    if (is.null(syntax$token) || length(unmapped)) return(NULL)
    if (length(fragments) && any(vapply(fragments, function(f) {
        !isTRUE(f$complete) || any(grepl("=", f$content, fixed = TRUE))
    }, logical(1L)))) return(NULL)
    # Match the provider's physical syntax, including quoted or escaped
    # names, argument tags in native pipes and comments before the equals.
    tok <- syntax$token
    equals <- which(tok == "EQ_SUB")
    if (!length(equals)) return(character())
    if (length(equals) > 2048L) return(NULL)
    siblings <- syntax$children[tok[syntax$children] != "COMMENT"]
    before <- match(equals, siblings) - 1L
    if (anyNA(before) || any(before < 1L)) return(NULL)
    keys <- siblings[before]
    if (any(!tok[keys] %in% c("SYMBOL_SUB", "STR_CONST"))) return(NULL)
    tags <- unique(class_token_text(syntax$text[keys]))
    if (!anyNA(tags) && all(nzchar(tags)) && sum(nchar(tags, "bytes")) <= 32768L) tags
}

#' Open unconditional brace statements while preserving individual source ranges
#' @noRd
top_level_statements <- function(expressions, incomplete_lines = NULL) {
    .Call("top_level_statements_c", expressions, incomplete_lines, PACKAGE = "languageserver")
}

#' Resolve a static source path without evaluating project code
#' @noRd
index_source_candidates <- function(spec, from_path, workspace_root) {
    if (is.null(spec) || !length(spec$path) || !nzchar(spec$path)) return(NULL)
    raw_path <- path.expand(spec$path)
    absolute <- grepl(r"(^(?:/|[[:alpha:]]:[/\\]))", raw_path)
    join_path <- function(base, relative) {
        normalized_base <- fs::path_norm(base)
        normalized <- fs::path_norm(file.path(base, relative))
        rel <- fs::path_rel(normalized, start = normalized_base)
        file.path(base, rel)
    }
    candidates <- if (absolute) {
        raw_path
    } else if (isTRUE(spec$project_relative)) {
        join_path(workspace_root, raw_path)
    } else {
        c(
            join_path(workspace_root, raw_path),
            join_path(dirname(from_path), raw_path)
        )
    }
    candidates <- unique(vapply(candidates, index_normalize_path, character(1L)))
    candidates[vapply(candidates, function(candidate) {
        (identical(candidate, workspace_root) ||
                path_has_parent(candidate, workspace_root))
    }, logical(1L))]
}

#' Resolve a static source path without evaluating project code
#' @noRd
index_resolve_source <- function(spec, from_path, workspace_root) {
    candidates <- index_source_candidates(spec, from_path, workspace_root)
    if (is.null(candidates)) return(NULL)
    candidates <- candidates[vapply(candidates, function(candidate) {
        file.exists(candidate) && !dir.exists(candidate)
    }, logical(1L))]
    if (length(candidates)) candidates[[1L]] else NULL
}

# R source references include physical lines but expand tabs to stops eight
# columns apart. Convert boundary positions in batches without reparsing
# source whose literal tabs must survive in paths and function defaults.
index_physical_srcrefs <- function(expr, srcfile, text, tabbed) {
    refs <- attr(expr, "srcref")
    if (!length(refs)) return(expr)
    positions <- vapply(refs, as.integer, integer(8L))
    positions[c(1L, 3L), ] <- positions[c(7L, 8L), ]
    lines <- c(positions[1L, ], positions[3L, ])
    columns <- c(positions[5L, ] - 1L, positions[6L, ])
    columns <- index_physical_columns(columns, lines, text, tabbed)
    first <- seq_along(refs)
    positions[5L, ] <- columns[first] + 1L
    positions[6L, ] <- columns[first + length(refs)]
    attr(expr, "srcref") <- lapply(first, function(i) {
        ref <- refs[[i]]
        ref[] <- positions[, i]
        attr(ref, "srcfile") <- srcfile
        ref
    })
    # Braces carry a separate set of references for their top-level statements.
    for (i in seq_along(expr)) {
        if (member_head(expr[[i]], "{")) {
            expr[[i]] <- index_physical_srcrefs(expr[[i]], srcfile, text, tabbed)
        }
    }
    expr
}

index_physical_columns <- function(columns, lines, text, tabbed) {
    affected <- which(tabbed[lines])
    for (indices in split(affected, lines[affected])) {
        line <- lines[[indices[[1L]]]]
        tabs <- as.integer(gregexpr("\t", text[[line]], fixed = TRUE)[[1L]])
        between <- diff(c(0L, tabs)) - 1L
        stops <- cumsum((between %/% 8L + 1L) * 8L)
        extra <- c(0L, stops - tabs)
        columns[indices] <- columns[indices] - extra[findInterval(columns[indices], stops) + 1L]
    }
    columns
}

# A simple function declaration has the same name, kind and range in the
# shallow and full indexes. Other top-level expressions can introduce bindings
# through parser hooks (for example if, assign or makeActiveBinding).
catalog_declaration_file <- function(exprs, classes = list()) {
    plain <- vapply(exprs, function(expr) {
        if (member_head(expr, "library") || member_head(expr, "require")) return(TRUE)
        (member_head(expr, "<-") || member_head(expr, "=")) && length(expr) == 3L &&
            is.symbol(expr[[2L]]) && (is.atomic(expr[[3L]]) || member_head(expr[[3L]], "function"))
    }, logical(1L))
    if (!length(classes)) return(all(plain))
    if (any(vapply(classes, function(cls) !identical(cls$type, "R6") || !isTRUE(cls$binding), logical(1L)))) {
        return(FALSE)
    }
    bindings <- vapply(classes, `[[`, "", "name")
    other <- exprs[!plain]
    if (anyDuplicated(bindings) || length(other) != length(bindings)) return(FALSE)
    all(vapply(seq_along(other), function(i) catalog_r6_declaration(other[[i]], classes[[i]]), logical(1L)))
}

# Qualify a small part of R6's source syntax using the class record already
# built for workspace symbols. Member typing, documentation and origins still
# come from the ordinary R6 resolver after its owner is loaded.
catalog_r6_declaration <- function(expr, cls) {
    if (!(member_head(expr, "<-") || member_head(expr, "=")) || length(expr) != 3L ||
            !is.symbol(expr[[2L]]) || !identical(as.character(expr[[2L]]), cls$name)) return(FALSE)
    value <- expr[[3L]]
    if (!is.call(value) || !identical(value[[1L]], quote(R6::R6Class))) return(FALSE)
    args <- as.list(value)[-1L]
    if (!length(args) || !is.character(args[[1L]]) || length(args[[1L]]) != 1L ||
            !identical(args[[1L]], cls$class_name)) return(FALSE)
    tags <- names(args)
    if (is.null(tags)) tags <- rep("", length(args))
    sections <- tags[-1L]
    if (!tags[[1L]] %in% c("", "classname") || anyDuplicated(sections) ||
            !all(sections %in% c("public", "private", "active"))) return(FALSE)
    expected <- character()
    for (section in sections) {
        group <- args[[section]]
        if (!member_head(group, "list")) return(FALSE)
        fields <- as.list(group)[-1L]
        keys <- names(fields)
        if (length(fields) && (is.null(keys) || any(!nzchar(keys)) || anyDuplicated(keys))) return(FALSE)
        literal <- vapply(fields, function(field) {
            !missing(field) && (member_head(field, "function") || (section != "active" && is.atomic(field)))
        }, logical(1L))
        if (!all(literal)) return(FALSE)
        expected <- c(expected, keys)
    }
    recorded <- vapply(cls$children, `[[`, "", "name")
    !anyDuplicated(expected) && length(recorded) == length(expected) && setequal(recorded, expected)
}

#' Extract top-level definitions and source edges without building semantic XML
#' @noRd
index_shallow_summary <- function(path, content, workspace_root, metadata = NULL,
    parse_data = NULL) {
    path <- index_normalize_path(path)
    workspace_root <- index_normalize_path(workspace_root)
    if (is.null(metadata)) metadata <- index_file_info(path)
    expressions <- statements <- NULL
    incomplete_lines <- NULL
    parse_error <- isTRUE(parse_data$parse_error)
    if (is.null(parse_data)) {
        if (!isTRUE(getOption("keep.parse.data"))) {
            saved <- options(keep.parse.data = TRUE)
            on.exit(options(saved), add = TRUE)
        }
        # Keep tabs inside literals on the normal shallow-index path.
        text <- enc2utf8(content)
        srcfile <- srcfilecopy("<text>", text)
        expressions <- tryCatch(parse(text = text, srcfile = srcfile, keep.source = TRUE), error = identity)
        parse_error <- inherits(expressions, "error")
        tabbed <- grepl("\t", text, fixed = TRUE)
        if (parse_error) {
            # Recovery indexes physical columns, whereas R expands raw tabs.
            tab_lines <- which(tabbed)
            if (length(tab_lines)) {
                text <- normalize_parse_content(text)
                srcfile <- srcfilecopy("<text>", text)
                expressions <- tryCatch(parse(text = text, srcfile = srcfile, keep.source = TRUE), error = identity)
                if (inherits(expressions, "repeatedFormal")) {
                    template <- parse_tab_template(text, content, srcfile, expressions)
                    text <- template$content
                    srcfile <- template$srcfile
                    expressions <- template$expr
                } else if (!inherits(expressions, "error") && any(startsWith(text, "#line"))) {
                    expressions <- parse_provider_projection(text, expressions)
                }
            }
            if (inherits(expressions, "error")) {
                recovered <- recover_partial_content(text, srcfile, expressions, include_tokens = FALSE)
                expressions <- recovered$expr
                text <- recovered$content
                incomplete_lines <- recovered$incomplete_lines
            }
            if (length(expressions) && length(tab_lines)) {
                restored <- restore_tabbed_parse(expressions, utils::getParseData(expressions), text, content)
                expressions <- restored$expr
                incomplete_lines <- sort(unique(c(incomplete_lines, restored$incomplete_lines)))
            }
        } else if (any(tabbed) || any(startsWith(text, "#line"))) {
            expressions <- index_physical_srcrefs(expressions, srcfile, text, tabbed)
        }
        hints <- member_roxygen_type_index(text, utils::getParseData(expressions), uri = path_to_uri(path),
            parsed = if (!parse_error) expressions)
        expressions <- member_attach_type_hints(expressions, hints)
    }
    definitions <- list()
    functions <- list()
    source_specs <- list()
    named_bind <- FALSE
    if (!is.null(parse_data)) {
        definitions <- as.list(parse_data$definitions)
        functions <- as.list(parse_data$functions)
        source_specs <- parse_data$source_specs
    } else if (!is.null(expressions)) {
        statements <- top_level_statements(expressions)
        srcrefs <- attr(statements, "srcref")
        source_specs <- index_source_specs(expressions)
        bindings <- syntax_language_roots(statements, "
            select(r_node('expression', .child=r_node('call', .text=c('<-','=',':='))@binding),
                position=ordinal(binding), operator=text(binding))")
        named_bind <- any(bindings$operator == ":=")
        # Record replacement values in hash tables and append each name once.
        # Growing named lists both copies the list and scans its names.
        definitions_store <- new.env(hash = TRUE, parent = emptyenv())
        functions_store <- new.env(hash = TRUE, parent = emptyenv())
        definition_names <- collections::queue()
        function_names <- collections::queue()
        for (i in bindings$position[bindings$operator != ":="]) {
            expr <- statements[[i]]
            chain <- assignment_chain(expr)
            if (is.null(chain)) next
            value <- chain$value
            srcref <- if (length(srcrefs) >= i) srcrefs[[i]] else NULL
            if (is.null(srcref)) next
            def_type <- get_expr_type(value)
            if (def_type == "function") {
                fun <- null_function
                tryCatch(formals(fun) <- value[[2L]], error = function(e) NULL)
                fun <- utils::removeSource(fun)
                for (symbol in chain$targets) {
                    if (!exists(symbol, envir = functions_store, inherits = FALSE)) {
                        function_names$push(symbol)
                    }
                    assign(symbol, fun, envir = functions_store)
                }
            }
            range <- expr_range(srcref)
            for (symbol in chain$targets) {
                if (!exists(symbol, envir = definitions_store, inherits = FALSE)) {
                    definition_names$push(symbol)
                }
                assign(symbol, list(name = symbol, type = def_type, range = range),
                    envir = definitions_store)
            }
        }
        materialize <- function(store, names) {
            if (!names$size()) return(list())
            mget(unlist(names$as_list(), use.names = FALSE),
                envir = store, inherits = FALSE)
        }
        definitions <- materialize(definitions_store, definition_names)
        functions <- materialize(functions_store, function_names)
        functions[noncallable_definitions(definitions, names(functions))] <- NULL
    }

    # Resolve each spelling once. Derive both the selected edges and their
    # invalidation certificates from the same filesystem observation.
    candidates <- lapply(source_specs, index_source_candidates, from_path = path, workspace_root = workspace_root)
    paths <- unique(unlist(candidates, use.names = FALSE))
    sources <- list()
    source_candidates <- if (length(source_specs)) character()
    source_candidate_exists <- if (length(source_specs)) stats::setNames(logical(), character()) else logical()
    if (length(paths)) {
        directories <- file.info(paths, extra_cols = FALSE)$isdir
        present <- !is.na(directories) & !directories
        source_candidates <- vapply(paths, path_to_uri, character(1L), USE.NAMES = FALSE)
        source_candidate_exists <- stats::setNames(present, source_candidates)
        chosen <- vapply(candidates, function(group) {
            positions <- match(group, paths)
            positions[present[positions]][1L]
        }, integer(1L))
        sources <- as.list(source_candidates[unique(chosen[!is.na(chosen)])])
    }
    size <- if (is.data.frame(metadata) && nrow(metadata)) metadata$size[[1L]] else NA_real_
    mtime <- if (is.data.frame(metadata) && nrow(metadata)) metadata$mtime[[1L]] else as.POSIXct(NA)
    classes <- if (!is.null(parse_data)) parse_data$class_data$declarations else if (
        length(expressions) && (named_bind || any(grepl("R6Class|setClass|setRefClass|(new|deprecated)_(class|generic)|\\bmethod[[:space:]]*[(`]|set(Generic|GroupGeneric|Method|ReplaceMethod)|\\\\", content)))) {
        data <- utils::getParseData(expressions)
        if (any(tabbed) && identical(text, enc2utf8(content))) {
            # R expands tabs in parser columns. Full provider parses use physical character offsets.
            data$col1 <- index_physical_columns(data$col1 - 1L, data$line1, text, tabbed) + 1L
            data$col2 <- index_physical_columns(data$col2, data$line2, text, tabbed)
        }
        class_source_declarations(syntax_parse_data(data), content, path_to_uri(path), incomplete_lines)
    }
    if (is.null(parse_data)) definitions <- class_binding_definitions(definitions, classes)
    if (!is.null(parse_data)) hints <- parse_data$member_data$type_hints
    hint_names <- unique(attr(hints, "occurrences", exact = TRUE)$type)
    hint_uri <- attr(hints, "uri", exact = TRUE)
    uri <- path_to_uri(path)
    catalog <- if (is.null(parse_data)) !parse_error && catalog_declaration_file(expressions, classes) else parse_data$catalog_declarations
    summary <- list(
        uri = uri,
        path = path,
        catalog_declarations = catalog,
        # Optional negative filters. Older summaries simply require checking
        # their source when a request actually needs one of these facts.
        possible_refactor_name = if (!is.null(parse_data$reference_index) && !parse_error) {
            any(startsWith(c(as.character(names(definitions)), parse_data$reference_index$name), "extracted_"))
        } else {
            parse_error || any(grepl("extracted_|\\\\[0-7uxU]", content))
        },
        global_calls = if (!is.null(parse_data$reference_index) && !parse_error) {
            refs <- parse_data$reference_index
            call_names <- unique(refs$name[refs$token == "SYMBOL_FUNCTION_CALL" & !refs$qualified_call])
            if (length(call_names) <= 2048L && sum(nchar(call_names, "bytes")) <= 32768L) call_names
        },
        reference_names = if (is.null(parse_data)) {
            if (isTRUE(catalog)) index_reference_names(expressions, content)
        } else {
            parse_data$reference_names
        },
        size = as.numeric(size),
        mtime = as.numeric(mtime),
        ctime = if (is.data.frame(metadata) && nrow(metadata)) as.numeric(metadata$ctime[[1L]]) else NA_real_,
        content_hash = get_content_hash(content),
        has_type_hints = length(hint_names) > 0L,
        roxygen_uri = if (!identical(hint_uri, uri)) hint_uri,
        roxygen_topics = roxygen_topic_map(hints),
        inherits_params = isTRUE(attr(hints, "has_inheritance", exact = TRUE)),
        inherit_uses = roxygen_topic_uses(hints, content, parse_error || length(incomplete_lines) > 0L,
            if (!is.null(parse_data)) as.integer(parse_data$member_data$hint_comments)),
        hint_names = hint_names[!grepl("::", hint_names, fixed = TRUE)],
        reference_tags = if (parse_error) FALSE else if (!is.null(parse_data)) {
            parse_data$reference_tags
        } else {
            index_reference_tags(expressions)
        },
        definitions = definitions,
        class_declarations = classes,
        functions = functions,
        s4_declarations = if (is.null(parse_data)) s4_declarations(expressions, content, incomplete_lines) else
            parse_data$s4_declarations,
        s3 = s3_index_summary(content, uri, if (length(incomplete_lines)) expressions else statements,
            parse_data, incomplete_lines = incomplete_lines, hints = hints, classes = classes),
        sources = sources,
        source_candidates = source_candidates,
        source_candidate_exists = source_candidate_exists,
        parse_error = parse_error,
        package_root = index_package_root(path, workspace_root)
    )
    if (!parse_error && isFALSE(summary$reference_tags)) {
        summary$indirect_tags <- if (is.null(parse_data)) index_indirect_tags(expressions) else parse_data$indirect_tags
    }
    if (!parse_error && !length(incomplete_lines) && !length(parse_data$partial_incomplete_lines) &&
            !isTRUE(parse_data$has_line_directive) && !identical(summary$reference_names$lexical_only, FALSE) &&
            length(content) <= 65536L && sum(nchar(content, "bytes")) <= 1024^2) {
        if (!is.null(parse_data)) {
            fragments <- parse_data$glue_templates
            summary$formal_tags <- index_formal_tags(parse_data$syntax_data, fragments, attr(fragments, "unmapped"))
        } else if (!any(tabbed) && !any(startsWith(text, "#line"))) {
            data <- utils::getParseData(expressions)
            if (!is.null(data)) {
                syntax <- syntax_parse_data(data)
                glue <- if (isFALSE(summary$reference_tags)) glue_template_index(syntax, content)
                summary$formal_tags <- index_formal_tags(syntax, glue$fragments, glue$unmapped)
            }
        }
    }
    # Functions and nested expressions keep srcrefs to this shallow parse.
    # Their physical source is used by S3, but the full token table is only
    # needed while constructing the summary. Never mutate a caller's parse.
    if (is.null(parse_data)) {
        source <- attr(expressions, "srcfile", exact = TRUE)
        if (inherits(source, "srcfilecopy") && exists("parseData", source, inherits = FALSE)) {
            rm("parseData", envir = source)
        }
    }
    summary
}

#' Check that cached source calls still resolve to the same files
#' @noRd
index_source_candidates_current <- function(summary) {
    imports <- attr(summary$class_declarations, "namespace_imports", exact = TRUE)
    if (!is.null(imports) && !identical(imports, as.list(member_namespace_imports(summary$uri)))) return(FALSE)
    if (!class_s7_exports_current(summary$class_declarations)) return(FALSE)
    candidates <- summary$source_candidates
    if (!length(candidates)) return(TRUE)
    current_exists <- vapply(candidates, function(uri) {
        path <- path_from_uri(uri)
        file.exists(path) && !dir.exists(path)
    }, logical(1L))
    !is.null(summary$source_candidate_exists) && identical(
        unname(current_exists), unname(summary$source_candidate_exists))
}

catalog_completion_names <- function(summary, root) {
    if (!identical(summary$package_root, root) || isFALSE(summary$cacheable) || isTRUE(summary$parse_error)) return(NULL)
    if (isTRUE(summary$closed_catalog_admitted)) {
        return(summary$closed_catalog[c("functions", "fields")])
    }
    if (!isTRUE(summary$catalog_declarations)) return(NULL)
    fun <- names(summary$functions)
    list(functions = fun, fields = setdiff(names(summary$definitions), fun))
}

catalog_completion_labels <- function(entry) {
    if (is.null(entry)) return(NULL)
    if (is.null(entry$labels)) {
        labels <- function(counts) as.character(unlist(counts$keys(), use.names = FALSE))
        entry$labels <- list(functions = labels(entry$functions), fields = labels(entry$fields))
    }
    entry$labels
}

#' A bounded, project-wide index of R source metadata
#' @noRd
WorkspaceIndex <- R6::R6Class("WorkspaceIndex",
    private = list(
        glob_patterns = list(),
        glob_regex = list(),
        catalog = NULL,
        exact_postings = NULL,
        reference_blocks = NULL,
        context_generations = NULL,
        reference_generations = NULL,
        generations = NULL,
        awaiting_parses = NULL,
        failed_parses = NULL,
        pending_documents = NULL,
        diagnostics_generations = NULL,
        package_diagnostics_generations = NULL,
        diagnostics_discovery = 0L,
        dirty_updates = NULL,
        dirty_since = NULL,
        cache_path = NULL,
        worker_bootstrap = TRUE,
        worker_seed = NULL,
        worker_sync_uris = character(),
        worker_requests = list(),
        worker_key = NULL,
        worker_lifecycle = 0L,
        discovery_start = FALSE,
        discovery_generations = NULL,
        discovery_stale = NULL,
        discovery_result = NULL,
        discovery_position = 1L,
        discovery_roots = character(),
        discovery_incremental = FALSE,
        discovery_seen = NULL,
        discovery_known = character(),
        discovery_known_set = NULL,
        discovery_limit = 0L,
        discovered_files = NULL,
        pending_package_roots = character(),
        activated_packages = NULL,
        source_closures = NULL,
        dependent_closures = NULL,
        package_memberships = NULL,
        definition_counts = NULL,
        package_definition_counts = NULL,
        package_completion_counts = NULL,
        r6_packages = NULL,
        hinted_packages = NULL,
        inheriting_packages = NULL,
        topic_sources = NULL,
        inherit_consumers = NULL,
        hint_sources = NULL,
        s4_sources = NULL,
        helper_readers = list(),
        helper_attempts = list(),
        helper_reads_started = FALSE,
        update_definition_names = function(previous, current, counts = private$definition_counts) {
            for (name in setdiff(previous, current)) {
                count <- counts$get(name, 0L) - 1L
                if (count > 0L) counts$set(name, count)
                else counts$pop(name, NULL)
            }
            for (name in setdiff(current, previous)) {
                counts$set(name, counts$get(name, 0L) + 1L)
            }
        },
        update_package_definitions = function(previous, current) {
            if (length(previous$class_declarations) || length(current$class_declarations)) {
                r6_root <- function(summary) {
                    if (any(vapply(summary$class_declarations, function(cls) identical(cls$type, "R6"), logical(1L)))) {
                        summary$package_root
                    }
                }
                private$update_definition_names(r6_root(previous), r6_root(current), private$r6_packages)
            }
            if (isTRUE(previous$inherits_params) || isTRUE(current$inherits_params)) {
                private$update_definition_names(if (isTRUE(previous$inherits_params)) previous$package_root,
                    if (isTRUE(current$inherits_params)) current$package_root, private$inheriting_packages)
            }
            if (isTRUE(previous$has_type_hints) || isTRUE(current$has_type_hints)) {
                private$update_definition_names(if (isTRUE(previous$has_type_hints)) previous$package_root,
                    if (isTRUE(current$has_type_hints)) current$package_root, private$hinted_packages)
            }
            for (root in unique(Filter(Negate(is.null), list(previous$package_root, current$package_root)))) {
                if (!private$package_definition_counts$has(root)) {
                    private$package_definition_counts$set(root, collections::dict())
                }
                before <- if (identical(previous$package_root, root)) names(previous$definitions) else character()
                after <- if (identical(current$package_root, root)) names(current$definitions) else character()
                private$update_definition_names(before, after, private$package_definition_counts$get(root))
                # The full workspace namespace already owns editor buffers.
                # Supplement it with top-level labels from certified disk summaries.
                old <- catalog_completion_names(previous, root)
                new <- catalog_completion_names(current, root)
                if (!identical(old, new)) {
                    entry <- private$package_completion_counts$get(root, NULL)
                    if (is.null(entry)) {
                        entry <- new.env(parent = emptyenv())
                        entry$functions <- collections::dict()
                        entry$fields <- collections::dict()
                        entry$definition_counts <- private$package_definition_counts$get(root)
                        entry$summaries <- self$summaries
                        private$package_completion_counts$set(root, entry)
                    }
                    roxygen_update_uri_membership(entry$functions, current$uri, old$functions, new$functions)
                    private$update_definition_names(old$fields, new$fields, entry$fields)
                    entry$labels <- NULL
                    if (!entry$functions$size() && !entry$fields$size()) private$package_completion_counts$remove(root)
                }
            }
        },
        invalidate_package_files = function() {
            self$package_revision <- self$package_revision + 1L
            private$package_memberships$clear()
            private$reference_blocks <- NULL
        },
        invalidate_scopes = function(contexts, references) {
            for (uri in contexts) {
                private$context_generations$set(uri,
                    private$context_generations$get(uri, 0L) + 1L)
                if (private$source_closures$has(uri)) private$source_closures$remove(uri)
            }
            for (uri in references) {
                private$reference_generations$set(uri,
                    private$reference_generations$get(uri, 0L) + 1L)
                if (private$dependent_closures$has(uri)) private$dependent_closures$remove(uri)
            }
        },
        invalidate_diagnostics = function(uri, roots) {
            dependents <- if (self$reverse_edges$has(uri)) self$dependent_closure(uri) else uri
            for (dependent in dependents) {
                private$diagnostics_generations$set(dependent,
                    private$diagnostics_generations$get(dependent, 0L) + 1L)
            }
            for (root in unique(Filter(Negate(is.null), roots))) {
                private$package_diagnostics_generations$set(root,
                    private$package_diagnostics_generations$get(root, 0L) + 1L)
            }
            invisible(NULL)
        },
        mark_dirty = function(uri) {
            if (!is.null(self$cache_file())) private$dirty_updates$set(uri, TRUE)
            if (is.null(private$dirty_since)) private$dirty_since <- proc.time()[[3L]]
            self$cache_dirty <- TRUE
        },
        parse_blocked = function(uri) {
            private$awaiting_parses$has(uri) || private$failed_parses$has(uri)
        },
        request_is_current = function(request) {
            identical(private$generations$get(request$uri, 0L), request$generation) &&
                !private$parse_blocked(request$uri)
        },
        discovery_is_current = function(uri) {
            generation <- private$discovery_generations[[uri]]
            if (is.null(generation)) generation <- 0L
            identical(private$generations$get(uri, 0L), generation)
        },
        discovery_directory_allowed = function(directory) {
            if (!self$contains_path(directory)) return(FALSE)
            root <- fs::path_norm(self$root)
            directory <- fs::path_norm(directory)
            while (!identical(as.character(directory), as.character(root))) {
                if (!self$should_index(directory, directory = TRUE)) return(FALSE)
                directory <- dirname(directory)
            }
            TRUE
        },
        required_file = function(uri) {
            isFALSE(self$summaries$get(uri, NULL)$cacheable) ||
                (private$awaiting_parses$has(uri) && !private$awaiting_parses$get(uri)) ||
                self$reverse_edges$has(uri)
        },
        automatic_file_count = function() {
            # Discovery origin remains stable when a peer is opened and closed.
            private$discovered_files$size()
        },
        discovery_stale_files = function(candidates, truncated) {
            stale <- setdiff(candidates, private$discovery_seen$keys())
            if (private$discovery_incremental && isTRUE(truncated)) {
                # A quota-limited refresh may stop before an existing entry.
                # Retain it unless it has actually disappeared or been excluded.
                stale <- Filter(function(uri) {
                    path <- path_from_uri(uri)
                    !file.exists(path) || !self$should_index(path)
                }, stale)
            }
            stale
        },
        finish_discovery = function(batch_size, budget) {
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
        },
        finish_batch = function(result, requests) {
            self$worker_running <- FALSE
            private$worker_requests <- list()
            private$worker_bootstrap <- isTRUE(result$sync_needed)
            temp_file <- result$temp_file
            if (!is.null(temp_file)) {
                on.exit(unlink(temp_file), add = TRUE)
                if (identical(result$revision, self$revision) &&
                        private$dirty_updates$size() == 0L && !length(private$worker_sync_uris)) {
                    cache_file <- self$cache_file()
                    saved <- if (is.null(cache_file)) FALSE else tryCatch({
                        index_publish_cache(temp_file, cache_file)
                    }, error = function(e) FALSE)
                    if (isTRUE(saved)) {
                        self$cache_dirty <- FALSE
                        private$dirty_since <- NULL
                    }
                }
            }
            changed <- character()
            for (i in seq_along(requests)) {
                request <- requests[[i]]
                if (!private$request_is_current(request)) next
                if (i > result$processed) {
                    self$pending <- union(self$pending, request$uri)
                    next
                }
                summary <- result$summaries[[i]]
                if (is.null(summary)) {
                    if (isTRUE(result$retry[[i]]) && file.exists(request$path)) {
                        self$pending <- union(self$pending, request$uri)
                    }
                    next
                }
                info <- index_file_info(request$path)
                if (!index_summary_current(summary, info$size[[1L]], info$mtime[[1L]], info$ctime[[1L]]) ||
                        !index_source_candidates_current(summary)) {
                    self$pending <- union(self$pending, request$uri)
                    next
                }
                summary$cacheable <- TRUE
                self$set_summary(summary)
                previous_file <- self$files$get(request$uri, NULL)
                self$files$set(request$uri,
                    summary[c("uri", "path", "size", "mtime", "package_root")])
                if (!identical(previous_file$package_root, summary$package_root)) {
                    private$invalidate_package_files()
                }
                changed <- c(changed, request$uri)
            }
            if (length(changed) && is.function(self$on_update)) self$on_update(changed)
            invisible(changed)
        }
    ),
    public = list(
        root = NULL,
        files = NULL,
        summaries = NULL,
        shared_source_count = 0L,
        source_edges = NULL,
        reverse_edges = NULL,
        pending = NULL,
        truncated = FALSE,
        enabled = TRUE,
        cache_dirty = FALSE,
        restored_count = 0L,
        processing_batch = FALSE,
        revision = 0,
        topology_revision = 0L,
        package_revision = 0L,
        candidate_reverse_edges = NULL,
        task_manager = NULL,
        on_update = NULL,
        worker_running = FALSE,
        discovering = FALSE,
        mode = NULL,
        full_requested = FALSE,
        full_started = FALSE,
        prune_pending = FALSE,
        package_documents = "full",
        package_promotion = NULL,

        initialize = function(root, cache_path = NULL) {
            private$cache_path <- cache_path
            self$root <- if (length(root) && nzchar(root)) {
                index_normalize_path(root)
            } else {
                NULL
            }
            self$files <- collections::dict()
            self$summaries <- collections::dict()
            self$source_edges <- collections::dict()
            self$reverse_edges <- collections::dict()
            self$pending <- character()
            self$candidate_reverse_edges <- collections::dict()
            private$context_generations <- collections::dict()
            private$reference_generations <- collections::dict()
            private$generations <- collections::dict()
            private$awaiting_parses <- collections::dict()
            private$failed_parses <- collections::dict()
            private$pending_documents <- collections::dict()
            private$diagnostics_generations <- collections::dict()
            private$package_diagnostics_generations <- collections::dict()
            private$dirty_updates <- collections::dict()
            private$source_closures <- collections::dict()
            private$dependent_closures <- collections::dict()
            private$package_memberships <- collections::dict()
            private$definition_counts <- collections::dict()
            private$package_definition_counts <- collections::dict()
            private$package_completion_counts <- collections::dict()
            private$r6_packages <- collections::dict()
            private$hinted_packages <- collections::dict()
            private$inheriting_packages <- collections::dict()
            private$topic_sources <- collections::dict()
            private$inherit_consumers <- collections::dict()
            private$hint_sources <- collections::dict()
            private$s4_sources <- collections::dict()
            private$activated_packages <- collections::dict()
            private$discovery_seen <- collections::dict()
            private$discovered_files <- collections::dict()
            private$discovery_known_set <- collections::dict()
            private$worker_key <- tempfile("workspace-index-")
            self$mode <- index_mode(self$root)
            self$full_requested <- self$mode == "full"
            self$enabled <- !is.null(self$root) && self$mode != "off"
            if (self$enabled) self$set_project_helpers(lsp_settings$get("project_helpers"))
        },

        helper_rules = NULL,

        set_project_helpers = function(settings) {
            self$helper_rules <- project_helper_rules(self$root, settings,
                include = self$compiled_globs(), exclude = self$compiled_globs(TRUE))
            if (length(private$helper_readers)) self$prune_pending <- TRUE
            private$helper_readers <- list()
            private$helper_attempts <- list()
        },

        # Retain only shallow summaries for the lifetime of the calling scope.
        helper_summaries = function(caller, helpers, paths, info) {
            private$helper_reads_started <- TRUE
            private$helper_readers[[index_canonical_uri(caller)]] <- helpers
            uris <- names(paths)
            mtimes <- as.numeric(info$mtime)
            result <- lapply(seq_along(paths), function(i) {
                uri <- uris[[i]]
                stamp <- c(info$size[[i]], mtimes[[i]])
                summary <- self$summaries$get(uri, NULL)
                if (!isFALSE(summary$cacheable) && identical(c(summary$size, summary$mtime), stamp)) return(summary)
                # A failed read settles until the file changes. A client without
                # a file watcher can still pick up a newer on-disk definition.
                if (identical(private$helper_attempts[[uri]], stamp) || self$parse_failed(uri)) return(NULL)
                private$helper_attempts[[uri]] <- stamp
                if (is.null(self$task_manager)) return(self$update_path(paths[[i]]))
                self$queue_path(paths[[i]], invalidate = FALSE)
                NULL
            })
            stats::setNames(result, uris)
        },

        helpers_pending = function(uris) {
            if (!length(uris)) return(FALSE)
            any(uris %in% self$pending) ||
                any(vapply(private$worker_requests, function(r) r$uri %in% uris && private$request_is_current(r), logical(1L))) ||
                any(vapply(uris, private$awaiting_parses$has, logical(1L)))
        },

        package_topics_pending = function(root) {
            if (!self$enabled || is.null(root) || self$complete()) return(FALSE)
            directory <- file.path(root, "R")
            if (directory %in% private$pending_package_roots) return(TRUE)
            if (self$discovering && any(vapply(private$discovery_roots, function(path) {
                identical(directory, path) || path_has_parent(directory, path)
            }, logical(1L)))) return(TRUE)
            prefix <- paste0(path_to_uri(directory), "/")
            matches <- function(uris) length(uris) && any(startsWith(as.character(uris), prefix))
            matches(self$pending) || matches(private$awaiting_parses$keys()) ||
                any(vapply(private$worker_requests, function(r) startsWith(r$uri, prefix) && private$request_is_current(r), logical(1L)))
        },

        is_lazy = function() self$enabled && !self$full_requested,

        activate_package = function(uri) {
            if (!self$is_lazy()) return(FALSE)
            root <- self$package_root_for_uri(uri)
            if (is.null(root) || private$activated_packages$has(root) ||
                    !private$discovery_directory_allowed(file.path(root, "R"))) return(FALSE)
            private$activated_packages$set(root, TRUE)
            if (private$helper_reads_started) private$package_memberships$pop("active", NULL)
            private$pending_package_roots <- union(private$pending_package_roots, file.path(root, "R"))
            TRUE
        },

        watches_package = function(root) private$activated_packages$has(root),

        loads_package_sources = function(root) {
            !is.null(root) && (!private$helper_reads_started || !self$is_lazy() || self$watches_package(root))
        },

        # In lazy mode an explicitly named helper can have a package root
        # before any package source has been opened or sourced.
        active_package_source_uris = function() {
            if (!private$helper_reads_started || !self$is_lazy()) return(self$package_source_uris())
            if (!private$activated_packages$size()) return(character())
            if (!private$package_memberships$has("active")) {
                uris <- self$package_source_uris()
                active <- vapply(uris, function(uri) {
                    private$activated_packages$has(self$files$get(uri)$package_root)
                }, logical(1L))
                private$package_memberships$set("active", uris[active])
            }
            private$package_memberships$get("active")
        },

        watches_path = function(path) {
            if (!self$should_index(path)) return(FALSE)
            if (!self$is_lazy()) return(TRUE)
            uri <- index_canonical_uri(path_to_uri(path))
            root <- self$package_root_for_uri(uri)
            self$files$has(uri) || self$summaries$has(uri) ||
                (length(private$helper_readers) && uri %in% unlist(private$helper_readers, use.names = FALSE)) ||
                length(self$dependents(uri, include_candidates = TRUE)) > 0L ||
                (!is.null(root) && private$activated_packages$has(root))
        },

        prune_inactive = function(keep) {
            if (length(private$helper_readers)) {
                previous <- unlist(private$helper_readers, use.names = FALSE)
                private$helper_readers <- private$helper_readers[intersect(names(private$helper_readers), keep)]
                retained <- unlist(private$helper_readers, use.names = FALSE)
                private$helper_attempts <- private$helper_attempts[intersect(names(private$helper_attempts), retained)]
                # Supersede queued reads even if no summary has arrived yet.
                if (self$is_lazy()) {
                    for (uri in setdiff(previous, c(keep, retained))) self$invalidate(uri)
                }
                keep <- union(keep, retained)
            }
            if (!self$is_lazy()) return(invisible(NULL))
            keep <- vapply(keep, index_canonical_uri, "")
            known <- unique(c(self$files$keys(), self$summaries$keys(), private$failed_parses$keys()))
            for (uri in setdiff(known, keep)) self$remove(uri)
            invisible(NULL)
        },

        # Full semantic promotion of an unchanged declaration-only file can
        # proceed independently of Workspace Symbols. Closed reads verify the
        # content hash before marking their existing summary authoritative.
        catalog_complete = function() {
            if (self$complete()) return(TRUE)
            if (!is.null(self$package_promotion) || self$discovering || length(private$pending_package_roots) ||
                    length(self$pending) || length(private$worker_requests)) return(FALSE)
            pending <- union(private$awaiting_parses$keys(), private$pending_documents$keys())
            all(vapply(pending, function(uri) isTRUE(private$pending_documents$get(uri, FALSE)), logical(1L)))
        },

        editor_owns = function(uri) {
            uri <- index_canonical_uri(uri)
            if (private$awaiting_parses$has(uri)) return(!private$awaiting_parses$get(uri))
            isFALSE(self$summaries$get(uri, NULL)$cacheable)
        },

        complete = function() {
            is.null(self$package_promotion) && !self$discovering && !length(private$pending_package_roots) &&
                !length(self$pending) && !length(private$worker_requests) &&
                private$awaiting_parses$size() == 0L && private$pending_documents$size() == 0L
        },

        # A pending disk read or reload can replace a retained editor buffer.
        # A full parse already running on the loaded text cannot change it.
        source_reads_pending = function(uris) {
            if (any(self$pending %in% uris)) return(TRUE)
            if (any(vapply(private$worker_requests, function(request) {
                request$uri %in% uris && private$request_is_current(request)
            }, logical(1L)))) return(TRUE)
            queued <- setdiff(private$pending_documents$keys(), private$awaiting_parses$keys())
            any(queued %in% uris)
        },

        attach_worker = function(manager, on_update = NULL) {
            if (is.null(self$task_manager) && identical(self$mode, "full") &&
                    identical(tolower(lsp_settings$get("index_mode")), "auto")) {
                self$package_documents <- "catalog"
            }
            self$task_manager <- manager
            self$on_update <- on_update
            invisible(NULL)
        },

        detach_worker = function() {
            private$worker_lifecycle <- private$worker_lifecycle + 1L
            if (!is.null(self$task_manager)) {
                self$task_manager$cancel(private$worker_key)
                self$task_manager$add_task(paste0(private$worker_key, "-release"), create_task(
                    package_call(index_worker_release), list(key = private$worker_key), profiles = FALSE))
                # A delayed release must not remove a newly attached cursor.
                private$worker_key <- tempfile("workspace-index-")
            }
            self$task_manager <- NULL
            self$package_documents <- "full"
            self$package_promotion <- NULL
            self$on_update <- NULL
            self$worker_running <- FALSE
            self$discovering <- FALSE
            private$discovery_stale <- NULL
            private$discovery_result <- NULL
            private$discovery_generations <- NULL
            private$worker_bootstrap <- TRUE
            private$worker_seed <- NULL
            private$worker_sync_uris <- character()
            private$worker_requests <- list()
            private$pending_documents$clear()
            invisible(NULL)
        },

        invalidate = function(uri) {
            uri <- index_canonical_uri(uri)
            private$generations$set(uri, private$generations$get(uri, 0L) + 1L)
            if (!self$processing_batch) self$pending <- setdiff(self$pending, uri)
            invisible(NULL)
        },

        await_parse = function(uri, cacheable = FALSE) {
            if (!self$enabled || !self$should_index(path_from_uri(uri))) return(NULL)
            uri <- index_canonical_uri(uri)
            self$invalidate(uri)
            private$failed_parses$pop(uri, NULL)
            private$awaiting_parses$set(uri, isTRUE(cacheable))
            if (!isTRUE(cacheable) && private$pending_documents$has(uri)) {
                private$pending_documents$set(uri, FALSE)
            }
            previous <- self$summaries$get(uri, NULL)
            if (!is.null(previous) && isFALSE(previous$cacheable) !=
                    !isTRUE(cacheable)) {
                previous$cacheable <- isTRUE(cacheable)
                self$set_summary(previous)
                private$awaiting_parses$set(uri, isTRUE(cacheable))
            }
            if (!self$files$has(uri)) {
                path <- path_from_uri(uri)
                info <- file.info(path)
                self$files$set(uri, list(uri = uri, path = path,
                        size = as.numeric(info$size[[1L]]),
                        mtime = as.numeric(info$mtime[[1L]]),
                        package_root = index_package_root(path, self$root)))
                if (!is.null(self$files$get(uri)$package_root)) {
                    private$invalidate_package_files()
                }
            }
            invisible(NULL)
        },

        queue_path = function(path, force = FALSE, invalidate = TRUE) {
            if (!self$enabled || !self$should_index(path)) return(NULL)
            uri <- index_canonical_uri(path_to_uri(path))
            if (private$failed_parses$has(uri)) {
                if (!isTRUE(force) && !isTRUE(invalidate)) return(invisible(NULL))
                private$failed_parses$remove(uri)
            }
            if (private$awaiting_parses$has(uri)) {
                if (!isTRUE(force)) return(invisible(NULL))
                private$awaiting_parses$pop(uri, NULL)
            }
            if (!isTRUE(invalidate)) {
                # Lookup-driven requests share pending reads. File events use
                # the default invalidation path to supersede older snapshots.
                if (uri %in% self$pending) return(invisible(NULL))
                for (request in private$worker_requests) {
                    if (identical(request$uri, uri) && private$request_is_current(request)) {
                        return(invisible(NULL))
                    }
                }
            }
            if (isTRUE(invalidate)) self$invalidate(uri)
            self$pending <- union(self$pending, uri)
            invisible(NULL)
        },

        queue_document = function(uri, catalog_current = FALSE) {
            # Shallow summaries can arrive before the full parse needed by
            # refactoring. Keep that work visible until its parse is accepted.
            private$pending_documents$set(index_canonical_uri(uri), catalog_current)
            invisible(NULL)
        },

        finish_document = function(uri) {
            uri <- index_canonical_uri(uri)
            private$pending_documents$pop(uri, NULL)
            private$failed_parses$pop(uri, NULL)
            invisible(NULL)
        },

        document_pending = function(uri) {
            private$pending_documents$has(index_canonical_uri(uri))
        },

        fail_parse = function(uri, discard_summary = FALSE) {
            uri <- index_canonical_uri(uri)
            if (isTRUE(discard_summary) && self$summaries$has(uri)) {
                empty <- self$summaries$get(uri)
                empty$sources <- empty$source_candidates <- character()
                empty$definitions <- empty$functions <- empty$class_declarations <- empty$s4_declarations <- list()
                empty$parse_error <- FALSE
                empty$package_root <- NULL
                self$set_summary(empty)
                self$summaries$remove(uri)
                private$exact_postings <- private$catalog <- NULL
                if (self$source_edges$has(uri)) self$source_edges$remove(uri)
                private$mark_dirty(uri)
            }
            self$finish_document(uri)
            self$invalidate(uri)
            private$awaiting_parses$pop(uri, NULL)
            # Failed work is settled, but disk results must still not replace
            # an editor buffer. A new parse or explicit file event releases it.
            private$failed_parses$set(uri, TRUE)
            invisible(NULL)
        },

        parse_failed = function(uri) {
            private$failed_parses$has(index_canonical_uri(uri))
        },

        failed_parse_uris = function() as.character(private$failed_parses$keys()),

        scope_generation = function(uri, references = FALSE) {
            uri <- index_canonical_uri(uri)
            list(package = self$package_revision,
                source = if (references) private$reference_generations$get(uri, 0L)
                else private$context_generations$get(uri, 0L))
        },

        indexing_status = function(queued_documents = character()) {
            current <- Filter(private$request_is_current, private$worker_requests)
            pending <- unique(c(self$pending, private$awaiting_parses$keys(),
                    vapply(current, `[[`, character(1L), "uri"),
                    private$pending_documents$keys(), queued_documents))
            total <- self$files$size()
            cursor <- self$package_promotion
            remaining <- if (is.null(cursor)) 0L else length(cursor$uris) - cursor$next_file + 1L
            list(discovering = self$discovering || length(private$pending_package_roots) > 0L, total = total,
                completed = max(total - max(length(pending), remaining), 0L),
                failed = private$failed_parses$size(),
                done = !remaining && !self$discovering && !length(private$pending_package_roots) && !length(pending), truncated = self$truncated)
        },

        diagnostics_generation = function(uri) {
            uri <- index_canonical_uri(uri)
            root <- self$package_root_for_uri(uri)
            list(index = private$worker_key, discovery = private$diagnostics_discovery,
                source = private$diagnostics_generations$get(uri, 0L),
                package = if (is.null(root)) NULL else
                    private$package_diagnostics_generations$get(root, 0L))
        },

        invalidate_document_diagnostics = function(uri) {
            uri <- index_canonical_uri(uri)
            private$invalidate_diagnostics(uri, list(self$package_root_for_uri(uri)))
            invisible(NULL)
        },

        include_patterns = function() {
            value <- lsp_settings$get("index_include")
            if (!is.character(value) || !length(value)) "**/*.R" else value
        },

        exclude_patterns = function() {
            value <- lsp_settings$get("index_exclude")
            if (!is.character(value)) character() else value
        },

        compiled_globs = function(exclude = FALSE) {
            key <- if (exclude) "exclude" else "include"
            patterns <- if (exclude) self$exclude_patterns() else self$include_patterns()
            if (!identical(private$glob_patterns[[key]], patterns)) {
                private$glob_patterns[[key]] <- patterns
                valid <- patterns[!is.na(patterns) & nzchar(patterns)]
                private$glob_regex[[key]] <- vapply(valid, index_glob_regex, character(1L))
            }
            private$glob_regex[[key]]
        },

        max_files = function() {
            value <- suppressWarnings(as.integer(lsp_settings$get("index_max_files")))
            if (length(value) != 1L || is.na(value) || value < 1L) 10000L else value
        },

        max_file_bytes = function() {
            value <- suppressWarnings(as.numeric(
                lsp_settings$get("index_max_file_size_mb")))
            if (length(value) != 1L || is.na(value) || value <= 0) value <- 2
            value * 1024^2
        },

        contains_path = function(path) {
            if (!self$enabled || !length(path) || !nzchar(path)) return(FALSE)
            path <- index_normalize_path(path)
            identical(path, self$root) || path_has_parent(path, self$root)
        },

        should_index = function(path, directory = FALSE) {
            if (!self$contains_path(path)) return(FALSE)
            rel <- gsub("\\", "/", fs::path_rel(path, start = self$root),
                fixed = TRUE)
            if (index_glob_match(rel, NULL, directory, self$compiled_globs(TRUE))) {
                return(FALSE)
            }
            directory || index_glob_match(rel, NULL, regex = self$compiled_globs())
        },

        cache_file = function() {
            if (self$is_lazy()) return(NULL)
            if (!isTRUE(lsp_settings$get("index_persistent_cache"))) return(NULL)
            if (!is.null(private$cache_path)) return(private$cache_path)
            base <- tools::R_user_dir("languageserver", "cache")
            file.path(base, "workspace-index",
                paste0(digest::digest(self$root, algo = "xxhash64"), ".rds"))
        },

        load_cache = function() {
            cache_file <- self$cache_file()
            if (is.null(cache_file) || !file.exists(cache_file)) return(NULL)
            entries <- index_cache_entries(cache_file, self$root)
            if (is.null(entries)) return(NULL)
            summaries <- as.list(entries, all.names = TRUE)
            hits <- character(length(summaries))
            count <- 0L
            paths <- vapply(summaries, `[[`, "", "path")
            info <- index_file_info(paths)
            for (i in seq_along(summaries)) {
                summary <- summaries[[i]]
                uri <- summary$uri
                if (private$parse_blocked(uri) || isFALSE(self$summaries$get(uri, NULL)$cacheable)) next
                file <- list(path = summary$path, size = info$size[[i]],
                    mtime = as.numeric(info$mtime[[i]]), ctime = as.numeric(info$ctime[[i]]))
                if (is.na(file$size) || isTRUE(info$isdir[[i]])) next
                summary <- index_cache_match(summary, file)
                if (is.null(summary) || !index_source_candidates_current(summary)) next
                summary$package_root <- index_package_root(summary$path, self$root)
                self$set_summary(summary, restored = TRUE)
                count <- count + 1L
                hits[[count]] <- uri
            }
            invisible(hits[seq_len(count)])
        },

        checkpoint_cache = function() {
            # On an interrupted first pass keep completed disk records. If
            # discovery has not yet returned every old record, do not replace
            # a more complete cache from the preceding session.
            cache <- self$cache_file()
            if (is.null(cache) || (self$discovering && file.exists(cache))) return(invisible(NULL))
            self$save_cache()
        },

        save_cache = function() {
            if (!self$cache_dirty) return(NULL)
            cache_file <- self$cache_file()
            if (is.null(cache_file)) return(NULL)
            dir.create(dirname(cache_file), recursive = TRUE, showWarnings = FALSE)
            temp_file <- tempfile("index-", tmpdir = dirname(cache_file))
            on.exit(unlink(temp_file), add = TRUE)
            value <- list(
                version = index_cache_version,
                root = self$root, settings = index_cache_settings(),
                summaries = unname(Filter(function(summary) {
                    !isFALSE(summary$cacheable) && !isTRUE(attr(summary$class_declarations, "attachment_rules", exact = TRUE))
                }, self$summaries$values()))
            )
            saved <- tryCatch({
                suppressWarnings(index_write_snapshot(value, temp_file))
                index_publish_cache(temp_file, cache_file)
            }, error = function(e) FALSE)
            if (isTRUE(saved)) {
                self$cache_dirty <- FALSE
                private$dirty_since <- NULL
            }
            invisible(NULL)
        },

        discover = function(full = TRUE, directory = NULL, known_uris = NULL, file_limit = NULL, restore_cache = TRUE) {
            if (!self$enabled || !dir.exists(self$root)) return(invisible(NULL))
            if (!isTRUE(full) && self$is_lazy() && is.null(directory)) return(invisible(NULL))
            if (isTRUE(full)) {
                self$full_requested <- self$full_started <- TRUE
                private$pending_package_roots <- character()
            }
            if (is.null(directory)) self$restored_count <- 0L
            if (is.null(directory) && self$full_requested) self$full_started <- TRUE
            roots <- if (!is.null(directory)) {
                directory
            } else {
                if (index_is_package(self$root)) c(file.path(self$root, "R"), self$root) else self$root
            }
            roots <- Filter(private$discovery_directory_allowed, roots)
            if (!length(roots)) return(invisible(NULL))
            private$discovery_incremental <- !is.null(directory)
            private$discovery_roots <- roots
            private$discovery_known <- if (!is.null(known_uris)) {
                known_uris
            } else {
                known <- union(self$files$keys(), self$pending)
                if (private$discovery_incremental) known else Filter(private$required_file, known)
            }
            private$discovery_known_set <- collections::dict()
            for (uri in private$discovery_known) private$discovery_known_set$set(uri, TRUE)
            private$discovery_limit <- if (!is.null(file_limit)) {
                max(0L, file_limit)
            } else if (private$discovery_incremental) {
                max(0L, self$max_files() - private$automatic_file_count())
            } else {
                self$max_files()
            }
            private$discovery_seen <- collections::dict()
            private$diagnostics_discovery <- private$diagnostics_discovery + 1L
            if (!is.null(self$task_manager)) {
                private$worker_lifecycle <- private$worker_lifecycle + 1L
                if (self$worker_running) self$task_manager$cancel(private$worker_key)
                self$worker_running <- FALSE
                private$worker_requests <- list()
                self$discovering <- TRUE
                private$worker_bootstrap <- TRUE
                private$worker_seed <- NULL
                private$discovery_start <- TRUE
                private$discovery_stale <- NULL
                private$discovery_result <- NULL
                private$discovery_generations <- stats::setNames(
                    private$generations$values(), private$generations$keys())
                if (!private$discovery_incremental) {
                    self$files$clear()
                    private$discovered_files$clear()
                    self$pending <- character()
                    self$truncated <- FALSE
                }
                private$invalidate_package_files()
                self$revision <- self$revision + 1
                return(invisible(NULL))
            }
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
        },

        revalidate_closed_catalog = function(uri) {
            previous <- self$summaries$get(uri, NULL)
            if (is.null(previous$closed_catalog)) return(FALSE)
            allowed <- isTRUE(lsp_settings$get("index_mode") == "auto") && closed_catalog_admissible(previous)
            if (identical(allowed, isTRUE(previous$closed_catalog_admitted))) return(allowed)
            current <- previous
            current$closed_catalog_admitted <- if (allowed) TRUE
            private$update_package_definitions(previous, current)
            self$summaries$set(uri, current)
            self$revision <- self$revision + 1
            allowed
        },

        set_summary = function(summary, restored = FALSE) {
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
        },

        update_content = function(uri, content, metadata = NULL,
            cacheable = TRUE, parse_data = NULL) {
            if (!self$enabled) return(NULL)
            path <- path_from_uri(uri)
            if (!self$should_index(path)) return(NULL)
            uri <- index_canonical_uri(uri)
            if (private$awaiting_parses$has(uri)) {
                cacheable <- private$awaiting_parses$get(uri)
            }
            self$invalidate(uri)
            if (is.null(metadata)) metadata <- index_file_info(path)
            previous <- self$summaries$get(uri, NULL)
            key <- parse_data$full_cache_key
            reuse <- isTRUE(parse_data$closed_cache_hit) && isTRUE(cacheable) &&
                !isFALSE(previous$cacheable) && !is.null(key) && identical(key, previous$full_cache_key) &&
                identical(previous$content_hash, get_content_hash(content)) &&
                identical(previous$size, as.numeric(metadata$size[[1L]])) &&
                identical(previous$mtime, as.numeric(metadata$mtime[[1L]])) &&
                identical(previous$ctime, as.numeric(metadata$ctime[[1L]])) &&
                identical(previous$package_root, index_package_root(path, self$root)) &&
                index_source_candidates_current(previous)
            if (reuse) {
                # Both records originated from the same full parse. A hit
                # satisfies this generation's waiters without reindexing it.
                summary <- previous
                private$failed_parses$pop(uri, NULL)
                private$awaiting_parses$pop(uri, NULL)
                self$revision <- self$revision + 1
            } else {
                summary <- index_shallow_summary(path, content, self$root, metadata = metadata,
                    parse_data = parse_data)
                summary$uri <- uri
                summary$cacheable <- isTRUE(cacheable)
                if (summary$cacheable && !is.null(key)) {
                    summary$full_cache_key <- key
                    summary$closed_catalog <- parse_data$closed_catalog
                }
                summary <- self$set_summary(summary)
            }
            if (!self$processing_batch) {
                self$pending <- setdiff(self$pending, uri)
            }
            previous_file <- self$files$get(uri, NULL)
            self$files$set(uri, summary[c("uri", "path", "size", "mtime", "package_root")])
            if (!identical(previous_file$package_root, summary$package_root)) {
                private$invalidate_package_files()
            }
            summary
        },

        update_path = function(path) {
            if (!self$enabled || !self$should_index(path) || !file.exists(path)) {
                return(NULL)
            }
            info <- index_file_info(path)
            if (!nrow(info) || is.na(info$size[[1L]]) ||
                    info$size[[1L]] > self$max_file_bytes()) return(NULL)
            content <- tryCatch(read_text_lines(path),
                error = function(e) NULL)
            if (is.null(content)) return(NULL)
            self$update_content(path_to_uri(index_normalize_path(path)), content, info)
        },

        process_batch = function() {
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
                            } else min(batch_size, 20L),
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
        },

        remove = function(uri) {
            uri <- index_canonical_uri(uri)
            if (length(private$helper_attempts)) private$helper_attempts[[uri]] <- NULL
            private$discovered_files$pop(uri, NULL)
            self$finish_document(uri)
            if (!self$contains_path(path_from_uri(uri))) {
                # External buffers can acquire lookup and parse state while open.
                # No disk snapshot in this index needs a generation after close.
                private$source_closures$pop(uri, NULL)
                private$dependent_closures$pop(uri, NULL)
                private$diagnostics_generations$pop(uri, NULL)
                private$generations$pop(uri, NULL)
                return(invisible(NULL))
            }
            self$invalidate(uri)
            if (private$awaiting_parses$has(uri)) private$awaiting_parses$remove(uri)
            previous <- self$summaries$get(uri, NULL)
            if (!is.null(previous)) {
                empty <- previous
                empty$sources <- empty$source_candidates <- character()
                empty$definitions <- empty$functions <- empty$class_declarations <- empty$s4_declarations <- list()
                empty$parse_error <- FALSE
                empty$hint_names <- NULL
                empty$roxygen_topics <- empty$inherit_uses <- NULL
                empty$inherits_params <- FALSE
                empty$has_type_hints <- FALSE
                empty$package_root <- NULL
                self$set_summary(empty)
                self$summaries$remove(uri)
                private$exact_postings <- private$catalog <- NULL
            }
            if (self$source_edges$has(uri)) self$source_edges$remove(uri)
            if (self$files$has(uri)) {
                package_file <- !is.null(self$files$get(uri)$package_root)
                self$files$remove(uri)
                if (package_file) {
                    private$invalidate_package_files()
                }
            }
            private$mark_dirty(uri)
            self$revision <- self$revision + 1
            invisible(NULL)
        },

        source_closure = function(uri, update = FALSE) {
            uri <- index_canonical_uri(uri)
            if (!isTRUE(update) && private$source_closures$has(uri)) {
                return(private$source_closures$get(uri))
            }
            result <- character(self$max_files() + 1L)
            result_count <- 0L
            queue <- collections::queue()
            queue$push(index_canonical_uri(uri))
            visited <- new.env(hash = TRUE, parent = emptyenv())
            while (queue$size()) {
                current <- queue$pop()
                if (exists(current, envir = visited, inherits = FALSE)) next
                assign(current, TRUE, envir = visited)
                if (isTRUE(update) && !self$summaries$has(current)) {
                    if (is.null(self$task_manager)) self$update_path(path_from_uri(current))
                    else self$queue_path(path_from_uri(current), invalidate = FALSE)
                }
                result_count <- result_count + 1L
                if (result_count > length(result)) {
                    result <- c(result, character(length(result)))
                }
                result[[result_count]] <- current
                for (target in self$source_edges$get(current, character())) {
                    queue$push(target)
                }
            }
            result <- if (result_count) result[seq_len(result_count)] else character()
            if (!isTRUE(update)) private$source_closures$set(uri, result)
            result
        },

        dependent_closure = function(uri) {
            uri <- index_canonical_uri(uri)
            if (private$dependent_closures$has(uri)) return(private$dependent_closures$get(uri))
            result <- character(self$max_files() + 1L)
            result_count <- 0L
            queue <- collections::queue()
            queue$push(index_canonical_uri(uri))
            visited <- new.env(hash = TRUE, parent = emptyenv())
            while (queue$size()) {
                current <- queue$pop()
                if (exists(current, envir = visited, inherits = FALSE)) next
                assign(current, TRUE, envir = visited)
                result_count <- result_count + 1L
                if (result_count > length(result)) {
                    result <- c(result, character(length(result)))
                }
                result[[result_count]] <- current
                for (dependent in self$reverse_edges$get(current, character())) {
                    queue$push(dependent)
                }
            }
            result <- if (result_count) result[seq_len(result_count)] else character()
            private$dependent_closures$set(uri, result)
            result
        },

        dependents = function(uri, include_candidates = FALSE) {
            uri <- index_canonical_uri(uri)
            result <- self$reverse_edges$get(uri, character())
            if (isTRUE(include_candidates)) {
                result <- union(result, self$candidate_reverse_edges$get(uri, character()))
            }
            result
        },

        package_root_for_uri = function(uri) {
            uri <- index_canonical_uri(uri)
            if (self$summaries$has(uri)) {
                return(self$summaries$get(uri)$package_root)
            }
            if (self$files$has(uri)) return(self$files$get(uri)$package_root)
            path <- path_from_uri(uri)
            if (self$contains_path(path)) index_package_root(path, self$root) else NULL
        },

        package_source_uris = function(package_root = NULL) {
            key <- if (is.null(package_root)) "*" else package_root
            if (private$package_memberships$has(key)) return(private$package_memberships$get(key))
            uris <- self$files$keys()
            keep <- vapply(uris, function(uri) {
                root <- self$files$get(uri)$package_root
                !is.null(root) && (is.null(package_root) || identical(root, package_root))
            }, logical(1L))
            result <- uris[keep]
            private$package_memberships$set(key, result)
            result
        },

        s4_declaration_uris = function(name) private$s4_sources$get(name, character()),

        # Build posting blocks on first use. Replacing an individual file's
        # certificate dirties only its block. New package membership assigns
        # fresh file ordinals in the same order used by the provider.
        lexical_candidates = function(root, keys, owner, parameters = NULL) {
            if (private$failed_parses$size()) {
                failed <- private$failed_parses$keys()
                if (any(vapply(failed, function(uri) identical(self$files$get(uri, NULL)$package_root, root),
                            logical(1L)))) return(NULL)
            }
            if (is.null(private$reference_blocks)) private$reference_blocks <- collections::dict()
            entry <- private$reference_blocks$get(root, NULL)
            if (is.null(entry)) {
                entry <- file_postings(self$package_source_uris(root))
                private$reference_blocks$set(root, entry)
            }
            if (length(parameters) && posting_indirect_tags(entry, self$summaries, parameters)) return(NULL)
            peers <- posting_files(entry, self$summaries, keys, owner)
            if (is.null(peers) || !length(parameters)) return(peers)
            # The proposed name can make an untouched tag match a different
            # formal. Unknown or legacy records always need their source.
            keep <- vapply(peers, function(uri) {
                if (identical(uri, owner)) return(TRUE)
                tags <- self$summaries$get(uri, NULL)$formal_tags
                if (!is.character(tags) || anyNA(tags)) return(TRUE)
                for (parameter in parameters) if (any(startsWith(parameter, tags))) return(TRUE)
                FALSE
            }, logical(1L))
            peers[keep]
        },

        package_has_r6 = function(uri) {
            if (!private$r6_packages$size()) return(FALSE)
            root <- self$package_root_for_uri(uri)
            !is.null(root) && private$r6_packages$has(root)
        },

        package_has_type_hints = function(uri) {
            if (!private$hinted_packages$size()) return(FALSE)
            root <- self$package_root_for_uri(uri)
            !is.null(root) && private$hinted_packages$has(root)
        },

        multiple_definition_files = function(name) private$definition_counts$get(name, 0L) > 1L,

        roxygen_topic_uris = function(name) private$topic_sources$get(name, character()),
        roxygen_inherit_uris = function(name) private$inherit_consumers$get(name, character()),
        package_has_hint_inheritance = function(uri) {
            if (!private$inheriting_packages$size()) return(FALSE)
            root <- self$package_root_for_uri(uri)
            !is.null(root) && private$inheriting_packages$has(root)
        },

        type_hint_uris = function(name) private$hint_sources$get(name, character()),

        has_definition = function(name, uri = NULL) {
            if (!private$definition_counts$has(name)) return(FALSE)
            if (is.null(uri)) return(TRUE)
            root <- self$package_root_for_uri(uri)
            if (!is.null(root)) {
                counts <- private$package_definition_counts$get(root, NULL)
                return(!is.null(counts) && counts$has(name))
            }
            any(vapply(self$source_closure(uri), function(source) {
                name %in% names(self$summaries$get(source, NULL)$definitions)
            }, logical(1L)))
        },

        # Match document_uris_for_context(): package sources see their own
        # package, and external scratch buffers share the workspace namespace.
        package_read_roots = function(uri) {
            root <- self$package_root_for_uri(uri)
            if (!is.null(root) || self$contains_path(path_from_uri(uri))) return(root)
            roots <- as.character(unlist(private$package_definition_counts$keys(), use.names = FALSE))
            roots[vapply(roots, self$loads_package_sources, logical(1L))]
        },

        package_completion_labels = function(uri) {
            if (!self$enabled || identical(self$package_documents, "full")) return(NULL)
            roots <- self$package_read_roots(uri)
            if (is.null(roots)) return(NULL)
            incomplete <- !self$complete() || self$truncated
            if (length(roots) == 1L) {
                entry <- private$package_completion_counts$get(roots, NULL)
                return(c(catalog_completion_labels(entry), list(source = entry, incomplete = incomplete)))
            }
            entries <- lapply(roots, function(root) catalog_completion_labels(private$package_completion_counts$get(root, NULL)))
            combined <- function(type) unique(as.character(unlist(lapply(entries, `[[`, type), use.names = FALSE)))
            list(functions = combined("functions"), fields = combined("fields"), incomplete = incomplete)
        },

        definitions_for_query = function(pattern, exact = FALSE) {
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
    )
)
