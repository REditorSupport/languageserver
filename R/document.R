# Shared only with the owning workspace. Source-only readers need to notice
# a peer edit before its parse arrives, without treating metadata as an edit.
document_source_changed <- function(doc) {
    doc$spec_structure <- NULL
    doc$spec_model <- NULL
    doc$spec_repaired <- NULL
    clock <- doc$source_clock
    if (!is.null(clock)) clock$revision <- clock$revision + 1
}

Document <- R6::R6Class(
    "Document",
    public = list(
        uri = NULL,
        language = NULL,
        version = NULL,
        is_open = FALSE,
        nline = 0,
        content = NULL,
        tree_cache = NULL,
        position_cache = NULL,
        # An open version can reuse its accepted structure (TRUE), have fresh
        # per-provider facts, or remember a declined foreground scan (FALSE).
        structural_snapshot = NULL,
        call_scan_cache = NULL,
        signature_call_cache = NULL,
        parse_data = NULL,
        source_clock = NULL,
        superseded_parse_data = NULL,
        completion_outline = NULL,
        parse_generation = 0L,
        parse_failure = NULL,
        parsed_content = NULL,
        single_edit_line = NULL,
        read_edit = NULL,
        glue_edit_line = NULL,
        pending_semantic_result = NULL,
        glue_semantic_cache = NULL,
        last_glue_semantic_result = NULL,
        inlay_hint_data = NULL,
        inlay_hint_formals = NULL,
        is_rmarkdown = NULL,
        regions = NULL,
        loaded_packages = NULL,
        attachment_exclusions = NULL,
        requested_packages = NULL,
        member_refresh = FALSE,
        member_receivers = NULL,
        member_s3_dispatch = FALSE,
        member_binding_cache = NULL,
        member_workspace_view = NULL,
        member_source_cache = NULL,
        analysis_caches = NULL,
        spec_model = NULL,
        spec_structure = NULL,
        spec_repaired = NULL,
        s3_calls = NULL,
        s3_identity = NULL,
        s3_hint_worker = FALSE,
        s3_hint_subscriber = FALSE,
        member_revision = NULL,
        member_ordinary_edit = FALSE,
        pending_diagnostics = FALSE,
        diagnostics_generation = NULL,
        index_content_hash = NULL,
        disk_metadata = NULL,
        reference_tags = NULL,
        diagnostics_delay = 0,

        initialize = function(uri, language = NULL, version = NULL, content = "") {
            self$uri <- uri
            self$language <- language
            self$version <- version
            self$is_rmarkdown <- is_rmarkdown(uri, language)
            self$member_receivers <- ByteLruCache$new(4 * 1024^2, max_entries = 32L)
            self$s3_calls <- ByteLruCache$new(1 * 1024^2, max_entries = 32L)
            self$set_content(version, content)
            self$loaded_packages <- character()
            self$requested_packages <- NULL
        },

        did_open = function() {
            self$disk_metadata <- NULL
            if (!self$is_open) document_source_changed(self)
            self$is_open <- TRUE
            if (is.null(self$position_cache)) self$position_cache <- .Call("ls_position_cache", PACKAGE = "languageserver")
        },

        did_close = function() {
            if (self$is_open) document_source_changed(self)
            self$is_open <- FALSE
            if (identical(self$tree_cache$owner, self)) tree_sitter_release(self$tree_cache$trees)
            self$tree_cache <- NULL
            if (!is.null(self$position_cache)) .Call("ls_position_cache_clear", self$position_cache, PACKAGE = "languageserver")
            self$position_cache <- NULL
            self$structural_snapshot <- NULL
            self$single_edit_line <- NULL
            self$pending_semantic_result <- NULL
            self$glue_semantic_cache <- NULL
            self$last_glue_semantic_result <- NULL
        },

        set_content = function(version, content, change = NULL, tree_edit = NULL) {
            self$disk_metadata <- NULL
            self$read_edit <- NULL
            self$reference_tags <- NULL
            # All other physical R lines still match the accepted snapshot. A
            # second edited line or a full replacement invalidates that proof.
            row <- change$range$start$line
            snapshot_current <- !is.null(self$parse_data) && identical(self$version, self$parse_data$version)
            if (identical(version, self$version)) self$pending_semantic_result <- NULL
            self$single_edit_line <- if (!self$is_rmarkdown && length(row) == 1L &&
                    (snapshot_current || identical(self$single_edit_line, as.integer(row))) &&
                    length(content) == length(self$content) && row == change$range$end$line) as.integer(row)
            # Track only a single physically edited line since the accepted
            # parse. The completion provider must still verify the entire line.
            track_glue <- length(self$parse_data$glue_templates) || !is.null(self$glue_edit_line) ||
                identical(change$text, "{") || identical(change$text, "{}")
            self$glue_edit_line <- if (track_glue && length(row) == 1L &&
                    row == change$range$end$line && length(content) == length(self$content) &&
                    (snapshot_current || identical(self$glue_edit_line, as.integer(row)))) as.integer(row)
            self$completion_outline <- NULL
            self$member_workspace_view <- NULL
            self$member_source_cache <- NULL
            self$member_receivers$clear()
            self$s3_calls$clear()
            current <- identical(self$version, self$parse_data$version) || isTRUE(self$member_ordinary_edit)
            # A standalone identifier changes no declaration, call, delimiter
            # or lexical scope. Full replacements and all structural edits
            # still require the accepted current-version parse.
            self$member_ordinary_edit <- FALSE
            if (current && !self$is_rmarkdown && !isTRUE(self$parse_data$parse_error) &&
                    !is.null(change$range) && length(content) == length(self$content) &&
                    change$range$start$line == length(content) - 1L &&
                    change$range$end$line == length(content) - 1L) {
                changed <- length(content)
                items <- self$parse_data$member_data$items
                last <- if (length(items)) items[[length(items)]]
                standalone <- is.null(last) || last$end[[1L]] < length(content) - 1L ||
                    (is.symbol(last$expr) && last$start[[1L]] == length(content) - 1L)
                if (standalone && !identical(content[[changed]], self$content[[changed]])) {
                    pattern <- "^[ \\t]*[[:alnum:]_.]*[ \\t]*$"
                    self$member_ordinary_edit <- grepl(pattern, self$content[[changed]]) &&
                        grepl(pattern, content[[changed]])
                }
            }
            text_changed <- !identical(self$content, content)
            if (text_changed || !identical(self$version, version)) document_source_changed(self)
            if (text_changed) {
                self$structural_snapshot <- NULL
                self$inlay_hint_data <- inlay_hint_apply_change(self$inlay_hint_data, change, self$content)
                if (!is.null(self$parse_data) && identical(version, self$parse_data$version)) {
                    # didSave can replace text at the accepted version. Hide
                    # its old positions from providers until the worker replies.
                    self$superseded_parse_data <- self$parse_data
                    self$parse_data <- NULL
                    self$single_edit_line <- NULL
                    self$member_ordinary_edit <- FALSE
                }
            }
            self$version <- version
            self$nline <- length(content)
            previous_regions <- self$regions
            if (self$is_rmarkdown) {
                self$regions <- update_literate_regions(self$regions, self$content, content, change$range)
            }
            if (text_changed && !is.null(self$tree_cache)) {
                self$tree_cache <- document_update_trees(self, previous_regions, tree_edit,
                    length(content) - length(self$content))
            }
            self$content <- content
        },

        apply_content_changes = function(version, content_changes) {
            for (change in content_changes) {
                if (is.null(change$range)) {
                    self$set_content(
                        version,
                        split_document_lines(change$text)
                    )
                    next
                }

                start <- self$from_lsp_position(change$range$start)
                end <- self$from_lsp_position(change$range$end)
                replacement <- split_text_lines(change$text)

                start_line <- self$line0(start$row)
                end_line <- self$line0(end$row)
                prefix <- if (start$col > 0L) {
                    substr(start_line, 1L, start$col)
                } else {
                    ""
                }
                suffix <- substr(end_line, end$col + 1L, nchar(end_line))

                if (length(replacement) == 1L) {
                    changed <- paste0(prefix, replacement, suffix)
                } else {
                    middle <- if (length(replacement) > 2L) {
                        replacement[seq.int(2L, length(replacement) - 1L)]
                    } else {
                        character()
                    }
                    changed <- c(
                        paste0(prefix, replacement[[1L]]),
                        middle,
                        paste0(replacement[[length(replacement)]], suffix)
                    )
                }

                before <- if (start$row > 0L) {
                    self$content[seq_len(start$row)]
                } else {
                    character()
                }
                after <- if (end$row + 1L < length(self$content)) {
                    self$content[seq.int(end$row + 2L, length(self$content))]
                } else {
                    character()
                }
                tree_edit <- if (!is.null(self$tree_cache)) list(
                    start = tree_byte_point(start, start_line, self$position_cache),
                    end = tree_byte_point(end, end_line, self$position_cache),
                    text = paste(replacement, collapse = "\n"))
                self$set_content(version, c(before, changed, after), change, tree_edit)
            }
        },

        update_parse_data = function(parse_data) {
            if (!identical(self$parse_data, parse_data)) document_source_changed(self)
            accept_read_edit_caches(self, parse_data)
            self$read_edit <- NULL
            self$glue_semantic_cache <- NULL
            self$single_edit_line <- NULL
            self$glue_edit_line <- NULL
            pending <- self$pending_semantic_result$result
            if (!is.null(pending) && identical(pending$resultId, semantic_result_id(parse_data)) &&
                    identical(pending$data, parse_data$semantic_data$encoded)) {
                # The accepted snapshot can now serve as the delta base.
                self$pending_semantic_result <- NULL
            }
            self$completion_outline <- NULL
            self$member_workspace_view <- NULL
            self$member_source_cache <- NULL
            self$member_receivers$clear()
            self$s3_calls$clear()
            self$member_ordinary_edit <- FALSE
            self$parse_data <- parse_data
            self$structural_snapshot <- NULL
            self$superseded_parse_data <- NULL
            self$parsed_content <- self$content
            if (!isTRUE(parse_data$parse_error) && !isTRUE(parse_data$inlay_hint_incomplete)) {
                self$inlay_hint_data <- parse_data$range_data[c(
                    "calls", "arguments", "argument_order", "argument_lines"
                )]
                self$inlay_hint_data$last_call_end <-
                    inlay_hint_last_call_end(self$inlay_hint_data$calls)
                self$inlay_hint_formals <- new.env(parent = emptyenv())
            }
        },

        line = function(row) {
            if (row <= self$nline) self$content[row] else ""
        },

        line0 = function(row) {
            # row is 0-indexed
            if (row < self$nline) self$content[row + 1] else ""
        },

        find_token = function(row, col, forward = TRUE) {
            # row and col are 0-indexed
            text <- self$line0(row)
            matches <- scan_token(text, col, forward)
            if (!nzchar(matches$accessor) && grepl("::", text, fixed = TRUE)) {
                # Spaces and quoted package names can separate the scanner word
                # from its receiver. Keep the original spelling for source ranges.
                start <- col + nchar(matches$right_token) - nchar(matches$full_token)
                before <- substr(text, 1L, start)
                pattern <- r"{(?<![[:alnum:]_.])(`(?:\\.|[^`\\])+`|[[:alpha:]][[:alnum:].]+)[[:blank:]]*(:::?)[[:blank:]]*$}"
                spelling <- regmatches(before, regexec(pattern, before, perl = TRUE))[[1L]]
                if (length(spelling)) {
                    matches$package <- reference_symbol_names(spelling[[2L]])
                    matches$accessor <- spelling[[3L]]
                    matches$full_token <- paste0(spelling[[1L]], matches$full_token)
                }
            }
            return(list(
                full_token = matches$full_token,
                right_token = matches$right_token,
                package = empty_string_to_null(matches$package),
                accessor = matches$accessor,
                token = matches$token
            ))
        },

        detect_call = function(point, signature = FALSE) {
            row <- point$row
            col <- point$col

            if (signature) {
                bounds <- document_r_bounds(self, row)
                if (is.null(bounds)) return(list(token = ""))
                fub_result <- document_open_bracket(self, point, bounds)
                loc <- fub_result[[1L]]
                bracket <- fub_result[[2L]]
            } else if (col > 0) {
                if (is.null(self$call_scan_cache)) {
                    self$call_scan_cache <- .Call("new_bracket_scan_cache_c",
                        PACKAGE = "languageserver")
                }
                fub_result <- .Call("find_unbalanced_bracket_cached_c",
                    self$content, row, col - 1, FALSE, self$call_scan_cache,
                    PACKAGE = "languageserver")
                loc <- fub_result[[1]]
                bracket <- fub_result[[2]]
            } else {
                loc <- c(-1, -1)
                bracket <- " "
            }
            logger$info("bracket is", bracket)

            if (loc[1] < 0 || loc[2] < 0 || bracket != "(")
                return(list(token = ""))

            opening <- list(row = loc[[1L]], col = loc[[2L]])
            callee <- document_call_callee(self, opening)
            call_row <- if (is.null(callee)) opening$row else callee$row
            call_col <- if (is.null(callee)) opening$col else callee$col
            result <- self$find_token(call_row, call_col, forward = FALSE)
            if (result$token %in% c("if", "for", "while", "function")) {
                result <- list(full_token = "", package = NULL, accessor = "", token = "")
            } else if (!nzchar(result$token) && !is.null(callee) && substr(self$line0(call_row), call_col, call_col) == "`") {
                result <- document_quoted_call_token(self, callee, result)
            }
            logger$info("call:", result)

            list(
                full_token = result$full_token,
                package = result$package,
                accessor = result$accessor,
                token = result$token,
                opening = opening,
                callee = callee
            )
        },

        detect_token = function(point, forward = TRUE) {
            row <- point$row
            col <- point$col
            if (forward && grepl("`", self$line0(row), fixed = TRUE) && identical(self$parse_data$version, self$version)) {
                quoted <- document_quoted_namespace_token(self, point)
                if (!is.null(quoted)) return(quoted)
            }
            result <- self$find_token(row, col, forward = forward)

            logger$info("token:", result)

            col_end <- col + nchar(result$right_token)
            col_start <- col_end - nchar(result$full_token)

            list(
                range = list(
                    start = list(row = row, col = col_start),
                    end = list(row = row, col = col_end)
                ),
                full_token = result$full_token,
                package = result$package,
                accessor = result$accessor,
                token = result$token
            )
        },

        from_lsp_position = function(position) {
            # convert UTF-16 based position to code point based position
            text <- self$line0(position$line)
            list(
                row = position$line,
                col = code_point_from_unit(text, position$character, self$position_cache)
            )
        },

        to_lsp_position = function(row, col) {
            # convert code point based position to UTF-16 based position
            text <- self$line0(row)
            position(
                line = row,
                character = code_point_to_unit(text, col, self$position_cache)
            )
        }
    )
)


# The opening parenthesis establishes that the preceding backtick closes a name,
# even while the argument list is incomplete and has no current parse data.
#' @inheritParams server-objects
#' @noRd
document_quoted_call_token <- function(document, callee, result) {
    row <- callee$row
    prefix <- substr(document$line0(row), 1L, callee$col - 1L)
    bounds <- document_r_bounds(document, row)
    repeat {
        # Mask escape pairs without shifting columns. The last remaining
        # backtick is the opener, which can be on an earlier line.
        name <- regexpr("`[^`]*$", gsub(r"(\\.)", "  ", prefix, perl = TRUE), perl = TRUE)[[1L]]
        if (name > 0L) break
        if (row == bounds[[1L]]) return(result)
        row <- row - 1L
        prefix <- document$line0(row)
    }
    spelling <- paste(get_range_text(document$content, row + 1L, name, callee$row + 1L, callee$col), collapse = "\n")
    before <- document_call_callee(document, list(row = row, col = name - 1L))
    if (!is.null(before)) {
        prefix <- substr(document$line0(before$row), 1L, before$col)
        if (endsWith(prefix, "$") || endsWith(prefix, "@")) return(result)
        if (endsWith(prefix, "::")) {
            namespace <- document$find_token(before$row, before$col, forward = FALSE)
            if (is.null(namespace$package)) return(result)
            result <- namespace
        }
    }
    result$token <- reference_symbol_names(spelling)
    result$full_token <- paste0(result$full_token, spelling)
    result
}


# Backslash escapes can split a single quoted name into several scanner words.
# Use the current parser token for both the lookup name and its source range.
#' @inheritParams server-objects
#' @noRd
document_quoted_namespace_token <- function(document, point) {
    parsed <- document$parse_data
    row <- member_navigation_token(parsed, point)
    s <- parsed$syntax_data
    if (!row || !startsWith(s$text[[row]], "`")) return(NULL)
    kind <- s$token[[row]]
    accessor <- ""
    package <- NULL
    if (kind != "SYMBOL_PACKAGE") {
        if (!kind %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL")) return(NULL)
        siblings <- syntax_children(s, s$parent_row[[row]])
        if (length(siblings) != 3L || siblings[[3L]] != row || s$token[[siblings[[1L]]]] != "SYMBOL_PACKAGE") return(NULL)
        accessor <- s$text[[siblings[[2L]]]]
        package <- reference_symbol_names(s$text[[siblings[[1L]]]])
    }
    spelling <- s$text[[row]]
    list(range = list(start = list(row = s$line1[[row]] - 1L, col = s$col1[[row]]),
            end = list(row = s$line2[[row]] - 1L, col = s$col2[[row]] - 1L)),
        full_token = substr(spelling, 2L, nchar(spelling) - 1L), package = package, accessor = accessor,
        token = reference_symbol_names(spelling))
}

#' @inheritParams server-objects
#' @noRd
document_tail_edit_line <- function(document) {
    row <- document$single_edit_line
    if (is.null(row)) return(NULL)
    last <- document$nline - 1L
    if (row == last || (row == last - 1L && !nzchar(document$line0(last)))) row
}

#' Search backwards in a document content for a specific character
#' @noRd
find_unbalanced_bracket <- function(content, row, column, skip_empty_line = FALSE) {
    .Call("find_unbalanced_bracket",
        PACKAGE = "languageserver",
        content, row, column, skip_empty_line
    )
}

#' @inheritParams server-objects
#' @noRd
document_open_bracket <- function(document, point, bounds) {
    if (is.null(document$signature_call_cache)) {
        document$signature_call_cache <- .Call("new_signature_call_cache_c", PACKAGE = "languageserver")
    }
    .Call("signature_call_bracket_c", document$content, point$row, point$col, bounds[[1L]],
        document$signature_call_cache, PACKAGE = "languageserver")
}

#' check if a position is inside quotes
#' @inheritParams server-objects
#' @noRd
enclosed_by_quotes <- function(document, point) {
    text <- document$line0(point$row)
    col <- point$col
    .Call("enclosed_by_quotes", PACKAGE = "languageserver", text, col - 1)
}

detect_comments <- function(content, row) {
    .Call("detect_comments", PACKAGE = "languageserver",
        content, row)
}

#' Expression range in UTF-16 code units
#' @noRd
expr_range <- function(srcref) {
    lines <- attr(srcref, "srcfile")$lines
    # R is 1-indexed, language server is 0-indexed
    first_line <- srcref[1] - 1
    first_char <- code_point_to_unit(lines[srcref[1]], srcref[5] - 1)
    last_line <- srcref[3] - 1
    last_char <- code_point_to_unit(lines[srcref[3]], srcref[6])
    return(
        range(
            start = position(first_line, first_char),
            end = position(last_line, last_char)
        )
    )
}

get_range_text <- function(content, line1, col1, line2, col2) {
    lines <- content[line1:line2]
    lines[length(lines)] <- substr(lines[length(lines)], 1L, col2)
    lines[1] <- substr(lines[1], col1, nchar(lines[1]))
    lines
}

is_ns_call <- function(x) {
    length(x) == 3L && is.symbol(x[[1L]]) && as.character(x[[1L]]) %in% c("::", ":::")
}

# Check if an expression is a simple call like `foo(bar)` or `pkg::foo(bar)`
# This rules out anonymous function call like `(function(x) x + 1)(bar)`
is_simple_call <- function(x) {
    is.call(x) && (is.symbol(x[[1L]]) || is_ns_call(x[[1]]))
}

# We should handle base function specially as users may use base::fun form
# The reason that we only take care of `base` (not `utils`) is that only `base` calls can generate symbols
# Check if the lang is in base::fun form
is_base_call <- function(x) {
    is_ns_call(x) && as.character(x[[2L]]) == "base"
}

# Handle `base` function specically by removing the `base::` prefix
fun_string <- function(x) {
    if (is_base_call(x)) as.character(x[[3L]]) else deparse1(x)
}

# to see the pos/env/assign.env of assigning functions is set or not
# if unset, it means using the default value, which is top-level
# if set, we should compare to a vector of known "top-level" candidates
is_top_level <- function(arg_env, ...) {
    if (is.null(arg_env)) return(TRUE)
    default <- list(
        quote(parent.frame(1)), quote(parent.frame(1L)),
        quote(environment()),
        quote(.GlobalEnv), quote(globalenv())
    )
    extra <- substitute(list(...))[-1L]
    top_level_envs <- c(default, as.list(extra))
    any(vapply(top_level_envs, identical, x = arg_env, FUN.VALUE = logical(1L)))
}

null_function <- utils::removeSource(local(function() NULL, baseenv()))
any_args_function <- utils::removeSource(local(function(...) NULL, baseenv()))

# Assignment chains share their final value. Only literal targets bind names
# here; replacement calls and expressions inside the value have separate scope.
assignment_chain <- function(expr) {
    targets <- character()
    quoted <- character()
    repeat {
        if (length(expr) != 3L || identical(expr[[3L]], quote(expr = ))) break
        target <- member_name(expr[[2L]])
        if (is.null(target) || is.na(target) || !nzchar(target)) break
        targets <- c(targets, target)
        if (is.character(expr[[2L]])) quoted <- c(quoted, target)
        expr <- expr[[3L]]
        if (!is.call(expr) || !(identical(expr[[1L]], quote(`<-`)) ||
                    identical(expr[[1L]], quote(`=`)))) break
    }
    if (length(targets)) list(targets = targets, value = expr, quoted = quoted)
}

parse_assignment <- function(expr, action) {
    chain <- assignment_chain(expr)
    if (is.null(chain)) return()
    if (length(chain$quoted)) action$update(quoted_bindings = chain$quoted)
    for (target in chain$targets) action$assign(symbol = target, value = chain$value)
    action$parse(chain$value)
}

noncallable_definitions <- function(definitions, names) {
    names[!vapply(definitions[names], function(def) identical(def$type, "function"), logical(1L))]
}

# These base functions force the listed arguments in the caller's environment.
# Order matters for tryCatch(), whose finally expression runs on exit.
base_wrapper_arguments <- list(
    system.time = "expr", try = "expr", tryCatch = c("expr", "finally"),
    withCallingHandlers = "expr", withRestarts = "expr", allowInterrupts = "expr",
    suspendInterrupts = "expr", suppressPackageStartupMessages = "expr",
    suppressMessages = "expr", suppressWarnings = "expr",
    force = "x", identity = "x", invisible = "x"
)

wrapper_argument_positions <- function(expr, name) {
    fn <- get(name, envir = baseenv(), inherits = FALSE)
    if (is.primitive(fn)) fn <- args(fn)
    positions <- as.list(expr)
    positions[-1L] <- seq_along(expr)[-1L]
    call <- tryCatch(match.call(fn, as.call(positions), expand.dots = FALSE), error = function(e) NULL)
    unlist(as.list(call)[intersect(base_wrapper_arguments[[name]], names(call))], use.names = TRUE)
}

parser_hooks <- list(
    "{" = function(expr, action) {
        children <- as.list(expr)[-1L]
        srcrefs <- attr(expr, "srcref")
        if (!is.null(srcrefs) && length(srcrefs) > 1) {
            # srcref[[1]] is for the opening brace, skip it
            for (i in seq_along(children)) {
                action$parse(children[[i]], srcrefs[[i + 1]])
            }
        } else {
            action$parse(children)
        }
    },
    "(" = function(expr, action) {
        action$parse(as.list(expr)[-1L])
    },
    "if" = function(expr, action) {
        children <- as.list(expr)[-1L]
        srcrefs <- attr(expr, "srcref")
        if (!is.null(srcrefs) && length(srcrefs) > 1) {
            # srcref[[1]] is for "if", skip it
            for (i in seq_along(children)) {
                action$parse(children[[i]], srcrefs[[i + 1]])
            }
        } else {
            action$parse(children)
        }
    },
    "for" = function(expr, action) {
        if (is.symbol(e <- expr[[2L]])) {
            action$update(nonfuncts = as.character(e))
        }
        action$parse(expr[[4L]])
    },
    "while" = function(expr, action) {
        children <- as.list(expr)[-1L]
        srcrefs <- attr(expr, "srcref")
        if (!is.null(srcrefs) && length(srcrefs) > 1) {
            # srcref[[1]] is for "while", skip it
            for (i in seq_along(children)) {
                action$parse(children[[i]], srcrefs[[i + 1]])
            }
        } else {
            action$parse(children)
        }
    },
    "repeat" = function(expr, action) {
        action$parse(expr[[2L]])
    },
    "<-" = parse_assignment,
    "=" = parse_assignment,
    "assign" = function(expr, action) {
        call <- match.call(base::assign, expr)
        if (is.character(call$x) && is_top_level(call$pos, -1L, -1) && is_top_level(call$envir)) {
            action$assign(symbol = call$x, value = call$value)
            action$parse(call$value)
        }
    },
    "delayedAssign" = function(expr, action) {
        call <- match.call(base::delayedAssign, expr)
        if (is.character(call$x) && is_top_level(call$assign.env)) {
            action$assign(symbol = call$x, value = call$value)
            action$parse(call$value)
        }
    },
    "makeActiveBinding" = function(expr, action) {
        call <- match.call(base::makeActiveBinding, expr)
        if (is.character(call$sym) && is_top_level(call$env)) {
            action$assign(symbol = call$sym, value = call$fun, type = "variable")
        }
    },
    "library" = function(expr, action) {
        call <- match.call(base::library, expr)
        if (!isTRUE(call$character.only)) {
            action$update(packages = as.character(call$package))
        }
    },
    "require" = function(expr, action) {
        call <- match.call(base::require, expr)
        if (!isTRUE(call$character.only)) {
            action$update(packages = as.character(call$package))
        }
    },
    "pacman::p_load" = function(expr, action) {
        fun <- if (requireNamespace("pacman", quietly = TRUE)) pacman::p_load else
            function(..., char, install = TRUE, update = getOption("pac_update"), character.only = FALSE) NULL
        call <- match.call(fun, expr, expand.dots = FALSE)
        if (!isTRUE(call$character.only)) {
            packages <- vapply(call[["..."]], as.character, character(1L))
            action$update(packages = packages)
        }
    }
)

# A project may install hooks that consult arbitrary external state.
standard_parser_hooks <- parser_hooks

parse_expr <- function(content, expr, env, srcref = attr(expr, "srcref")) {
    if (length(expr) == 0L || is.symbol(expr) || is.atomic(expr)) {
        return(env)
    }

    if (is.expression(expr)) {
        for (i in seq_along(expr)) {
            Recall(content, expr[[i]], env, srcref[[i]])
        }
    } else if (is.list(expr)) {
        for (i in seq_along(expr)) {
            e <- expr[[i]]
            if (missing(e)) next
            # Use the element's own srcref if available, otherwise inherit parent's
            e_srcref <- attr(e, "srcref")
            if (is.null(e_srcref)) e_srcref <- srcref
            Recall(content, e, env, e_srcref)
        }
    } else if (is_simple_call(expr)) {
        f <- fun_string(expr[[1L]])
        fun <- parser_hooks[[f]]
        if (!is.null(base_wrapper_arguments[[f]])) {
            for (i in wrapper_argument_positions(expr, f)) {
                if (is.call(expr[[i]])) parse_expr(content, expr[[i]], env, srcref)
            }
        } else if (is.function(fun)) {
            action <- list(
                update = function(...) {
                    updates <- list(...)
                    for (name in names(updates)) {
                        values <- updates[[name]]
                        values <- values[nzchar(values)]
                        if (length(values)) {
                            if (name == "nonfuncts") {
                                for (value in values) {
                                    if (!exists(value, envir = env$nonfuncts_seen,
                                            inherits = FALSE)) {
                                        env$nonfuncts$push(value)
                                        assign(value, TRUE, envir = env$nonfuncts_seen)
                                    }
                                }
                            } else {
                                env[[name]] <- union(env[[name]], values)
                            }
                        }
                    }
                },
                assign = function(symbol, value, type = get_expr_type(value)) {
                    if (!nzchar(symbol)) return(NULL)

                    env$objects$push(symbol)
                    if (!is.null(env$nested_by_position)) {
                        # An explicit type (e.g. makeActiveBinding) overrides the value.
                        rows <- if (missing(type)) outline_function_rows(value, env$nested_by_position)
                        if (length(rows) || !is.null(env$outline_store[[symbol]])) {
                            env$outline_store[[symbol]] <- rows
                        }
                    }

                    expr_range <- expr_range(srcref)
                    if (!exists(
                        symbol, envir = env$definitions_store,
                        inherits = FALSE)) {
                        env$definition_names$push(symbol)
                    }
                    assign(symbol, list(
                        name = symbol,
                        type = type,
                        range = expr_range
                    ), envir = env$definitions_store)

                    doc_line1 <- detect_comments(content, expr_range$start$line) + 1
                    if (doc_line1 <= expr_range$start$line) {
                        comment <- content[seq.int(doc_line1, expr_range$start$line)]
                        if (!exists(
                            symbol, envir = env$documentation_store,
                            inherits = FALSE)) {
                            env$documentation_names$push(symbol)
                        }
                        assign(symbol, comment, envir = env$documentation_store)
                    }

                    if (type == "function") {
                        env$functs$push(symbol)
                        fun <- null_function
                        formals(fun) <- value[[2L]]
                        if (!exists(
                            symbol, envir = env$functions_store,
                            inherits = FALSE)) {
                            env$function_names$push(symbol)
                        }
                        assign(symbol, utils::removeSource(fun), envir = env$functions_store)
                        assign(
                            symbol, get_signature(quote_completion_name(symbol), value),
                            envir = env$signatures_store)
                    } else {
                        env$nonfuncts$push(symbol)
                        assign(symbol, TRUE, envir = env$nonfuncts_seen)
                    }
                },
                parse = function(expr, srcref_override = NULL) {
                    if (!is.null(srcref_override)) {
                        parse_expr(content, expr, env, srcref_override)
                    } else {
                        parse_expr(content, expr, env, srcref)
                    }
                }
            )
            tryCatch(fun(expr, action), error = function(e) NULL)
        }
    }
    env
}

#' Parse a document
#'
#' Build the list of called packages, functions, variables, formals and
#' signatures in the document in order to add them to the current [Workspace].
#' Parse document content
#'
#' @importFrom digest digest
#' @noRd
normalize_parse_content <- function(content, is_rmarkdown = FALSE,
    parseable_only = TRUE) {
    if (is_rmarkdown) {
        content <- purl(content, parseable_only = parseable_only)
    }
    if (length(content) == 0) {
        content <- ""
    }
    # Parser columns must count Unicode code points and tabs at their physical
    # width. R can report byte columns for unmarked native-encoding strings.
    enc2utf8(gsub("\t", " ", content, fixed = TRUE))
}

get_content_hash <- function(content) {
    digest::digest(content, algo = "xxhash64")
}

# Keep the whitespace-only cache hit for unquoted code. A tab in a string,
# quoted name or special operator can affect a binding or a source() path.
parse_cache_content <- function(content, normalized = normalize_parse_content(content)) {
    if (identical(content, normalized) || !any(grepl("\t", content, fixed = TRUE))) return(normalized)
    noncomment <- !grepl("^[[:blank:]]*#", content)
    if (any(grepl("[`'\"%]", content[noncomment]))) enc2utf8(content) else normalized
}

parse_document <- function(uri, content, is_rmarkdown = FALSE,
    content_hash = NULL, include_xml = TRUE, attachment_exclusions = NULL, tree_gap = NULL,
    defer_documentation = FALSE, recovery_tree = tree_sitter_new, keep_package_candidates = FALSE) {
    # Provider indexes need R's token table even if the worker's startup
    # profile disabled parse data for ordinary user code.
    if (!isTRUE(getOption("keep.parse.data"))) {
        saved <- options(keep.parse.data = TRUE)
        on.exit(options(saved), add = TRUE)
    }
    if (is_rmarkdown) {
        regions <- parse_literate_regions(content)
        literate <- literate_provider_content(content, regions)
        original <- literate$original_content
        content <- literate$content
        incomplete_lines <- literate$incomplete_lines
        if (is.null(content_hash)) content_hash <- literate_parse_hash(literate$original_content, regions)
    } else {
        normalized <- normalize_parse_content(content)
        original <- parse_cache_content(content, normalized)
        content <- normalized
        incomplete_lines <- integer()
        if (is.null(content_hash)) content_hash <- get_content_hash(original)
    }

    env <- new.env(parent = .GlobalEnv)
    env$packages <- character()
    env$xml_data <- NULL
    env$xml_doc <- NULL
    env$content_hash <- content_hash
    # A source directive can remap every following srcref to a virtual file.
    env$has_line_directive <- !is_rmarkdown && any(startsWith(content, "#line"))
    env$parse_error <- FALSE
    env$inlay_hint_incomplete <- length(incomplete_lines) > 0L
    env$inlay_hint_incomplete_lines <- if (is_rmarkdown) literate$inlay_fallback_lines else integer()

    logger$info("parse_document: parsing", uri)
    # R stores partial parse data here even when parse() cannot return an expression.
    srcfile <- srcfilecopy("<text>", content)
    expr <- tryCatch(parse(text = content, srcfile = srcfile, keep.source = TRUE), error = identity)
    if (inherits(expr, "repeatedFormal") && !identical(original, content)) {
        template <- parse_tab_template(content, original, srcfile, expr)
        content <- template$content
        srcfile <- template$srcfile
        expr <- template$expr
    }
    recovery <- NULL
    if (inherits(expr, "error")) {
        recovery <- recover_partial_content(content, srcfile, expr,
            verify_member_prefix = !is_rmarkdown && !env$has_line_directive)
        expr <- recovery$expr
        incomplete_lines <- sort(unique(c(incomplete_lines, recovery$incomplete_lines)))
        env$parse_error <- TRUE
        env$inlay_hint_incomplete <- TRUE
        env$inlay_hint_incomplete_lines <- sort(unique(c(env$inlay_hint_incomplete_lines, recovery$inlay_fallback_lines)))
    } else if (env$has_line_directive) {
        expr <- parse_provider_projection(content, expr)
    }

    # Native queues append in constant time. Updating vectors bound to an
    # environment copies their whole capacity on every assignment.
    env$objects <- collections::queue()
    env$functs <- collections::queue()
    env$nonfuncts <- collections::queue()
    env$nonfuncts_seen <- new.env(hash = TRUE, parent = emptyenv())
    env$definitions_store <- new.env(hash = TRUE, parent = emptyenv())
    env$documentation_store <- new.env(hash = TRUE, parent = emptyenv())
    env$functions_store <- new.env(hash = TRUE, parent = emptyenv())
    env$outline_store <- new.env(hash = TRUE, parent = emptyenv())
    env$signatures_store <- new.env(hash = TRUE, parent = emptyenv())
    env$definition_names <- collections::queue()
    env$documentation_names <- collections::queue()
    env$function_names <- collections::queue()

    data <- if (is.null(recovery)) utils::getParseData(expr) else recovery$syntax
    value_source <- NULL
    projected <- if (is.null(recovery)) content else recovery$content
    if (!identical(original, content) && any(grepl("\t", original, fixed = TRUE))) {
        value_source <- original
        restored <- restore_tabbed_parse(expr, data, projected, original)
        expr <- restored$expr
        data <- restored$data
        if (length(restored$incomplete_lines)) {
            projected <- restored$content
            incomplete_lines <- sort(unique(c(incomplete_lines, restored$incomplete_lines)))
            env$inlay_hint_incomplete <- TRUE
            if (!is_rmarkdown) env$parse_error <- TRUE
        }
    }
    env$reference_tags <- if (env$parse_error || is_rmarkdown) FALSE else index_reference_tags(expr)
    env$syntax_data <- syntax_parse_data(data)
    assignments <- symbol_assignment_rows(data, env$syntax_data)
    env$nested_by_position <- outline_nested_functions(env$syntax_data, assignments)
    parse_expr(content, expr, env)
    names_vector <- function(queue) {
        if (queue$size()) unlist(queue$as_list(), use.names = FALSE)
        else character()
    }
    materialize <- function(store, names) {
        if (!names$size()) return(list())
        mget(names_vector(names), envir = store, inherits = FALSE)
    }
    env$objects <- names_vector(env$objects)
    env$functs <- names_vector(env$functs)
    env$nonfuncts <- names_vector(env$nonfuncts)
    env$definitions <- materialize(
        env$definitions_store, env$definition_names)
    comments <- materialize(env$documentation_store, env$documentation_names)
    if (defer_documentation) {
        env$documentation_comments <- comments
    } else {
        env$documentation <- lapply(comments, function(block) analysis_documentation(NULL, block))
    }
    env$functions <- materialize(
        env$functions_store, env$function_names)
    env$signatures <- materialize(
        env$signatures_store, env$function_names)
    rebound <- intersect(env$functs, env$nonfuncts)
    if (length(rebound)) {
        masked <- noncallable_definitions(env$definitions, rebound)
        env$functs <- env$functs[!env$functs %in% masked]
        env$nonfuncts <- env$nonfuncts[!env$nonfuncts %in% setdiff(rebound, masked)]
        env$functions[masked] <- NULL
        env$signatures[masked] <- NULL
    }
    env$outline_data <- outline_parse_data(env$syntax_data)
    env$outline_data$nested_functions <- as.list(env$outline_store, all.names = TRUE)
    rm(list = c(
        "nonfuncts_seen",
        "nested_by_position", "outline_store",
        "definitions_store", "documentation_store",
        "functions_store", "signatures_store",
        "definition_names", "documentation_names", "function_names"
    ), envir = env)

    if (keep_package_candidates) env$package_candidates <- env$packages
    env$packages <- basename(find.package(env$packages, quiet = TRUE))
    env$navigation_data <- navigation_parse_data(env$syntax_data)
    verified <- NULL
    if (length(incomplete_lines)) {
        first <- env$syntax_data$first_child[env$syntax_data$roots]
        if (any(env$syntax_data$token[first] == "'{'")) {
            blocks <- which(vapply(expr, member_head, logical(1L), "{"))
            braces <- expr[blocks]
            attr(braces, "srcref") <- attr(expr, "srcref")[blocks]
            verified <- top_level_statements(braces, incomplete_lines)
        }
    }
    # Cursor recovery also tracks unfinished member accesses and their package
    # hints. Keep its original source and bounded recovery on a syntax error.
    hints <- member_roxygen_type_index(content, env$syntax_data, uri = uri, value_source = value_source,
        parsed = if (!is_rmarkdown && !env$parse_error && is.null(value_source)) expr,
        barriers = c(incomplete_lines + 1L, if (is_rmarkdown) vapply(regions$cells, `[[`, integer(1L), "start_line")))
    hints <- member_type_hint_uri(member_merge_type_hints(if (is_rmarkdown) literate$type_hints else recovery$type_hints, hints), uri)
    env$member_data <- member_document_index(content, expr, data, recovery$incomplete_lines,
        defer_small_scopes = is_rmarkdown && length(incomplete_lines) > 0L, value_source = value_source,
        verified = verified, type_hints = hints,
        recovered_imports = if (!is.null(recovery)) member_projected_imports(expr, incomplete_lines, env$syntax_data),
        wrapper_syntax = env$syntax_data,
        verified_restart = if (identical(incomplete_lines, recovery$incomplete_lines)) recovery$member_restart,
        reuse_projection = !is.null(recovery) && !is_rmarkdown && !env$has_line_directive &&
            member_projection_reusable(content, recovery, expr, incomplete_lines, tree_gap, recovery_tree))
    env$member_data$hint_comments <- if (is_rmarkdown) literate$hint_comments else recovery$hint_comments
    env$member_data$damaged_type_blocks <- if (is_rmarkdown) literate$damaged_type_blocks else recovery$damaged_type_blocks
    if (is_rmarkdown && length(literate$member_packages)) {
        env$member_data$packages <- union(env$member_data$packages, literate$member_packages)
        env$member_data$hint_only_packages <- setdiff(env$member_data$hint_only_packages, literate$member_packages)
    }
    hint_names <- if (isTRUE(env$member_data$has_type_hints)) {
        types <- roxygen_declared_types(env$member_data$type_hints)
        setdiff(types[!grepl("::", types, fixed = TRUE)], c(member_builtin_hint_types, names(env$member_data$bindings)))
    }
    use_hint_imports <- length(hint_names) > 0L
    if (use_hint_imports) env$member_data$use_hint_imports <- TRUE
    namespace_imports <- member_namespace_imports(uri, use_hint_imports)
    env$member_data$document_package <- attr(namespace_imports, "package")
    if (length(namespace_imports)) {
        used <- member_syntax_names(expr)
        setters <- member_s7_intrinsics[endsWith(member_s7_intrinsics, "<-")]
        used <- union(used, setters[sub("<-$", "", setters) %in% used])
        imported <- member_import_bindings(namespace_imports, if (use_hint_imports) union(used, hint_names) else used)
        env$member_data$namespace_bindings <- imported
        packages <- vapply(imported, `[[`, "", "package")
        if (use_hint_imports || length(env$member_data$hint_only_packages)) {
            # Keep packages needed by executable code available when hints are off.
            ordinary <- setdiff(env$member_data$packages, env$member_data$hint_only_packages)
            from_code <- vapply(imported, function(x) any(x$names %in% used), logical(1L))
            env$member_data$hint_only_packages <- setdiff(union(env$member_data$hint_only_packages, packages),
                union(ordinary, packages[from_code]))
        }
        env$member_data$packages <- union(env$member_data$packages, packages)
        if (use_hint_imports) env$member_data$hint_import_packages <- unique(packages)
    }
    env$member_data$attachment_exclusions <- attachment_exclusions
    env$member_data$namespace_imports <- namespace_imports
    env$member_data$package_classes <- !is.null(env$member_data$document_package) &&
        (length(namespace_imports) > 0L || "S7" %in% env$member_data$packages || "S7" %in% env$packages)
    overlay <- !is.null(recovery) || (is_rmarkdown && length(literate$incomplete_lines) > 0L)
    class_imports <- if (use_hint_imports) member_namespace_imports(uri) else namespace_imports
    class_index <- new.env(hash = TRUE, parent = emptyenv())
    classes <- class_source_declarations(env$syntax_data, content, uri, incomplete_lines, class_imports, attachment_exclusions,
        navigation = env$navigation_data, class_index = class_index)
    env$definitions <- class_binding_definitions(env$definitions, classes, env)
    env$semantic_data <- semantic_parse_data(data, content, env$syntax_data, assignments,
        encode = !overlay, classes = classes)
    env$range_data <- range_provider_parse_data(data, content, env$syntax_data)
    if (length(incomplete_lines) || env$parse_error) {
        env$partial_incomplete_lines <- incomplete_lines
        if (is_rmarkdown) {
            rows <- incomplete_lines + 1L
            originals <- original[rows]
            env$literate_replacements <- restore_parse_tabs(projected[rows], originals,
                which(grepl("\t", originals, fixed = TRUE)))
        }
        env$partial_complete_roots <- partial_complete_roots(env$syntax_data, incomplete_lines, verified)
    }
    if (!is.null(recovery)) {
        partial_semantic <- semantic_parse_data(recovery$token_data, content,
            only_lines = recovery$incomplete_lines, encode = FALSE)
        env$semantic_data <- merge_partial_tokens(env$semantic_data, partial_semantic, recovery$incomplete_lines)
        partial_strings <- range_provider_strings(recovery$token_data)
        env$range_data$strings <- merge_partial_strings(env$range_data$strings, partial_strings, recovery$incomplete_lines)
    }
    if (is_rmarkdown && length(literate$incomplete_lines)) {
        env$semantic_data <- merge_partial_tokens(env$semantic_data, literate$partial_tokens, literate$incomplete_lines)
        env$range_data$strings <- merge_partial_strings(env$range_data$strings, literate$partial_strings, literate$incomplete_lines)
    }
    templates <- if (any(env$range_data$calls$name %in% names(glue_template_packages))) {
        glue_template_index(env$syntax_data, original)
    }
    partial <- if (!is.null(recovery)) partial_glue_template_index(recovery$token_data, original)
    fragments <- c(templates$fragments, partial$fragments)
    unmapped <- c(templates$unmapped, partial$unmapped)
    if (is_rmarkdown) {
        fragments <- c(fragments, literate$glue_fragments)
        unmapped <- c(unmapped, literate$unmapped_glue)
    }
    env$glue_templates <- glue_order_fragments(fragments, unmapped)
    # The same source can acquire different token kinds after NAMESPACE or
    # attachment rules change. Delta requests must distinguish those parses.
    if (length(attr(classes, "source_exports", exact = TRUE))) {
        env$semantic_result_id <- digest::digest(list(content_hash, env$semantic_data$encoded), algo = "xxhash64")
    }
    env$source_specs <- index_source_specs(expr)
    env$s4_declarations <- s4_declarations(expr, content, incomplete_lines)
    env$data_mask <- data_mask_index(env)
    masked <- env$data_mask$column
    # A column assignment such as DT[, v := 1] is also an assignment in
    # R's parse tree. Keep it out of subsequent lexical definition lookups.
    if (length(masked)) env$navigation_data <- navigation_exclude_masked(env$syntax_data, env$navigation_data, masked)
    env$completion_data <- completion_parse_data(data, env$syntax_data, masked)
    env$reference_index <- reference_parse_data(
        data, content, env$completion_data, uri, env$definitions, env$syntax_data, env$data_mask)
    # Indexed providers need no XML. Keep it out of worker snapshots and
    # materialize it from syntax only for class extraction or a legacy provider.
    env$xml_deferred <- !include_xml
    if (include_xml) env$xml_data <- syntax_xml(env$syntax_data)
    xml <- function() if (is.null(env$xml_data)) syntax_xml(env$syntax_data) else env$xml_data
    env$class_data <- tryCatch(class_parse_data(uri, content, xml(),
            env$syntax_data, env$definitions, class_index), error = function(e) NULL)
    env$class_data$declarations <- classes
    if (isTRUE(env$member_data$has_type_hints)) {
        dependencies <- member_type_hint_packages(env)
        env$member_data$type_hint_dependencies <- dependencies
        env$member_data$type_hint_packages <- unique(unlist(dependencies, use.names = FALSE))
        sites <- attr(hints, "occurrences", exact = TRUE)
        if (any(sites$advisory)) {
            explicit <- unique(sites$type[!sites$advisory_hint])
            env$member_data$advisory_only_types <- setdiff(names(dependencies), explicit)
            env$member_data$s3_hint_packages <- as.character(unique(unlist(dependencies[explicit], use.names = FALSE)))
        }
    }
    if (length(classes) || length(attributes(classes))) env$class_data$bytes <- sum(env$class_data$bytes, as.numeric(utils::object.size(classes)))
    # These original-id lookup tables are used only while constructing
    # worker indexes. Providers use the compact physical syntax tree.
    env$syntax_data[c("id_row", "id_first", "id_next", "id_function_scope", "scope_row",
            "parent", "first_child", "next_sibling", "function_scope", "top", "order")] <- NULL
    # IMPORTANT: Do NOT create xml_doc here - this function runs in a child process
    # and xml2 external pointers cannot be serialized across process boundaries.
    # Legacy providers materialize it lazily in the main process.

    env
}


normalize_package_request <- function(packages) {
    enc2utf8(unname(as.character(packages)))
}

# With only S3 dispatch enabled, advisory links never need a class model.
s3_document_hint_packages <- function(data) {
    if (is.null(data$s3_hint_packages)) data$type_hint_packages else data$s3_hint_packages
}

# Only enabled providers need models from documentation. Executable code
# always retains its namespaces, including packages also mentioned in prose.
roxygen_document_hint_packages <- function(data, members = isTRUE(lsp_settings$get("member_completion"))) {
    if (!roxygen_type_hints_enabled()) return(NULL)
    if (members && (is.null(data$s3_hint_packages) || isTRUE(lsp_settings$get("roxygen_advisory_type_hints")))) {
        return(data$type_hint_packages)
    }
    if (members || isTRUE(lsp_settings$get("s3_dispatch"))) s3_document_hint_packages(data)
}

roxygen_type_dependency_packages <- function(data, types) {
    if (length(data$advisory_only_types) && !isTRUE(lsp_settings$get("roxygen_advisory_type_hints"))) {
        types <- setdiff(types, data$advisory_only_types)
    }
    unique(unlist(data$type_hint_dependencies[types], use.names = FALSE))
}

member_request_namespaces <- function(data, namespaces = data$packages) {
    only <- data$hint_only_packages
    if (length(only)) {
        namespaces <- setdiff(namespaces, setdiff(only, roxygen_document_hint_packages(data)))
    }
    namespaces
}

member_package_request <- function(parse_data) {
    namespaces <- member_request_namespaces(parse_data$member_data)
    list(
        packages = normalize_package_request(parse_data$packages),
        namespace_packages = normalize_package_request(unique(namespaces))
    )
}


parse_callback <- function(self, uri, version, parse_data, source_content = NULL, cache = TRUE) {
    workspace <- self$get_workspace(uri)
    if (is.null(parse_data) || !workspace$documents$has(uri)) return(NULL)
    logger$info("parse_callback called:", list(uri = uri, version = version))
    doc <- workspace$documents$get(uri)
    if ((!is.null(version) && !identical(doc$version, version)) ||
            (!is.null(source_content) && !identical(doc$content, source_content))) {
        logger$info("parse_callback: discarded stale result", list(
            uri = uri,
            result_version = version,
            document_version = doc$version
        ))
        return(NULL)
    }

    if (isTRUE(parse_data$closed_cache_hit)) logger$info("Closed parse restored from disk:", uri)
    parse_data$version <- version
    doc$parse_failure <- NULL
    old_parse_data <- doc$parse_data
    if (is.null(old_parse_data)) old_parse_data <- doc$superseded_parse_data
    previous_packages <- doc$requested_packages
    if (is.null(previous_packages) && !is.null(old_parse_data) &&
            !isTRUE(old_parse_data$parse_error)) {
        previous_packages <- member_package_request(old_parse_data)
    }
    topology <- workspace$index$topology_revision
    workspace$update_parse_data(uri, parse_data)
    if (!is.null(workspace$index) && isTRUE(workspace$index$enabled) &&
            is.function(self$refresh_index_documents)) {
        self$refresh_index_documents(workspace, uri,
            refresh = isTRUE(doc$is_open) || is.null(workspace$index$package_root_for_uri(uri)) ||
                length(workspace$index$source_edges$get(index_canonical_uri(uri), character())) > 0L ||
                !identical(topology, workspace$index$topology_revision))
    }

    if (isTRUE(doc$pending_diagnostics)) {
        doc$pending_diagnostics <- FALSE
        schedule_diagnostics(
            self, uri, doc, delay = doc$diagnostics_delay)
    }

    # Cache parse results in the main process (child-process caches are not shared)
    if (cache && !is.null(parse_data$content_hash)) {
        cache_entry <- as.list(parse_data)
        cache_entry$closed_cache_hit <- NULL
        cache_entry$xml_doc <- NULL
        if (!is.null(cache_entry$navigation_data)) {
            cache_entry$navigation_data$cache <- new.env(hash = TRUE, parent = emptyenv())
        }
        for (name in c("document_symbols_cache", "folding_ranges_cache", "link_strings_cache",
                "linked_editing_cache", "colors_cache")) cache_entry[[name]] <- NULL
        # Local reference identities and cached flat symbols contain the URI.
        # Identical text in another file may share semantic tokens, but must
        # not reuse those document-specific provider results.
        cache_entry$cache_uri <- uri
        source_bytes <- sum(vapply(cache_entry$member_data$items, function(item) {
            if (is.null(item$source$bytes)) 0 else item$source$bytes
        }, numeric(1L)))
        if (!is.null(cache_entry$navigation_data$bytes)) {
            source_bytes <- source_bytes + cache_entry$navigation_data$bytes
        }
        if (!is.null(cache_entry$member_data$source_bytes)) {
            source_bytes <- source_bytes + cache_entry$member_data$source_bytes
        }
        if (!is.null(cache_entry$class_data$bytes)) {
            source_bytes <- source_bytes + cache_entry$class_data$bytes
        }
        if (inherits(workspace$parse_cache, "ByteLruCache")) {
            workspace$parse_cache$set(parse_data$content_hash, cache_entry, additional_bytes = source_bytes)
        } else {
            workspace$parse_cache$set(parse_data$content_hash, cache_entry)
        }
    }

    detected_packages <- member_package_request(parse_data)
    hint_packages_changed <- !isTRUE(lsp_settings$get("member_completion")) && isTRUE(lsp_settings$get("s3_dispatch")) &&
        roxygen_type_hints_enabled() && !identical(s3_document_hint_packages(old_parse_data$member_data), s3_document_hint_packages(parse_data$member_data))
    if (!isTRUE(parse_data$parse_error)) {
        requested_packages <- detected_packages
        if (is.null(previous_packages) || isTRUE(doc$member_refresh) || hint_packages_changed ||
                !identical(previous_packages, requested_packages)) {
            doc$requested_packages <- requested_packages
            # Shared resolution can complete synchronously from its cache.
            # Set explicit imports first so the expanded search path returned
            # by that callback is not overwritten afterward.
            loaded_packages <- requested_packages$packages
            changed <- !setequal(doc$loaded_packages, loaded_packages)
            doc$loaded_packages <- loaded_packages
            if (changed) workspace$update_loaded_packages()
            self$resolve_task_manager$add_task(
                uri,
                resolve_task(self, uri, doc, requested_packages$packages,
                    namespace_packages = requested_packages$namespace_packages)
            )
            doc$member_refresh <- FALSE
        } else if (is.null(doc$requested_packages)) {
            doc$requested_packages <- requested_packages
        }
    } else if (length(detected_packages$namespace_packages) ||
            length(setdiff(detected_packages$packages, previous_packages$packages))) {
        # A partial tree can confirm new imports and namespace receivers, but
        # cannot prove that a previously requested package is no longer used.
        requested_packages <- previous_packages
        if (is.null(requested_packages)) requested_packages <- list(
            packages = normalize_package_request(doc$loaded_packages), namespace_packages = character())
        requested_packages$packages <- normalize_package_request(union(
            requested_packages$packages, detected_packages$packages))
        requested_packages$namespace_packages <- normalize_package_request(union(
            requested_packages$namespace_packages, detected_packages$namespace_packages))
        if (!identical(doc$requested_packages, requested_packages) || isTRUE(doc$member_refresh) || hint_packages_changed) {
            doc$requested_packages <- requested_packages
            self$resolve_task_manager$add_task(uri,
                resolve_task(self, uri, doc, requested_packages$packages,
                    namespace_packages = requested_packages$namespace_packages))
            doc$member_refresh <- FALSE
        }
    }

    if (isTRUE(doc$s3_hint_worker) && !identical(old_parse_data$member_data$content_key, parse_data$member_data$content_key)) {
        s3_wake_hint_dependents(self, workspace, uri, recheck = TRUE)
    }
    if (is.function(self$queue_pending_replies)) {
        self$queue_pending_replies(uri)
    } else {
        drain_pending_replies(self, uri, version)
    }
    invisible(NULL)
}

#' Serve a bounded round of pending providers, rotating between methods
#' @noRd
drain_pending_replies <- function(self, uri, version, max_replies = Inf, first = 1L) {
    queues <- self$pending_replies$get(uri, NULL)
    n <- length(queues)
    processed <- 0L
    if (!n) return(list(processed = processed, ready = FALSE, first = 1L))
    eligible <- function(queue, method) {
        if (!queue$size()) return(FALSE)
        item <- queue$peek()
        if (!is.null(version) && !is.null(item$version) && item$version > version) return(FALSE)
        # Retry an extension's source-only query as soon as its parse is ready.
        # If it declines, the normal handler can then wait for package metadata.
        if (isTRUE(item$extension_parse_only) && !is.null(document)) {
            return(identical(document$version, document$parse_data$version))
        }
        if (identical(method, "textDocument/documentHighlight") && identical(item$version, document$version) &&
                !highlight_parse_current(document)) return(FALSE)
        if (!is.null(item$selection_task) && identical(item$version, document$version) &&
                !identical(document$version, document$parse_data$version)) return(FALSE)
        if (length(item$helpers) && identical(item$version, version)) {
            index <- self$get_workspace(uri)$index
            if (isTRUE(index$enabled) && index$helpers_pending(item$helpers)) return(FALSE)
        }
        if (!is.null(document) && identical(item$version, document$version) &&
                method %in% c("textDocument/completion", "textDocument/hover", "textDocument/signatureHelp", "textDocument/definition")) {
            point <- document$from_lsp_position(item$params$position)
            opener <- identical(method, "textDocument/completion") && identical(item$params$context$triggerCharacter, "{")
            if (glue_request_pending(document, point, opener)) return(FALSE)
            workspace <- self$get_workspace(uri)
            context <- glue_cursor_context(document, point, workspace)
            if (!is.null(context)) return(!glue_request_waiting(self, uri, workspace, context, method, item$id))
        }
        if (method %in% c("textDocument/typeDefinition", "textDocument/implementation") && !is.null(document) &&
                identical(item$version, document$version)) {
            point <- document$from_lsp_position(item$params$position)
            return(!class_navigation_waiting(self, self$get_workspace(uri), document, point, method, item$id))
        }
        if (identical(method, "textDocument/definition") && !is.null(document) &&
                identical(item$version, document$version)) {
            point <- document$from_lsp_position(item$params$position)
            return(identical(document$version, document$parse_data$version) &&
                    !index_context_waiting(self, self$get_workspace(uri), document, point, hover = TRUE) &&
                    !member_metadata_waiting(self, uri, document, point, request_id = item$id))
        }
        if (!is.null(document) && identical(item$version, document$version) &&
                method %in% c("textDocument/completion", "textDocument/hover", "textDocument/signatureHelp")) {
            point <- document$from_lsp_position(item$params$position)
            call <- if (identical(method, "textDocument/signatureHelp")) {
                document$detect_call(point, signature = TRUE)
            } else {
                NULL
            }
            if (index_context_waiting(self, self$get_workspace(uri), document, point,
                    hover = identical(method, "textDocument/hover"), call = call)) return(FALSE)
            if (member_metadata_waiting(self, uri, document, point, request_id = item$id, inherited_only = identical(method, "textDocument/hover"),
                    call = if (is.null(call)) document$detect_call(point) else call)) return(FALSE)
            if (s3_metadata_waiting(self, uri, document, point,
                    hover = identical(method, "textDocument/hover"), call = call, request_id = item$id)) return(FALSE)
        }
        TRUE
    }
    repeat {
        workspace <- if (is.function(self$get_workspace)) self$get_workspace(uri)
        document <- if (!is.null(workspace)) workspace$documents$get(uri, NULL)
        readiness <- lapply(names(queues), function(method) {
            tryCatchStack(eligible(queues[[method]], method), error = identity)
        })
        ready <- vapply(readiness, function(result) inherits(result, "error") || isTRUE(result), logical(1L))
        available <- which(ready)
        if (!length(available) || processed >= max_replies) break
        after <- available[available >= first]
        selected <- if (length(after)) after[[1L]] else available[[1L]]
        item <- queues[[selected]]$pop()
        if (!is.null(item$selection_task)) self$parse_task_manager$cancel(item$selection_task)
        s3_forget_hint_waiters(workspace, uri, item$id)
        first <- selected %% n + 1L
        if (inherits(readiness[[selected]], "error")) {
            self$deliver(ResponseErrorMessage$new(item$id, "InternalError", to_string(readiness[[selected]])))
        } else if (!is.null(version) && !is.null(item$version) && item$version < version) {
            self$deliver(ResponseErrorMessage$new(item$id, "RequestCancelled",
                    "Request superseded by a newer parse result"))
        } else {
            method <- names(queues)[[selected]]
            tryCatchStack({
                if (method %in% c("textDocument/completion", "textDocument/hover", "textDocument/signatureHelp", "textDocument/documentHighlight") &&
                        isTRUE(workspace$index$package_documents %in% c("catalog", "loading")) &&
                        is.function(self$handle_request)) {
                    # The new parse may name a closed source (e.g. an R6
                    # owner). Re-evaluate admission with this version.
                    self$handle_request(Request$new(item$id, method, item$params))
                } else {
                    self$request_handlers[[method]](self, item$id, item$params)
                }
            }, error = function(e) {
                self$deliver(ResponseErrorMessage$new(item$id, "InternalError", to_string(e)))
            })
        }
        processed <- processed + 1L
    }
    list(processed = processed, ready = any(ready), first = first)
}

#' Prepare a parse for the current document version
#' @inheritParams server-objects
#' @param self (`LanguageServer`) Server receiving the parse result.
#' @returns (`Task | NULL`) The parse task, or `NULL` when an existing parse was reused.
#' @noRd
parse_task <- function(self, uri, document, delay = 0, retry = TRUE) {
    version <- document$version
    source_content <- document$content
    document$parse_generation <- document$parse_generation + 1L
    document$parse_failure <- NULL
    generation <- document$parse_generation
    was_open <- document$is_open
    if (!is.null(document$parse_data) &&
            identical(version, document$parse_data$version) &&
            identical(source_content, document$parsed_content)) {
        # Saving unchanged content still refreshes diagnostics and package
        # metadata, but must not reparse a buffer evicted from the LRU cache.
        parse_callback(self, uri, version, document$parse_data, source_content, cache = FALSE)
        return(NULL)
    }
    if (document$is_rmarkdown) {
        content <- document$content
        source <- parse_cache_content(literate_r_content(content, document$regions))
        content_hash <- literate_parse_hash(source, document$regions)
    } else {
        content <- document$content
        content_hash <- get_content_hash(parse_cache_content(content))
    }

    # Check cache in the main process before spawning a child task
    workspace <- self$get_workspace(uri)
    index <- workspace$index
    index_key <- if (!is.null(index)) index$diagnostics_generation(uri)$index
    current <- function() {
        identical(self$get_workspace(uri), workspace) &&
            identical(workspace$index, index) &&
            (is.null(index) || identical(index$diagnostics_generation(uri)$index, index_key)) &&
            identical(workspace$documents$get(uri, NULL), document) &&
            identical(document$parse_generation, generation) &&
            identical(document$is_open, was_open) &&
            identical(document$version, version) && identical(document$content, source_content)
    }
    if (!is.null(index) && index$parse_failed(uri)) {
        index$await_parse(uri, cacheable = !isTRUE(document$is_open))
    }
    if (workspace$parse_cache$has(content_hash)) {
        cached_entry <- workspace$parse_cache$get(content_hash)
        if (identical(cached_entry$cache_uri, uri) &&
                identical(cached_entry$member_data$attachment_exclusions, document$attachment_exclusions) &&
                identical(cached_entry$member_data$namespace_imports,
                    member_namespace_imports(uri, isTRUE(cached_entry$member_data$use_hint_imports))) &&
                class_s7_exports_current(cached_entry$class_data$declarations)) {
            logger$info("parse_task: cache hit for", uri)
            cached_env <- list2env(cached_entry, parent = .GlobalEnv)
            if (!is.null(cached_env$navigation_data)) {
                cached_env$navigation_data$cache <- new.env(hash = TRUE, parent = emptyenv())
            }
            # get() already refreshed recency. Rebuilding and sizing the same
            # snapshot would repeat worker-result work on the request loop.
            parse_callback(self, uri, version, cached_env, source_content, cache = FALSE)
            return(NULL)
        }
    }

    args <- list(uri = uri, content = content, is_rmarkdown = document$is_rmarkdown,
        content_hash = content_hash, include_xml = FALSE, attachment_exclusions = document$attachment_exclusions,
        tree_gap = if (!document$is_rmarkdown && !is.null(document$tree_cache)) document_tree_edit_gap(document),
        defer_documentation = !was_open)
    cache_path <- closed_parse_cache_path(index, uri, was_open, document$is_rmarkdown)
    if (!is.null(cache_path)) args$cache_path <- cache_path
    task <- create_task(
        target = if (is.null(cache_path)) package_call(parse_document) else package_call(parse_closed_document),
        args = args,
        callback = function(result) parse_callback(self, uri, version, result, source_content),
        error = function(e) {
            logger$info("parse_task:", e)
            if (!current()) return(invisible(NULL))
            if (retry) {
                # TaskManager removes the running entry after this callback.
                # Replacing it here would cancel the task completing now.
                self$queue_parse_retry(uri, function() {
                    if (current()) self$parse_task_manager$add_task(uri,
                        parse_task(self, uri, document, retry = FALSE))
                })
            } else {
                document$parse_failure <- list(version = version,
                    message = paste("Document parsing failed:", conditionMessage(e)))
                fail_pending_replies(self, uri, version)
                if (!is.null(index)) {
                    index$fail_parse(uri)
                    self$refresh_index_documents(workspace)
                }
            }
        },
        delay = delay
    )
    if (inherits(task, "Task")) task$background_parse <- !isTRUE(was_open)
    task
}

#' @inheritParams server-objects
#' @noRd
reply_parse_failure <- function(self, id, document) {
    failure <- document$parse_failure
    if (is.null(failure) || !identical(failure$version, document$version)) return(FALSE)
    self$deliver(ResponseErrorMessage$new(id, "InternalError", failure$message))
    TRUE
}

fail_pending_replies <- function(self, uri, version) {
    workspace <- self$get_workspace(uri)
    document <- workspace$documents$get(uri)
    for (queue in self$pending_replies$get(uri, NULL)) {
        retained <- list()
        while (queue$size()) {
            item <- queue$pop()
            if (!is.null(item$version) && !is.null(version) && item$version > version) {
                retained[[length(retained) + 1L]] <- item
            } else if (!is.null(item$version) && !is.null(version) && item$version < version) {
                if (!is.null(item$selection_task)) self$parse_task_manager$cancel(item$selection_task)
                s3_forget_hint_waiters(workspace, uri, item$id)
                self$deliver(ResponseErrorMessage$new(item$id, "RequestCancelled",
                        "Request superseded by a newer parse result"))
            } else {
                if (!is.null(item$selection_task)) self$parse_task_manager$cancel(item$selection_task)
                s3_forget_hint_waiters(workspace, uri, item$id)
                reply_parse_failure(self, item$id, document)
            }
        }
        for (item in retained) queue$push(item)
    }
    invisible(NULL)
}

resolve_callback <- function(self, uri, version, packages) {
    # Version changes or a metadata-application error must not strand requests
    # after TaskManager removes the completed resolve task.
    on.exit(s3_queue_ready(self, uri), add = TRUE)
    workspace <- self$get_workspace(uri)
    if (!workspace$documents$has(uri)) return(NULL)
    doc <- workspace$documents$get(uri)
    if (!identical(doc$version, version) &&
            !(is.list(packages) && !is.null(packages$requested) &&
                identical(doc$requested_packages, packages$requested))) return(NULL)
    if (is.list(packages) && !is.null(packages$members)) {
        # Background workspace files also prepare metadata. Prefer packages
        # requested by open documents when those results compete for space.
        open_documents <- Filter(function(document) isTRUE(document$is_open), workspace$documents$values())
        protect <- unique(unlist(lapply(open_documents, function(document) {
            c(document$requested_packages$packages, document$requested_packages$namespace_packages)
        }), use.names = FALSE))
        protect <- union(protect, workspace$startup_member_packages)
        for (package in names(packages$members)) {
            snapshot <- packages$members[[package]]
            if (inherits(workspace$member_metadata, "MemberMetadataCache")) {
                previous <- workspace$member_metadata$catalog(package)
                if (isTRUE(nzchar(snapshot$generation)) && identical(previous$generation, snapshot$generation)) next
                workspace$member_metadata$set(package, snapshot, protect = protect)
                next
            }
            index <- member_index_thaw(snapshot)
            if (!is.null(index)) {
                if (inherits(workspace$member_metadata, c("ByteLruCache", "MemberMetadataCache"))) {
                    workspace$member_metadata$set(package, as.list(index), protect = protect)
                } else {
                    workspace$member_metadata$set(package, as.list(index))
                }
            }
        }
        if (!is.null(packages$s3) && !is.null(workspace$s3_metadata)) {
            for (package in names(packages$s3)) workspace$s3_metadata$set(package, packages$s3[[package]], protect)
        }
        if (identical(doc$requested_packages$packages, packages$requested$packages) &&
                !identical(doc$attachment_exclusions, packages$attachment_exclusions)) {
            doc$attachment_exclusions <- packages$attachment_exclusions
            if (is.function(self$text_sync)) self$text_sync(uri, doc, parse = TRUE)
        }
        packages <- packages$packages
    }
    logger$info("resolve_callback called:", list(uri = uri, version = version))
    workspace$load_packages(packages)
    doc <- workspace$documents$get(uri)
    doc$loaded_packages <- packages
    workspace$update_loaded_packages()
}

#' @inheritParams server-objects
#' @noRd
member_task_request <- function(workspace, document, packages, namespace_packages) {
    list(workspace = workspace, document = document,
        packages = normalize_package_request(packages),
        namespace_packages = normalize_package_request(namespace_packages),
        requested = document$requested_packages, lib_paths = .libPaths(),
        cache_dir = package_metadata_cache_root())
}

#' Prepare a worker task to load package member information for a document
#' @inheritParams server-objects
#' @param self (`LanguageServer`) Server managing the member lookup.
#' @returns (`Task`) The member lookup task for the scheduler.
#' @noRd
resolve_member_task <- function(self, uri, document, packages, namespace_packages, force_refresh = FALSE,
    resolution_request = NULL, member_packages = NULL) {
    workspace <- self$get_workspace(uri)
    state <- new.env(parent = emptyenv())
    state$request <- member_task_request(workspace, document, packages, namespace_packages)
    if (!is.null(member_packages)) state$request$member_packages <- member_packages
    state$refresh_pending <- FALSE
    metadata <- workspace$member_metadata
    known <- list()
    shared <- inherits(self$member_task_manager, "SharedTaskManager")
    # A shared result must include unchanged models too: another document or
    # workspace may not have the catalogs that this workspace already knows.
    if (!shared && !is.null(metadata)) {
        for (package in metadata$keys()) {
            catalog <- if (is.function(metadata$catalog)) metadata$catalog(package) else metadata$get(package)
            if (is.null(catalog$error) && !is.null(catalog$identity) &&
                    ((!isTRUE(catalog$dataset_only) && is.null(catalog$preparation_error)) || member_bounded_s7_snapshot(catalog))) {
                known[package] <- list(catalog$identity)
            }
        }
    }
    requested <- document$requested_packages
    version <- document$version
    current <- function() {
        manager <- self$member_task_manager
        active <- if (is.function(manager$get_task)) manager$get_task(uri) else NULL
        hinted <- length(member_packages) && roxygen_type_hints_enabled() && isTRUE(lsp_settings$get("s3_dispatch")) &&
            identical(s3_document_hint_packages(document$parse_data$member_data), member_packages)
        (isTRUE(lsp_settings$get("member_completion")) || hinted) &&
            (!is.function(manager$get_task) || identical(active$context, state)) &&
            identical(.libPaths(), state$request$lib_paths) &&
            identical(self$get_workspace(uri), workspace) &&
            identical(workspace$documents$get(uri, NULL), document) &&
            identical(document$requested_packages, requested)
    }
    refresh <- function() {
        if (!isTRUE(state$refresh_pending) || !current()) return(invisible(NULL))
        state$refresh_pending <- FALSE
        self$member_task_manager$add_task(uri,
            resolve_member_task(self, uri, document, packages, namespace_packages,
                force_refresh = TRUE, member_packages = member_packages))
        invisible(NULL)
    }
    settled <- function() {
        refresh()
        # Shared delivery has a post-removal callback. An isolated worker is
        # still marked running during its final callback, even on failure.
        if (is.null(sharing) && current()) s3_wake_hint_dependents(self, workspace, uri, forget = TRUE)
        s3_queue_ready(self, uri)
    }
    callback <- function(result) {
        on.exit(settled(), add = TRUE)
        if (current()) resolve_callback(self, uri, version, result)
    }
    error <- function(e) {
        on.exit(settled(), add = TRUE)
        logger$info("member metadata task:", e)
    }
    if (shared && is.null(resolution_request)) {
        resolution_request <- package_resolution_request(packages, namespace_packages, TRUE, FALSE, member_packages = member_packages)
    }
    sharing <- if (shared) package_task_sharing(self, uri, document, resolution_request, callback, error,
        refresh = isTRUE(force_refresh) || isTRUE(document$member_refresh))
    task <- create_task(
        target = package_call(member_resolve_packages),
        args = list(pkgs = packages, lib_paths = state$request$lib_paths, namespace_packages = namespace_packages,
            prepare = TRUE, prepare_s3 = FALSE, known_members = known, cache_dir = state$request$cache_dir,
            member_packages = member_packages,
            report_cache = isTRUE(lsp_settings$get("debug")) || isTRUE(lsp_settings$get("trace"))),
        callback = function(result) {
            if (!is.null(result$cache_observations)) {
                # Log once per finished worker before sharing with subscribers.
                logger$info("Member metadata cache outcomes:", result$cache_observations)
                result$cache_observations <- NULL
            }
            if (is.null(sharing)) callback(result) else sharing$complete(result)
        },
        error = function(e) {
            if (is.null(sharing)) error(e) else sharing$fail(e)
        },
        profiles = FALSE
    )
    task$context <- state
    task$sharing <- sharing
    task
}

#' Prepare a worker task to resolve a document's package information
#' @inheritParams server-objects
#' @param self (`LanguageServer`) Server managing package resolution.
#' @returns (`Task | NULL`) The resolution task, or `NULL` when no package information needs resolving.
#' @noRd
resolve_task <- function(self, uri, document, packages, delay = 0, namespace_packages = character()) {
    split_members <- !is.null(self$member_task_manager)
    package_requests <- length(packages) > 0L || length(namespace_packages) > 0L
    prepare_s3 <- isTRUE(lsp_settings$get("s3_dispatch"))
    members_enabled <- isTRUE(lsp_settings$get("member_completion"))
    hinted <- roxygen_document_hint_packages(document$parse_data$member_data, members_enabled)
    member_packages <- if (!members_enabled && prepare_s3 && roxygen_type_hints_enabled()) hinted
    prepare_members <- package_requests && (members_enabled || length(member_packages) > 0L)
    if (prepare_members && length(hinted)) {
        workspace <- self$get_workspace(uri)
        if (is.null(workspace$s3_hint_workers)) workspace$s3_hint_workers <- collections::dict()
        if (!workspace$s3_hint_workers$has(uri)) workspace$s3_hint_workers$set(uri, list())
        document$s3_hint_worker <- TRUE
    } else if (isTRUE(document$s3_hint_worker)) {
        s3_wake_hint_dependents(self, self$get_workspace(uri), uri, forget = TRUE)
    }
    if (split_members && !prepare_members) {
        self$member_task_manager$cancel(uri)
    }
    if (!package_requests) {
        # Repair failed startup catalogs asynchronously for an open source
        # document, without resolving every background workspace file.
        if (!prepare_s3 || !isTRUE(document$is_open)) return(NULL)
        metadata <- self$get_workspace(uri)$s3_metadata
        missing <- vapply(startup_packages, function(package) {
            catalog <- metadata$catalog(package)
            is.null(catalog) || !is.null(catalog$error)
        }, logical(1L))
        if (!any(missing)) return(NULL)
    }
    version <- document$version
    shared_members <- prepare_members && inherits(self$member_task_manager, "SharedTaskManager")
    shared_resolve <- inherits(self$resolve_task_manager, "SharedTaskManager")
    installations <- if (shared_members || shared_resolve) {
        package_resolution_installations(unique(c(startup_packages, packages, namespace_packages)), .libPaths())
    }
    member_request <- if (shared_members) {
        package_resolution_request(packages, namespace_packages, TRUE, FALSE, installations = installations,
            member_packages = member_packages)
    }
    # Neither worker depends on the other's result. In particular, an S3
    # timeout must not prevent member models from being prepared and applied.
    if (split_members && prepare_members) {
        manager <- self$member_task_manager
        previous <- if (is.function(manager$get_task)) manager$get_task(uri) else NULL
        request <- member_task_request(self$get_workspace(uri), document, packages, namespace_packages)
        if (!is.null(member_packages)) request$member_packages <- member_packages
        # Incomplete fingerprints use isolated per-document workers. Their
        # existing context checks still permit queued promotion and one
        # followup after running preparation, without cross-document reuse.
        same_installation <- !inherits(manager, "SharedTaskManager") ||
            (is.null(previous$sharing) && !isTRUE(member_request$installations$complete)) ||
            identical(previous$sharing$key, digest::digest(member_request, algo = "xxhash64"))
        if (same_installation && is.environment(previous$context) && identical(previous$context$request, request)) {
            # A queued worker already sees the latest package installation.
            # Running work finishes once, then one fresh worker validates all
            # saves received during preparation without repeating that work.
            if (is.null(previous$execution_started_at)) {
                if (shared_members && isTRUE(document$member_refresh)) manager$promote(uri, refresh = TRUE)
                else if (is.function(manager$promote)) manager$promote(uri)
            } else {
                previous$context$refresh_pending <- TRUE
            }
        } else {
            manager$add_task(uri,
                resolve_member_task(self, uri, document, packages, namespace_packages,
                    resolution_request = member_request, member_packages = member_packages))
        }
    }
    settle_combined <- function() {
        if (split_members || !is.null(sharing) || !isTRUE(document$s3_hint_worker)) return(invisible(NULL))
        manager <- self$resolve_task_manager
        active <- if (is.function(manager$get_task)) manager$get_task(uri)
        if (is.null(active) || identical(active, task)) {
            s3_wake_hint_dependents(self, self$get_workspace(uri), uri, forget = TRUE)
        }
    }
    # S3 loads every startup namespace first, regardless of the attached
    # search path. Explicit startup qualifiers cannot change its registry
    # context. Member workers model the requested names themselves and keep
    # their original request; preserve all attachment and other namespace order.
    resolve_namespaces <- namespace_packages
    if (shared_resolve && isTRUE(installations$complete) && prepare_s3 && (split_members || !prepare_members)) {
        resolve_namespaces <- setdiff(namespace_packages, startup_packages)
    }
    callback <- function(result) {
        on.exit(settle_combined(), add = TRUE)
        if (!identical(resolve_namespaces, namespace_packages) && is.list(result) && is.list(result$requested)) {
            result$requested$namespace_packages <- normalize_package_request(unique(namespace_packages))
        }
        resolve_callback(self, uri, version, result)
    }
    error <- function(e) {
        on.exit(settle_combined(), add = TRUE)
        on.exit(s3_queue_ready(self, uri), add = TRUE)
        logger$info("resolve_task:", e)
        workspace <- self$get_workspace(uri)
        for (package in unique(c(startup_packages, packages, namespace_packages))) workspace$s3_metadata$set(package,
            list(schema = 1L, package = package, generation = "", functions = list(), objects = list(), methods = list(), dependencies = character(), error = conditionMessage(e)))
    }
    sharing <- if (shared_resolve) package_task_sharing(self, uri, document,
        package_resolution_request(packages, resolve_namespaces, prepare_members && !split_members, prepare_s3,
            installations = installations, member_packages = if (!split_members) member_packages),
        callback, error, refresh = isTRUE(document$member_refresh))
    task <- create_task(
        target = package_call(member_resolve_packages),
        args = list(pkgs = packages, lib_paths = .libPaths(), namespace_packages = resolve_namespaces,
            prepare = prepare_members && !split_members,
            prepare_s3 = prepare_s3, cache_dir = package_metadata_cache_root(),
            member_packages = if (!split_members) member_packages),
        callback = function(result) {
            if (is.null(sharing)) callback(result) else sharing$complete(result)
        },
        error = function(e) {
            if (is.null(sharing)) error(e) else sharing$fail(e)
        },
        delay = delay,
        profiles = FALSE
    )
    task$sharing <- sharing
    task
}
