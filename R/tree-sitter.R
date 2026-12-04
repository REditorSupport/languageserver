# tree-sitter points use zero-based rows and UTF-8 byte columns. The document
# has already converted editor UTF-16 columns to code points.
tree_byte_point <- function(point, line, cache = NULL) {
    col <- as.integer(point$col)
    byte <- if (is.na(col) || is.na(line)) NA_integer_ else {
        .Call("ls_position_columns", line, col, 2L, cache, PACKAGE = "languageserver")
    }
    if (is.null(byte)) byte <- nchar(enc2utf8(substr(line, 1L, col)), type = "bytes")
    as.integer(c(point$row, byte))
}

tree_sitter_new <- function(lines) {
    .Call("ls_tree_new", paste(lines, collapse = "\n"), PACKAGE = "languageserver")
}

# Interactive providers can wait for the normal parse worker. Check the bytes
# before joining the lines so large documents do not allocate a second copy.
tree_sitter_foreground_max_lines <- 65536L

tree_sitter_foreground <- function(lines) {
    limit <- 1048576L
    if (length(lines) > tree_sitter_foreground_max_lines) return(NULL)
    bytes <- sum(nchar(lines, type = "bytes", keepNA = FALSE), length(lines), -1.0)
    if (bytes > limit) return(NULL)
    .Call("ls_tree_new_bounded", paste(lines, collapse = "\n"), limit, 25L, PACKAGE = "languageserver")
}

tree_sitter_gap <- function(tree, row, top_level = FALSE) {
    if (is.null(tree)) return(FALSE)
    owner <- .Call("ls_tree_gap", tree, as.integer(row), PACKAGE = "languageserver")
    if (top_level) identical(owner, "program") else !is.null(owner)
}

tree_sitter_release <- function(trees) {
    for (tree in trees) .Call("ls_tree_release", tree, PACKAGE = "languageserver")
    invisible(NULL)
}

# Native state belongs to one open Document. In particular, a shallow clone
# used to inspect an earlier semantic snapshot must never edit the live tree.
#' @inheritParams server-objects
#' @noRd
document_tree_session <- function(document, row) {
    if (!isTRUE(document$is_open) || length(row) != 1L || is.na(row) ||
            row < 0L || row >= document$nline) return(NULL)
    first <- 0L
    if (document$is_rmarkdown) {
        cell <- literate_r_cell_at(document$regions, row)
        if (is.null(cell) || cell$body_end - cell$body_start + 1L > tree_sitter_foreground_max_lines) return(NULL)
        first <- cell$body_start - 1L
    } else if (document$nline > tree_sitter_foreground_max_lines) {
        return(NULL)
    }
    cache <- document$tree_cache
    if (!identical(cache$owner, document)) cache <- list(owner = document, trees = list())
    key <- as.character(first)
    tree <- cache$trees[[key]]
    if (is.null(tree)) {
        lines <- document$content
        if (document$is_rmarkdown) {
            lines <- lines[seq.int(cell$body_start, cell$body_end)]
            lines[cell$option_lines - first] <- ""
        }
        tree <- tree_sitter_foreground(lines)
        if (is.null(tree)) tree <- FALSE
        cache$trees[[key]] <- tree
        document$tree_cache <- cache
    }
    if (isFALSE(tree)) return(NULL)
    list(tree = tree, row = as.integer(row - first))
}

#' @inheritParams server-objects
#' @noRd
document_tree_access <- function(document, point) {
    session <- document_tree_session(document, point$row)
    if (is.null(session)) return(NULL)
    where <- tree_byte_point(list(row = session$row, col = point$col), document$line0(point$row), document$position_cache)
    .Call("ls_tree_cursor", session$tree, where, PACKAGE = "languageserver")
}

#' @inheritParams server-objects
#' @noRd
document_tree_gap <- function(document, row, top_level = FALSE) {
    session <- document_tree_session(document, row)
    !is.null(session) && tree_sitter_gap(session$tree, session$row, top_level)
}

# Only the row is sent to a worker, which checks it against the current R
# projection. Ordinary edits need no synchronous syntax query.
#' @inheritParams server-objects
#' @noRd
document_tree_edit_gap <- function(document) {
    row <- document$single_edit_line
    if (!is.null(row) && row >= 0L && row < document$nline && standalone_accessor_line(document$line0(row)) &&
            document_tree_gap(document, row)) row
}

tree_sitter_edit <- function(tree, edit, first) {
    offset <- c(first, 0L)
    .Call("ls_tree_edit", tree, edit$start - offset, edit$end - offset, edit$text,
        PACKAGE = "languageserver")
}

# The only changed text must be the right-hand identifier of a complete,
# standalone accessor. R's accepted token supplies its old role and extent.
# No string, declaration or enclosing scope can begin or end on that leaf.
#' @inheritParams server-objects
#' @noRd
tree_read_edit <- function(document, parsed, row) {
    text <- document$line0(row)
    if (!grepl("::|[$@]", text)) return(FALSE)
    session <- document_tree_session(document, row)
    if (is.null(session)) return(FALSE)
    span <- .Call("ls_tree_read_name", session$tree, session$row, PACKAGE = "languageserver")
    if (is.null(span)) return(FALSE)
    s <- parsed$syntax_data
    name_tokens <- c("SYMBOL", "SLOT")
    old <- navigation_token(parsed, row + 1L, span[[1L]] + 1L, prefer_start = name_tokens)
    if (!old || !s$token[[old]] %in% name_tokens || s$line1[[old]] != row + 1L ||
            s$col1[[old]] != span[[1L]] + 1L) return(FALSE)
    before <- substr(text, 1L, span[[1L]])
    name <- substr(text, span[[1L]] + 1L, span[[2L]])
    previous <- s$text[[old]]
    if (!identical(make.names(name), name) || startsWith(previous, "`") ||
            !identical(document$parsed_content[[row + 1L]], paste0(before, previous, substring(text, span[[2L]] + 1L)))) {
        return(FALSE)
    }
    list(row = row, col = code_point_to_unit(text, span[[1L]]), standalone = span[[3L]] == 1L,
        old_width = code_point_to_unit(previous, nchar(previous)), width = code_point_to_unit(name, nchar(name)))
}

# Reuse the accepted role only for a final semantic token whose source extent
# is otherwise unchanged. Punctuation after a number cannot shift another
# color, inline variable or semantic token on this line.
#' @inheritParams server-objects
#' @noRd
tree_plain_token_edit <- function(document, parsed, row) {
    data <- parsed$semantic_data
    if (!length(data$lines)) return(FALSE)
    rows <- range_line_indices(data$lines, row, row)
    if (!length(rows)) return(FALSE)
    i <- rows[[length(rows)]]
    type <- data$types[[i]]
    comment <- type == SemanticTokenTypes$comment
    if ((!comment && type != SemanticTokenTypes$number) || data$modifiers[[i]] != 0L) return(FALSE)

    previous <- document$parsed_content[[row + 1L]]
    current <- document$line0(row)
    col <- data$cols[[i]]
    start <- code_point_from_unit(previous, col)
    kind <- if (comment) "COMMENT" else "NUM_CONST"
    token <- navigation_token(parsed, row + 1L, start + 1L, prefer_start = kind)
    s <- parsed$syntax_data
    if (!token || s$token[[token]] != kind || s$line1[[token]] != row + 1L ||
            s$col1[[token]] != start + 1L || s$line2[[token]] != row + 1L) return(FALSE)
    old <- s$text[[token]]
    old_width <- data$lengths[[i]]
    if (code_point_to_unit(old, nchar(old)) != old_width ||
            !identical(substr(previous, start + 1L, s$col2[[token]]), old)) return(FALSE)
    session <- document_tree_session(document, row)
    if (is.null(session)) return(FALSE)
    point <- tree_byte_point(list(row = session$row, col = start), previous, document$position_cache)
    text <- .Call("ls_tree_plain_token", session$tree, point, PACKAGE = "languageserver")
    if (is.null(text) || !identical(current, paste0(substr(previous, 1L, start), text,
                substring(previous, s$col2[[token]] + 1L)))) return(FALSE)
    if (comment) {
        # Roxygen splits tags into semantic spans; line directives can remap
        # source references beyond the edited line.
        if (!startsWith(text, "#") || any(grepl("^#[[:blank:]]*('|line)", c(old, text)))) return(FALSE)
    } else {
        decimal <- "^([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]+)?$"
        suffix <- substring(previous, s$col2[[token]] + 1L)
        if (!all(grepl(decimal, c(old, text))) || nzchar(trimws(chartr(")]}", "   ", suffix)))) return(FALSE)
    }
    list(row = row, col = col, old_width = old_width,
        width = code_point_to_unit(text, nchar(text)), standalone = FALSE)
}

#' @inheritParams server-objects
#' @noRd
document_read_edit <- function(document, parsed) {
    row <- document$single_edit_line
    if (is.null(row) || !isTRUE(document$is_open) || !identical(parsed, document$parse_data) ||
            is.null(parsed$syntax_data) || isTRUE(parsed$parse_error) || isTRUE(parsed$has_line_directive)) return(NULL)
    if (is.null(document$read_edit)) {
        edit <- tree_read_edit(document, parsed, row)
        document$read_edit <- if (isFALSE(edit)) tree_plain_token_edit(document, parsed, row) else edit
        rekey_read_edit_caches(document, parsed, document$read_edit)
    }
    if (!isFALSE(document$read_edit)) document$read_edit
}

# Providers of literal and declaration ranges can use their accepted indexes
# after a proven read edit. Binding, dispatch and reference queries still use
# current_parse_data(), which requires an accepted semantic snapshot.
#' @inheritParams server-objects
#' @noRd
read_range_parse_data <- function(uri, workspace, document, standalone = FALSE) {
    parsed <- workspace$get_parse_data(uri)
    if (!is.null(parsed$version) && parsed$version != document$version) {
        edit <- document_read_edit(document, parsed)
        if (is.null(edit) || (standalone && !edit$standalone)) return(NULL)
    }
    parsed
}

# Reuse independent cells when insertions move their fences. A cell whose
# boundaries or projected option lines cannot be reconciled is rebuilt on its
# next query. The common single-line edit touches only the containing tree.
#' @inheritParams server-objects
#' @noRd
document_update_trees <- function(document, previous, edit, delta) {
    cache <- document$tree_cache
    if (!identical(cache$owner, document)) return(NULL)
    if (is.null(edit) || (!document$is_rmarkdown && document$nline > tree_sitter_foreground_max_lines)) {
        return(tree_sitter_release(cache$trees))
    }
    start <- edit$start[[1L]]
    end <- edit$end[[1L]]
    current <- document$regions
    if (!document$is_rmarkdown || (start == end && !delta && identical(previous, current))) {
        first <- 0L
        if (document$is_rmarkdown) {
            cell <- literate_r_cell_at(current, start)
            if (is.null(cell)) return(cache)
            first <- cell$body_start - 1L
        }
        key <- as.character(first)
        tree <- cache$trees[[key]]
        if (!is.null(tree) && !tree_sitter_edit(tree, edit, first)) {
            tree_sitter_release(list(tree))
            cache$trees[[key]] <- NULL
        }
        return(cache)
    }

    cell_map <- function(regions) {
        cells <- Filter(function(cell) cell$executable && identical(tolower(cell$engine), "r"), regions$cells)
        names(cells) <- vapply(cells, function(cell) as.character(cell$body_start - 1L), character(1L))
        cells
    }
    old_cells <- cell_map(previous)
    new_cells <- cell_map(current)
    retained <- list()
    keep <- logical(length(cache$trees))
    for (i in seq_along(cache$trees)) {
        key <- names(cache$trees)[[i]]
        old <- old_cells[[key]]
        first <- old$body_start - 1L
        last <- old$body_end - 1L
        new_first <- if (first > end) first + delta else first
        new_key <- as.character(new_first)
        cell <- new_cells[[new_key]]
        if (is.null(cell) || cell$body_end - cell$body_start + 1L > tree_sitter_foreground_max_lines) next

        # Convert the edit to one-based physical lines for option comparisons.
        options <- old$option_lines
        if (any(options > start & options <= end + 1L)) next
        options[options > end + 1L] <- options[options > end + 1L] + delta
        if (!identical(cell$option_lines, options)) next
        expected_end <- if (last < start) last else last + delta
        if (cell$body_end - 1L != expected_end) next

        tree <- cache$trees[[key]]
        if (last >= start && first <= end) {
            if (start < first || end > last || !tree_sitter_edit(tree, edit, first)) next
        }
        retained[[new_key]] <- tree
        keep[[i]] <- TRUE
    }
    tree_sitter_release(cache$trees[!keep])
    cache$trees <- retained
    cache
}
