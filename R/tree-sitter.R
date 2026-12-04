# tree-sitter points use zero-based rows and UTF-8 byte columns. The document
# has already converted editor UTF-16 columns to code points.
tree_byte_point <- function(point, line) {
    as.integer(c(point$row, nchar(enc2utf8(substr(line, 1L, point$col)), type = "bytes")))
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

document_tree_access <- function(document, point) {
    session <- document_tree_session(document, point$row)
    if (is.null(session)) return(NULL)
    where <- tree_byte_point(list(row = session$row, col = point$col), document$line0(point$row))
    .Call("ls_tree_cursor", session$tree, where, PACKAGE = "languageserver")
}

document_tree_gap <- function(document, row, top_level = FALSE) {
    session <- document_tree_session(document, row)
    !is.null(session) && tree_sitter_gap(session$tree, session$row, top_level)
}

# Only the row is sent to a worker, which checks it against the current R
# projection. Ordinary edits need no synchronous syntax query.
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

# Reuse independent cells when insertions move their fences. A cell whose
# boundaries or projected option lines cannot be reconciled is rebuilt on its
# next query. The common single-line edit touches only the containing tree.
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
