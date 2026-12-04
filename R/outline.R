#' Syntax-only facts shared by document outline providers
#' @noRd
outline_parse_data <- function(syntax) {
    comments <- syntax$order[syntax$token[syntax$order] == "COMMENT"]
    opening <- which(syntax$token %in% c("'('", "'['", "'{'", "LBB") &
            syntax$parent_row > 0L)
    closing <- which(syntax$token %in% c("')'", "']'", "'}'") &
            syntax$parent_row > 0L)
    # Two separate closing bracket tokens belong to the same [[ expression.
    first <- last <- integer(length(syntax$token))
    opening <- opening[order(syntax$order_rank[opening])]
    closing <- closing[order(syntax$order_rank[closing])]
    opening <- opening[!duplicated(syntax$parent_row[opening])]
    closing <- closing[!duplicated(syntax$parent_row[closing], fromLast = TRUE)]
    first[syntax$parent_row[opening]] <- opening
    last[syntax$parent_row[closing]] <- closing
    rows <- syntax$order[syntax$token[syntax$order] == "expr"]
    rows <- rows[first[rows] > 0L & last[rows] > 0L]
    rows <- rows[syntax$line1[rows] < syntax$line2[rows] &
            syntax$line1[first[rows]] < syntax$line1[last[rows]]]
    blocks <- list(syntax$line1[first[rows]], syntax$line1[last[rows]] - 1L)
    list(
        comments = list(text = syntax$text[comments],
            line = syntax$line1[comments], col = syntax$col1[comments]),
        blocks = blocks, block_index = outline_block_index(blocks)
    )
}

# Editing one standalone read leaves declarations, comments and blocks in
# place. Sections can end on this line, so recompute their ranges from the
# current text. Incomplete middle statements can affect recovery of a suffix.
#' @inheritParams server-objects
#' @noRd
outline_after_single_access <- function(document, parsed) {
    row <- document$single_edit_line
    if (is.null(row) || !isTRUE(document$is_open) || is.null(parsed$outline_data) ||
            !identical(parsed, document$parse_data) || isTRUE(parsed$has_line_directive)) return(FALSE)
    if (isTRUE(document_read_edit(document, parsed)$standalone)) return(TRUE)
    tail <- !is.null(document_tail_edit_line(document))
    if (isTRUE(parsed$parse_error) && (!tail || !identical(parsed$partial_incomplete_lines, row))) return(FALSE)
    old <- trimws(document$parsed_content[[row + 1L]])
    if (tail) {
        if (nzchar(old) && !grepl("^[[:alpha:].][[:alnum:]_.]*((:{2,3}|[$@])[[:alnum:]_.]*)?$", old)) return(FALSE)
    } else if (!grepl("^[[:alpha:].][[:alnum:]_.]*[[:blank:]]*(:{2,3}|[$@])[[:blank:]]*[[:alpha:].][[:alnum:]_.]*$", old)) {
        return(FALSE)
    }
    syntax <- parsed$syntax_data
    line_number <- row + 1L
    roots <- syntax$roots[syntax$line1[syntax$roots] <= line_number & syntax$line2[syntax$roots] >= line_number]
    if (!tail && length(roots) != 1L) return(FALSE)
    if (any(syntax$line1[roots] != line_number | syntax$line2[roots] != line_number)) return(FALSE)
    line <- trimws(document$line0(row), which = "right")
    if (!grepl("::|[$@]", line)) return(FALSE)
    access <- document_tree_access(document, list(row = row, col = nchar(line)))
    if (!isTRUE(access$standalone)) return(FALSE)
    if (tail) return(TRUE)
    if (!nzchar(access$prefix)) return(FALSE)
    # The editor grammar also recognizes some expressions rejected by R.
    read <- tryCatch(str2lang(line), error = function(e) NULL)
    is.call(read) && length(read) == 3L && is.symbol(read[[2L]]) && is.symbol(read[[3L]])
}

#' Group local function declarations by the visible function that contains them
#' @noRd
outline_nested_functions <- function(syntax, assignments) {
    local <- which(syntax$function_scope[assignments$name] > 0L &
            syntax$text[assignments$operator] %in% c("<-", "=", "->"))
    if (!any(assignments$function_row[local] > 0L)) return(NULL)

    # Resolve reassignments in source order within each lexical function,
    # before linking children to the surviving function literals.
    expressions <- syntax$parent_row[assignments$operator[local]]
    local <- local[order(syntax$order_rank[expressions])]
    rows <- assignments$name[local]
    values <- assignments$function_row[local]
    bindings <- paste(syntax$function_scope[rows], reference_symbol_names(syntax$text[rows]), sep = "\r")
    keep <- !duplicated(bindings, fromLast = TRUE) & values > 0L
    if (!any(keep)) return(NULL)
    rows <- rows[keep]
    values <- values[keep]

    # Visit enclosing declarations first, so each named function inherits
    # its parent's outline owner. An anonymous scope ends the chain.
    scopes <- syntax$function_scope[rows]
    parents <- match(scopes, values, nomatch = 0L)
    for (i in order(syntax$order_rank[values])) {
        if (parents[[i]]) scopes[[i]] <- scopes[[parents[[i]]]]
    }
    keys <- paste(syntax$line1[scopes], syntax$col1[scopes], sep = ":")
    list2env(split(rows, keys), parent = emptyenv(), hash = TRUE)
}

#' Look up a function literal by its own source reference, including inside an unbraced if
#' @noRd
outline_function_rows <- function(value, by_position) {
    while (is.call(value) && length(value) == 2L && identical(value[[1L]], as.name("("))) {
        value <- value[[2L]]
    }
    if (!is.call(value) || length(value) != 4L || !identical(value[[1L]], as.name("function"))) return(NULL)
    ref <- value[[4L]]
    if (inherits(ref, "srcref")) by_position[[paste(ref[[1L]], ref[[5L]], sep = ":")]]
}

#' Build interval containment once instead of comparing every pair of blocks
#' @noRd
outline_block_index <- function(blocks) {
    if (is.null(blocks) || !length(blocks[[1L]])) {
        return(list(blocks = blocks, children = list()))
    }
    pairs <- unique(cbind(blocks[[1L]], blocks[[2L]]))
    blocks <- list(pairs[, 1L], pairs[, 2L])
    n <- nrow(pairs)
    parent <- integer(n)
    stack <- integer(n)
    depth <- 0L
    for (i in order(blocks[[1L]], -blocks[[2L]])) {
        while (depth > 0L && blocks[[1L]][[i]] > blocks[[2L]][[stack[[depth]]]]) {
            depth <- depth - 1L
        }
        if (depth > 0L) {
            enclosing <- stack[[depth]]
            # Ranges are normally laminar. Retain the original containment
            # implementation for a crossing interval from non-parser XML.
            if (blocks[[2L]][[i]] > blocks[[2L]][[enclosing]]) return(NULL)
            parent[[i]] <- enclosing
        }
        depth <- depth + 1L
        stack[[depth]] <- i
    }
    list(blocks = blocks, children = split(seq_len(n), parent))
}

#' Preserve recursive section ordering using indexed direct block children
#' @noRd
outline_document_ranges <- function(content, index, symbol) {
    blocks <- index$blocks
    visit <- function(start_line, end_line, children) {
        if (start_line > end_line) return(NULL)
        children <- children[blocks[[1L]][children] >= start_line &
                blocks[[2L]][children] <= end_line &
                !(blocks[[1L]][children] == start_line & blocks[[2L]][children] == end_line)]
        ranges <- lapply(children, function(i) {
            visit(blocks[[1L]][[i]], blocks[[2L]][[i]], index$children[[as.character(i)]])
        })
        highest <- if (length(children)) lapply(blocks, `[`, children) else NULL
        lines <- outline_lines_out_blocks(start_line, end_line, highest)
        list(
            sections = c(get_r_document_section_ranges(content, lines),
                unlist(lapply(ranges, `[[`, "sections"), recursive = FALSE, use.names = FALSE)),
            binary_ranges = c(if (!symbol) get_r_document_binary_ranges(content, lines, highest),
                unlist(lapply(ranges, `[[`, "binary_ranges"), recursive = FALSE, use.names = FALSE))
        )
    }
    visit(1L, length(content), index$children[["0"]])
}

#' Materialize uncovered line runs without expanding every nested block
#' @noRd
outline_lines_out_blocks <- function(start_line, end_line, blocks) {
    if (is.null(blocks) || !length(blocks[[1L]])) return(seq.int(start_line, end_line))
    ordered <- order(blocks[[1L]], blocks[[2L]])
    starts <- blocks[[1L]][ordered]
    ends <- blocks[[2L]][ordered]
    pieces <- vector("list", length(starts) + 1L)
    cursor <- start_line
    for (i in seq_along(starts)) {
        if (cursor < starts[[i]]) pieces[[i]] <- seq.int(cursor, starts[[i]] - 1L)
        cursor <- max(cursor, ends[[i]] + 1L)
    }
    if (cursor <= end_line) pieces[[length(pieces)]] <- seq.int(cursor, end_line)
    # The final line is included even if it lies inside a block, as in the
    # original section implementation.
    unique(c(unlist(pieces, use.names = FALSE), end_line))
}
