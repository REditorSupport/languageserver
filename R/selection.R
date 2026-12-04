# The native JSON encoder can handle 128 nested lists. Reserve room for the
# response, range and positions, and share a construction budget across cursors.
selection_range_limit <- function(points) {
    max(2L, min(96L, 512L %/% max(1L, length(points))))
}

selection_tree_ranges <- function(spans, offset = 0L) {
    parent <- NULL
    for (i in rev(seq_len(ncol(spans)))) {
        start <- position(offset + spans[1L, i], spans[2L, i])
        end <- position(offset + spans[3L, i], spans[4L, i])
        parent <- list(range = range(start, end), parent = parent)
    }
    parent
}

# Process-local state is released before returning. Only compact UTF-16
# ranges cross the process boundary. A declined parse awaits the semantic
# snapshot already scheduled for the same version.
selection_worker <- function(content, points, byte_limit = 4L * 1024L^2L, budget_ms = 500L) {
    if (length(points) > 32L || length(content) > 250000L ||
            sum(nchar(content, type = "bytes"), length(content) - 1) > byte_limit) return(NULL)
    limit <- selection_range_limit(points)
    tree <- .Call("ls_tree_new_bounded", paste(content, collapse = "\n"), as.integer(byte_limit),
        budget_ms, PACKAGE = "languageserver")
    if (is.null(tree)) return(NULL)
    on.exit(tree_sitter_release(list(tree)))
    cache <- if (length(points) > 1L) .Call("ls_position_cache", PACKAGE = "languageserver")
    if (!is.null(cache)) on.exit(.Call("ls_position_cache_clear", cache, PACKAGE = "languageserver"), add = TRUE)
    results <- lapply(points, function(point) {
        if (point$row < 0L || point$row >= length(content)) return(NULL)
        where <- tree_byte_point(point, content[[point$row + 1L]], cache)
        .Call("ls_tree_selection_bounded", tree, where, limit, PACKAGE = "languageserver")
    })
    if (isTRUE(.Call("ls_tree_declined", tree, PACKAGE = "languageserver"))) return(NULL)
    results
}

#' @inheritParams server-objects
#' @noRd
cancel_pending_selection <- function(self, uri, message) {
    if (is.null(self$pending_replies)) return(invisible(NULL))
    queue <- self$pending_replies$get(uri, NULL)[["textDocument/selectionRange"]]
    if (!is.null(queue) && queue$size()) {
        item <- queue$pop()
        self$parse_task_manager$cancel(item$selection_task)
        self$deliver(ResponseErrorMessage$new(item$id, "RequestCancelled", message))
    }
    invisible(NULL)
}

#' @inheritParams server-objects
#' @noRd
queue_large_selection <- function(self, id, params, workspace, document, points) {
    uri <- document$uri
    queue <- self$pending_replies$get(uri)[["textDocument/selectionRange"]]
    key <- paste0("selection\n", uri)
    token <- new.env(parent = emptyenv())
    item <- list(id = id, version = document$version, params = params, selection_task = key, token = token)
    cancel_pending_selection(self, uri, "Selection superseded by a newer request")
    enqueue_latest_reply(self, uri, "textDocument/selectionRange", item)
    content <- document$content
    # Oversized snapshots use the existing semantic task. Promotion also
    # lets a single-worker host satisfy the request with whichever job wins.
    if (length(points) > 32L || length(content) > 250000L ||
            sum(nchar(content, type = "bytes"), length(content) - 1) > 4 * 1024^2) return(invisible(NULL))
    callback <- function(results) {
        if (is.null(results) || !queue$size() || !identical(queue$peek()$token, token) ||
                !identical(self$get_workspace(uri), workspace) ||
                !identical(workspace$documents$get(uri, NULL), document) ||
                !identical(document$version, item$version) || !identical(document$content, content)) return(invisible(NULL))
        ranges <- Map(function(spans, point) {
            if (!is.null(spans)) return(selection_tree_ranges(spans))
            pos <- document$to_lsp_position(point$row, point$col)
            list(range = range(pos, pos), parent = NULL)
        }, results, points)
        queue$pop()
        self$deliver(Response$new(id, ranges))
    }
    task <- create_task(target = package_call(selection_worker), args = list(content = content, points = points),
        callback = callback, error = function(error) logger$info("background selection:", conditionMessage(error)))
    self$parse_task_manager$add_task(key, task)
    self$parse_task_manager$promote(key)
    invisible(NULL)
}

#' The response to a textDocument/selectionRange Request
#'
#' @inheritParams server-objects
#' @noRd
selection_range_reply <- function(id, uri, workspace, document, points, defer_large = FALSE) {
    result <- NULL

    limit <- selection_range_limit(points)
    parse_data <- workspace$get_parse_data(uri)
    cursor_range <- function(point) {
        pos <- document$to_lsp_position(point$row, point$col)
        list(range = range(pos, pos), parent = NULL)
    }
    if (is.null(parse_data) ||
            (!is.null(parse_data$version) && parse_data$version != document$version)) {
        if (!isTRUE(document$is_open)) return(Response$new(id))
        declined <- FALSE
        result <- lapply(points, function(point) {
            session <- document_tree_session(document, point$row)
            if (is.null(session)) {
                if (defer_large && point$row >= 0L && point$row < document$nline) declined <<- TRUE
                return(cursor_range(point))
            }
            where <- tree_byte_point(list(row = session$row, col = point$col), document$line0(point$row), document$position_cache)
            spans <- .Call("ls_tree_selection_bounded", session$tree, where, limit, PACKAGE = "languageserver")
            if (is.null(spans)) {
                if (defer_large && isTRUE(.Call("ls_tree_declined", session$tree, PACKAGE = "languageserver"))) {
                    declined <<- TRUE
                }
                return(cursor_range(point))
            }
            selection_tree_ranges(spans, point$row - session$row)
        })
        if (declined) return(NULL)
        return(Response$new(id, result = result))
    }

    syntax <- parse_data$syntax_data
    if (!is.null(syntax)) {
        result <- lapply(points, function(point) {
            if (!check_r_region(document, point)) return(cursor_range(point))
            row <- navigation_token(parse_data, point$row + 1L, point$col + 1L)
            if (!row) return(cursor_range(point))
            if (syntax$line2[[row]] == point$row + 1L && syntax$col2[[row]] == point$col) {
                next_row <- navigation_token(parse_data, point$row + 1L, point$col + 2L)
                if (next_row && syntax$line1[[next_row]] == point$row + 1L &&
                        syntax$col1[[next_row]] == point$col + 1L) row <- next_row
            }
            ancestors <- integer(limit)
            n <- 0L
            while (row) {
                if (n < limit) n <- n + 1L
                ancestors[[n]] <- row
                row <- syntax$parent_row[[row]]
            }
            result <- NULL
            for (i in rev(seq_len(n))) {
                result <- list(range = navigation_range(document, syntax, ancestors[[i]]), parent = result)
            }
            result
        })
        return(Response$new(id, result = result))
    }

    xdoc <- parse_data_xml(parse_data)
    if (!is.null(xdoc)) {
        result <- lapply(points, function(point) {
            if (!check_r_region(document, point)) return(cursor_range(point))
            row <- point$row + 1
            col <- point$col + 1
            token <- xdoc_find_token(xdoc, row, col)
            if (!inherits(token, "xml_missing") && as.integer(xml_attr(token, "line2")) == row &&
                    as.integer(xml_attr(token, "col2")) == col - 1L) {
                following <- xdoc_find_token(xdoc, row, col + 1L)
                if (!inherits(following, "xml_missing") && as.integer(xml_attr(following, "line1")) == row &&
                        as.integer(xml_attr(following, "col1")) == col) token <- following
            }
            nodes <- xml_find_all_(token, "ancestor-or-self::*[@line1]")
            if (!length(nodes)) return(cursor_range(point))
            if (length(nodes) > limit) {
                nodes <- nodes[c(1L, seq.int(length(nodes) - limit + 2L, length(nodes)))]
            }
            ranges <- lapply(nodes, function(token) {
                range(
                    start = document$to_lsp_position(
                        row = as.integer(xml_attr(token, "line1")) - 1,
                        col = as.integer(xml_attr(token, "col1")) - 1),
                    end = document$to_lsp_position(
                        row = as.integer(xml_attr(token, "line2")) - 1,
                        col = as.integer(xml_attr(token, "col2")))
                )
            })
            selection_range <- NULL
            for (item in ranges) {
                selection_range <- list(
                    range = item,
                    parent = selection_range
                )
            }
            selection_range
        })
    }

    Response$new(id, result = result)
}
