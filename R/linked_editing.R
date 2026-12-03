#' Test whether an LSP position is inside a range
#' @noRd
lsp_range_contains <- function(target_range, point) {
    after_start <- point$line > target_range$start$line ||
        (point$line == target_range$start$line &&
            point$character >= target_range$start$character)
    before_end <- point$line < target_range$end$line ||
        (point$line == target_range$end$line &&
            point$character <= target_range$end$character)
    after_start && before_end
}

#' Extract documented parameter ranges from a contiguous roxygen block
#' @param document (`Document`) Source document containing the definition and its roxygen block.
#' @param definition_row Zero-based line where the function definition starts.
#' @returns A list keyed by parameter name, with one LSP range per documented occurrence.
#' @noRd
roxygen_parameter_ranges <- function(document, definition_row) {
    rows <- integer()
    row <- definition_row - 1L
    while (row >= 0L && grepl("^\\s*#'", document$line0(row))) {
        rows <- c(row, rows)
        row <- row - 1L
    }

    result <- list()
    pattern <- "^\\s*#'\\s*@param\\s+([^[:space:]]+)"
    for (row in rows) {
        line <- document$line0(row)
        match <- regexec(pattern, line, perl = TRUE)[[1]]
        if (match[[1L]] == -1L) next

        lengths <- attr(match, "match.length")
        capture_start <- match[[2L]]
        capture <- substr(
            line,
            capture_start,
            capture_start + lengths[[2L]] - 1L
        )
        pieces <- strsplit(capture, ",", fixed = TRUE)[[1]]
        offset <- 0L
        for (piece in pieces) {
            name <- trimws(piece)
            if (!nzchar(name)) next
            local_start <- regexpr(name, piece, fixed = TRUE)[[1L]] - 1L
            start_col <- capture_start - 1L + offset + local_start
            result[[name]] <- c(result[[name]], list(range(
                document$to_lsp_position(row, start_col),
                document$to_lsp_position(row, start_col + nchar(name))
            )))
            offset <- offset + nchar(piece) + 1L
        }
    }
    result
}

#' Index definition and documentation intervals once per document version
#' @param parse_data Parsed definitions and class declarations for this document version.
#' @param document (`Document`) Source document containing the definitions and their roxygen blocks.
#' @noRd
linked_editing_index <- function(parse_data, document) {
    cached <- parse_data$linked_editing_cache
    definitions <- parse_data$definitions
    if (!is.null(cached) && identical(cached$content, document$content) &&
            identical(cached$definitions, definitions)) return(cached)

    functions <- which(vapply(definitions, function(definition) {
        identical(definition$type, "function")
    }, logical(1L)))
    candidates <- definitions[functions]
    for (class in parse_data$class_data$declarations) {
        methods <- which(vapply(class$children, function(child) identical(child$kind, SymbolKind$Method), logical(1L)))
        for (i in methods) {
            body <- class$member_values[[i]]
            candidates[[paste0("method:", body)]] <- list(range = class$children[[i]]$range, method = body)
        }
    }
    starts <- vapply(candidates, function(definition) {
        as.integer(definition$range$start$line)
    }, integer(1L))
    ends <- vapply(candidates, function(definition) {
        as.integer(definition$range$end$line)
    }, integer(1L))
    roxygen <- grepl("^\\s*#'", document$content)
    previous_non_roxygen <- cummax(ifelse(roxygen, 0L, seq_along(roxygen)))
    documented_starts <- starts
    preceding <- which(starts > 0L & starts <= length(document$content))
    documented_starts[preceding] <- previous_non_roxygen[starts[preceding]]
    cached <- list(
        content = document$content,
        definitions = definitions,
        candidates = candidates,
        symbols = names(candidates),
        starts = documented_starts,
        ends = ends,
        ranges = new.env(parent = emptyenv())
    )
    if (is.environment(parse_data)) parse_data$linked_editing_cache <- cached
    cached
}

#' The response to a textDocument/linkedEditingRange request
#'
#' Links roxygen @param names with the corresponding R function formal. This
#' makes correcting a parameter name update its documentation at the same time.
#' @param workspace (`Workspace`) Workspace holding the parse data for `uri`.
#' @param document (`Document`) Source document containing the requested position.
#' @param point LSP cursor position, with a zero-based line and UTF-16 character offset.
#' @returns (`Response | NULL`) A response whose result contains the linked ranges or is `NULL`
#'   when none apply. Returns `NULL` while waiting for current parse data.
#' @noRd
linked_editing_range_reply <- function(id, uri, workspace, document, point) {
    internal_point <- document$from_lsp_position(point)
    if (!check_r_region(document, internal_point)) {
        return(Response$new(id, result = NULL))
    }

    parse_data <- current_parse_data(uri, workspace, document)
    if (is.null(parse_data)) return(NULL)
    syntax <- parse_data$syntax_data
    indexed <- linked_editing_index(parse_data, document)
    candidates <- which(indexed$starts <= point$line & indexed$ends >= point$line)
    for (symbol in indexed$symbols[candidates]) {
        if (exists(symbol, envir = indexed$ranges, inherits = FALSE)) {
            linked <- get(symbol, envir = indexed$ranges, inherits = FALSE)
            for (ranges in linked) {
                if (any(vapply(ranges, lsp_range_contains, logical(1L), point = point))) {
                    return(Response$new(id, result = list(ranges = ranges)))
                }
            }
            next
        }
        definition <- indexed$candidates[[symbol]]
        definition_row <- definition$range$start$line
        documented <- roxygen_parameter_ranges(document, definition_row)
        if (!length(documented)) {
            assign(symbol, list(), envir = indexed$ranges)
            next
        }
        # A standalone block can contain several statements on the same line.
        # Only the function in this documented definition owns its @param tags.
        start <- document$from_lsp_position(definition$range$start)
        end <- document$from_lsp_position(definition$range$end)
        in_definition <- function(line1, col1, line2, col2) {
            (line1 > start$row + 1L | (line1 == start$row + 1L & col1 > start$col)) &
                (line2 < end$row + 1L | (line2 == end$row + 1L & col2 <= end$col))
        }
        formal_rows <- integer()
        formal_nodes <- NULL
        if (!is.null(definition$method) && !is.null(syntax)) {
            children <- syntax_children(syntax, definition$method)
            formal_rows <- children[syntax$token[children] == "SYMBOL_FORMALS"]
            if (!length(formal_rows)) next
        } else if (!is.null(syntax) && !is.null(parse_data$navigation_data)) {
            functions <- navigation_definitions(parse_data, start$row + 1L, start$col + 1L, symbol, "signature")
            functions <- functions[in_definition(syntax$line1[functions], syntax$col1[functions],
                    syntax$line2[functions], syntax$col2[functions])]
            if (!length(functions)) next
            children <- syntax_children(syntax, functions[[1L]])
            formal_rows <- children[syntax$token[children] == "SYMBOL_FORMALS"]
            if (!length(formal_rows)) next
        } else {
            xdoc <- parse_data_xml(parse_data)
            if (is.null(xdoc)) return(Response$new(id, result = NULL))
            xpath <- glue(
                signature_xpath,
                row = definition_row + 1L,
                token_quote = xml_single_quote(symbol)
            )
            scopes <- xdoc_find_enclosing_scopes(xdoc, start$row + 1L, start$col + 1L)
            context <- if (length(scopes)) scopes[[1L]] else xdoc
            function_nodes <- xml_find_all_(context, xpath)
            function_nodes <- function_nodes[in_definition(as.integer(xml_attr(function_nodes, "line1")),
                    as.integer(xml_attr(function_nodes, "col1")), as.integer(xml_attr(function_nodes, "line2")),
                    as.integer(xml_attr(function_nodes, "col2")))]
            if (!length(function_nodes)) next
            function_node <- function_nodes[[1L]]
            formal_nodes <- xml_find_all_(function_node, "SYMBOL_FORMALS")
            if (!length(formal_nodes)) next
        }

        linked <- list()
        for (i in seq_len(if (length(formal_rows)) length(formal_rows) else length(formal_nodes))) {
            if (length(formal_rows)) {
                formal <- formal_rows[[i]]
                name <- syntax$text[[formal]]
                formal_range <- navigation_range(document, syntax, formal)
            } else {
                formal <- formal_nodes[[i]]
                name <- xml_text(formal)
                formal_range <- range(
                    document$to_lsp_position(as.integer(xml_attr(formal, "line1")) - 1L,
                        as.integer(xml_attr(formal, "col1")) - 1L),
                    document$to_lsp_position(as.integer(xml_attr(formal, "line2")) - 1L,
                        as.integer(xml_attr(formal, "col2")))
                )
            }
            documentation_ranges <- documented[[name]]
            if (!length(documentation_ranges)) next

            ranges <- c(list(formal_range), documentation_ranges)
            linked[[length(linked) + 1L]] <- ranges
        }
        assign(symbol, linked, envir = indexed$ranges)
        for (ranges in linked) {
            if (any(vapply(ranges, lsp_range_contains, logical(1L), point = point))) {
                return(Response$new(id, result = list(ranges = ranges)))
            }
        }
    }

    Response$new(id, result = NULL)
}
