# Older snapshots can carry only parser XML. Reconstruct its ordered syntax
# once, so the modern and legacy paths share every refactoring safety check.
refactor_syntax <- function(parsed) {
    s <- parsed$syntax_data
    if (!is.null(s)) return(s)
    if (!is.null(parsed$refactor_syntax)) return(parsed$refactor_syntax)
    xdoc <- parsed$xml_doc
    if (is.null(xdoc) && !is.null(parsed$xml_data)) {
        xdoc <- tryCatch(xml2::read_xml(parsed$xml_data), error = function(e) NULL)
    }
    if (is.null(xdoc)) return(NULL)
    s <- attr(xdoc, "top_level_index", exact = TRUE)$syntax
    if (is.null(s)) {
        nodes <- xml_find_all_(xdoc, "descendant::*[@line1]")
        token <- xml_name(nodes)
        terminal <- xml2::xml_length(nodes) == 0L
        text <- character(length(nodes))
        text[terminal] <- xml_text(nodes[terminal])
        token[token == "OP-LAMBDA"] <- "'\\\\'"
        token[token == "OP-PIPE"] <- "PIPE"
        operators <- startsWith(token, "OP-")
        token[operators] <- paste0("'", text[operators], "'")
        # syntax_parse_data reconstructs the XML ancestry from physical spans.
        s <- syntax_parse_data(data.frame(id = seq_along(nodes), parent = integer(length(nodes)),
                token = token, text = text, terminal = terminal,
                line1 = as.integer(xml_attr(nodes, "line1")), col1 = as.integer(xml_attr(nodes, "col1")),
                line2 = as.integer(xml_attr(nodes, "line2")), col2 = as.integer(xml_attr(nodes, "col2"))))
    }
    if (is.environment(parsed)) parsed$refactor_syntax <- s
    s
}

#' Compare internal code-point positions
#' @noRd
refactor_compare_point <- function(left, right) {
    if (left$row < right$row ||
            left$row == right$row && left$col < right$col) {
        -1L
    } else if (left$row > right$row ||
            left$row == right$row && left$col > right$col) {
        1L
    } else {
        0L
    }
}

#' Convert a syntax row to an internal code-point range
#' @noRd
refactor_node_range <- function(s, row) {
    list(
        start = list(row = s$line1[[row]] - 1L, col = s$col1[[row]] - 1L),
        end = list(row = s$line2[[row]] - 1L, col = s$col2[[row]])
    )
}

#' Test internal range relationships
#' @noRd
refactor_range_equal <- function(left, right) {
    refactor_compare_point(left$start, right$start) == 0L &&
        refactor_compare_point(left$end, right$end) == 0L
}

#' @noRd
refactor_range_contains <- function(outer, inner) {
    refactor_compare_point(outer$start, inner$start) <= 0L &&
        refactor_compare_point(outer$end, inner$end) >= 0L
}

#' Extract text from an internal code-point range
#' @inheritParams server-objects
#' @noRd
refactor_range_text <- function(document, item_range) {
    start <- item_range$start
    end <- item_range$end
    if (start$row == end$row) {
        return(substr(
            document$line0(start$row), start$col + 1L, end$col
        ))
    }
    lines <- document$content[(start$row:end$row) + 1L]
    lines[[1L]] <- substr(lines[[1L]], start$col + 1L, nchar(lines[[1L]]))
    lines[[length(lines)]] <- substr(
        lines[[length(lines)]], 1L, end$col
    )
    paste(lines, collapse = "\n")
}

#' Move one code-point position forward
#' @inheritParams server-objects
#' @noRd
refactor_next_point <- function(document, point) {
    line_length <- nchar(document$line0(point$row))
    if (point$col < line_length) {
        list(row = point$row, col = point$col + 1L)
    } else if (point$row + 1L < document$nline) {
        list(row = point$row + 1L, col = 0L)
    } else {
        point
    }
}

#' Move one code-point position backward
#' @inheritParams server-objects
#' @noRd
refactor_previous_point <- function(document, point) {
    if (point$col > 0L) {
        list(row = point$row, col = point$col - 1L)
    } else if (point$row > 0L) {
        row <- point$row - 1L
        list(row = row, col = nchar(document$line0(row)))
    } else {
        point
    }
}

#' Trim whitespace around an internal range
#' @inheritParams server-objects
#' @noRd
refactor_trim_range <- function(document, item_range) {
    start <- item_range$start
    end <- item_range$end
    while (refactor_compare_point(start, end) < 0L) {
        line <- document$line0(start$row)
        character <- if (start$col < nchar(line)) {
            substr(line, start$col + 1L, start$col + 1L)
        } else {
            "\n"
        }
        if (!grepl("\\s", character, perl = TRUE)) break
        next_point <- refactor_next_point(document, start)
        if (refactor_compare_point(next_point, start) == 0L) break
        start <- next_point
    }
    while (refactor_compare_point(start, end) < 0L) {
        previous <- refactor_previous_point(document, end)
        line <- document$line0(previous$row)
        character <- if (previous$col < nchar(line)) {
            substr(line, previous$col + 1L, previous$col + 1L)
        } else {
            "\n"
        }
        if (!grepl("\\s", character, perl = TRUE)) break
        if (refactor_compare_point(previous, end) == 0L) break
        end <- previous
    }
    list(start = start, end = end)
}

#' Convert an internal range to an LSP range
#' @inheritParams server-objects
#' @noRd
refactor_lsp_range <- function(document, item_range) {
    range(
        document$to_lsp_position(
            item_range$start$row, item_range$start$col
        ),
        document$to_lsp_position(item_range$end$row, item_range$end$col)
    )
}

#' Test whether a node is a sequential statement container
#' @noRd
refactor_sequence_container <- function(s, row) {
    if (!row) return(TRUE)
    NROW(syntax_query_rows(s, r"(select(r_node('expr', .child=r_node("'{'"))@block, block=row(block)))",
        roots = row)) > 0L
}

#' Find the statement and sequential container enclosing an expression
#' @noRd
refactor_statement_context <- function(s, row) {
    boundary <- r"(r_node(.parent=r_node(.child=r_node(c("'{'", "IF", "ELSE", "FOR", "WHILE",
        "REPEAT", "FUNCTION", "OP-LAMBDA", "'\\\\'"))@mark)@container)@statement)"
    query <- paste0("select(either(", boundary, ",r_node(.ancestor=", boundary,
        ")), statement=row(statement), container=row(container), mark=text(mark))")
    hits <- syntax_query_rows(s, query, roots = row)
    if (is.null(hits)) return(NULL)
    if (!nrow(hits)) {
        root <- if (length(s$top)) s$top[[row]] else {
            top <- syntax_query_rows(s, "select(either(r_node(.parent=absent(r_node()))@top,
                r_node(.ancestor=r_node(.parent=absent(r_node()))@top)), top=row(top))", roots = row)
            if (NROW(top)) top$top[[1L]] else 0L
        }
        if (root) return(list(statement = root, container = 0L))
        return(NULL)
    }
    nearest <- which.max(s$order_rank[hits$container])
    if (hits$mark[[nearest]] == "{") list(statement = hits$statement[[nearest]], container = hits$container[[nearest]])
}

# Query strict descendants; identical physical ranges can still be nested.
refactor_leaves <- function(s, row) {
    leaves <- syntax_query_rows(s, "select(r_node(.desc=r_node(.child=absent(r_node()))@leaf),
        leaf=row(leaf))", roots = row)
    if (!is.null(leaves)) return(leaves$leaf[s$terminal[leaves$leaf]])
    # Safety checks require every descendant. Preserve the accepted terminal
    # index if an exceptionally large selection exceeds the query work limit.
    last <- row
    while (s$child_start[[last]] <= s$child_end[[last]]) last <- s$children[[s$child_end[[last]]]]
    ranks <- s$order_rank[s$terminals]
    s$terminals[ranks > s$order_rank[[row]] & ranks <= s$order_rank[[last]]]
}

refactor_global_statement <- function(s, row) {
    identical(rename_binding_scopes(s, row), 0L)
}

#' Test whether an expression can be replaced by another expression
#' @noRd
refactor_expression_movable <- function(s, node, statement) {
    current <- node
    repeat {
        if (current == statement) {
            return(TRUE)
        }
        parent <- s$parent_row[[current]]
        if (!parent) return(FALSE)
        children <- syntax_children(s, parent)
        current_index <- match(current, children)
        child_names <- s$token[children]

        # The whole RHS needs its pipe argument, but independent expressions
        # inside its arguments may move. Keep placeholders and data-mask
        # expressions in the context that supplies their bindings.
        pipes <- which(child_names %in% c("PIPE", "OP-PIPE") |
                child_names == "SPECIAL" & s$text[children] %in% c("%>%", "%<>%", "%T>%", "%$%"))
        if (length(pipes) && current_index > pipes[[1L]]) {
            pipe <- pipes[[1L]]
            if (node == current || s$text[[children[[pipe]]]] == "%$%") return(FALSE)
            leaves <- refactor_leaves(s, node)
            if (any(s$token[leaves] == "PLACEHOLDER")) return(FALSE)
            if (child_names[[pipe]] == "SPECIAL" &&
                    any(s$token[leaves] %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL") &
                            s$text[leaves] %in% c(".", "`.`"))) return(FALSE)
        }

        assignments <- which(child_names %in% c(
            "LEFT_ASSIGN", "RIGHT_ASSIGN", "EQ_ASSIGN"
        ))
        if (length(assignments)) {
            operator_index <- assignments[[1L]]
            right_assignment <- identical(
                child_names[[operator_index]], "RIGHT_ASSIGN"
            )
            if ((!right_assignment && current_index < operator_index) ||
                    (right_assignment && current_index > operator_index)) {
                return(FALSE)
            }
        }

        open_parenthesis <- which(child_names == "'('")
        if (length(open_parenthesis) &&
                current_index < open_parenthesis[[1L]]) {
            return(FALSE)
        }

        member_operators <- which(child_names %in% c(
            "'$'", "'@'", "NS_GET", "NS_GET_INT"
        ))
        if (length(member_operators) &&
                current_index > member_operators[[1L]]) {
            return(FALSE)
        }
        current <- parent
    }
}

#' Find expressions beginning at the selection, in document order
#' @noRd
refactor_starting_expressions <- function(s, start) {
    line <- start$row + 1L
    col <- start$col + 1L
    row <- navigation_token(list(syntax_data = s), line, col, prefer_start = TRUE)
    starting <- integer()
    while (row && s$line1[[row]] == line && s$col1[[row]] == col) {
        if (s$token[[row]] == "expr") starting <- c(starting, row)
        row <- s$parent_row[[row]]
    }
    rev(starting)
}

#' Compare the rows and columns of any number of positions
#' @noRd
refactor_at_or_before <- function(row, col, other_row, other_col) {
    row < other_row | (row == other_row & col <= other_col)
}

#' Find contiguous statement expressions matching a selected range
#' @noRd
refactor_statement_selection <- function(s, starting, selected_range) {
    # Work out from the deepest expression beginning at the selection.
    # Its direct statement siblings are already in source order.
    for (first in rev(starting)) {
        container <- s$parent_row[[first]]
        if (!refactor_sequence_container(s, container)) next
        end <- selected_range$end
        if (s$line2[[first]] == end$row + 1L && s$col2[[first]] == end$col) {
            return(list(nodes = first, container = container, range = selected_range))
        }
        siblings <- syntax_children(s, container)
        exprs <- siblings[s$token[siblings] == "expr"]
        last <- which(s$line2[exprs] == end$row + 1L & s$col2[exprs] == end$col)
        begin <- match(first, exprs)
        if (length(last) && begin < last[[1L]]) {
            return(list(nodes = exprs[seq.int(begin, last[[1L]])],
                    container = container, range = selected_range))
        }
    }
    NULL
}

#' Validate that a range lies in one R source region
#' @inheritParams server-objects
#' @noRd
refactor_range_in_r_region <- function(document, item_range) {
    if (!check_r_region(document, item_range$start)) {
        return(FALSE)
    }
    end_point <- refactor_previous_point(document, item_range$end)
    if (!check_r_region(document, end_point)) {
        return(FALSE)
    }
    if (!document$is_rmarkdown) {
        return(TRUE)
    }
    start_cell <- literate_r_cell_at(document$regions, item_range$start$row)
    end_cell <- literate_r_cell_at(document$regions, end_point$row)
    !is.null(start_cell) && !is.null(end_cell) &&
        identical(start_cell$start_line, end_cell$start_line)
}

#' Build the shared context for selection-based refactorings
#' @inheritParams server-objects document
#' @inheritParams optional-server-objects workspace
#' @noRd
refactor_selection_context <- function(uri, workspace, document, item_range) {
    if (is.null(workspace)) {
        return(NULL)
    }
    parse_data <- current_parse_data(uri, workspace, document)
    if (is.null(parse_data)) return(NULL)
    selected_range <- refactor_trim_range(document, item_range)
    if (refactor_compare_point(
        selected_range$start, selected_range$end
    ) >= 0L ||
        !refactor_range_in_r_region(document, selected_range)) {
        return(NULL)
    }
    s <- refactor_syntax(parse_data)
    if (is.null(s)) return(NULL)
    starting <- refactor_starting_expressions(s, selected_range$start)
    if (!length(starting)) return(NULL)
    ends <- which(s$line2[starting] == selected_range$end$row + 1L &
            s$col2[starting] == selected_range$end$col)
    expression <- if (length(ends)) starting[[ends[[length(ends)]]]]
    statements <- refactor_statement_selection(s, starting, selected_range)
    if (is.null(expression) && is.null(statements)) {
        return(NULL)
    }
    if (!partial_root_contains(parse_data, selected_range$start, selected_range$end)) {
        # A selection may contain several complete top-level statements. The
        # XML selection already covers their full ranges; also check that no
        # original source between them was omitted during recovery.
        missing <- parse_data$partial_incomplete_lines
        if (is.null(statements) || is.null(missing) ||
                any(missing >= selected_range$start$row & missing <= selected_range$end$row)) {
            return(NULL)
        }
        if (statements$container) {
            # A verified endpoint proves the parent of these contiguous
            # siblings too. Any gap between them was excluded above.
            span <- refactor_node_range(s, statements$nodes[[1L]])
            if (!partial_root_contains(parse_data, span$start, span$end)) return(NULL)
        }
    }
    # Both extract actions inspect the same selected expression and surrounding
    # statement. Keep their structural results within this request.
    selected_leaves <- if (length(expression)) refactor_leaves(s, expression) else integer()
    statement <- if (length(expression) && !refactor_atomic_expression(s, selected_leaves)) {
        refactor_statement_context(s, expression)
    }
    list(
        parse_data = parse_data,
        syntax = s,
        range = selected_range,
        expression = expression,
        leaves = selected_leaves,
        statement_context = statement,
        bound_names = new.env(parent = emptyenv()),
        statements = statements
    )
}

#' Detect syntax whose evaluation context cannot safely move
#' @noRd
refactor_unsafe_syntax <- function(s, node, extracting_function = FALSE, leaves = refactor_leaves(s, node)) {
    tokens <- s$token[leaves]
    text <- s$text[leaves]
    unsafe_calls <- c(
        "quote", "substitute", "bquote", "expression", "alist",
        "missing", "match.call", "parent.frame", "sys.call", "sys.calls",
        "sys.frame", "sys.function"
    )
    if (extracting_function) unsafe_calls <- c(unsafe_calls, "return", "on.exit", "nargs")
    any(tokens %in% c("'~'", "BREAK", "NEXT")) ||
        extracting_function && any(tokens %in% c("FUNCTION", "OP-LAMBDA", "'\\\\'")) ||
        any(tokens %in% c("LEFT_ASSIGN", "RIGHT_ASSIGN") & text %in% c("<<-", "->>")) ||
        any(tokens == "SYMBOL_FUNCTION_CALL" & text %in% unsafe_calls)
}

#' Parse a simple standalone assignment expression
#' @noRd
refactor_assignment_parts <- function(s, node) {
    if (!node || s$token[[node]] != "expr") return(NULL)
    hit <- syntax_query_rows(s, navigation_assignment_pattern, roots = node)
    if (NROW(hit) != 1L || s$text[[hit$op]] %in% c("<<-", "->>")) return(NULL)
    list(node = node, target = hit$target, target_node = hit$name, name = s$text[[hit$name]],
        value = hit$value, operator = s$text[[hit$op]])
}

#' Find an assignment ancestor defining a symbol occurrence
#' @noRd
refactor_definition_assignment <- function(s, token) {
    row <- s$parent_row[[token]]
    while (row) {
        assignment <- refactor_assignment_parts(s, row)
        if (!is.null(assignment) && assignment$target_node == token) return(assignment)
        row <- s$parent_row[[row]]
    }
    NULL
}

#' Collect names visible to generated refactoring bindings
#' @inheritParams server-objects
#' @noRd
refactor_bound_names <- function(workspace, uri, global = TRUE) {
    uris <- workspace_document_uris(workspace, uri)
    if (global) uris <- union(uris, workspace_reference_document_uris(workspace, uri))
    groups <- vector("list", length(uris))
    for (i in seq_along(uris)) {
        document_uri <- uris[[i]]
        parse_data <- workspace$get_parse_data(document_uri)
        if (is.null(parse_data)) next
        uncertain <- character()
        if (global) {
            # Generated names are ASCII identifiers. Reserve even potential
            # names in unparsed code. Escaped spellings cannot be ruled out.
            missing <- parse_data$partial_incomplete_lines
            if (isTRUE(parse_data$parse_error) && is.null(missing)) return(NULL)
            if (length(missing)) {
                text <- workspace$documents$get(document_uri)$content[missing + 1L]
                if (any(grepl("\\", text, fixed = TRUE))) return(NULL)
                words <- regmatches(text, gregexpr("[A-Za-z0-9._]+", text))
                uncertain <- unlist(words, use.names = FALSE)
            }
        }
        groups[[i]] <- c(
            uncertain,
            names(parse_data$definitions),
            parse_data$reference_index$name
        )
    }
    as.character(unlist(groups, use.names = FALSE))
}

#' Generate a deterministic collision-free binding name
#' @inheritParams server-objects
#' @noRd
refactor_unique_name <- function(base, workspace, uri, global = TRUE, cache = NULL) {
    scope <- if (global) "global" else "local"
    if (!is.null(cache) && exists(scope, cache, inherits = FALSE)) {
        existing <- cache[[scope]]
    } else {
        existing <- refactor_bound_names(workspace, uri, global)
        if (!is.null(cache)) cache[[scope]] <- existing
    }
    if (is.null(existing)) return(NULL)
    if (!base %in% existing) {
        return(base)
    }
    suffix <- 2L
    repeat {
        candidate <- paste0(base, "_", suffix)
        if (!candidate %in% existing) {
            return(candidate)
        }
        suffix <- suffix + 1L
    }
}

#' Test whether the workspace index is complete enough for a top-level binding
#' @inheritParams server-objects
#' @noRd
refactor_index_ready <- function(workspace) {
    index <- workspace$index
    if (is.null(index)) return(TRUE)
    status <- index$indexing_status()
    if (isTRUE(index$truncated) || isTRUE(index$worker_running) ||
            !isTRUE(status$done) || status$failed > 0L) return(FALSE)
    all(vapply(workspace$documents$values(), function(document) {
        summary <- index$summaries$get(index_canonical_uri(document$uri), NULL)
        !is.null(document$parse_data) &&
            identical(document$content, document$parsed_content) &&
            identical(document$version, document$parse_data$version) &&
            (is.null(summary) || identical(summary$content_hash, document$index_content_hash))
    }, logical(1L)))
}

#' Reindent source text from its original column
#' @noRd
refactor_reindent_text <- function(text, original_col, prefix,
    trim_first = FALSE, protected_lines = integer()) {
    lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
    for (i in seq_along(lines)) {
        if (i %in% protected_lines) next
        if ((i > 1L || isTRUE(trim_first)) && original_col > 0L) {
            leading <- attr(regexpr("^[ \\t]*", lines[[i]]), "match.length")
            remove <- min(leading, original_col)
            lines[[i]] <- substr(lines[[i]], remove + 1L, nchar(lines[[i]]))
        }
        lines[[i]] <- paste0(prefix, lines[[i]])
    }
    paste(lines, collapse = "\n")
}

#' Find multiline literals and quoted names whose interior whitespace is data
#' @noRd
refactor_multiline_quoted_ranges <- function(context) {
    s <- context$syntax
    if (is.null(s)) s <- refactor_syntax(context$parse_data)
    quoted <- which((s$token == "STR_CONST" | startsWith(s$token, "SYMBOL")) & s$line1 < s$line2)
    lapply(quoted, function(row) refactor_node_range(s, row))
}

#' Protect leading characters belonging to a multiline literal or quoted name
#' @noRd
refactor_protected_quoted_lines <- function(context) {
    rows <- unique(unlist(lapply(refactor_multiline_quoted_ranges(context), function(item_range) {
        first <- max(item_range$start$row + 1L, context$range$start$row)
        last <- min(item_range$end$row, context$range$end$row)
        if (first <= last) seq.int(first, last) else integer()
    }), use.names = FALSE))
    as.integer(rows - context$range$start$row + 1L)
}

#' Avoid editor indentation changes inside multiline literals and quoted names
#' @noRd
refactor_snippet_preserves_quoted_text <- function(context, insertion_point) {
    !any(vapply(refactor_multiline_quoted_ranges(context), function(item_range) {
        refactor_compare_point(item_range$start, context$range$end) < 0L &&
            refactor_compare_point(item_range$end, insertion_point) > 0L
    }, logical(1L)))
}

#' Build non-overlapping insertion and replacement edits
#' @inheritParams server-objects
#' @noRd
refactor_insert_and_replace <- function(document, insertion_point,
    insertion_text, replacement_range, replacement_text, snippet = FALSE) {
    if (snippet) {
        # One snippet links the declaration and its use. Separate snippet
        # edits do not share tab stops, so include the unchanged text between
        # the insertion point and the selection in the same bounded edit.
        between <- refactor_range_text(document, list(
            start = insertion_point, end = replacement_range$start
        ))
        return(list(list(
            range = refactor_lsp_range(document, list(
                start = insertion_point, end = replacement_range$end
            )),
            snippet = list(kind = "snippet", value = paste0(
                insertion_text, escape_completion_snippet(between), replacement_text
            ))
        )))
    }
    if (refactor_compare_point(
        insertion_point, replacement_range$start
    ) == 0L) {
        return(list(text_edit(
            refactor_lsp_range(document, replacement_range),
            paste0(insertion_text, replacement_text)
        )))
    }
    list(
        text_edit(
            range(
                document$to_lsp_position(
                    insertion_point$row, insertion_point$col
                ),
                document$to_lsp_position(
                    insertion_point$row, insertion_point$col
                )
            ),
            insertion_text
        ),
        text_edit(
            refactor_lsp_range(document, replacement_range),
            replacement_text
        )
    )
}

#' Return indentation and insertion metadata for a statement
#' @inheritParams server-objects
#' @noRd
refactor_insertion_context <- function(document, s, statement) {
    statement_range <- refactor_node_range(s, statement)
    row <- statement_range$start$row
    line <- document$line0(row)
    prefix <- substr(line, 1L, statement_range$start$col)
    if (nzchar(prefix) && !grepl("^[ \\t]*$", prefix)) {
        return(NULL)
    }
    list(
        point = list(row = row, col = 0L),
        indent = prefix,
        statement_range = statement_range
    )
}

#' Test whether an expression is only a single atomic token
#' @noRd
refactor_atomic_expression <- function(s, leaves) {
    length(leaves) == 1L && s$token[[leaves]] %in% c("SYMBOL", "NUM_CONST", "STR_CONST", "NULL_CONST")
}

#' Create an extract-variable code action
#' @inheritParams server-objects
#' @noRd
refactor_extract_variable_action <- function(uri, workspace, document,
    context, client_capabilities = NULL) {
    s <- context$syntax
    node <- context$expression
    leaves <- context$leaves
    if (is.null(node) || refactor_atomic_expression(s, leaves) ||
        refactor_unsafe_syntax(s, node, leaves = leaves) ||
        any(s$token[leaves] %in% c(
            "LEFT_ASSIGN", "RIGHT_ASSIGN", "EQ_ASSIGN", "FUNCTION", "OP-LAMBDA", "'\\\\'"
        ))) {
        return(NULL)
    }
    statement_context <- context$statement_context
    if (is.null(statement_context)) {
        return(NULL)
    }
    if (!refactor_expression_movable(s, node, statement_context$statement) ||
            refactor_unsafe_syntax(s, statement_context$statement)) {
        return(NULL)
    }
    insertion <- refactor_insertion_context(
        document, s, statement_context$statement
    )
    if (is.null(insertion)) {
        return(NULL)
    }
    global <- refactor_global_statement(s, statement_context$statement)
    if (global && !refactor_index_ready(workspace)) return(NULL)
    name <- refactor_unique_name("extracted_value", workspace, uri, global, context$bound_names)
    if (is.null(name)) return(NULL)
    selected_text <- refactor_range_text(document, context$range)
    continuation <- paste0(
        insertion$indent,
        strrep(" ", nchar(name) + nchar(" <- "))
    )
    lines <- strsplit(selected_text, "\n", fixed = TRUE)[[1L]]
    if (length(lines) > 1L) {
        protected <- refactor_protected_quoted_lines(context)
        tail_text <- paste(lines[-1L], collapse = "\n")
        tail_text <- refactor_reindent_text(
            tail_text, context$range$start$col, continuation,
            trim_first = TRUE, protected_lines = protected[protected > 1L] - 1L
        )
        selected_text <- paste(lines[[1L]], tail_text, sep = "\n")
    }
    insertion_text <- paste0(
        insertion$indent, name, " <- ", selected_text, "\n"
    )
    # Snippet clients can normalize indentation, including the unchanged
    # source enclosed by the linked edit. Ordinary edits avoid that adjustment.
    snippet <- code_action_snippet_support(client_capabilities) &&
        refactor_snippet_preserves_quoted_text(context, insertion$point)
    replacement <- name
    if (snippet) {
        insertion_text <- paste0(
            escape_completion_snippet(insertion$indent),
            "${1:", escape_completion_snippet(name), "}",
            escape_completion_snippet(paste0(" <- ", selected_text, "\n"))
        )
        replacement <- "$1$0"
    }
    edits <- refactor_insert_and_replace(
        document,
        insertion$point,
        insertion_text,
        context$range,
        replacement,
        snippet = snippet
    )
    list(
        title = "Extract expression to variable",
        kind = CodeActionKind$RefactorExtract,
        edit = code_action_workspace_edit(
            uri, edits, document, client_capabilities
        )
    )
}

#' Return indexed occurrence ranges as internal code-point ranges
#' @noRd
refactor_occurrence_range <- function(index, i) {
    list(
        start = list(
            row = index$line[[i]], col = index$code_point_col[[i]]
        ),
        end = list(
            row = index$end_line[[i]], col = index$code_point_end_col[[i]]
        )
    )
}

#' Find reference occurrences wholly contained by an internal range
#' @noRd
refactor_occurrences_in_range <- function(index, item_range) {
    refactor_at_or_before(item_range$start$row, item_range$start$col, index$line, index$code_point_col) &
        refactor_at_or_before(index$end_line, index$code_point_end_col, item_range$end$row, item_range$end$col)
}

#' Test whether a selection contains a binding definition
#' @noRd
refactor_selection_defines_binding <- function(context) {
    index <- context$parse_data$reference_index
    if (is.null(index) || !length(index$name)) return(FALSE)
    any(index$is_definition & refactor_occurrences_in_range(index, context$range))
}

#' Test whether a selected definition is available to a selected read
#' @noRd
refactor_definition_precedes_read <- function(context, index, definition, read) {
    definition_range <- refactor_occurrence_range(index, definition)
    read_range <- refactor_occurrence_range(index, read)
    if (refactor_compare_point(
        definition_range$end, read_range$start) > 0L) return(FALSE)

    s <- context$syntax
    token <- navigation_token(
        list(syntax_data = s),
        definition_range$start$row + 1L,
        definition_range$start$col + 1L
    )
    if (!token) return(FALSE)
    assignment <- refactor_definition_assignment(s, token)
    if (!is.null(assignment) && refactor_range_contains(
        refactor_node_range(s, assignment$node), read_range)) return(FALSE)
    TRUE
}

#' Analyze free variables and live-out bindings for function extraction
#' @noRd
refactor_function_bindings <- function(context) {
    index <- context$parse_data$reference_index
    if (is.null(index) || !length(index$name)) {
        return(list(free = character(), outputs = character()))
    }
    selected <- which(refactor_occurrences_in_range(index, context$range))
    selected_definitions <- unique(index$definition_key[
        selected[index$is_definition[selected]]
    ])
    reads <- selected[!index$is_definition[selected]]
    free <- reads[vapply(reads, function(read) {
        definition_key <- index$definition_key[[read]]
        if (!startsWith(definition_key, "local:")) return(FALSE)
        definitions <- selected[
            index$is_definition[selected] &
                index$definition_key[selected] == definition_key
        ]
        !length(definitions) || !any(vapply(definitions, function(definition) {
            refactor_definition_precedes_read(
                context, index, definition, read)
        }, logical(1L)))
    }, logical(1L))]
    free_names <- unique(index$name[free])

    later_reads <- !index$is_definition & refactor_at_or_before(context$range$end$row,
        context$range$end$col, index$line, index$code_point_col)
    output_keys <- intersect(selected_definitions, index$definition_key[later_reads])
    definitions <- rev(selected[index$is_definition[selected]])
    output_indices <- definitions[match(output_keys, index$definition_key[definitions])]

    list(
        free = free_names,
        outputs = unique(index$name[output_indices])
    )
}

#' Create an extract-function code action
#' @inheritParams server-objects
#' @noRd
refactor_extract_function_action <- function(uri, workspace, document,
    context, client_capabilities = NULL) {
    s <- context$syntax
    selection <- context$statements
    if (is.null(selection)) {
        node <- context$expression
        if (is.null(node)) {
            return(NULL)
        }
        statement_context <- context$statement_context
        if (is.null(statement_context)) {
            return(NULL)
        }
        if (refactor_atomic_expression(s, context$leaves) ||
            !refactor_expression_movable(
                s, node, statement_context$statement
            ) ||
            refactor_unsafe_syntax(
                s, statement_context$statement,
                extracting_function = TRUE
            )) {
            return(NULL)
        }
        selection <- list(
            nodes = node,
            container = statement_context$container,
            range = context$range
        )
        statement <- statement_context$statement
    } else {
        statement <- selection$nodes[[1L]]
    }
    for (node in selection$nodes) {
        leaves <- if (identical(node, context$expression)) context$leaves else refactor_leaves(s, node)
        if (refactor_unsafe_syntax(s, node, extracting_function = TRUE, leaves = leaves)) return(NULL)
        tokens <- s$token[leaves]
        if (any(tokens %in% c("SYMBOL", "SYMBOL_FORMALS") & s$text[leaves] == "...")) return(NULL)
        # Replacement assignments rebind their receiver in the caller.
        writes <- leaves[tokens %in% c("LEFT_ASSIGN", "EQ_ASSIGN", "RIGHT_ASSIGN")]
        for (write in writes) {
            siblings <- syntax_children(s, s$parent_row[[write]])
            exprs <- siblings[s$token[siblings] == "expr"]
            if (s$token[[write]] == "RIGHT_ASSIGN") {
                targets <- exprs[s$order_rank[exprs] > s$order_rank[[write]]]
                target <- utils::head(targets, 1L)
            } else {
                targets <- exprs[s$order_rank[exprs] < s$order_rank[[write]]]
                target <- utils::tail(targets, 1L)
            }
            if (length(target)) {
                lhs <- syntax_children(s, target)
                if (length(lhs) != 1L || s$token[[lhs]] != "SYMBOL") return(NULL)
            }
        }
    }
    insertion <- refactor_insertion_context(document, s, statement)
    if (is.null(insertion)) return(NULL)
    global <- refactor_global_statement(s, statement)
    # A top-level brace or control-flow block still writes into the file's
    # global scope. The selected assignment may be read in another document.
    if (global && (!refactor_index_ready(workspace) || refactor_selection_defines_binding(context))) return(NULL)

    bindings <- refactor_function_bindings(context)
    if (length(bindings$outputs) > 1L) {
        return(NULL)
    }
    if (length(bindings$outputs)) {
        last <- selection$nodes[[length(selection$nodes)]]
        # A brace expression returns the value of its last statement.
        while (refactor_sequence_container(s, last)) {
            children <- syntax_children(s, last)
            statements <- children[s$token[children] == "expr"]
            if (!length(statements)) return(NULL)
            last <- statements[[length(statements)]]
        }
        final_assignment <- refactor_assignment_parts(s, last)
        if (is.null(final_assignment) ||
                !identical(final_assignment$name, bindings$outputs[[1L]])) {
            return(NULL)
        }
    }

    name <- refactor_unique_name("extracted_function", workspace, uri, global, context$bound_names)
    if (is.null(name) || name %in% bindings$free) {
        return(NULL)
    }
    arguments <- paste(bindings$free, collapse = ", ")
    selected_text <- refactor_range_text(document, context$range)
    body_indent <- paste0(insertion$indent, "  ")
    body <- refactor_reindent_text(
        selected_text, context$range$start$col, body_indent,
        protected_lines = refactor_protected_quoted_lines(context)
    )
    insertion_text <- paste0(
        insertion$indent, name, " <- function(", arguments, ") {\n",
        body, "\n", insertion$indent, "}\n"
    )
    call <- paste0(name, "(", arguments, ")")
    replacement <- if (length(bindings$outputs)) {
        paste0(bindings$outputs[[1L]], " <- ", call)
    } else {
        call
    }
    snippet <- code_action_snippet_support(client_capabilities) &&
        refactor_snippet_preserves_quoted_text(context, insertion$point)
    if (snippet) {
        insertion_text <- paste0(
            escape_completion_snippet(insertion$indent),
            "${1:", escape_completion_snippet(name), "}",
            escape_completion_snippet(paste0(
                " <- function(", arguments, ") {\n", body, "\n", insertion$indent, "}\n"
            ))
        )
        replacement <- paste0(
            if (length(bindings$outputs)) {
                escape_completion_snippet(paste0(bindings$outputs[[1L]], " <- "))
            } else {
                ""
            },
            "$1", escape_completion_snippet(paste0("(", arguments, ")")), "$0"
        )
    }
    edits <- refactor_insert_and_replace(
        document,
        insertion$point,
        insertion_text,
        context$range,
        replacement,
        snippet = snippet
    )
    list(
        title = "Extract selection to function",
        kind = CodeActionKind$RefactorExtract,
        edit = code_action_workspace_edit(
            uri, edits, document, client_capabilities
        )
    )
}

#' Find an indexed symbol occurrence at a requested range
#' @noRd
refactor_occurrence_at_range <- function(index, item_range) {
    if (is.null(index) || !length(index$name)) {
        return(NULL)
    }
    point <- item_range$start
    candidates <- which(refactor_at_or_before(index$line, index$code_point_col, point$row, point$col) &
            refactor_at_or_before(point$row, point$col, index$end_line, index$code_point_end_col))
    if (!length(candidates)) {
        return(NULL)
    }
    candidates[[1L]]
}

#' Compute the full-line range used to remove a declaration
#' @inheritParams server-objects
#' @noRd
refactor_declaration_removal_range <- function(document, assignment_range) {
    start_row <- assignment_range$start$row
    end_row <- assignment_range$end$row
    prefix <- substr(
        document$line0(start_row), 1L, assignment_range$start$col
    )
    suffix <- substr(
        document$line0(end_row), assignment_range$end$col + 1L,
        nchar(document$line0(end_row))
    )
    if (!grepl("^[ \\t]*$", prefix) || !grepl("^[ \\t]*$", suffix)) {
        return(NULL)
    }
    end <- if (end_row + 1L < document$nline) {
        list(row = end_row + 1L, col = 0L)
    } else {
        list(row = end_row, col = nchar(document$line0(end_row)))
    }
    list(start = list(row = start_row, col = 0L), end = end)
}

#' Create an inline-local-variable code action
#' @noRd
# A binding read or overloaded operator can force promises or invoke an
# active binding. Only closed integer/double literal arithmetic within these
# bounds is movable across an arbitrary consumer (including lazy calls).
refactor_inline_literal <- function(s, node, base_operator) {
    children <- syntax_children(s, node)
    parts <- s$token[children]
    if (length(parts) == 1L && parts %in% c("NUM_CONST", "STR_CONST", "NULL_CONST")) return(TRUE)
    args <- children[parts == "expr"]
    op <- children[parts != "expr"]
    if (length(op) != 1L || !length(args) || length(args) > 2L ||
            !s$text[[op]] %in% c("+", "-", "*") || !base_operator(op)) return(FALSE)
    all(vapply(args, function(arg) {
        tokens <- syntax_children(s, arg)
        if (length(tokens) != 1L || s$token[[tokens]] != "NUM_CONST") return(FALSE)
        value <- tryCatch(str2lang(s$text[[tokens]]), error = function(e) NULL)
        is.numeric(value) && length(value) == 1L && is.finite(value) && abs(value) <= 32767
    }, logical(1L)))
}

refactor_inline_eager_use <- function(s, use, eager, base_operator) {
    while (use != eager) {
        parent <- s$parent_row[[use]]
        if (!parent) return(FALSE)
        children <- syntax_children(s, parent)
        children <- children[s$token[children] != "COMMENT"]
        if (length(children) != 3L || use != children[[1L]] ||
                !s$text[[children[[2L]]]] %in% c("+", "-", "*", "/", "^", "%%", "%/%") ||
                !base_operator(children[[2L]])) return(FALSE)
        # These primitive operators force the first operand before evaluating
        # the second. An intervening call or an earlier operand could skip or
        # reorder the expression being inlined.
        use <- parent
    }
    TRUE
}

# Test execution order across standalone brace statements. A block used as an
# assignment value, call argument or conditional body cannot be stepped over.
refactor_inline_sequence <- function(s, assignment, read, literal) {
    sibling <- function(row, before = FALSE) {
        children <- syntax_children(s, s$parent_row[[row]])
        expr <- children[s$token[children] == "expr"]
        rank <- s$order_rank[[row]]
        adjacent <- if (before) utils::tail(expr[s$order_rank[expr] < rank], 1L) else utils::head(expr[s$order_rank[expr] > rank], 1L)
        if (length(adjacent)) adjacent[[1L]] else 0L
    }
    container <- s$parent_row[[assignment]]
    read_parent <- s$parent_row[[read]]
    if (container != read_parent) {
        read_range <- refactor_node_range(s, read)
        while (container && !refactor_range_contains(refactor_node_range(s, container), read_range)) {
            if (!literal && sibling(assignment)) return(FALSE)
            assignment <- container
            container <- s$parent_row[[assignment]]
            if (!refactor_sequence_container(s, container)) return(FALSE)
        }
        if (!literal) {
            while (read_parent != container) {
                if (sibling(read, before = TRUE)) return(FALSE)
                read <- read_parent
                read_parent <- s$parent_row[[read]]
                if (!refactor_sequence_container(s, read_parent)) return(FALSE)
            }
        }
    }
    literal || sibling(assignment) == read
}

#' @inheritParams server-objects document
#' @inheritParams optional-server-objects workspace
#' @noRd
refactor_inline_variable_action <- function(uri, workspace, document,
    item_range, client_capabilities = NULL) {
    if (is.null(workspace) || !check_r_region(document, item_range$start)) {
        return(NULL)
    }
    parse_data <- current_parse_data(uri, workspace, document)
    if (is.null(parse_data) || !partial_root_contains(parse_data, item_range$start, item_range$end)) {
        return(NULL)
    }
    index <- parse_data$reference_index
    selected <- refactor_occurrence_at_range(index, item_range)
    if (is.null(selected)) {
        return(NULL)
    }
    definition_key <- index$definition_key[[selected]]
    if (!startsWith(definition_key, paste0("local:", uri, ":"))) {
        return(NULL)
    }
    same_binding <- which(index$definition_key == definition_key)
    definitions <- same_binding[index$is_definition[same_binding]]
    reads <- same_binding[!index$is_definition[same_binding]]
    if (length(definitions) != 1L || length(reads) != 1L ||
            !identical(index$definition_kind[[definitions]], "variable")) {
        return(NULL)
    }
    definition_range <- refactor_occurrence_range(index, definitions)
    read_range <- refactor_occurrence_range(index, reads)
    if (refactor_compare_point(read_range$start, definition_range$end) <= 0L) {
        return(NULL)
    }

    s <- refactor_syntax(parse_data)
    if (is.null(s)) return(NULL)
    token_node <- navigation_token(
        list(syntax_data = s),
        definition_range$start$row + 1L,
        definition_range$start$col + 1L
    )
    if (!token_node) {
        return(NULL)
    }
    assignment <- refactor_definition_assignment(s, token_node)
    if (is.null(assignment)) {
        return(NULL)
    }
    parent <- s$parent_row[[assignment$node]]
    if (!refactor_sequence_container(s, parent) ||
            refactor_unsafe_syntax(s, assignment$value)) {
        return(NULL)
    }

    removal_range <- refactor_declaration_removal_range(
        document, refactor_node_range(s, assignment$node)
    )
    if (is.null(removal_range)) {
        return(NULL)
    }
    read_node <- navigation_token(
        list(syntax_data = s),
        read_range$start$row + 1L,
        read_range$start$col + 2L
    )
    if (!read_node || !refactor_range_equal(refactor_node_range(s, read_node), read_range)) {
        return(NULL)
    }
    read_statement <- refactor_statement_context(s, s$parent_row[[read_node]])
    if (is.null(read_statement) ||
            !refactor_expression_movable(s, s$parent_row[[read_node]], read_statement$statement) ||
            refactor_unsafe_syntax(s, read_statement$statement)) {
        return(NULL)
    }

    # Constants can cross statements. A saved expression can read mutable
    # state, including through an environment alias or an active binding.
    # Keep such reads before any intervening computation.
    base_operator <- function(operator) {
        if (is.null(parse_data$syntax_data)) return(FALSE)
        index <- workspace$index
        failed <- if (is.function(index$failed_parse_uris)) index$failed_parse_uris()
        # A failed source in scope can mask the primitive or attach a package
        # that does. Its absence from the available bindings proves nothing.
        if (length(failed) && (!index$contains_path(path_from_uri(uri)) ||
                    any(failed %in% reference_source_scope(workspace, uri)))) return(FALSE)
        name <- s$text[[operator]]
        at <- refactor_node_range(s, operator)$start
        if (length(navigation_definitions(parse_data, at$row + 1L, at$col + 1L, name, last = TRUE))) return(FALSE)
        if (!is.function(workspace$guess_namespace)) return(TRUE)
        owner <- call_with_optional_uri(workspace$guess_namespace, name, isf = TRUE, uri = uri)
        is.null(owner) || identical(owner, "base")
    }
    literal <- refactor_inline_literal(s, assignment$value, base_operator)
    if (!refactor_inline_sequence(s, assignment$node, read_statement$statement, literal)) return(NULL)
    if (!literal) {
        use <- s$parent_row[[read_node]]
        target <- refactor_assignment_parts(s, read_statement$statement)
        eager <- if (is.null(target)) read_statement$statement else target$value
        if (!refactor_inline_eager_use(s, use, eager, base_operator)) return(NULL)
        leaves <- refactor_leaves(s, read_statement$statement)
        writes <- leaves[s$token[leaves] %in% c("LEFT_ASSIGN", "EQ_ASSIGN", "RIGHT_ASSIGN")]
        for (write in writes) {
            if (refactor_compare_point(refactor_node_range(s, s$parent_row[[write]])$end,
                    read_range$start) <= 0L) return(NULL)
        }
    }

    value_text <- refactor_range_text(
        document, refactor_node_range(s, assignment$value)
    )
    edits <- list(
        text_edit(refactor_lsp_range(document, removal_range), ""),
        text_edit(
            refactor_lsp_range(document, read_range),
            paste0("(", value_text, ")")
        )
    )
    list(
        title = sprintf("Inline local variable `%s`", index$name[[selected]]),
        kind = CodeActionKind$RefactorInline,
        edit = code_action_workspace_edit(
            uri, edits, document, client_capabilities
        )
    )
}

#' Return all refactoring actions for a code-action request
#' @inheritParams server-objects document
#' @inheritParams optional-server-objects workspace
#' @noRd
refactor_code_actions <- function(uri, workspace, document, item_range, only,
    client_capabilities = NULL) {
    result <- list()
    if (code_action_kind_requested(CodeActionKind$RefactorExtract, only)) {
        context <- refactor_selection_context(
            uri, workspace, document, item_range
        )
        if (!is.null(context)) {
            variable <- refactor_extract_variable_action(
                uri, workspace, document, context, client_capabilities
            )
            funct <- refactor_extract_function_action(
                uri, workspace, document, context, client_capabilities
            )
            if (!is.null(variable)) result[[length(result) + 1L]] <- variable
            if (!is.null(funct)) result[[length(result) + 1L]] <- funct
        }
    }
    if (code_action_kind_requested(CodeActionKind$RefactorInline, only)) {
        inline <- refactor_inline_variable_action(
            uri, workspace, document, item_range, client_capabilities
        )
        if (!is.null(inline)) result[[length(result) + 1L]] <- inline
    }
    result
}
