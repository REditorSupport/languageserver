#' Build serializable indexes for viewport providers in the parse worker
#' @noRd
range_provider_parse_data <- function(data, content, syntax = NULL) {
    if (is.null(syntax) && NROW(data)) syntax <- syntax_parse_data(data)
    empty <- list(
        variables = list(
            name = character(), line = integer(), col = integer(),
            end_line = integer(), end_col = integer()
        ),
        calls = list(
            name = character(), package = character(),
            first_argument = integer(), last_argument = integer(),
            line = integer(), col = integer(),
            end_line = integer(), end_col = integer(),
            context_line = integer(), context_col = integer(), implicit_argument = logical(),
            opening_line = integer(), opening_col = integer(), member = logical()
        ),
        arguments = list(
            call = integer(), line = integer(), col = integer(),
            name = character(), symbol = character(), present = logical()
        ),
        argument_order = integer(),
        argument_lines = integer(),
        strings = range_provider_strings(syntax)
    )
    if (is.null(data) || !nrow(data)) return(empty)

    if (!is.null(syntax$id_next) && length(syntax$id_next) != nrow(data)) stop("invalid shared provider syntax")
    index <- viewport_syntax_matches(syntax, data)
    variable_rows <- index$variable
    # Concrete leaves arrive in physical source order from the query.
    empty$variables <- list(
        name = reference_symbol_names(data$text[variable_rows]),
        line = as.integer(data$line1[variable_rows] - 1L),
        col = as.integer(data$col1[variable_rows] - 1L),
        end_line = as.integer(data$line2[variable_rows] - 1L),
        end_col = data$col2[variable_rows]
    )

    # Store UTF-16 positions once. Different columns on the same Unicode line
    # are converted together rather than rescanning that line per occurrence.
    non_ascii <- nchar(content, type = "bytes") != nchar(content, type = "chars")
    has_unicode <- any(non_ascii)
    convert_columns <- function(lines, cols) {
        if (!has_unicode) return(cols)
        convert <- which(non_ascii[lines + 1L] & !is.na(lines))
        if (!length(convert)) return(cols)
        by_line <- split(convert, lines[convert])
        for (indices in by_line) {
            cols[indices] <- code_point_to_unit(content[[lines[indices[[1L]]] + 1L]], cols[indices])
        }
        cols
    }
    empty$variables$col <- convert_columns(empty$variables$line, empty$variables$col)
    empty$variables$end_col <- convert_columns(empty$variables$end_line, empty$variables$end_col)

    text_at <- function(rows) {
        result <- rep(NA_character_, length(rows))
        present <- rows > 0L
        result[present] <- data$text[rows[present]]
        result
    }
    context <- ifelse(index$pipe > 0L, index$pipe, index$call)
    bound_calls <- integer()
    if (":=" %in% data$text) {
        binds <- data$parent[data$token == "LEFT_ASSIGN" & data$text == ":="]
        bound_calls <- which(data$parent[index$call] %in% binds)
        context[bound_calls] <- match(data$parent[index$call[bound_calls]], data$id)
    }
    empty$calls <- list(
        name = data$text[index[["function"]]],
        package = text_at(index$package),
        first_argument = index$first_argument,
        last_argument = index$last_argument,
        opening_line = as.integer(data$line1[index$opening] - 1L),
        opening_col = convert_columns(data$line1[index$opening] - 1L, data$col1[index$opening] - 1L),
        member = as.logical(index$member),
        line = as.integer(data$line1[index$call] - 1L),
        col = convert_columns(data$line1[index$call] - 1L, data$col1[index$call] - 1L),
        end_line = as.integer(data$line2[index$call] - 1L),
        end_col = convert_columns(data$line2[index$call] - 1L, data$col2[index$call]),
        context_line = as.integer(data$line1[context] - 1L),
        context_col = convert_columns(data$line1[context] - 1L, data$col1[context] - 1L),
        implicit_argument = as.logical(index$implicit_argument)
    )
    if (length(bound_calls)) empty$calls$named_bind <- seq_along(index$call) %in% bound_calls
    first <- index$argument_first
    present <- first > 0L
    line <- col <- rep(NA_integer_, length(first))
    line[present] <- data$line1[first[present]] - 1L
    col[present] <- data$col1[first[present]] - 1L
    empty$arguments <- list(
        call = index$argument_call,
        line = line,
        col = convert_columns(line, col),
        name = text_at(index$argument_name),
        symbol = text_at(index$argument_symbol),
        present = present
    )
    argument_order <- which(present)
    argument_order <- argument_order[order(line[argument_order], col[argument_order])]
    empty$argument_order <- argument_order
    empty$argument_lines <- line[argument_order]
    empty
}

# Extract call heads and direct argument slots once for the viewport providers.
# An empty argument occupies a slot, including the sole slot in f().
viewport_syntax_matches <- function(syntax, data) {
    matches <- viewport_query_matches(syntax, data)
    if (!is.null(matches)) return(matches)
    index <- .Call("range_provider_fallback_c", syntax, PACKAGE = "languageserver")
    index$variable <- index$variable[order(syntax$order_rank[index$variable])]
    index$member <- as.logical(index$member)
    index$implicit_argument <- as.logical(index$implicit_argument)
    index
}

viewport_query_matches <- function(syntax, data) {
    variables <- syntax_query_rows(syntax, "select(r_node(c('SYMBOL', 'SYMBOL_FORMALS'),
        .prev_code=absent(r_node(c(\"'$'\", \"'@'\", 'NS_GET', 'NS_GET_INT'))))@v, at=row(v))")$at
    if (is.null(variables)) return(NULL)
    calls <- syntax_query_rows(syntax, "select(r_node(\"'('\",
        .prev_code=r_node(c('expr','expr_or_assign_or_help'), .prev=absent(r_node()),
            .child=either(r_node('SYMBOL_FUNCTION_CALL')@name,
                r_node(c(\"'$'\", \"'@'\"), .next_code=r_node()@name),
                r_node('LBB', .next_code=r_node(.child=r_node('STR_CONST',
                    .next_code=absent(r_node()), .prev=absent(r_node()))@name))))@head,
        .parent=r_node(c('expr', 'expr_or_assign_or_help'),
            .child=r_node(\"')'\"))@call)@open,
        call=row(call), open=row(open), head=row(head), name=row(name))")
    if (is.null(calls)) return(NULL)
    # Parser row order is part of the serialized argument/call index.
    if (is.unsorted(calls$call)) calls <- calls[order(calls$call), , drop = FALSE]
    if (anyDuplicated(calls$call)) calls <- calls[!duplicated(calls$call, fromLast = TRUE), , drop = FALSE]
    # Namespace, member, and pipe operators are much rarer than call heads.
    # Start from their kind postings and project one neighboring expression.
    namespaces <- syntax_query_rows(syntax, "select(r_node('SYMBOL_PACKAGE',
        .parent=r_node()@head)@pkg, head=row(head), pkg=row(pkg))")
    if (is.null(namespaces)) return(NULL)
    pkg <- namespaces$pkg[match(calls$head, namespaces$head)]
    members <- syntax_query_rows(syntax, "select(r_node(c(\"'$'\", \"'@'\", 'LBB'),
        .parent=r_node()@head), head=row(head))")
    if (is.null(members)) return(NULL)
    pipes <- syntax_query_rows(syntax, "select(r_node(c('PIPE','SPECIAL'),
        .text=c('|>','%>%','%<>%','%T>%'), .next_code=r_node()@call)@op, call=row(call), op=row(op))")
    if (is.null(pipes)) return(NULL)
    pipe <- pipes$op[match(calls$call, pipes$call)]
    pairs <- syntax_direct_parts(syntax, calls$call)
    if (is.null(pairs)) return(NULL)
    keep <- data$token[pairs$child] != "COMMENT"
    part_call <- match(pairs$parent[keep], calls$call)
    parts <- pairs$child[keep]
    # Each capture group is already in source order. Only reorder entire
    # groups when the parser's call rows and physical preorder differ.
    if (is.unsorted(part_call)) {
        by_call <- order(part_call, method = "radix")
        parts <- parts[by_call]
        part_call <- part_call[by_call]
    }
    is_end <- data$token[parts] %in% c("','", "')'")
    ends <- which(is_end)
    calls_for_args <- part_call[ends]
    counts <- tabulate(calls_for_args, nrow(calls))
    last_arg <- cumsum(counts)
    first_arg <- last_arg - counts + 1L
    opening <- match(calls$open, parts)
    begins <- c(0L, ends)[seq_along(ends)] + 1L
    begins[first_arg] <- opening + 1L
    present <- begins < ends
    first <- last <- name <- symbol <- integer(length(ends))
    first[present] <- parts[begins[present]]
    last[present] <- parts[ends[present] - 1L]
    tagged <- which(present & ends - begins >= 2L)
    tagged <- tagged[data$token[first[tagged]] == "SYMBOL_SUB" &
            data$token[parts[begins[tagged] + 1L]] == "EQ_SUB"]
    name[tagged] <- first[tagged]
    leaves <- syntax_query_rows(syntax, "select(r_node(c('expr','expr_or_assign_or_help'),
        .child=r_node(c('SYMBOL','PLACEHOLDER'), .prev=absent(r_node()),
            .next=absent(r_node()))@leaf)@value, value=row(value), leaf=row(leaf))", roots = last[present])
    if (is.null(leaves)) return(NULL)
    leaf <- leaves$leaf[match(last, leaves$value)]
    plain <- which(first == last & !is.na(leaf) & data$token[leaf] == "SYMBOL")
    symbol[plain] <- leaf[plain]
    pipe[is.na(pipe)] <- 0L
    pkg[is.na(pkg)] <- 0L
    pipe_rows <- pipe[calls_for_args]
    implicit <- pipe != 0L
    slots <- which(pipe_rows > 0L & !is.na(leaf))
    pipe_tokens <- data$token[pipe_rows[slots]]
    values <- leaf[slots]
    native <- pipe_tokens == "PIPE" & name[slots] > 0L & data$token[values] == "PLACEHOLDER"
    dot <- pipe_tokens == "SPECIAL" & data$text[values] == "."
    implicit[calls_for_args[slots[native | dot]]] <- FALSE
    list(variable = variables, call = calls$call, `function` = calls$name, package = pkg,
        first_argument = first_arg, last_argument = last_arg, pipe = pipe, opening = calls$open,
        member = calls$head %in% members$head, implicit_argument = implicit, argument_call = calls_for_args,
        argument_first = first, argument_name = name, argument_symbol = symbol)
}

# Pre-index snapshots retain XML or a reconstructible compact tree. Recover the
# viewport columns once so all request paths use the same projections.
viewport_parse_index <- function(parsed, content) {
    if (!is.null(parsed$range_data)) return(parsed$range_data)
    if (is.null(parsed$xml_data) && is.null(parsed$xml_doc) && !isTRUE(parsed$xml_deferred)) return(NULL)
    s <- refactor_syntax(parsed)
    if (is.null(s)) return(NULL)
    data <- list2DF(s[c("id", "token", "text", "terminal", "line1", "col1", "line2", "col2")])
    data$parent <- c(0L, s$id)[s$parent_row + 1L]
    result <- range_provider_parse_data(data, content)
    if (is.environment(parsed)) parsed$range_data <- result
    result
}

# Document links and colors need only complete single-line string literals.
range_provider_strings <- function(data) {
    literals <- syntax_query_rows(data, "select(r_node('STR_CONST')@s,
        line=line(s), col1=col(s), col2=end_col(s), where=line(s) == end_line(s))")
    if (is.null(literals)) {
        rows <- which(data$token == "STR_CONST" & data$line1 == data$line2)
        if (length(rows)) rows <- rows[order(data$line1[rows], data$col1[rows])]
        literals <- list(line = data$line1[rows], col1 = data$col1[rows], col2 = data$col2[rows])
    }
    width <- literals$col2 - literals$col1
    keep <- which(width > 1L & width <= 256L)
    list(line = as.integer(literals$line[keep]), col1 = as.integer(literals$col1[keep]),
        col2 = as.integer(literals$col2[keep]))
}

#' Select an inclusive interval of a sorted line index without a full scan
#' @noRd
range_line_indices <- function(lines, first, last) {
    bounds <- .Call("range_line_bounds_c", lines, first, last, PACKAGE = "languageserver")
    if (bounds[[1L]] > bounds[[2L]]) integer() else seq.int(bounds[[1L]], bounds[[2L]])
}

#' Select positions in the half-open range used by LSP requests
#' @noRd
range_position_selected <- function(line, col, request_range) {
    start <- request_range$start
    end <- request_range$end
    (line > start$line | line == start$line & col >= start$character) &
        (line < end$line | line == end$line & col < end$character)
}
