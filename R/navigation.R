#' Build shared, serializable syntax and navigation facts in the parse worker
#' @noRd
syntax_parse_data <- function(data) {
    columns <- c("id", "parent", "token", "text", "terminal", "line1", "col1", "line2", "col2")
    if (is.null(data) || !nrow(data)) {
        data <- list(id = integer(), parent = integer(), token = character(),
            text = character(), terminal = logical(), line1 = integer(),
            col1 = integer(), line2 = integer(), col2 = integer())
        ordered <- integer()
    } else {
        data <- as.list(data[columns])
        # Match xmlparsedata's opening-node order, including nested nodes with
        # identical ranges. The native builder also places detached comments
        # according to their ranges, as XML does, rather than their parent id.
        ordered <- order(data$line1, data$col1, -data$line2, -data$col2, data$terminal)
    }
    adjacency <- .Call("syntax_index_c", data, as.integer(ordered), PACKAGE = "languageserver")
    index <- c(data, adjacency)
    index$maxcol <- if (length(data$col1)) max(data$col1, data$col2) + 1L else 1L
    rows <- index$terminals
    index$tokens <- list(line1 = data$line1[rows], col1 = data$col1[rows],
        line2 = data$line2[rows], col2 = data$col2[rows], is_string = data$token[rows] == "STR_CONST")
    index
}

#' Serialize parser XML without allocating intermediate R tags and data frames
#' @noRd
syntax_xml <- function(syntax) {
    result <- .Call("syntax_xml_c", syntax, PACKAGE = "languageserver")
    if (!is.null(result)) return(result)
    columns <- c("token", "text", "terminal", "line1", "col1", "line2", "col2")
    data <- list2DF(syntax[columns])
    data$parent <- integer(nrow(data))
    xmlparsedata::xml_parse_data(data)
}

# Stored worker snapshots keep the rank of each row and omit the inverse
# permutation. Use exact lookup because $order can partially match order_rank.
syntax_preorder <- function(syntax) {
    rows <- syntax[["order"]]
    if (is.null(rows)) order(syntax$order_rank, method = "radix") else rows
}

syntax_descendants <- function(syntax, row, ordered = syntax_preorder(syntax)) {
    last <- row
    while (syntax$child_start[[last]] <= syntax$child_end[[last]]) last <- syntax$children[[syntax$child_end[[last]]]]
    if (last == row) return(integer())
    ordered[seq.int(syntax$order_rank[[row]] + 1L, syntax$order_rank[[last]])]
}

# Step over comment siblings in an accepted compact parse.
syntax_next_code_row <- function(syntax, row) {
    if (row && is.null(syntax$next_sibling)) {
        parent <- syntax$parent_row[[row]]
        siblings <- if (parent) syntax$children else syntax$roots
        lo <- if (parent) syntax$child_start[[parent]] else 1L
        last <- if (parent) syntax$child_end[[parent]] else length(siblings)
        hi <- last
        rank <- syntax$order_rank[[row]]
        # Siblings are packed in preorder. Find the successor without copying
        # the entire argument list once for every tag in a wide class.
        while (lo <= hi) {
            mid <- lo + (hi - lo) %/% 2L
            if (syntax$order_rank[[siblings[[mid]]]] <= rank) lo <- mid + 1L else hi <- mid - 1L
        }
        while (lo <= last) {
            next_row <- siblings[[lo]]
            if (syntax$token[[next_row]] != "COMMENT") return(next_row)
            lo <- lo + 1L
        }
        return(0L)
    }
    while (row) {
        row <- syntax$next_sibling[[row]]
        if (!row || syntax$token[[row]] != "COMMENT") break
    }
    row
}

#' Convert occurrences on each Unicode line in one batch
#' @noRd
syntax_unit_columns <- function(content, lines, start, end, non_ascii = NULL) {
    if (is.null(non_ascii)) {
        non_ascii <- nchar(content, type = "bytes") != nchar(content, type = "chars")
    }
    selected <- which(!is.na(lines) & non_ascii[lines])
    for (indices in split(selected, lines[selected])) {
        units <- code_point_to_unit(content[[lines[[indices[[1L]]]]]],
            c(start[indices], end[indices]))
        n <- length(indices)
        start[indices] <- units[seq_len(n)]
        end[indices] <- units[n + seq_len(n)]
    }
    list(start = start, end = end)
}

# The raw row captures retain the identity used by lexical and refactoring
# indexes, including the expression wrapper around the target name.
navigation_assignment_pattern <- local({
    target <- "r_node('expr', .child=r_node('SYMBOL', .prev=absent(r_node()), .next=absent(r_node()))@name)@target"
    paste0("select(r_node(.child=either(",
        "r_node(c('LEFT_ASSIGN','EQ_ASSIGN'), .prev_code=", target, ", .next_code=r_node('expr')@value)@op,",
        "r_node('RIGHT_ASSIGN', .prev_code=r_node('expr')@value, .next_code=", target, ")@op))@site, ",
        "site=row(site), target=row(target), name=row(name), value=row(value), op=row(op))")
})

navigation_function_pattern <- r"(select(
    r_node(.child=r_node(c("FUNCTION", "OP-LAMBDA", "'\\\\'")))@fn, fn=row(fn)))"

navigation_records <- function(s) {
    token <- s$token
    operators <- which(token %in% c("LEFT_ASSIGN", "EQ_ASSIGN", "RIGHT_ASSIGN"))
    sites <- syntax_query_rows(s, navigation_assignment_pattern, roots = unique(s$parent_row[operators]))
    formals <- syntax_query_rows(s, "select(r_node('SYMBOL_FORMALS', .parent=r_node()@fn)@arg,
        arg=row(arg), scope=row(fn))")
    loops <- syntax_query_rows(s, "select(r_node('forcond', .parent=r_node()@loop,
        .child=r_node('SYMBOL')@var), arg=row(var), scope=row(loop))")
    if (is.null(sites) || is.null(formals) || is.null(loops)) return(NULL)

    # Simple navigation can reuse a pending parse only when all assignments
    # and evaluations are accounted for. This is a lexical visibility policy.
    left <- operators[token[operators] != "RIGHT_ASSIGN"]
    parens <- s$parent_row[token == "'('"]
    simple <- !any(parens == 0L) && all(s$function_close[parens] > 0L) &&
        all(operators %in% sites$op) && all(s$text[left] %in% c("<-", "=")) &&
        all(token[s$terminals] %in% c("LEFT_ASSIGN", "EQ_ASSIGN", "SYMBOL", "SYMBOL_FORMALS",
            "NUM_CONST", "STR_CONST", "NULL_CONST", "FUNCTION", "COMMENT", "'('", "')'", "'{'", "'}'",
            "','", "EQ_FORMALS", "'+'", "'-'", "'*'", "'/'", "'^'"))
    sites <- sites[order(s$order_rank[sites$site]), , drop = FALSE]
    functions <- syntax_query_rows(s, navigation_function_pattern, roots = sites$value[token[sites$op] != "RIGHT_ASSIGN"])
    if (is.null(functions)) return(NULL)
    fn <- integer(nrow(sites))
    selected <- token[sites$op] != "RIGHT_ASSIGN" & sites$value %in% functions$fn
    fn[selected] <- sites$value[selected]

    formals <- formals[s$function_close[formals$scope] > 0L, , drop = FALSE]
    scope_name <- c(formals$arg, loops$arg)
    order <- order(s$order_rank[scope_name])
    records <- list(node = sites$site, name = sites$name, value = sites$value, "function" = fn,
        scope = c(formals$scope, loops$scope)[order], scope_name = scope_name[order],
        scope_hover = c(formals$scope, loops$arg)[order])
    attr(records, "simple_bindings") <- simple
    records
}

#' Index local declaration histories without changing legacy navigation scope
#' @noRd
navigation_parse_data <- function(syntax, records = navigation_records(syntax)) {
    if (is.null(records)) records <- .Call("navigation_index_c", syntax, PACKAGE = "languageserver")
    make_groups <- function(rows, names) {
        list2env(split(rows, names), hash = TRUE, parent = emptyenv())
    }
    records$by_name <- make_groups(seq_along(records$node), reference_symbol_names(syntax$text[records$name]))
    scope_names <- paste(records$scope, reference_symbol_names(syntax$text[records$scope_name]), sep = "\r")
    records$by_scope_name <- make_groups(seq_along(records$scope), scope_names)
    records$cache <- new.env(hash = TRUE, parent = emptyenv())
    records$bytes <- sum(vapply(list(records$by_name, records$by_scope_name), function(groups) {
        as.numeric(utils::object.size(as.list(groups)))
    }, numeric(1L)))
    records
}

# XML-only worker snapshots keep the same source extents. Rehydrate their
# navigation tables once so hover and signature use the same structural rules.
navigation_snapshot <- function(parsed) {
    if (is.null(parsed) || (!is.null(parsed$syntax_data) && !is.null(parsed$navigation_data))) return(parsed)
    cached <- parsed$legacy_navigation
    if (!is.null(cached)) return(cached)
    syntax <- refactor_syntax(parsed)
    if (is.null(syntax)) return(NULL)
    view <- list(syntax_data = syntax, navigation_data = navigation_parse_data(syntax))
    if (is.environment(parsed)) parsed$legacy_navigation <- view
    view
}

navigation_exclude_masked <- function(syntax, records, masked) {
    keep <- !records$name %in% masked
    scopes <- !records$scope_name %in% masked
    if (all(keep) && all(scopes)) return(records)
    assignments <- c("node", "name", "value", "function")
    records[assignments] <- lapply(records[assignments], "[", keep)
    scoped <- c("scope", "scope_name", "scope_hover")
    records[scoped] <- lapply(records[scoped], "[", scopes)
    navigation_parse_data(syntax, records)
}

# Binary lookup returns an index into the ordered terminal rows.
syntax_token_index <- function(syntax, line, col) {
    .Call("navigation_find_token_c", PACKAGE = "languageserver",
        syntax$tokens$line1, syntax$tokens$col1, syntax$tokens$line2, syntax$tokens$col2,
        syntax$tokens$is_string, as.integer(c(line, col)))
}

#' Find a token using the shared terminal interval index
#'
#' At a shared boundary, providers can prefer specific tokens that start
#' under the cursor. Other tokens keep the usual end-of-identifier behavior.
#' @noRd
navigation_token <- function(parse_data, line, col, prefer_start = NULL) {
    syntax <- parse_data$syntax_data
    if (is.null(syntax)) return(NULL)
    rows <- syntax$terminals
    selected <- syntax_token_index(syntax, line, col)
    if (!selected) return(0L)
    if (!is.null(prefer_start) && selected < length(rows)) {
        following <- rows[[selected + 1L]]
        if (syntax$line1[[following]] == line && syntax$col1[[following]] == col &&
                (isTRUE(prefer_start) || syntax$token[[following]] %in% prefer_start)) return(following)
    }
    rows[[selected]]
}

#' Query declaration histories in the same order as the legacy XPath union
#' @noRd
navigation_definitions <- function(parse_data, line, col, name,
    mode = "definition", token = 0L, last = FALSE) {
    name <- reference_symbol_names(name)
    syntax <- parse_data$syntax_data
    index <- parse_data$navigation_data
    if (is.null(syntax) || is.null(index)) return(NULL)
    candidates <- get0(name, envir = index$by_name, inherits = FALSE, ifnotfound = integer())
    result <- .Call("navigation_select_c", syntax, index, candidates,
        as.integer(c(line, col, token)), match(mode, c("definition", "hover", "signature")),
        as.logical(last), PACKAGE = "languageserver")
    if (mode == "signature") return(result)

    scopes <- .Call("syntax_enclosing_c", syntax, as.integer(c(line, col)), PACKAGE = "languageserver")
    for (scope in scopes) {
        selected <- get0(paste(scope, name, sep = "\r"), envir = index$by_scope_name,
            inherits = FALSE, ifnotfound = integer())
        selected <- selected[syntax$line1[index$scope_name[selected]] <= line]
        if (length(selected)) {
            nodes <- if (mode == "hover") index$scope_hover[selected] else index$scope_name[selected]
            result <- if (last) utils::tail(nodes, 1L) else c(result, nodes)
        }
    }
    if (last) result else unique(result)
}

#' Syntax ranges use code points and inclusive parser endpoints
#' @inheritParams server-objects
#' @noRd
navigation_range <- function(document, syntax, row) {
    range(start = document$to_lsp_position(syntax$line1[[row]] - 1L, syntax$col1[[row]] - 1L),
        end = document$to_lsp_position(syntax$line2[[row]] - 1L, syntax$col2[[row]]))
}

#' Format and memoize a local function's header without allocating its body
#' @inheritParams server-objects
#' @noRd
navigation_signature <- function(document, parse_data, row, symbol) {
    index <- parse_data$navigation_data
    key <- paste0("signature:", row, ":", symbol)
    found <- get0(key, envir = index$cache, inherits = FALSE)
    if (!is.null(found)) return(found)
    syntax <- parse_data$syntax_data
    closing <- syntax$function_close[[row]]
    text <- get_range_text(document$content,
        syntax$line1[[row]], syntax$col1[[row]], syntax$line2[[closing]], syntax$col2[[closing]])
    found <- analysis_function_header(document, text, symbol)$signature
    assign(key, found, envir = index$cache)
    found
}

#' Documentation is immutable for the lifetime of an accepted parse
#' @inheritParams server-objects
#' @noRd
navigation_documentation <- function(document, parse_data, line) {
    cache <- parse_data$navigation_data$cache
    key <- paste0("documentation:", line)
    if (exists(key, envir = cache, inherits = FALSE)) return(get(key, envir = cache))
    first <- detect_comments(document$content, line - 1L) + 1L
    comments <- if (first < line) document$content[seq.int(first, line - 1L)] else character()
    doc <- analysis_documentation(document, comments)
    assign(key, doc, envir = cache)
    doc
}

#' Resolve preceding call tokens for named-argument hover
#' @noRd
navigation_argument_call <- function(syntax, row) {
    calls <- syntax_query_rows(syntax, "select(r_node(.before=r_node('expr',
        .child=r_node('SYMBOL_FUNCTION_CALL')@call)@head), head=row(head), name=text(call))", roots = row)
    if (!NROW(calls)) return(NULL)
    head <- calls$head[[1L]]
    packages <- syntax_query_rows(syntax, "select(r_node(.child=r_node('SYMBOL_PACKAGE')@pkg),
        package=text(pkg))", roots = head)
    list(name = calls$name[[1L]], package = if (NROW(packages)) packages$package[[1L]])
}

# A function's direct formals exclude parameters of nested functions.
navigation_formals <- function(syntax, declaration) {
    result <- syntax_query_rows(syntax, "select(r_node(.child=r_node('SYMBOL_FORMALS')@arg),
        formal=row(arg), name=text(arg))", roots = declaration)
    if (!is.null(result)) return(result)
    children <- syntax_children(syntax, declaration)
    formals <- children[syntax$token[children] == "SYMBOL_FORMALS"]
    data.frame(formal = formals, name = syntax$text[formals], stringsAsFactors = FALSE)
}

navigation_bare_symbol <- function(syntax, row) {
    hits <- syntax_query_rows(syntax, "select(r_node(.parent=r_node(),
        .prev=absent(r_node()), .next=absent(r_node()))@name, token=row(name))", roots = row)
    NROW(hits) > 0L
}

#' Whether a symbol follows a dollar operator amongst its direct siblings
#' @noRd
navigation_after_dollar <- function(syntax, row) {
    hits <- syntax_query_rows(syntax, r"(select(r_node(.before=r_node(c("'$'", "OP-DOLLAR")))@key, key=row(key)))",
        roots = row)
    NROW(hits) > 0L
}

#' Indexed local hover, retaining package and member fallbacks
#' @inheritParams server-objects document
#' @inheritParams workspace-view
#' @noRd
navigation_hover <- function(uri, workspace, document, parse_data, line, col, env_row = NULL) {
    syntax <- parse_data$syntax_data
    # The key of a verified .env$name reads the enclosing lexical scope.
    row <- if (is.null(env_row)) navigation_token(parse_data, line, col) else env_row
    empty <- list(contents = NULL, resolved = FALSE)
    if (!row) return(empty)
    kind <- syntax$token[[row]]
    name <- syntax$text[[row]]
    if (kind %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL")) {
        if (is.null(env_row) && navigation_after_dollar(syntax, row)) return(empty)
        found <- navigation_definitions(parse_data, line, col, name, "hover", row, last = TRUE)
        if (!length(found)) return(empty)
        declaration <- found[[1L]]
        hits <- syntax_query_rows(syntax, "select(r_node(.child=r_node(c('LEFT_ASSIGN','RIGHT_ASSIGN','EQ_ASSIGN')),
            .child=r_node('expr')@value), value=row(value))", roots = declaration)
        functions <- hits$value[syntax$function_close[hits$value] > 0L]
        if (length(functions)) {
            first <- syntax$line1[[functions[[1L]]]]
            text <- navigation_signature(document, parse_data, functions[[1L]], name)
        } else {
            first <- syntax$line1[[declaration]]
            text <- trimws(document$content[[first]])
        }
        doc <- navigation_documentation(document, parse_data, first)
        doc_string <- if (is.character(doc)) doc else if (is.list(doc)) {
            if (is.null(doc$markdown)) doc$description else doc$markdown
        }
        return(list(contents = c(sprintf("```r\n%s\n```", text), doc_string), resolved = TRUE))
    }
    if (kind == "SYMBOL_SUB") {
        call <- navigation_argument_call(syntax, row)
        if (is.null(call)) return(empty)
        if (is.null(call$package)) {
            found <- navigation_definitions(parse_data, line, col, call$name, "signature", last = TRUE)
            if (length(found)) {
                declaration <- found[[1L]]
                doc <- navigation_documentation(document, parse_data, syntax$line1[[declaration]])
                contents <- NULL
                if (is.list(doc)) {
                    description <- doc$arguments[[name]]
                    if (!is.null(description)) contents <- c(
                        sprintf("```r\n%s\n```", navigation_signature(document, parse_data, declaration, call$name)),
                        sprintf("`%s` - %s", name, description))
                }
                return(list(contents = contents, resolved = TRUE))
            }
        }
        return(list(contents = function_argument_hover_contents(workspace, call$name, call$package, name, uri), resolved = TRUE))
    }
    if (kind == "SYMBOL_FORMALS") {
        declaration <- syntax$parent_row[[row]]
        doc <- navigation_documentation(document, parse_data, syntax$line1[[declaration]])
        contents <- if (is.list(doc) && !is.null(doc$arguments[[name]])) sprintf("`%s` - %s", name, doc$arguments[[name]])
        return(list(contents = contents, resolved = TRUE))
    }
    if (kind == "SYMBOL_PACKAGE") {
        contents <- package_hover_contents(name, workspace$package_context)
        return(list(contents = contents, resolved = TRUE))
    }
    operators <- substr(kind, 1L, 1L) == "'" || startsWith(kind, "OP-")
    list(contents = NULL, resolved = kind %in% c("SLOT", "STR_CONST", "COMMENT") || operators)
}
