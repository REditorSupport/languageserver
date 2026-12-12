#' Semantic Token Types and Modifiers
#'
#' Define the legend for semantic tokens
#' @noRd

# Token types for R code
SemanticTokenTypes <- list(
    namespace = 0L,
    type = 1L,
    class = 2L,
    enum = 3L,
    interface = 4L,
    struct = 5L,
    typeParameter = 6L,
    parameter = 7L,
    variable = 8L,
    property = 9L,
    enumMember = 10L,
    event = 11L,
    `function` = 12L,
    method = 13L,
    macro = 14L,
    keyword = 15L,
    modifier = 16L,
    comment = 17L,
    string = 18L,
    number = 19L,
    regexp = 20L,
    operator = 21L,
    decorator = 22L,
    label = 23L
)

# Token modifiers
SemanticTokenModifiers <- list(
    declaration = 0L,
    definition = 1L,
    readonly = 2L,
    static = 3L,
    deprecated = 4L,
    abstract = 5L,
    async = 6L,
    modification = 7L,
    documentation = 8L,
    defaultLibrary = 9L
)

semantic_declaration_modifier <- bitwShiftL(1L, SemanticTokenModifiers$declaration)
semantic_documentation_modifier <- bitwShiftL(1L, SemanticTokenModifiers$documentation)
semantic_readonly_default_modifier <- bitwOr(
    bitwShiftL(1L, SemanticTokenModifiers$readonly),
    bitwShiftL(1L, SemanticTokenModifiers$defaultLibrary)
)

semantic_boolean_constants <- c("TRUE", "FALSE")
semantic_numeric_builtin_constants <- c(
    "Inf", "NaN", "NA",
    "NA_integer_", "NA_real_", "NA_complex_", "NA_character_"
)

is_semantic_ellipsis_symbol <- function(text) {
    text == "..." | grepl("^\\.\\.[0-9]+$", text)
}

#' Row indices of the target symbol for each assignment operator row
#' @noRd
assignment_target_symbol_rows <- function(data, assign_rows, id_parent) {
    if (!length(assign_rows)) return(integer())
    is_right <- data$token[assign_rows] == "RIGHT_ASSIGN"
    expr_rows <- which(data$token == "expr" & data$parent %in% data$parent[assign_rows])
    left_exprs <- expr_rows[data$parent[expr_rows] %in% data$parent[assign_rows[!is_right]]]
    right_exprs <- expr_rows[data$parent[expr_rows] %in% data$parent[assign_rows[is_right]]]
    target_ids <- data$id[c(
        left_exprs[!duplicated(data$parent[left_exprs])],
        right_exprs[!duplicated(data$parent[right_exprs], fromLast = TRUE)]
    )]
    sym_rows <- which(data$token == "SYMBOL" & data$parent > 0L)
    p <- data$parent[sym_rows]
    repeat {
        move <- p > 0L & !(p %in% target_ids)
        if (!any(move)) break
        p[move] <- id_parent[p[move]]
    }
    m <- match(target_ids, p, nomatch = 0L)
    sym_rows[m[m > 0L]]
}

#' Innermost enclosing function `<expr>` id for each row (0L if top-level)
#' @noRd
enclosing_function_scope_ids <- function(rows, data, id_parent) {
    fn_parents <- unique(data$parent[
        data$token %in% c("FUNCTION", "\\", "'\\'", "'\\\\'") &
            data$parent > 0L
    ])
    p <- data$parent[rows]
    repeat {
        move <- p > 0L & !(p %in% fn_parents)
        if (!any(move)) break
        p[move] <- id_parent[p[move]]
    }
    p
}

#' Local variable and loop-variable binding scopes for candidate symbols
#' @noRd
local_symbol_binding_scopes <- function(data, cand_rows, cand_names, id_parent) {
    assign_rows <- which(
        data$token %in% c("LEFT_ASSIGN", "EQ_ASSIGN", "RIGHT_ASSIGN") &
            data$text %in% c("<-", "=", "->") &
            data$parent > 0L
    )
    target_rows <- assignment_target_symbol_rows(data, assign_rows, id_parent)
    assigned_idx <- which(cand_rows %in% target_rows)

    forcond_ids <- data$id[data$token == "forcond"]
    for_idx <- if (length(forcond_ids)) {
        which(data$parent[cand_rows] %in% forcond_ids)
    } else {
        integer()
    }

    bind_idx <- unique(c(assigned_idx, for_idx))
    if (!length(bind_idx)) {
        return(list(scope_ids = integer(), names = character()))
    }

    fn_scope <- enclosing_function_scope_ids(cand_rows[bind_idx], data, id_parent)
    bind_names <- cand_names[bind_idx]
    in_fn <- fn_scope > 0L
    scope_ids <- fn_scope[in_fn]
    scope_names <- bind_names[in_fn]

    if (length(for_idx)) {
        for_expr_ids <- id_parent[data$parent[cand_rows[for_idx]]]
        valid_for <- for_expr_ids > 0L
        scope_ids <- c(scope_ids, for_expr_ids[valid_for])
        scope_names <- c(scope_names, cand_names[for_idx[valid_for]])
    }

    list(
        scope_ids = as.integer(scope_ids),
        names = scope_names
    )
}

#' Classify source reads of a function formal within its binding scope
#' @noRd
formal_parameter_symbol_ids <- function(data, syntax, plain_symbols) {
    formal_rows <- syntax_query_rows(syntax, "select(r_node('SYMBOL_FORMALS')@f,
        at=row(f), where=text(f) != '...' & text(f) != '`...`')")$at
    if (is.null(formal_rows)) {
        formal_rows <- which(data$token == "SYMBOL_FORMALS" & !data$text %in% c("...", "`...`"))
    }
    formal_rows <- formal_rows[data$parent[formal_rows] > 0L]
    if (!length(formal_rows)) return(integer())
    formal_names <- reference_symbol_names(data$text[formal_rows])
    unique_names <- unique(formal_names)
    sym_rows <- plain_symbols[data$parent[plain_symbols] > 0L]
    sym_names <- reference_symbol_names(data$text[sym_rows])
    in_formals <- sym_names %in% unique_names
    cand_rows <- sym_rows[in_formals]
    if (!length(cand_rows)) return(integer())
    cand_names <- sym_names[in_formals]

    max_id <- max(data$id, data$parent, 0L)
    id_parent <- integer(max_id)
    valid_nodes <- data$id > 0L & data$parent > 0L
    id_parent[data$id[valid_nodes]] <- data$parent[valid_nodes]

    local_bindings <- local_symbol_binding_scopes(
        data, cand_rows, cand_names, id_parent
    )

    formal_parents <- data$parent[formal_rows]
    is_scope <- logical(max_id)
    is_scope[c(formal_parents, local_bindings$scope_ids)] <- TRUE
    # Index only bindings that occur. Formals come first so match() retains
    # their precedence over a local assignment in the same scope.
    bindings <- paste(formal_parents, formal_names, sep = ":")
    if (length(local_bindings$scope_ids)) {
        bindings <- c(bindings, paste(local_bindings$scope_ids, local_bindings$names, sep = ":"))
    }

    super_assign_rows <- which(
        data$token %in% c("LEFT_ASSIGN", "RIGHT_ASSIGN") &
            data$text %in% c("<<-", "->>") &
            data$parent > 0L
    )
    super_target_rows <- assignment_target_symbol_rows(data, super_assign_rows, id_parent)

    anc <- data$parent[cand_rows]
    is_super <- cand_rows %in% super_target_rows
    if (any(is_super)) {
        fn_ids <- enclosing_function_scope_ids(cand_rows[is_super], data, id_parent)
        anc[is_super] <- ifelse(fn_ids > 0L, id_parent[fn_ids], 0L)
    }
    matched <- logical(length(cand_rows))
    active <- which(anc > 0L)
    anc <- anc[active]
    steps <- 0L
    max_steps <- nrow(data)

    while (length(active) && steps <= max_steps) {
        at_scope <- which(is_scope[anc])
        if (length(at_scope)) {
            keys <- paste(anc[at_scope], cand_names[active[at_scope]], sep = ":")
            binding <- match(keys, bindings, nomatch = 0L)
            hit_idx <- at_scope[binding > 0L]
            if (length(hit_idx)) {
                matched[active[hit_idx]] <- binding[binding > 0L] <= length(formal_rows)
                active <- active[-hit_idx]
                anc <- anc[-hit_idx]
                if (!length(active)) break
            }
        }
        anc <- id_parent[anc]
        keep <- anc > 0L
        if (!all(keep)) {
            active <- active[keep]
            anc <- anc[keep]
        }
        steps <- steps + 1L
    }

    as.integer(data$id[cand_rows[matched]])
}

#' Split a Roxygen2 comment line (`#' ...`) into semantic token spans
#' @noRd
roxygen_comment_spans <- function(comment_text, base_col0) {
    total_len <- nchar(comment_text)
    m <- regexec(
        "^#'\\s*(@[[:alpha:]][[:alnum:]._]*)(?:\\s+(`(?:\\\\.|[^`\\\\])+`|[^[:space:]]+))?",
        comment_text,
        perl = TRUE
    )[[1L]]
    if (m[[1L]] == -1L) {
        return(list(
            starts = as.integer(base_col0),
            ends = as.integer(base_col0 + total_len),
            types = as.integer(SemanticTokenTypes$comment)
        ))
    }
    match_lens <- attr(m, "match.length")
    tag_start <- m[[2L]] - 1L
    tag_end <- tag_start + match_lens[[2L]]
    tag_text <- substr(comment_text, m[[2L]], tag_end)

    starts <- c(base_col0, base_col0 + tag_start)
    ends <- c(base_col0 + tag_start, base_col0 + tag_end)
    types <- c(SemanticTokenTypes$comment, SemanticTokenTypes$macro)
    last_end <- tag_end

    if (identical(tag_text, "@param") && length(m) >= 3L && m[[3L]] > 0L) {
        param_start <- m[[3L]] - 1L
        param_end <- param_start + match_lens[[3L]]
        starts <- c(starts, base_col0 + param_start)
        ends <- c(ends, base_col0 + param_end)
        types <- c(types, SemanticTokenTypes$parameter)
        last_end <- param_end
    }

    if (last_end < total_len) {
        starts <- c(starts, base_col0 + last_end)
        ends <- c(ends, base_col0 + total_len)
        types <- c(types, SemanticTokenTypes$comment)
    }

    list(
        starts = as.integer(starts),
        ends = as.integer(ends),
        types = as.integer(types)
    )
}

#' Check whether an LSP column on a line falls inside a semantic comment or string
#' @noRd
semantic_in_comment_or_string <- function(semantic, row, col, strict_comment_start = FALSE) {
    on_line <- which(semantic$lines == row)
    if (!length(on_line)) return(FALSE)
    types <- semantic$types[on_line]
    cols <- semantic$cols[on_line]
    ends <- cols + semantic$lengths[on_line]
    if (any(types == SemanticTokenTypes$string & cols <= col & ends > col)) return(TRUE)
    is_comment <- types == SemanticTokenTypes$comment |
        bitwAnd(semantic$modifiers[on_line], semantic_documentation_modifier) != 0L
    any(is_comment) &&
        (if (strict_comment_start) min(cols[is_comment]) < col else min(cols[is_comment]) <= col) &&
        max(ends[is_comment]) >= col
}

#' Get the semantic tokens legend
#'
#' Returns the legend that defines token types and modifiers
#' @noRd
get_semantic_tokens_legend <- function() {
    list(
        tokenTypes = names(SemanticTokenTypes),
        tokenModifiers = names(SemanticTokenModifiers)
    )
}

#' Create an empty semantic token index
#' @noRd
empty_semantic_data <- function() {
    list(
        lines = integer(),
        cols = integer(),
        lengths = integer(),
        types = integer(),
        modifiers = integer(),
        encoded = integer()
    )
}

symbol_assignment_patterns <- local({
    target <- "r_node(c('expr','expr_or_assign_or_help'),
        .child=r_node('SYMBOL', .prev=absent(r_node()), .next=absent(r_node()))@name)"
    assigned <- function(op, target_side, value_side) {
        sprintf("select(r_node(%s, %s=%s, %s=r_node()@value)@op,
            name=row(name), value=row(value), op=row(op))", op, target_side, target, value_side)
    }
    c(assigned("c('LEFT_ASSIGN','EQ_ASSIGN')", ".prev_code", ".next_code"),
        assigned("'RIGHT_ASSIGN'", ".next_code", ".prev_code"))
})

#' Parse rows for assignments to simple names
#'
#' The function row identifies the literal inside any parentheses, or is zero
#' when the assignment has another value.
#' @noRd
symbol_assignment_rows <- function(data, syntax = NULL) {
    if (is.null(data) || !length(data$id)) return(list(name = integer(), function_row = integer(), operator = integer()))
    if (is.null(syntax)) syntax <- syntax_parse_data(data)
    left <- syntax_query_rows(syntax, symbol_assignment_patterns[[1L]])
    right <- syntax_query_rows(syntax, symbol_assignment_patterns[[2L]])
    if (is.null(left) || is.null(right)) return(.Call("symbol_assignment_fallback_c", syntax, PACKAGE = "languageserver"))
    writes <- rbind(left, right)
    writes <- writes[order(writes$op), , drop = FALSE]
    rhs <- writes$value
    # A parenthesized function still defines a callable binding. Process a
    # whole layer at once, preserving the innermost function's original row.
    pending <- seq_along(rhs)
    while (length(pending)) {
        wrappers <- syntax_query_rows(syntax, "select(r_node(.child=r_node(
            .prev_code=r_node(\"'('\", .prev_code=absent(r_node())),
            .next_code=r_node(\"')'\", .next_code=absent(r_node())))@value)@group,
            group=row(group), value=row(value))", roots = rhs[pending])
        if (is.null(wrappers)) return(.Call("symbol_assignment_fallback_c", syntax, PACKAGE = "languageserver"))
        at <- match(rhs[pending], wrappers$group)
        pending <- pending[!is.na(at)]
        rhs[pending] <- wrappers$value[stats::na.omit(at)]
    }
    functions <- syntax_query_rows(syntax,
        "select(r_node(.child=r_node(.text=c('function', '\\\\')))@fn, fn=row(fn))", roots = rhs)$fn
    if (is.null(functions)) return(.Call("symbol_assignment_fallback_c", syntax, PACKAGE = "languageserver"))
    rhs[!rhs %in% functions] <- 0L
    list(name = writes$name, function_row = rhs, operator = writes$op)
}

class_semantic_types <- function(cls) {
    kind <- if (cls$kind == SymbolKind$Method) SemanticTokenTypes$method else if (
        cls$kind == SymbolKind$Function) SemanticTokenTypes[["function"]] else SemanticTokenTypes$class
    c(kind, vapply(cls$children, function(x) {
        if (x$kind == SymbolKind$Method) SemanticTokenTypes$method else SemanticTokenTypes$property
    }, integer(1L)))
}

#' Build a compact semantic token index from R parse data
#'
#' This runs in the parse worker. Keeping ordinary integer vectors here avoids
#' repeatedly walking the XML document on the main language-server thread.
#' @noRd
semantic_parse_data <- function(data, content, syntax = NULL,
    assignments = symbol_assignment_rows(data, syntax), only_lines = NULL, encode = TRUE, classes = NULL) {
    if (is.null(data) || !nrow(data)) {
        return(empty_semantic_data())
    }

    token_types <- c(
        SYMBOL = SemanticTokenTypes$variable,
        SYMBOL_FUNCTION_CALL = SemanticTokenTypes[["function"]],
        SYMBOL_FORMALS = SemanticTokenTypes$parameter,
        SYMBOL_SUB = SemanticTokenTypes$parameter,
        SLOT = SemanticTokenTypes$property,
        SYMBOL_PACKAGE = SemanticTokenTypes$namespace,
        FUNCTION = SemanticTokenTypes$keyword,
        KEYWORD = SemanticTokenTypes$keyword,
        IF = SemanticTokenTypes$keyword,
        ELSE = SemanticTokenTypes$keyword,
        FOR = SemanticTokenTypes$keyword,
        IN = SemanticTokenTypes$keyword,
        WHILE = SemanticTokenTypes$keyword,
        REPEAT = SemanticTokenTypes$keyword,
        NEXT = SemanticTokenTypes$keyword,
        BREAK = SemanticTokenTypes$keyword,
        NULL_CONST = SemanticTokenTypes$keyword,
        PLACEHOLDER = SemanticTokenTypes$variable,
        NUM_CONST = SemanticTokenTypes$number,
        INT_CONST = SemanticTokenTypes$number,
        FLOAT_CONST = SemanticTokenTypes$number,
        STRING = SemanticTokenTypes$string,
        STR_CONST = SemanticTokenTypes$string,
        COMMENT = SemanticTokenTypes$comment,
        LEFT_ASSIGN = SemanticTokenTypes$operator,
        RIGHT_ASSIGN = SemanticTokenTypes$operator,
        EQ_ASSIGN = SemanticTokenTypes$operator,
        EQ_SUB = SemanticTokenTypes$operator,
        EQ_FORMALS = SemanticTokenTypes$operator,
        SPECIAL = SemanticTokenTypes$operator,
        NS_GET = SemanticTokenTypes$operator,
        NS_GET_INT = SemanticTokenTypes$operator,
        GT = SemanticTokenTypes$operator,
        GE = SemanticTokenTypes$operator,
        LT = SemanticTokenTypes$operator,
        LE = SemanticTokenTypes$operator,
        EQ = SemanticTokenTypes$operator,
        NE = SemanticTokenTypes$operator,
        AND = SemanticTokenTypes$operator,
        OR = SemanticTokenTypes$operator,
        AND2 = SemanticTokenTypes$operator,
        OR2 = SemanticTokenTypes$operator,
        `$` = SemanticTokenTypes$operator,
        `'$'` = SemanticTokenTypes$operator,
        `@` = SemanticTokenTypes$operator,
        `'@'` = SemanticTokenTypes$operator,
        `~` = SemanticTokenTypes$operator,
        `'~'` = SemanticTokenTypes$operator,
        `?` = SemanticTokenTypes$operator,
        `'?'` = SemanticTokenTypes$operator,
        `:` = SemanticTokenTypes$operator,
        `':'` = SemanticTokenTypes$operator,
        `+` = SemanticTokenTypes$operator,
        `'+'` = SemanticTokenTypes$operator,
        `-` = SemanticTokenTypes$operator,
        `'-'` = SemanticTokenTypes$operator,
        `*` = SemanticTokenTypes$operator,
        `'*'` = SemanticTokenTypes$operator,
        `/` = SemanticTokenTypes$operator,
        `'/'` = SemanticTokenTypes$operator,
        `^` = SemanticTokenTypes$operator,
        `'^'` = SemanticTokenTypes$operator,
        `!` = SemanticTokenTypes$operator,
        `'!'` = SemanticTokenTypes$operator,
        PIPE = SemanticTokenTypes$operator,
        PIPEBIND = SemanticTokenTypes$operator,
        `\\` = SemanticTokenTypes$keyword,
        `'\\'` = SemanticTokenTypes$keyword,
        `'\\\\'` = SemanticTokenTypes$keyword
    )

    selected <- data$terminal & data$token %in% names(token_types)
    if (!is.null(only_lines)) {
        selected <- selected & findInterval(data$line2 - 1L, only_lines) >
            findInterval(data$line1 - 2L, only_lines)
    }
    rows <- which(selected)
    if (!length(rows)) {
        return(empty_semantic_data())
    }

    # Nearly all parser tokens are single-line, so build those vectors in one
    # operation. UTF-16 conversion is only needed on lines containing UTF-8
    # multibyte characters; ASCII positions are already LSP code units.
    single_rows <- rows[data$line1[rows] == data$line2[rows]]
    is_roxygen <- data$token[single_rows] == "COMMENT" &
        startsWith(data$text[single_rows], "#'")
    roxygen_rows <- single_rows[is_roxygen]
    std_rows <- single_rows[!is_roxygen]

    tok <- data$token[std_rows]
    txt <- data$text[std_rows]
    row_ids <- data$id[std_rows]
    row_parents <- data$parent[std_rows]

    line1_vec <- as.integer(data$line1[std_rows])
    start_cp <- as.integer(data$col1[std_rows] - 1L)
    end_cp <- as.integer(data$col2[std_rows])
    types <- as.integer(unname(token_types[tok]))
    modifiers <- as.integer(ifelse(
        tok == "SYMBOL_FORMALS",
        semantic_declaration_modifier,
        0L
    ))

    if (is.null(syntax)) syntax <- syntax_parse_data(data)
    access <- syntax_query_rows(syntax, "select(r_node(c(\"'$'\", \"'@'\", '$', '@', 'NS_GET', 'NS_GET_INT'),
        .parent=r_node()@owner)@op, owner=row(owner), op=row(op))")
    if (is.null(access)) {
        ops <- which(data$token %in% c("'$'", "'@'", "$", "@", "NS_GET", "NS_GET_INT") & syntax$parent_row > 0L)
        access <- list(owner = syntax$parent_row[ops], op = ops)
    }
    member_or_ns_parents <- data$id[access$owner]
    plain <- syntax_query_rows(syntax, "select(r_node('SYMBOL')@s, at=row(s))")$at
    if (is.null(plain)) plain <- which(data$token == "SYMBOL")
    plain <- plain[!data$parent[plain] %in% member_or_ns_parents]
    is_return <- tok == "SYMBOL_FUNCTION_CALL" & txt == "return" & !(row_parents %in% member_or_ns_parents)
    types[is_return] <- SemanticTokenTypes$keyword

    is_null_or_placeholder <- tok %in% c("NULL_CONST", "PLACEHOLDER")
    modifiers[is_null_or_placeholder] <- semantic_readonly_default_modifier

    is_bool_num <- tok == "NUM_CONST" & txt %in% semantic_boolean_constants
    types[is_bool_num] <- SemanticTokenTypes$keyword
    modifiers[is_bool_num] <- semantic_readonly_default_modifier

    is_na_inf <- tok == "NUM_CONST" & txt %in% semantic_numeric_builtin_constants
    modifiers[is_na_inf] <- semantic_readonly_default_modifier
    plain_sym <- tok == "SYMBOL" & !(row_parents %in% member_or_ns_parents)
    param_sym_ids <- formal_parameter_symbol_ids(data, syntax, plain)
    if (length(param_sym_ids)) {
        is_param_ref <- plain_sym & (row_ids %in% param_sym_ids)
        types[is_param_ref] <- SemanticTokenTypes$parameter
    }
    is_ellipsis_sym <- plain_sym & is_semantic_ellipsis_symbol(txt)
    types[is_ellipsis_sym] <- SemanticTokenTypes$variable
    modifiers[is_ellipsis_sym] <- semantic_readonly_default_modifier

    function_names <- assignments$name[assignments$function_row > 0L]
    if (length(function_names)) {
        fun_lhs <- std_rows %in% function_names
        types[fun_lhs] <- SemanticTokenTypes[["function"]]
        modifiers[fun_lhs] <- semantic_declaration_modifier
    }

    member_parents <- data$id[access$owner[data$token[access$op] %in% c("'$'", "'@'")]]
    keys <- row_parents %in% member_parents
    types[keys & tok == "SYMBOL"] <- SemanticTokenTypes$property
    types[keys & tok == "SYMBOL_FUNCTION_CALL"] <- SemanticTokenTypes$method
    if (is.null(classes) && any(reference_symbol_names(data$text[data$token == "SYMBOL_FUNCTION_CALL"]) %in% names(class_call_helpers))) {
        if (is.null(syntax)) syntax <- syntax_parse_data(data)
        classes <- class_source_declarations(syntax, content, "")
    }
    if (length(classes)) {
        declared <- unlist(lapply(classes, function(cls) c(cls$name_row, cls$member_rows)), use.names = FALSE)
        kinds <- unlist(lapply(classes, class_semantic_types), use.names = FALSE)
        hits <- match(declared, std_rows)
        keep <- !is.na(hits) & tok[hits] != "STR_CONST"
        types[hits[keep]] <- kinds[keep]
        modifiers[hits[keep]] <- semantic_declaration_modifier
    }

    if (length(roxygen_rows)) {
        span_list <- lapply(roxygen_rows, function(row_index) {
            roxygen_comment_spans(
                data$text[[row_index]],
                data$col1[[row_index]] - 1L
            )
        })
        span_counts <- vapply(span_list, function(s) length(s$starts), integer(1L))
        rx_starts <- unlist(lapply(span_list, `[[`, "starts"), use.names = FALSE)
        line1_vec <- c(
            line1_vec,
            rep.int(as.integer(data$line1[roxygen_rows]), span_counts)
        )
        start_cp <- c(start_cp, rx_starts)
        end_cp <- c(end_cp, unlist(lapply(span_list, `[[`, "ends"), use.names = FALSE))
        types <- c(types, unlist(lapply(span_list, `[[`, "types"), use.names = FALSE))
        modifiers <- c(
            modifiers,
            rep.int(as.integer(semantic_documentation_modifier), length(rx_starts))
        )
    }

    # LSP tokens occupy one line. Expand multiline strings in one batch so
    # embedded SQL or long text literals do not copy every preceding token
    # once per source line.
    multi <- rows[data$line1[rows] != data$line2[rows]]
    if (length(multi)) {
        first <- data$line1[multi]
        last <- pmin.int(length(content), data$line2[multi])
        if (!is.null(only_lines)) {
            # Find the slice of requested lines covered by each token. Two
            # tokens ending and starting on one line each retain their span.
            only_lines <- unique(only_lines)
            first <- findInterval(first - 2L, only_lines) + 1L
            last <- findInterval(last - 1L, only_lines)
        }
        spans <- pmax.int(0L, last - first + 1L)
        lines <- sequence(spans, from = first)
        if (!is.null(only_lines)) lines <- only_lines[lines] + 1L
        source_rows <- rep.int(multi, spans)
        widths <- nchar(content[lines])
        first <- lines == data$line1[source_rows]
        last <- lines == data$line2[source_rows]
        starts <- integer(length(lines))
        ends <- widths
        starts[first] <- pmin.int(widths[first], data$col1[source_rows[first]] - 1L)
        ends[last] <- pmin.int(widths[last], data$col2[source_rows[last]])
        line1_vec <- c(line1_vec, lines)
        start_cp <- c(start_cp, starts)
        end_cp <- c(end_cp, ends)
        token <- data$token[source_rows]
        types <- c(types, unname(token_types[token]))
        modifiers <- c(modifiers, (token == "SYMBOL_FORMALS") * semantic_declaration_modifier)
    }

    if (!is.null(only_lines)) {
        used <- unique(line1_vec)
        units <- syntax_unit_columns(content[used], match(line1_vec, used), start_cp, end_cp)
    } else {
        units <- syntax_unit_columns(content, line1_vec, start_cp, end_cp)
    }
    cols <- units$start
    lengths <- as.integer(units$end - units$start)

    lines <- as.integer(line1_vec - 1L)
    keep <- lengths > 0L
    lines <- lines[keep]
    cols <- cols[keep]
    lengths <- lengths[keep]
    types <- types[keep]
    modifiers <- modifiers[keep]
    if (!length(lines)) return(empty_semantic_data())

    order_index <- order(lines, cols)
    lines <- lines[order_index]
    cols <- cols[order_index]
    lengths <- lengths[order_index]
    types <- types[order_index]
    modifiers <- modifiers[order_index]

    encoded <- if (encode) .Call(
        "encode_semantic_tokens_c",
        lines, cols, lengths, types, modifiers,
        PACKAGE = "languageserver"
    )

    list(
        lines = lines,
        cols = cols,
        lengths = lengths,
        types = types,
        modifiers = modifiers,
        encoded = encoded
    )
}

#' Select semantic token data for an LSP range
#' @noRd
semantic_data_for_range <- function(data, range) {
    if (is.null(data) || !length(data$lines)) return(empty_semantic_data())
    .Call(
        "semantic_token_range_c", data,
        as.integer(c(range$start$line, range$start$character)),
        as.integer(c(range$end$line, range$end$character)),
        PACKAGE = "languageserver"
    )
}

#' Compute one compact semantic-token delta edit
#' @noRd
semantic_token_delta <- function(previous, current) {
    .Call("semantic_token_delta_c", previous, current, PACKAGE = "languageserver")
}

semantic_xml_token_types <- c(
    SYMBOL = SemanticTokenTypes$variable,
    SYMBOL_FUNCTION_CALL = SemanticTokenTypes[["function"]],
    SYMBOL_FORMALS = SemanticTokenTypes$parameter,
    SYMBOL_SUB = SemanticTokenTypes$parameter,
    SLOT = SemanticTokenTypes$property,
    SYMBOL_PACKAGE = SemanticTokenTypes$namespace,
    FUNCTION = SemanticTokenTypes$keyword,
    KEYWORD = SemanticTokenTypes$keyword,
    IF = SemanticTokenTypes$keyword,
    ELSE = SemanticTokenTypes$keyword,
    FOR = SemanticTokenTypes$keyword,
    IN = SemanticTokenTypes$keyword,
    WHILE = SemanticTokenTypes$keyword,
    REPEAT = SemanticTokenTypes$keyword,
    NEXT = SemanticTokenTypes$keyword,
    BREAK = SemanticTokenTypes$keyword,
    NULL_CONST = SemanticTokenTypes$keyword,
    PLACEHOLDER = SemanticTokenTypes$variable,
    NUM_CONST = SemanticTokenTypes$number,
    INT_CONST = SemanticTokenTypes$number,
    FLOAT_CONST = SemanticTokenTypes$number,
    STRING = SemanticTokenTypes$string,
    STR_CONST = SemanticTokenTypes$string,
    COMMENT = SemanticTokenTypes$comment,
    LEFT_ASSIGN = SemanticTokenTypes$operator,
    RIGHT_ASSIGN = SemanticTokenTypes$operator,
    EQ_ASSIGN = SemanticTokenTypes$operator,
    EQ_SUB = SemanticTokenTypes$operator,
    EQ_FORMALS = SemanticTokenTypes$operator,
    SPECIAL = SemanticTokenTypes$operator,
    NS_GET = SemanticTokenTypes$operator,
    NS_GET_INT = SemanticTokenTypes$operator,
    GT = SemanticTokenTypes$operator,
    GE = SemanticTokenTypes$operator,
    LT = SemanticTokenTypes$operator,
    LE = SemanticTokenTypes$operator,
    EQ = SemanticTokenTypes$operator,
    NE = SemanticTokenTypes$operator,
    AND = SemanticTokenTypes$operator,
    OR = SemanticTokenTypes$operator,
    AND2 = SemanticTokenTypes$operator,
    OR2 = SemanticTokenTypes$operator,
    PIPE = SemanticTokenTypes$operator,
    PIPEBIND = SemanticTokenTypes$operator,
    `OP-DOLLAR` = SemanticTokenTypes$operator,
    `OP-AT` = SemanticTokenTypes$operator,
    `OP-TILDE` = SemanticTokenTypes$operator,
    `OP-QUESTION` = SemanticTokenTypes$operator,
    `OP-COLON` = SemanticTokenTypes$operator,
    `OP-PLUS` = SemanticTokenTypes$operator,
    `OP-MINUS` = SemanticTokenTypes$operator,
    `OP-STAR` = SemanticTokenTypes$operator,
    `OP-SLASH` = SemanticTokenTypes$operator,
    `OP-CARET` = SemanticTokenTypes$operator,
    `OP-EXCLAMATION` = SemanticTokenTypes$operator,
    `OP-PIPE` = SemanticTokenTypes$operator,
    OP = SemanticTokenTypes$operator,
    `OP-LAMBDA` = SemanticTokenTypes$keyword
)

#' Get semantic token type for an XML token
#'
#' Maps R parser token names to LSP semantic token types
#' @noRd
get_token_type <- function(token_name) {
    idx <- match(token_name, names(semantic_xml_token_types), nomatch = 0L)
    if (idx > 0L) semantic_xml_token_types[[idx]] else SemanticTokenTypes$variable
}

#' Extract semantic tokens from a document
#'
#' Analyzes the parse tree and extracts all semantic tokens from a document
#' @inheritParams server-objects
#' @noRd
extract_semantic_tokens <- function(uri, workspace, document, range = NULL) {
    parse_data <- workspace$get_parse_data(uri)
    if (is.null(parse_data)) return(list())
    if (!is.null(parse_data$semantic_data)) {
        view <- semantic_interpolation_view(workspace, document, parse_data, semantic_interpolation_config(parse_data))
        data <- semantic_interpolation_data(parse_data, view, workspace, document, range)
    } else {
        if (is.null(parse_data_xml(parse_data))) return(list())
        data <- semantic_legacy_interpolation(workspace, document, parse_data, range)
        if (is.null(data)) {
            s <- refactor_syntax(parse_data)
            if (is.null(s)) return(list())
            raw <- list2DF(s[c("id", "token", "text", "terminal", "line1", "col1", "line2", "col2")])
            raw$parent <- c(0L, s$id)[s$parent_row + 1L]
            # The XML OP-EXPONENT tag represents both R power spellings.
            raw$token[raw$token == "'**'"] <- "'^'"
            # The XML may describe a longer, previously accepted document.
            lines <- if (any(raw$line2 > document$nline)) seq_len(document$nline) - 1L
            data <- semantic_parse_data(raw, document$content, s, only_lines = lines,
                classes = parse_data$class_data$declarations)
            if (!is.null(range)) data <- semantic_data_for_range(data, range)
        }
    }
    lapply(seq_along(data$lines), function(i) list(line = data$lines[[i]], col = data$cols[[i]],
        length = data$lengths[[i]], tokenType = data$types[[i]], tokenModifiers = data$modifiers[[i]]))
}

#' Encode semantic tokens in LSP format
#'
#' Converts token list to LSP semantic tokens data array format
#' Uses relative position encoding for efficiency.
#' Performance: Implemented in C for large documents
#' @noRd
encode_semantic_tokens <- function(tokens) {
    if (length(tokens) == 0) {
        return(list(data = integer(0)))
    }

    # Pre-allocate vectors for better performance
    n <- length(tokens)
    lines <- integer(n)
    cols <- integer(n)
    lengths <- integer(n)
    types <- integer(n)
    mods <- integer(n)

    # Single loop extraction instead of 5 vapply calls
    # Explicitly coerce to maintain integer type
    for (i in seq_along(tokens)) {
        t <- tokens[[i]]
        lines[i] <- as.integer(t$line)
        cols[i] <- as.integer(t$col)
        lengths[i] <- as.integer(t$length)
        types[i] <- as.integer(t$tokenType)
        mods[i] <- as.integer(t$tokenModifiers)
    }

    # Only sort if necessary (XML traversal usually produces document order)
    # Create ordering key: line * large_number + col for single-pass sort check
    if (n > 1) {
        # Use numeric (64-bit) to avoid integer overflow on large files
        # Max line in typical files is hundreds, so numeric is safe and precise
        order_key <- lines * 1000000.0 + cols
        if (is.unsorted(order_key, strictly = FALSE)) {
            logger$info("encode_semantic_tokens: explicit ordering required for ", n, " tokens")
            order_idx <- order(lines, cols)
            lines <- lines[order_idx]
            cols <- cols[order_idx]
            lengths <- lengths[order_idx]
            types <- types[order_idx]
            mods <- mods[order_idx]
        }
    }

    # Performance: Use C implementation for encoding
    data <- .Call("encode_semantic_tokens_c",
        lines, cols, lengths, types, mods,
        PACKAGE = "languageserver")

    list(data = data)
}

semantic_result_id <- function(parsed) {
    if (is.null(parsed$semantic_result_id)) parsed$content_hash else parsed$semantic_result_id
}

#' The response to a textDocument/semanticTokens/full Request
#'
#' Returns semantic tokens for the entire document
#' @inheritParams server-objects
#' @noRd
semantic_tokens_full_reply <- function(id, uri, workspace, document) {
    logger$info("semantic_tokens_full: ", uri)

    parse_data <- workspace$get_parse_data(uri)
    if (is.null(parse_data)) return(NULL)
    if (!is.null(parse_data$version) && parse_data$version != document$version) {
        result <- semantic_pending_full(parse_data, document, workspace)
        if (is.null(result)) return(NULL)
        return(Response$new(id, result = result))
    }

    semantic_data <- parse_data$semantic_data
    if (is.null(semantic_data)) {
        tokens <- extract_semantic_tokens(uri, workspace, document)
        result <- encode_semantic_tokens(tokens)
        if (!is.null(parse_data$content_hash)) result$resultId <- digest::digest(result$data, algo = "xxhash64")
    } else {
        result <- semantic_interpolation_full(parse_data, workspace, document)
    }
    if (!is.null(document$pending_semantic_result)) document$pending_semantic_result <- NULL

    Response$new(
        id,
        result = result
    )
}

# A simple final-line edit cannot change the classification of a completed
# preceding R statement. Reuse those tokens while the structural worker runs.
#' @inheritParams server-objects document
#' @inheritParams optional-server-objects workspace
#' @noRd
semantic_tokens_after_tail_edit <- function(parsed, document, request_range = NULL, workspace = NULL,
    config = semantic_interpolation_config(parsed)) {
    line <- document_tail_edit_line(document)
    syntax <- parsed$syntax_data
    if (is.null(line) || is.null(syntax) || is.null(parsed$semantic_data) || isTRUE(parsed$has_line_directive)) return(NULL)
    missing <- parsed$partial_incomplete_lines
    if (isTRUE(parsed$parse_error) && (!length(missing) || missing[[1L]] < line)) return(NULL)
    roots <- syntax$roots
    if (any(syntax$line1[roots] <= line & syntax$line2[roots] > line)) return(NULL)

    text <- document$line0(line)
    # Limit synchronous parsing to an ordinary name, namespace access or
    # unary plus. Other edits can change lexical context or require recovery.
    simple <- "^[[:blank:]]*([[:alpha:].][[:alnum:]_.]*(:{1,3}[[:alnum:]_.]*)?|[+][0-9]*)[[:blank:]]*(#.*)?$"
    if (nchar(text, type = "bytes") > 256L || !grepl(simple, text)) return(NULL)
    previous <- parsed$semantic_data
    if (!is.null(config)) {
        # Both versions of this line must be free of declarations and calls.
        # The accepted prefix then has the same bindings and physical ranges.
        old_line <- document$parsed_content[[line + 1L]]
        if (nchar(old_line, type = "bytes") > 256L || !grepl(simple, old_line)) return(NULL)
        original <- document$clone(deep = FALSE)
        original$content <- document$parsed_content
        original$version <- parsed$version
        view <- semantic_interpolation_view(workspace, original, parsed, config)
        document$glue_semantic_cache <- view
        previous <- semantic_interpolation_data(parsed, view, workspace, original, request_range)
    }
    end <- request_range$end
    if (!is.null(end) && (end$line < line || (end$line == line && end$character == 0L))) {
        return(if (is.null(config)) semantic_data_for_range(previous, request_range)$encoded else previous$encoded)
    }

    if (!isTRUE(getOption("keep.parse.data"))) {
        saved <- options(keep.parse.data = TRUE)
        on.exit(options(saved), add = TRUE)
    }
    text <- normalize_parse_content(text)
    src <- srcfilecopy("<text>", text)
    expr <- tryCatch(parse(text = text, srcfile = src, keep.source = TRUE), error = identity)
    data <- if (inherits(expr, "error")) recover_partial_content(text, src, expr)$token_data else
        utils::getParseData(expr)
    tokens <- semantic_parse_data(data, text, encode = is.null(request_range))
    if (is.null(request_range)) {
        n <- .Call("range_line_bounds_c", previous$lines, line, line, PACKAGE = "languageserver")[[1L]] - 1L
        before <- if (n == length(previous$lines)) previous$encoded else previous$encoded[seq_len(n * 5L)]
        last_line <- if (n) previous$lines[[n]] else 0L
        suffix <- tokens$encoded
        if (length(suffix)) suffix[[1L]] <- line - last_line
    } else {
        prefix <- semantic_data_for_range(previous, list(start = request_range$start, end = position(line, 0L)))
        before <- prefix$encoded
        tokens$lines <- tokens$lines + line
        suffix <- semantic_data_for_range(tokens, request_range)$encoded
        if (length(suffix) && length(prefix$lines)) {
            suffix[[1L]] <- suffix[[1L]] - prefix$lines[[length(prefix$lines)]]
        }
    }
    c(before, suffix)
}

semantic_read_tokens <- function(parsed, edit, request_range = NULL) {
    if (is.null(edit)) return(NULL)
    if (!edit$standalone && (length(parsed$class_data$declarations) || !is.null(parsed$semantic_result_id))) return(NULL)
    data <- parsed$semantic_data
    if (!length(data$lines)) return(NULL)
    rows <- range_line_indices(data$lines, edit$row, edit$row)
    i <- rows[data$cols[rows] == edit$col & data$lengths[rows] == edit$old_width]
    if (length(i) != 1L || i != rows[[length(rows)]]) return(NULL)
    if (is.null(request_range)) {
        encoded <- data$encoded
        if (edit$width != edit$old_width) encoded[(i - 1) * 5 + 3] <- edit$width
        return(encoded)
    }
    .Call("semantic_read_range_c", data,
        as.integer(c(request_range$start$line, request_range$start$character)),
        as.integer(c(request_range$end$line, request_range$end$character)),
        as.integer(c(i, edit$width)), PACKAGE = "languageserver")$encoded
}

#' @inheritParams server-objects document
#' @inheritParams optional-server-objects workspace
#' @noRd
semantic_pending_full <- function(parsed, document, workspace = NULL) {
    edit <- document_read_edit(document, parsed)
    if (is.null(edit) && is.null(document_tail_edit_line(document))) return(NULL)
    if (!class_s7_exports_current(parsed$class_data$declarations)) return(NULL)
    pending <- document$pending_semantic_result
    config <- semantic_interpolation_config(parsed)
    context <- semantic_interpolation_context(workspace, document, config)
    if (!is.null(pending) && identical(pending$version, document$version) && identical(pending$context, context)) return(pending$result)
    encoded <- if (is.null(config)) semantic_read_tokens(parsed, edit)
    if (is.null(encoded)) encoded <- semantic_tokens_after_tail_edit(parsed, document, workspace = workspace, config = config)
    if (is.null(encoded)) return(NULL)
    id <- get_content_hash(parse_cache_content(document$content))
    if (!is.null(config) || !is.null(parsed$semantic_result_id)) id <- digest::digest(list(id, encoded), algo = "xxhash64")
    result <- list(data = encoded, resultId = id)
    document$pending_semantic_result <- list(version = document$version, context = context, result = result)
    result
}

# Verify using the accepted R index that the previous text occupied one
# complete root or direct brace statement. Matching the full physical range
# excludes strings, continued assignments, and argument subexpressions.
read_statement_row <- function(parsed, text, row) {
    if (nchar(text, type = "bytes") > 4096L ||
            !grepl("^[[:alnum:]_.+*/^[:blank:]-]+$", text)) return(0L)
    first <- as.integer(regexpr("[^[:blank:]]", text))
    if (first < 1L) return(0L)
    last <- nchar(sub("[[:blank:]]+$", "", text))
    syntax <- parsed$syntax_data
    node <- navigation_token(parsed, row + 1L, first, prefer_start = TRUE)
    for (depth in seq_len(64L)) {
        if (!length(node) || !node || syntax$line1[[node]] != row + 1L ||
                syntax$line2[[node]] != row + 1L) return(0L)
        parent <- syntax$parent_row[[node]]
        if (syntax$token[[node]] == "expr" && syntax$col1[[node]] == first && syntax$col2[[node]] == last) {
            if (!parent || syntax$token[[syntax$children[[syntax$child_start[[parent]]]]]] == "'{'") return(node)
        }
        node <- parent
    }
    0L
}

semantic_read_scope <- function(parsed, text, row) {
    node <- read_statement_row(parsed, text, row)
    if (!node) return(NULL)
    syntax <- parsed$syntax_data
    parent <- syntax$parent_row[[node]]
    # In a large file the changed line can be parsed independently once we
    # know the original statement boundary and the formals in scope. Other
    # ancestors can introduce a loop variable, a nested scope or a mask.
    formals <- NULL
    for (depth in seq_len(64L)) {
        if (!parent) return(if (is.null(formals)) character() else formals)
        start <- syntax$child_start[[parent]]
        head <- syntax$token[[syntax$children[[start]]]]
        if (head %in% c("FUNCTION", "'\\\\'")) {
            if (!is.null(formals) || syntax$child_end[[parent]] - start > 256L) return(NULL)
            children <- syntax_children(syntax, parent)
            formals <- syntax$text[children[syntax$token[children] == "SYMBOL_FORMALS"]]
            if (sum(nchar(formals, type = "bytes")) > 4096L) return(NULL)
        } else if (head != "'{'") {
            if (syntax$child_end[[parent]] - start != 2L) return(NULL)
            children <- syntax_children(syntax, parent)
            if (children[[3L]] != node || !syntax$text[[children[[2L]]]] %in% c("<-", "=") ||
                    is.null(formals)) return(NULL)
        }
        node <- parent
        parent <- syntax$parent_row[[node]]
    }
    NULL
}

# Parse the changed read with the formals of its verified enclosing scope.
# The resulting token spans use the editor's UTF-16 columns.
tree_read_fragment <- function(text, scope) {
    if (nchar(text, type = "bytes") > 4096L) return(NULL)
    fragment <- if (length(scope)) c(paste0("function(", paste(scope, collapse = ","), ") {"), text, "}") else text
    tree <- tree_sitter_foreground(fragment)
    if (is.null(tree)) return(NULL)
    on.exit(tree_sitter_release(list(tree)))
    .Call("ls_tree_read_expression", tree, as.integer(length(scope) > 0L), PACKAGE = "languageserver")
}

# Serve a bounded row from the current tree. Only merge neighboring rows
# from an accepted snapshot when the edit preserved their semantic context.
semantic_tree_range <- function(document, parsed, range) {
    if (!isTRUE(document$is_open) || document$is_rmarkdown || isTRUE(parsed$has_line_directive) ||
            isTRUE(parsed$parse_error) || !is.null(document$superseded_parse_data)) return(NULL)
    row <- document$single_edit_line
    first <- range$start$line
    last <- range$end$line - as.integer(range$end$character == 0L)
    one_line <- identical(as.integer(first), as.integer(last))
    if (is.null(row)) {
        if (!one_line || !is.null(parsed)) return(NULL)
        row <- as.integer(first)
    }
    if (row < 0L || row >= document$nline) return(NULL)
    text <- document$line0(row)
    if (nchar(text, type = "bytes") > 4096L) return(NULL)
    scope <- if (!is.null(parsed$syntax_data) && identical(parsed, document$parse_data)) {
        semantic_read_scope(parsed, document$parsed_content[[row + 1L]], row)
    }
    if (!is.null(scope)) {
        spans <- tree_read_fragment(text, scope)
    } else {
        if (!one_line || first != row) return(NULL)
        session <- document_tree_session(document, row)
        if (is.null(session)) return(NULL)
        spans <- .Call("ls_tree_read_expression", session$tree, session$row, PACKAGE = "languageserver")
    }
    if (is.null(spans)) return(NULL)
    legend <- unlist(SemanticTokenTypes[c("variable", "parameter", "number", "operator")], use.names = FALSE)
    tokens <- list(lines = rep.int(row, ncol(spans)), cols = spans[1L, ], lengths = spans[2L, ],
        types = legend[spans[3L, ] + 1L], modifiers = integer(ncol(spans)), encoded = NULL)
    current <- semantic_data_for_range(tokens, range)
    if (one_line && first == row) return(current$encoded)
    if (is.null(scope) || length(parsed$class_data$declarations) || !is.null(parsed$semantic_result_id) ||
            last - first > 256L) return(NULL)
    bounds <- .Call("range_line_bounds_c", parsed$semantic_data$lines, as.integer(first), as.integer(last),
        PACKAGE = "languageserver")
    if (diff(bounds) > 4096L) return(NULL)
    accepted <- semantic_data_for_range(parsed$semantic_data, range)
    merge_partial_tokens(accepted, current, row)$encoded
}

#' The response to a textDocument/semanticTokens/range Request
#'
#' Returns semantic tokens for a specific range in the document
#' @inheritParams server-objects
#' @noRd
semantic_tokens_range_reply <- function(id, uri, workspace, document, range) {
    logger$info("semantic_tokens_range: ", uri)

    parse_data <- workspace$get_parse_data(uri)
    if (is.null(parse_data)) {
        encoded <- semantic_tree_range(document, NULL, range)
        if (is.null(encoded)) return(NULL)
        return(Response$new(id, result = list(data = encoded)))
    }
    if (!is.null(parse_data$version) && parse_data$version != document$version) {
        if (!class_s7_exports_current(parse_data$class_data$declarations)) return(NULL)
        config <- semantic_interpolation_config(parse_data)
        encoded <- if (is.null(config)) {
            semantic_tree_range(document, parse_data, range)
        }
        if (is.null(encoded) && is.null(config)) {
            encoded <- semantic_read_tokens(parse_data, document_read_edit(document, parse_data), range)
        }
        if (is.null(encoded)) encoded <- semantic_tokens_after_tail_edit(parse_data, document, range, workspace, config)
        if (is.null(encoded)) return(NULL)
        return(Response$new(id, result = list(data = encoded)))
    }

    semantic_data <- parse_data$semantic_data
    if (is.null(semantic_data)) {
        tokens <- extract_semantic_tokens(uri, workspace, document, range = range)
        result <- encode_semantic_tokens(tokens)
    } else {
        view <- semantic_interpolation_view(workspace, document, parse_data, semantic_interpolation_config(parse_data))
        selected <- semantic_interpolation_data(parse_data, view, workspace, document, range)
        result <- list(data = selected$encoded)
    }

    Response$new(
        id,
        result = result
    )
}

#' The response to a textDocument/semanticTokens/full/delta Request
#' @inheritParams server-objects
#' @noRd
semantic_tokens_delta_reply <- function(id, uri, workspace, document,
    previous_result_id) {
    parse_data <- workspace$get_parse_data(uri)
    if (is.null(parse_data)) {
        return(NULL)
    }
    pending <- document$pending_semantic_result$result
    last_glue <- document$last_glue_semantic_result
    if (!is.null(parse_data$version) && parse_data$version != document$version) {
        current <- semantic_pending_full(parse_data, document, workspace)
        if (is.null(current)) return(NULL)
    } else if (is.null(parse_data$semantic_data)) {
        return(semantic_tokens_full_reply(id, uri, workspace, document))
    } else {
        current <- semantic_interpolation_full(parse_data, workspace, document)
        if (!is.null(pending)) document$pending_semantic_result <- NULL
    }

    previous <- NULL
    if (!is.null(previous_result_id) && identical(current$resultId, previous_result_id)) {
        previous <- current$data
    } else if (!is.null(previous_result_id) && identical(last_glue$resultId, previous_result_id)) {
        previous <- last_glue$data
    } else if (!is.null(previous_result_id) && identical(pending$resultId, previous_result_id)) {
        previous <- pending$data
    } else if (!is.null(previous_result_id) && identical(semantic_result_id(parse_data), previous_result_id)) {
        previous <- parse_data$semantic_data$encoded
    } else if (!is.null(previous_result_id) && !is.null(workspace$parse_cache) && workspace$parse_cache$has(previous_result_id)) {
        cached <- workspace$parse_cache$get(previous_result_id)
        if (is.null(cached$semantic_result_id) || identical(cached$semantic_result_id, previous_result_id)) {
            previous <- cached$semantic_data$encoded
        }
    }

    if (is.null(previous)) {
        return(Response$new(id, result = current))
    }

    Response$new(id, result = list(
        resultId = current$resultId,
        edits = semantic_token_delta(previous, current$data)
    ))
}
