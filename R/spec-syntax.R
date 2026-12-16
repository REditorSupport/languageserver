# Adapter between an accepted parser snapshot and portable manifest operands.
spec_atom <- function(s, node) {
    if (!length(node) || !node) return(0L)
    if (s$terminal[[node]]) return(node)
    children <- syntax_children(s, node)
    if (length(children) == 1L && s$terminal[[children]]) children[[1L]] else 0L
}

spec_name <- function(s, node) {
    id <- spec_atom(s, node)
    if (id && s$token[[id]] %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_PACKAGE", "SYMBOL_SUB",
            "SYMBOL_FORMALS", "SLOT", "STR_CONST")) class_token_text(s$text[[id]])
}

spec_args <- function(values, tags = integer(length(values))) {
    labels <- names(values)
    lapply(seq_along(values), function(i) {
        list(name = if (is.null(labels)) "" else labels[[i]], node = unname(values[[i]]), tag = tags[[i]])
    })
}

# Materialize one compact relation for source-specific semantic operations.
# Captures are opaque portable IDs. Kind, spelling and named edge come from the
# same prepared query on either parser. The host adds its R-scope row mapping.
spec_query_edges <- function(index, budget = 1e6L) {
    plan <- syntax_query_plan("select(node(.child=node()@child)@parent, parent, child,
        kind=kind(child), role=field(child), spelling=text(child))")
    result <- syntax_query_execute(plan, index, budget = budget)
    if (identical(result$status, "complete")) result$rows
}

spec_query_structure <- function(document, parsed = document$parse_data) {
    s <- parsed$syntax_data
    if (is.null(s) || isTRUE(parsed$has_line_directive)) return(NULL)
    token <- parsed$navigation_data$cache
    current <- identical(parsed, document$parse_data) && identical(document$version, parsed$version)
    if (current) {
        cached <- document$spec_structure
        if (!is.null(cached) && identical(cached$token, token) &&
                identical(cached$version, document$version)) return(cached$value)
    }
    lines <- parsed$extension_source
    if (is.null(lines)) {
        if (isTRUE(parsed$parse_error) || length(parsed$partial_incomplete_lines)) return(NULL)
        lines <- if (isTRUE(document$is_rmarkdown)) {
            literate_r_content(document$content, document$regions)
        } else document$content
    }
    build <- function() {
        if (length(s$token) > 65536L || sum(nchar(lines, type = "bytes") + 1) > 262145 ||
                any(grepl("\r", lines, fixed = TRUE)) || any(grepl("^#line(?:\\s|$)", lines, perl = TRUE))) return(NULL)
        # The parser worker uses code-point columns (a tab counts as one). Use
        # the original byte text so a package query sees exact literal spelling.
        data <- s
        data$parent <- c(0L, s$id)[s$parent_row + 1L]
        bridge <- .Call("ls_query_accepted_r", enc2utf8(paste(lines, collapse = "\n")), data, PACKAGE = "languageserver")
        if (!is.list(bridge)) return(NULL)
        index <- list(status = "complete", resident = .Call("ls_query_index", bridge[[1L]], PACKAGE = "languageserver"))
        edges <- spec_query_edges(index)
        if (is.null(edges)) return(NULL)
        rows <- bridge[[2L]]
        tokens <- bridge[[3L]]
        n <- length(rows)
        # The VM orders roots by preorder, then children by preorder. Keep
        # packed slices rather than allocating a small list for each AST node.
        boundaries <- c(0L, cumsum(tabulate(edges$parent, nbins = n)))
        kinds <- roles <- spellings <- character(n)
        kinds[[1L]] <- "program"
        kinds[edges$child] <- edges$kind
        roles[edges$child] <- edges$role
        spellings[edges$child] <- edges$spelling
        # Synthetic program/argument/parameter nodes have no accepted R row.
        # The leaves inside them map directly to the original tags and operands.
        ids <- integer(length(s$token))
        mapped <- which(rows > 0L)
        ids[rows[mapped]] <- mapped
        leaves <- which(kinds %in% c("identifier", "string", "number", "constant", "placeholder", "loop_control"))
        ids[tokens[leaves]] <- leaves
        parents <- integer(n)
        parents[edges$child] <- edges$parent
        list(index = index, matches = new.env(hash = TRUE, parent = emptyenv()), rows = rows,
            ids = ids, parents = parents, tokens = tokens, children = edges$child,
            boundaries = boundaries, kinds = kinds, roles = roles, spellings = spellings)
    }
    value <- build()
    if (current) document$spec_structure <- list(token = token, version = document$version, value = value)
    value
}

spec_children <- function(tree, id) {
    first <- tree$boundaries[[id]] + 1L
    last <- tree$boundaries[[id + 1L]]
    if (first > last) integer() else tree$children[seq.int(first, last)]
}

spec_query_slots <- function(tree, slots) {
    lapply(slots, function(slot) {
        parts <- spec_children(tree, slot)
        roles <- tree$roles[parts]
        tag <- parts[roles == "name"]
        value <- parts[roles == "value"]
        list(name = if (length(tag)) class_token_text(tree$spellings[[tag]]) else "",
            node = if (length(value)) tree$rows[[value]] else 0L,
            tag = if (length(tag)) tree$rows[[tag]] else 0L)
    })
}

spec_call <- function(tree, node) {
    if (!length(node) || !node) return(NULL)
    id <- tree$ids[[node]]
    if (!id) return(NULL)
    kind <- tree$kinds[[id]]
    parts <- spec_children(tree, id)
    name <- tree$spellings[[id]]
    rows <- tree$rows
    if (kind == "call") {
        head <- parts[[1L]]
        head_kind <- tree$kinds[[head]]
        receiver <- package <- NULL
        if (head_kind == "identifier") {
            name <- tree$spellings[[head]]
        } else if ((head_kind == "member" && tree$spellings[[head]] == "$") ||
                (head_kind == "namespace" && tree$spellings[[head]] == "::")) {
            target <- spec_children(tree, head)
            if (!tree$kinds[[target[[2L]]]] %in% c("identifier", "string")) return(NULL)
            name <- tree$spellings[[target[[2L]]]]
            if (head_kind == "member") receiver <- rows[[target[[1L]]]]
            else package <- class_token_text(tree$spellings[[target[[1L]]]])
        } else return(NULL)
        return(list(node = node, kind = if (is.null(receiver)) "call" else "member",
            name = class_token_text(name), package = package, callee = rows[[head]], receiver = receiver,
            args = spec_query_slots(tree, parts[-1L])))
    }
    if (!kind %in% c("member", "namespace", "binary", "unary", "group", "subscript")) return(NULL)
    args <- if (kind == "subscript") {
        c(spec_args(rows[parts[[1L]]]), spec_query_slots(tree, parts[-1L]))
    } else spec_args(rows[parts])
    operands <- vapply(args, `[[`, integer(1L), "node")
    callee <- tree$tokens[[id]]
    list(node = node, kind = "operator", name = if (kind == "group") "(" else name,
        callee = callee, receiver = operands[[1L]], args = args, operands = operands)
}

# match.call matches inert integer ordinals, so neither actuals nor defaults are
# evaluated. Keep the original argument tag, expression and missing slot.
spec_match_args <- function(call, formals) {
    if (is.null(formals)) return(list(named = list(), dots = call$args))
    if (!length(formals)) {
        if (length(call$args)) return(NULL)
        return(list(named = list(), dots = list()))
    }
    if (any(vapply(call$args, function(a) identical(a$name, "..."), logical(1L)))) return(NULL)
    fn <- function() NULL
    formals(fn) <- as.pairlist(stats::setNames(rep(list(quote(expr = )), length(formals)), formals))
    ids <- as.list(seq_along(call$args))
    names(ids) <- vapply(call$args, `[[`, "", "name")
    matched <- tryCatch(as.list(match.call(fn, as.call(c(list(as.name("f")), ids)),
        expand.dots = FALSE))[-1L], error = function(e) NULL)
    if (is.null(matched) && length(ids)) return(NULL)
    dots <- as.integer(matched[["..."]])
    named <- matched[names(matched) != "..."]
    list(named = lapply(named, function(i) call$args[[i]]), dots = unname(call$args[dots]))
}

spec_source <- function(ref, call) {
    switch(ref$ref, arg = {
        name <- ref$name
        if (is.null(name) && ref$position <= length(call$formals)) name <- call$formals[[ref$position]]
        if (length(name)) call$matched$named[[name]]$node %s3_or% 0L else 0L
    }, capture = call$captures[[ref$name]] %s3_or% 0L, dots = call$matched$dots,
        operand = if (ref$position <= length(call$operands)) call$operands[[ref$position]] else 0L,
        callee = call$callee %s3_or% 0L, receiver = call$receiver %s3_or% 0L, result = call$node, 0L)
}

spec_schema_join <- function(a, b) {
    if (is.null(a) || is.null(b)) return(list(names = character(), origins = list(), complete = FALSE))
    keys <- intersect(a$names, b$names)
    left <- match(keys, a$names)
    right <- match(keys, b$names)
    origins <- lapply(seq_along(keys), function(i) {
        x <- a$origins[[left[[i]]]]
        if (identical(x, b$origins[[right[[i]]]])) x
    })
    list(names = keys, origins = origins, complete = isTRUE(a$complete) && isTRUE(b$complete) &&
        identical(a$names, b$names), numeric = intersect(a$numeric, b$numeric))
}
