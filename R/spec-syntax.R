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

spec_args <- function(s, values, tags = integer(length(values))) {
    labels <- names(values)
    lapply(seq_along(values), function(i) {
        list(name = if (is.null(labels)) "" else labels[[i]], node = unname(values[[i]]), tag = tags[[i]])
    })
}

spec_call <- function(s, node) {
    if (!length(node) || !node || s$token[[node]] != "expr" ||
            s$child_end[[node]] - s$child_start[[node]] > 2048L) return(NULL)
    parts <- syntax_children(s, node)
    parts <- parts[s$token[parts] != "COMMENT"]
    if (length(parts) < 2L) return(NULL)
    head <- parts[[1L]]
    second <- s$text[[parts[[2L]]]]
    if (length(parts) == 3L && s$token[[parts[[2L]]]] %in% c("NS_GET", "NS_GET_INT")) {
        return(list(node = node, kind = "operator", name = second, operands = parts[c(1L, 3L)],
            callee = parts[[2L]], args = spec_args(s, parts[c(1L, 3L)])))
    }
    if (second == "(" && s$token[[head]] == "expr") {
        v <- syntax_call_arguments(s, node, member = TRUE)
        if (is.null(v)) return(NULL)
        lhs <- syntax_children(s, head)
        if (length(lhs) == 3L && s$token[[lhs[[2L]]]] == "NS_GET_INT") return(NULL)
        return(list(node = node, kind = if (is.null(v$receiver)) "call" else "member", name = v$name,
            package = v$package, callee = head, receiver = v$receiver, args = spec_args(s, v$values, v$tags)))
    }
    if (second %in% c("[", "[[")) {
        arguments <- parts[seq.int(3L, length(parts))]
        arguments <- arguments[!s$text[arguments] %in% c("]", "]]")]
        groups <- if (length(arguments)) {
            commas <- s$token[arguments] == "','"
            split(arguments[!commas], factor(cumsum(c(1L, commas))[seq_along(commas)][!commas],
                levels = seq_len(1L + sum(commas))))
        } else list()
        args <- list(list(name = "", node = head, tag = 0L))
        for (group in groups) {
            value <- group[s$token[group] == "expr"]
            tag <- group[s$token[group] %in% c("SYMBOL_SUB", "STR_CONST")]
            args[[length(args) + 1L]] <- list(name = if (length(tag)) spec_name(s, tag[[1L]]) else "",
                node = if (length(value)) value[[1L]] else 0L, tag = if (length(tag)) tag[[1L]] else 0L)
        }
        operands <- vapply(args, `[[`, integer(1L), "node")
        return(list(node = node, kind = "operator", name = second, receiver = head,
            args = args, operands = operands, callee = parts[[2L]]))
    }
    if (length(parts) == 3L && s$token[[head]] == "expr" && s$terminal[[parts[[2L]]]]) {
        operands <- parts[c(1L, 3L)]
        return(list(node = node, kind = "operator", name = second, receiver = head,
            callee = parts[[2L]], operands = operands, args = spec_args(s, operands)))
    }
    if ((s$text[[head]] == "(" && length(parts) == 3L) ||
            (length(parts) == 2L && s$text[[head]] %in% c("!", "-", "+", "~"))) {
        return(list(node = node, kind = "operator", name = s$text[[head]], callee = head,
            receiver = parts[[2L]], operands = parts[[2L]], args = spec_args(s, parts[[2L]])))
    }
    NULL
}

# match.call matches inert integer ordinals, so neither actuals nor defaults are
# evaluated. Keep the original argument tag, expression and missing slot.
spec_match_args <- function(call, formals) {
    if (!length(formals)) return(list(named = list(), dots = call$args))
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
    }, dots = call$matched$dots, operand = if (ref$position <= length(call$operands)) call$operands[[ref$position]] else 0L,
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
