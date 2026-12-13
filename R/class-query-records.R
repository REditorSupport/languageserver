# Reconstruct syntactic class records for calls outside the declaration
# model (nested factories, masked bindings, explicit pipes and quoted tags).
# Rows retain physical source identity. Class ownership guards still belong
# to class_source_declarations(); these maps serve the historical hierarchy.
class_query_arguments <- function(syntax, call, helper) {
    # Names supplied by string tags retain their positional interpretation
    # here. This matches the historical argument grouping for hierarchy.
    fn <- switch(helper, R6Class = R6::R6Class, setClass = methods::setClass,
        setRefClass = methods::setRefClass, setMethod = methods::setMethod)
    parsed <- syntax_call_arguments(syntax, call, computed_name = helper)
    if (is.null(parsed)) parsed <- list(values = integer(), tags = integer())
    named <- integer(length(parsed$tags))
    present <- which(parsed$tags > 0L)
    named[present] <- syntax$token[parsed$tags[present]] == "SYMBOL_SUB"
    keys <- rep("", length(named))
    keys[as.logical(named)] <- syntax$text[parsed$tags[as.logical(named)]]
    names(parsed$values) <- keys
    parsed <- syntax_pipe_arguments(syntax, call, parsed)
    class_matched_arguments(parsed, names(formals(fn)))
}

class_helper_rows <- function(syntax) {
    rows <- which(syntax$token == "SYMBOL_FUNCTION_CALL" & syntax$text %in% class_index_helpers)
    rows[order(syntax$order_rank[rows])]
}

class_query_sites <- function(syntax, candidates = NULL) {
    calls <- syntax_query_rows(syntax, r"(select(r_node('SYMBOL_FUNCTION_CALL',
        .text=c('R6Class','setClass','setRefClass','setMethod'),
        .ancestor=r_node('expr', .child=r_node("'('"))@call)@helper,
        helper=row(helper), site=row(call), name=text(helper)))", roots = candidates)
    if (is.null(calls)) {
        helpers <- class_helper_rows(syntax)
        if (!is.null(candidates)) helpers <- helpers[helpers %in% candidates]
        sites <- integer(length(helpers))
        if (length(helpers)) {
            # Propagate the nearest qualifying call in one pass. A helper in
            # a nested factory or a qualified call can have several ancestors.
            enclosing <- integer(length(syntax$token))
            call <- logical(length(enclosing))
            parents <- syntax$parent_row[syntax$token == "'('"]
            call[parents[parents > 0L]] <- TRUE
            call <- call & syntax$token == "expr"
            for (row in syntax_preorder(syntax)) {
                p <- syntax$parent_row[[row]]
                if (p) enclosing[[row]] <- if (call[[p]]) p else enclosing[[p]]
            }
            sites <- enclosing[helpers]
        }
        keep <- sites > 0L
        calls <- data.frame(helper = helpers[keep], site = sites[keep], name = syntax$text[helpers[keep]])
    }
    if (!nrow(calls)) return(calls)
    # A callee inside another constructor belongs to its nearest call.
    calls <- calls[!duplicated(calls$helper, fromLast = TRUE), , drop = FALSE]
    calls[!duplicated(calls[c("site", "name")]), , drop = FALSE]
}

# Collect strings following setMethod heads, including nested method calls.
# Visit overlapping argument subtrees only once, in query result order.
class_query_method_literals <- function(s, call) {
    ordered <- syntax_preorder(s)
    rows <- syntax_descendants(s, call, ordered)
    heads <- s$parent_row[rows[s$token[rows] == "SYMBOL_FUNCTION_CALL" & s$text[rows] == "setMethod"]]
    heads <- heads[heads > 0L]
    heads <- heads[s$token[heads] == "expr"]
    heads <- heads[!duplicated(s$parent_row[heads])]
    args <- unlist(lapply(heads, function(head) {
        siblings <- syntax_children(s, s$parent_row[[head]])
        siblings[s$order_rank[siblings] > s$order_rank[[head]] & s$token[siblings] == "expr"]
    }), use.names = FALSE)
    args <- args[order(s$order_rank[args])]
    hits <- vector("list", length(args))
    last <- 0L
    for (i in seq_along(args)) {
        start <- s$order_rank[[args[[i]]]]
        if (start <= last) next
        rows <- syntax_descendants(s, args[[i]], ordered)
        last <- start + length(rows)
        hits[[i]] <- rows[s$token[rows] == "STR_CONST"]
    }
    as.integer(unlist(hits, use.names = FALSE))
}

class_query_record <- function(document, syntax, call, helper) {
    query <- function(pattern, row, fallback) {
        if (!length(row) || row <= 0L) return(integer())
        result <- syntax_query_rows(syntax, pattern, roots = row)
        if (is.null(result)) fallback else result$hit
    }
    children <- function(row, kinds) {
        rows <- syntax_children(syntax, row)
        rows[syntax$token[rows] %in% kinds]
    }
    descendants <- function(row, kind) {
        rows <- syntax_descendants(syntax, row)
        rows[syntax$token[rows] == kind]
    }
    ancestors <- function(row) {
        # The VM orders captures by preorder, outermost ancestor first.
        n <- 0L
        parents <- integer(syntax$max_depth)
        while (row <- syntax$parent_row[[row]]) {
            if (syntax$token[[row]] == "expr") {
                n <- n + 1L
                parents[[n]] <- row
            }
        }
        rev(parents[seq_len(n)])
    }
    # Consumers select only the first following expression.
    next_value <- function(row) {
        while (row <- syntax_next_code_row(syntax, row)) {
            if (syntax$token[[row]] == "expr") return(row)
        }
        integer()
    }
    first <- function(x) if (length(x)) x[[1L]] else 0L
    lhs_name <- function(row) {
        lhs <- first(query("select(r_node(.child=r_node('expr')@x), hit=row(x))", row, children(row, "expr")))
        first(query("select(r_node(.child=r_node('SYMBOL')@x), hit=row(x))", lhs, children(lhs, "SYMBOL")))
    }
    text <- function(rows) {
        # XML 1.0 cannot encode literal C0 controls. Retain the spelling used
        # by existing hierarchy keys while keeping the original source extent.
        class_token_text(gsub("[\001-\010\013-\037]", "", syntax$text[rows], perl = TRUE))
    }
    strings <- function(row) {
        query("select(r_node(.desc=r_node('STR_CONST')@x), hit=row(x))", row, descendants(row, "STR_CONST"))
    }
    tags <- function(row, recursive = FALSE) {
        pattern <- if (recursive) {
            "select(r_node(.desc=r_node('EQ_SUB', .prev_code=r_node(c('SYMBOL_SUB','STR_CONST'))@x)), hit=row(x))"
        } else {
            "select(r_node(.child=r_node('EQ_SUB', .prev_code=r_node(c('SYMBOL_SUB','STR_CONST'))@x)), hit=row(x))"
        }
        query(pattern, row, {
            rows <- if (recursive) syntax_descendants(syntax, row) else syntax_children(syntax, row)
            labels <- rows[syntax$token[rows] %in% c("SYMBOL_SUB", "STR_CONST")]
            after <- vapply(labels, function(tag) syntax_next_code_row(syntax, tag), integer(1L))
            labels[after > 0L][syntax$token[after[after > 0L]] == "EQ_SUB"]
        })
    }
    type <- switch(helper, R6Class = "R6", setClass = "S4", setRefClass = "RefClass", setMethod = "S4")
    at <- function(row) class_index_range(document, syntax, row)
    relative <- function(name, row) list(name = name, uri = document$uri, range = at(row), classType = type)
    definition <- function(row, kind, detail, value = row) {
        selected <- at(row)
        extent <- if (value == row) selected else range(selected$start, at(value)$end)
        document_symbol(text(row), kind, extent, selected, detail = detail)
    }

    args <- class_query_arguments(syntax, call, helper)
    arg <- function(key) {
        value <- args[[key]]
        if (is.integer(value) && length(value) == 1L) value else 0L
    }
    if (helper == "setMethod") {
        # The first string supplied to the method is its display name.
        literals <- query("
            select(r_node(.desc=r_node('SYMBOL_FUNCTION_CALL', .text='setMethod',
                .parent=r_node('expr', .after=r_node('expr', .desc=r_node('STR_CONST')@x)))), hit=row(x))", call,
            class_query_method_literals(syntax, call))
        signature <- text(strings(arg("signature")))
        methods <- list()
        if (length(literals) >= 2L) {
            targets <- intersect(signature, text(literals[-1L]))
            targets <- targets[nzchar(targets)]
            method <- definition(literals[[1L]], SymbolKind$Method, "method")
            methods <- stats::setNames(rep(list(method), length(targets)), targets)
        }
        return(list(methods = methods))
    }

    class_arg <- arg(if (helper == "R6Class") "classname" else "Class")
    literal <- first(query("select(r_node(.child=r_node('STR_CONST')@x), hit=row(x))",
            class_arg, children(class_arg, "STR_CONST")))
    binding <- subtype <- 0L
    if (helper == "R6Class") {
        owners <- query("select(r_node(.ancestor=r_node('expr', .child=r_node(c('LEFT_ASSIGN','EQ_ASSIGN')))@x),
            hit=row(x))", call, {
                rows <- ancestors(call)
                rows[vapply(rows, function(i) length(children(i, c("LEFT_ASSIGN", "EQ_ASSIGN"))) > 0L, logical(1L))]
            })
        if (length(owners)) binding <- lhs_name(utils::tail(owners, 1L))
        if (!literal) {
            enclosing <- query("select(r_node(.ancestor=r_node('expr')@x), hit=row(x))", call, ancestors(call))
            for (row in enclosing) {
                subtype <- lhs_name(row)
                if (subtype) break
            }
        }
    }
    primary <- if (literal) literal else binding
    names <- unique(text(c(literal, binding)[c(literal, binding) > 0L]))
    names <- names[nzchar(names)]
    child <- if (primary) relative(text(primary), primary)
    subtype <- if (literal) child else if (subtype) relative(text(subtype), subtype)
    parents <- members <- list()
    if (helper == "R6Class") {
        inherit <- arg("inherit")
        if (inherit) {
            # A symbol wins over a literal even if the literal appears first.
            inherited <- first(query("select(r_node(.desc=r_node('SYMBOL')@x), hit=row(x))", inherit,
                    descendants(inherit, "SYMBOL")))
            if (!inherited) inherited <- first(strings(inherit))
            spelling <- if (inherited) {
                text(inherited)
            } else {
                leaves <- query("select(r_node(.desc=r_node(.child=absent(r_node()))@x), hit=row(x))", inherit, {
                    rows <- syntax_descendants(syntax, inherit)
                    rows[syntax$child_start[rows] > syntax$child_end[rows]]
                })
                class_token_text(paste0(gsub("[\001-\010\013-\037]", "", syntax$text[leaves], perl = TRUE), collapse = ""))
            }
            parents <- list(relative(spelling, inherit))
        }
        for (access in c("public", "private", "active")) {
            section <- arg(access)
            if (!length(query("select(r_node(.child=r_node('expr',
                .child=r_node('SYMBOL_FUNCTION_CALL', .text='list')))@x, hit=row(x))", section, {
                    list_head <- function(i) any(syntax$text[children(i, "SYMBOL_FUNCTION_CALL")] == "list")
                    if (any(vapply(children(section, "expr"), list_head, logical(1L)))) section else integer()
                }))) next
            for (tag in tags(section)) {
                value <- first(query("select(r_node(.after=r_node('expr')@x), hit=row(x))", tag, next_value(tag)))
                if (!value) next
                fn <- query(r"(select(r_node(.child=r_node(c('FUNCTION',"'\\\\'","OP-LAMBDA")))@x,
                    hit=row(x)))", value, {
                        if (length(children(value, c("FUNCTION", "'\\\\'", "OP-LAMBDA")))) value else integer()
                    })
                kind <- if (access == "active") SymbolKind$Property else if (length(fn)) SymbolKind$Method else SymbolKind$Field
                members[[length(members) + 1L]] <- definition(tag, kind, access, value)
            }
        }
    } else {
        parents <- lapply(strings(arg("contains")), function(row) relative(text(row), row))
        if (helper == "setClass") {
            slots <- arg("slots")
            if (!slots) slots <- arg("representation")
            labels <- tags(slots, TRUE)
            members <- lapply(labels[nzchar(text(labels))], definition, kind = SymbolKind$Field, detail = "slot")
        } else {
            specified <- first(query("select(r_node(.child=r_node('SYMBOL_SUB', .text='methods',
                .next_code=r_node('EQ_SUB', .after=r_node('expr')@x))), hit=row(x))", call, {
                    keys <- children(call, "SYMBOL_SUB")
                    eq <- vapply(keys[syntax$text[keys] == "methods"], function(i) syntax_next_code_row(syntax, i), integer(1L))
                    eq <- eq[eq > 0L]
                    key <- first(eq[syntax$token[eq] == "EQ_SUB"])
                    if (key) next_value(key) else integer()
                }))
            members <- c(lapply(tags(arg("fields")), definition, kind = SymbolKind$Field, detail = "field"),
                lapply(tags(specified), definition, kind = SymbolKind$Method, detail = "method"))
        }
    }
    list(type = type, names = names, child = child, subtype = list(subtype), parents = parents, members = members)
}

class_query_records <- function(syntax, document, records) {
    calls <- class_query_sites(syntax, records$candidates)
    for (i in seq_len(nrow(calls))) {
        key <- as.character(calls$helper[[i]])
        if (is.null(records[[key]])) records[[key]] <- class_query_record(document, syntax, calls$site[[i]], calls$name[[i]])
    }
    records$candidates <- calls$helper
    records
}
