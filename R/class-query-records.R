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

class_query_sites <- function(syntax, candidates = NULL) {
    calls <- syntax_query_rows(syntax, r"(select(r_node('SYMBOL_FUNCTION_CALL',
        .text=c('R6Class','setClass','setRefClass','setMethod'),
        .ancestor=r_node('expr', .child=r_node("'('"))@call)@helper,
        helper=row(helper), site=row(call), name=text(helper)))", roots = candidates)
    if (!NROW(calls)) return(calls)
    # A callee inside another constructor belongs to its nearest call.
    calls <- calls[!duplicated(calls$helper, fromLast = TRUE), , drop = FALSE]
    calls[!duplicated(calls[c("site", "name")]), , drop = FALSE]
}

class_query_record <- function(document, syntax, call, helper) {
    query <- function(pattern, roots) {
        roots <- roots[roots > 0L]
        if (length(roots)) syntax_query_rows(syntax, pattern, roots = roots)$hit else integer()
    }
    first <- function(x) if (length(x)) x[[1L]] else 0L
    text <- function(rows) {
        # XML 1.0 cannot encode literal C0 controls. Retain the spelling used
        # by existing hierarchy keys while keeping the original source extent.
        class_token_text(gsub("[\001-\010\013-\037]", "", syntax$text[rows], perl = TRUE))
    }
    strings <- function(roots) query("select(r_node(.desc=r_node('STR_CONST')@x), hit=row(x))", roots)
    tags <- function(roots, recursive = FALSE) {
        pattern <- if (recursive) {
            "select(r_node(.desc=r_node('EQ_SUB', .prev_code=r_node(c('SYMBOL_SUB','STR_CONST'))@x)), hit=row(x))"
        } else {
            "select(r_node(.child=r_node('EQ_SUB', .prev_code=r_node(c('SYMBOL_SUB','STR_CONST'))@x)), hit=row(x))"
        }
        query(pattern, roots)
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
                .parent=r_node('expr', .after=r_node('expr', .desc=r_node('STR_CONST')@x)))), hit=row(x))", call)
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

    literal <- first(query("select(r_node(.child=r_node('STR_CONST')@x), hit=row(x))",
            arg(if (helper == "R6Class") "classname" else "Class")))
    binding <- subtype <- 0L
    if (helper == "R6Class") {
        owners <- query("select(r_node(.ancestor=r_node('expr', .child=r_node(c('LEFT_ASSIGN','EQ_ASSIGN')))@x),
            hit=row(x))", call)
        if (length(owners)) {
            lhs <- first(query("select(r_node(.child=r_node('expr')@x), hit=row(x))", utils::tail(owners, 1L)))
            binding <- first(query("select(r_node(.child=r_node('SYMBOL')@x), hit=row(x))", lhs))
        }
        if (!literal) {
            ancestors <- query("select(r_node(.ancestor=r_node('expr')@x), hit=row(x))", call)
            for (row in ancestors) {
                lhs <- first(query("select(r_node(.child=r_node('expr')@x), hit=row(x))", row))
                subtype <- first(query("select(r_node(.child=r_node('SYMBOL')@x), hit=row(x))", lhs))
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
            inherited <- first(query("select(r_node(.desc=r_node('SYMBOL')@x), hit=row(x))", inherit))
            if (!inherited) inherited <- first(strings(inherit))
            spelling <- if (inherited) {
                text(inherited)
            } else {
                leaves <- query("select(r_node(.desc=r_node(.child=absent(r_node()))@x), hit=row(x))", inherit)
                class_token_text(paste0(gsub("[\001-\010\013-\037]", "", syntax$text[leaves], perl = TRUE), collapse = ""))
            }
            parents <- list(relative(spelling, inherit))
        }
        for (access in c("public", "private", "active")) {
            section <- arg(access)
            if (!length(query("select(r_node(.child=r_node('expr',
                .child=r_node('SYMBOL_FUNCTION_CALL', .text='list')))@x, hit=row(x))", section))) next
            for (tag in tags(section)) {
                value <- first(query("select(r_node(.after=r_node('expr')@x), hit=row(x))", tag))
                if (!value) next
                fn <- query(r"(select(r_node(.child=r_node(c('FUNCTION',"'\\\\'","OP-LAMBDA")))@x,
                    hit=row(x)))", value)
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
                .next_code=r_node('EQ_SUB', .after=r_node('expr')@x))), hit=row(x))", call))
            members <- c(lapply(tags(arg("fields")), definition, kind = SymbolKind$Field, detail = "field"),
                lapply(tags(specified), definition, kind = SymbolKind$Method, detail = "method"))
        }
    }
    list(type = type, names = names, child = child, subtype = list(subtype), parents = parents, members = members)
}

class_query_records <- function(syntax, document, records) {
    calls <- class_query_sites(syntax, records$candidates)
    if (!NROW(calls)) {
        records$candidates <- integer()
        return(records)
    }
    records$candidates <- calls$helper
    for (i in seq_len(nrow(calls))) {
        key <- as.character(calls$helper[[i]])
        if (is.null(records[[key]])) records[[key]] <- class_query_record(document, syntax, calls$site[[i]], calls$name[[i]])
    }
    records
}
