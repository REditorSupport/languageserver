# The source declaration pass already knows the matched constructor arguments and
# the physical rows of its members. Keep these records inside one worker parse.
class_index_helpers <- c("R6Class", "setClass", "setRefClass", "setMethod")

#' @inheritParams server-objects
#' @noRd
class_index_range <- function(document, syntax, row) {
    # Match the numeric line and UTF-16 column types of get_element_range().
    location <- range(document$to_lsp_position(syntax$line1[[row]] - 1, syntax$col1[[row]] - 1),
        document$to_lsp_position(syntax$line2[[row]] - 1, syntax$col2[[row]]))
    if (syntax$token[[row]] == "STR_CONST") class_literal_range(location, syntax$text[[row]]) else location
}

#' @inheritParams server-objects
#' @noRd
class_index_record <- function(document, syntax, row, helper, call, args, cls) {
    # The XML fallback also indexes unrecognized owners, nested calls and pipe
    # forms. Do not replace those records with differently scoped declarations.
    # The legacy XML encoding discards literal C0 controls (R string escapes
    # for the same characters survive). Keep its decoded names for this case.
    lines <- seq.int(syntax$line1[[row]], syntax$line2[[row]])
    if (any(grepl("[\001-\010\013-\037]", document$content[lines], useBytes = TRUE))) return(NULL)
    parent <- syntax$parent_row[[row]]
    if (parent) {
        parts <- syntax_children(syntax, parent)
        if (syntax$parent_row[[parent]] || length(parts) != 3L || parts[[3L]] != row ||
                !syntax$token[[parts[[2L]]]] %in% c("LEFT_ASSIGN", "EQ_ASSIGN") ||
                !cls$binding) return(NULL)
    }
    if (any(call$values == 0L)) return(NULL)
    tags <- call$tags[call$tags > 0L]
    if (any(syntax$token[tags] != "SYMBOL_SUB") || any(startsWith(syntax$text[tags], "`"))) return(NULL)
    at <- function(row) class_index_range(document, syntax, row)
    relative <- function(name, row) list(name = name, uri = document$uri, range = at(row), classType = cls$type)
    descendants <- function(row) {
        last <- row
        while (syntax$child_start[[last]] <= syntax$child_end[[last]]) last <- syntax$children[[syntax$child_end[[last]]]]
        if (last == row) integer() else syntax$order[seq.int(syntax$order_rank[[row]] + 1L, syntax$order_rank[[last]])]
    }
    strings <- function(row) {
        if (!length(row) || !row) return(integer())
        hits <- syntax_query_rows(syntax, "select(r_node(.desc=r_node('STR_CONST')@literal), leaf=row(literal))", roots = row)$leaf
        if (!is.null(hits)) return(hits)
        rows <- descendants(row)
        rows[syntax$token[rows] == "STR_CONST"]
    }
    tag_symbols <- function(group, detail, kind, recursive = FALSE) {
        if (!length(group) || !group) return(list())
        pattern <- if (recursive) {
            "select(r_node(.desc=r_node(c('SYMBOL_SUB','STR_CONST'))@tag), token=row(tag))"
        } else {
            "select(r_node(.child=r_node(c('SYMBOL_SUB','STR_CONST'))@tag), token=row(tag))"
        }
        labels <- syntax_query_rows(syntax, pattern, roots = group)$token
        if (is.null(labels)) {
            rows <- if (recursive) descendants(group) else syntax_children(syntax, group)
            labels <- rows[syntax$token[rows] %in% c("SYMBOL_SUB", "STR_CONST")]
        }
        out <- list()
        for (tag in labels) {
            next_row <- syntax$next_sibling[[tag]]
            while (next_row && syntax$token[[next_row]] == "COMMENT") next_row <- syntax$next_sibling[[next_row]]
            if (next_row && syntax$token[[next_row]] == "EQ_SUB") {
                name <- class_token_text(syntax$text[[tag]])
                if (!nzchar(name) && identical(detail, "slot")) next
                selection <- at(tag)
                out[[length(out) + 1L]] <- document_symbol(name, kind, selection, selection, detail = detail)
            }
        }
        out
    }

    if (helper == "setMethod") {
        signature <- class_token_text(syntax$text[strings(args$signature)])
        literals <- unlist(lapply(call$values, strings), use.names = FALSE)
        methods <- list()
        if (length(literals) >= 2L) {
            method <- document_symbol(class_token_text(syntax$text[[literals[[1L]]]]), SymbolKind$Method,
                at(literals[[1L]]), at(literals[[1L]]), detail = "method")
            targets <- intersect(signature, class_token_text(syntax$text[literals[-1L]]))
            targets <- targets[nzchar(targets)]
            methods <- stats::setNames(rep(list(method), length(targets)), targets)
        }
        return(list(methods = methods))
    }
    literal <- cls$literal_row
    if (!literal && !(helper == "R6Class" && cls$binding && is.null(args$classname))) return(NULL)
    if (!nzchar(cls$class_name)) return(NULL)
    names <- if (helper == "R6Class") unique(c(cls$class_name, cls$name)) else cls$class_name
    name_row <- if (literal) literal else cls$name_row
    child <- relative(cls$class_name, name_row)
    parents <- list()
    if (helper == "R6Class") {
        if (length(args$inherit)) {
            leaf <- class_literal_row(syntax, args$inherit, c("SYMBOL", "STR_CONST"))
            if (!leaf) return(NULL)
            parents <- list(relative(class_token_text(syntax$text[[leaf]]), args$inherit))
        }
        # Canonical list sections have the same direct members as the source
        # declaration, including functions nested inside member values.
        for (section in c("public", "private", "active")) {
            group <- args[[section]]
            if (!length(group)) next
            fields <- syntax_call_arguments(syntax, group)
            tags <- fields$tags[fields$tags > 0L]
            if (!identical(fields$name, "list") || any(fields$values == 0L) ||
                    any(!syntax$token[tags] %in% c("SYMBOL_SUB", "STR_CONST")) ||
                    (!is.null(fields$package) && fields$package != "base")) return(NULL)
        }
        members <- cls$children
        for (i in seq_along(members)) {
            member <- members[[i]]
            tag <- cls$member_rows[[i]]
            selected <- member$selectionRange
            selected$start$line <- as.double(selected$start$line)
            selected$end$line <- as.double(selected$end$line)
            if (syntax$token[[tag]] == "STR_CONST") selected <- class_literal_range(selected, syntax$text[[tag]])
            member$selectionRange <- selected
            member$range$start <- selected$start
            member$range$end$line <- as.double(member$range$end$line)
            members[[i]] <- member
        }
    } else {
        parents <- lapply(strings(args$contains), function(tag) relative(class_token_text(syntax$text[[tag]]), tag))
        if (helper == "setClass") {
            slots <- if (length(args$slots)) args$slots else args$representation
            members <- tag_symbols(slots, "slot", SymbolKind$Field, recursive = TRUE)
        } else {
            # RefClass fields accept partial or positional matching. The legacy
            # method outline uses the explicitly named methods= argument.
            methods <- if ("methods" %in% names(call$values)) call$values[["methods"]]
            members <- c(tag_symbols(args$fields, "field", SymbolKind$Field),
                tag_symbols(methods, "method", SymbolKind$Method))
        }
    }
    list(type = cls$type, names = names, child = child, parents = parents, members = members)
}

class_index_from_records <- function(records, definitions, result) {
    # The source token order is also the order of the legacy XPath node sets.
    calls <- mget(as.character(records$candidates), envir = records, ifnotfound = list(NULL), inherits = FALSE)
    if (any(vapply(calls, is.null, logical(1L)))) return(NULL)
    first_members <- new.env(hash = TRUE, parent = emptyenv())
    methods <- new.env(hash = TRUE, parent = emptyenv())
    for (call in calls) {
        if (is.null(call$type)) {
            for (name in names(call$methods)) methods[[name]] <- c(methods[[name]], list(call$methods[[name]]))
            next
        }
        for (name in call$names) {
            key <- class_index_key(call$type, name)
            if (!exists(key, first_members, inherits = FALSE)) first_members[[key]] <- call$members
            if (!exists(key, result$supertypes, inherits = FALSE)) result$supertypes[[key]] <- list()
        }
        if (length(call$child$name) && nzchar(call$child$name)) {
            key <- class_index_key(call$type, call$child$name)
            result$supertypes[[key]] <- c(result$supertypes[[key]], call$parents)
        }
        child <- if (length(call$subtype)) call$subtype[[1L]] else call$child
        for (name in unique(vapply(call$parents, `[[`, "", "name"))) {
            if (!nzchar(name)) next
            key <- class_index_key(call$type, name)
            if (!exists(key, result$subtypes, inherits = FALSE)) result$subtypes[[key]] <- list()
            if (!is.null(child)) result$subtypes[[key]] <- c(result$subtypes[[key]], list(child))
        }
    }
    for (def in definitions) {
        if (!is.null(def$type) && def$type %in% c("R6", "S4", "RefClass") && !is.null(def$name)) {
            key <- class_index_key(def$type, def$name)
            children <- first_members[[key]]
            if (def$type == "S4") children <- c(children, methods[[def$name]])
            result$members[[key]] <- if (length(children)) children else list()
        }
    }
    # The R6 hierarchy deduplicates repeated parent/child names. S4 and
    # RefClass preserve repeated registrations in the per-file index.
    for (map in result[c("supertypes", "subtypes")]) {
        for (key in ls(map, all.names = TRUE, pattern = "^R6\\r")) {
            entries <- map[[key]]
            map[[key]] <- entries[!duplicated(vapply(entries, `[[`, "", "name"))]
        }
    }
    result
}
