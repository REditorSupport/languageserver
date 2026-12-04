# An accepted lexical identity or a literal source function can settle a
# request before the rest of its package has full semantic documents. The
# actual provider still checks its own metadata dependencies when dispatched.
#' @inheritParams server-objects
#' @noRd
package_local_provider <- function(method, document, position, workspace) {
    if (!method %in% c("textDocument/hover", "textDocument/signatureHelp") ||
            is.null(document) || is.null(position)) return(FALSE)
    p <- document$parse_data
    index <- workspace$index
    if (is.null(p) || !identical(document$version, p$version) || isTRUE(p$parse_error) ||
            document$is_rmarkdown || isTRUE(p$has_line_directive) || !is.null(document$superseded_parse_data) ||
            !index$catalog_complete() || length(p$class_data$declarations) || !is.null(p$data_mask) ||
            isTRUE(p$member_data$has_type_hints) || length(p$member_data$imports) || length(p$member_data$packages) ||
            length(p$member_data$namespace_imports) || index$package_has_type_hints(document$uri) ||
            index$package_has_hint_inheritance(document$uri) || index$package_has_r6(document$uri)) return(FALSE)
    point <- document$from_lsp_position(position)
    if (point$row < 0L || point$row >= document$nline) return(FALSE)
    syntax <- p$syntax_data
    nav <- p$navigation_data
    if (identical(method, "textDocument/hover")) {
        # Without calls or replacement writes, an ordinary formal has no
        # member or dispatch context; a variable must bind a literal scalar.
        if (!isTRUE(attr(nav, "simple_bindings", exact = TRUE))) return(FALSE)
        token <- navigation_token(p, point$row + 1L, point$col + 1L)
        if (!length(token) || !token || !syntax$token[[token]] %in% c("SYMBOL", "SYMBOL_FORMALS")) return(FALSE)
        name <- syntax$text[[token]]
        ref <- reference_index_at(p$reference_index, point, name)
        if (!ref || !startsWith(p$reference_index$definition_key[[ref]], "local:")) return(FALSE)
        ids <- get0(name, nav$by_name, inherits = FALSE)
        if (identical(p$reference_index$definition_kind[[ref]], "formal")) return(!length(ids))
        if (!identical(p$reference_index$definition_kind[[ref]], "variable") || length(ids) != 1L) return(FALSE)
        value <- nav$value[[ids]]
        leaf <- syntax$child_start[[value]]
        return(leaf == syntax$child_end[[value]] &&
            syntax$token[[syntax$children[[leaf]]]] %in% c("NUM_CONST", "STR_CONST", "NULL_CONST"))
    }

    # Require an ordinary direct top-level call. An S3 generic, an aliased
    # callee, a sourced binding or unknown intervening evaluation keeps the
    # full workspace path.
    call <- document$detect_call(point, signature = TRUE)
    if (is.null(call$opening) || !identical(call$accessor, "") ||
            length(p$member_data$effects) != 1L || index$multiple_definition_files(call$token)) return(FALSE)
    expr <- p$member_data$effects[[1L]]
    if (!member_head(expr$expr, call$token) || !member_before(expr$start, c(point$row, point$col)) ||
            !member_before(c(point$row, point$col), expr$end) || length(expr$expr) > 65L) return(FALSE)
    # Lazy arguments may execute in the caller, e.g. a nested assignment
    # overwriting the callee. Literal arguments cannot introduce a binding.
    if (!all(vapply(as.list(expr$expr)[-1L], is.atomic, logical(1L)))) return(FALSE)
    callee <- navigation_token(p, call$opening$row + 1L, call$opening$col, prefer_start = "SYMBOL_FUNCTION_CALL")
    if (!length(callee) || !callee || !identical(syntax$token[[callee]], "SYMBOL_FUNCTION_CALL") ||
            !identical(syntax$text[[callee]], call$token)) return(FALSE)
    owner <- syntax$parent_row[[callee]]
    if (!owner) return(FALSE)
    root <- syntax$parent_row[[owner]]
    if (!root || syntax$parent_row[[root]]) return(FALSE)
    # Block dynamic work hidden inside assignment RHSs as well as extra
    # top-level effect statements. Inspect only the bounded call-head index.
    calls <- p$range_data$calls
    if (length(calls$name) != 1L || !identical(calls$name, call$token)) return(FALSE)
    history <- p$member_data$bindings[[call$token]]
    if (length(history) != 1L || !member_before(history[[1L]]$end, expr$start) ||
            !member_head(history[[1L]]$expr, "function") || !is.null(s3_generic_descriptor(history[[1L]]$expr))) return(FALSE)
    ids <- get0(call$token, nav$by_name, inherits = FALSE)
    length(ids) == 1L && !syntax$parent_row[[nav$node[[ids]]]] && nav[["function"]][[ids]] > 0L
}
