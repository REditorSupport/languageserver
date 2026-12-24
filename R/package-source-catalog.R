# Disk discovery uses canonical URIs. An unsaved editor buffer can use a
# different spelling, including while its replacement parse is still queued.
# Limit alias lookup to paths with an editor-owned summary or pending parse.
#' @inheritParams server-objects
#' @noRd
package_open_alias <- function(workspace, uri) {
    index <- workspace$index
    if (!is.function(index$editor_owns) || !index$editor_owns(uri)) return(NULL)
    open <- workspace_s4_open_uris(workspace, uri, workspace$documents$keys())
    alias <- open[index_canonical_uri(uri)]
    if (length(alias) && !is.na(alias) && alias != uri) workspace$documents$get(unname(alias))
}

# Plain declarations and certified full-derived summaries can serve catalog
# reads. Materialize other closed sources, and all requested sources in full mode.
#' @inheritParams server-objects
#' @noRd
package_load_document <- function(workspace, uri) {
    if (!identical(workspace$index$package_documents, "catalog") || workspace$documents$has(uri)) return(TRUE)
    summary <- workspace$index$summaries$get(uri, NULL)
    !is.null(summary) && !isTRUE(summary$catalog_declarations) && !isTRUE(summary$closed_catalog_admitted)
}

# These methods consult workspace bindings, member owners or call sites.
# Diagnostics globals, symbols, folding, selection, colors and inline values
# already consume the document or the workspace summaries directly.
package_context_methods <- c(
    "textDocument/completion", "completionItem/resolve", "textDocument/definition",
    "textDocument/typeDefinition", "textDocument/implementation", "textDocument/hover",
    "textDocument/signatureHelp", "textDocument/documentHighlight", "textDocument/documentLink",
    "textDocument/codeAction", "textDocument/codeLens", "codeLens/resolve",
    "textDocument/references", "textDocument/rename", "textDocument/prepareRename",
    "textDocument/prepareCallHierarchy", "callHierarchy/incomingCalls", "callHierarchy/outgoingCalls",
    "textDocument/prepareTypeHierarchy", "typeHierarchy/supertypes", "typeHierarchy/subtypes",
    "textDocument/inlayHint", "inlayHint/resolve"
)

# An open document's ordinary reads can use the current parse, visible
# namespaces and the source inventory as it arrives. A named callee can also
# request its own closed source. Member accesses retain their owner/dispatch
# preparation. NULL delegates to that path; "" has no source to promote.
#' @inheritParams server-objects
#' @noRd
package_open_read_name <- function(request, document, workspace) {
    if (!isTRUE(document$is_open)) return(NULL)
    method <- request$method
    params <- request$params
    if (identical(method, "completionItem/resolve")) {
        data <- params$data
        if (!isTRUE(data$type %in% c("function", "nonfunction", "scope", "package", "lazydata"))) return(NULL)
        if (identical(data$package, WORKSPACE)) return(params$label)
        return("")
    }
    if (!method %in% c("textDocument/completion", "textDocument/hover", "textDocument/signatureHelp") ||
            is.null(params$position)) return(NULL)
    point <- document$from_lsp_position(params$position)
    if (identical(method, "textDocument/hover")) {
        member <- member_hover_location(document, point)
        if (is.null(member)) member <- member_argument_location(document, point)
        if (!is.null(member)) return(if (package_local_member(workspace, document, member$cursor)) "")
        token <- document$detect_token(point)
        parsed <- document$parse_data
        if (!is.null(parsed$syntax_data) && identical(document$version, parsed$version) && identical(token$accessor, "")) {
            row <- navigation_token(parsed, point$row + 1L, point$col + 1L)
            if (!row) return("")
            kind <- parsed$syntax_data$token[[row]]
            if (identical(kind, "SYMBOL_SUB")) token <- document$detect_call(point, signature = TRUE)
            else if (!kind %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_FORMALS")) return("")
        }
    } else {
        if (identical(method, "textDocument/completion")) {
            if (!is.null(completion_namespace_access(document, point))) return("")
            cursor <- member_cursor(document, point)
            if (!is.null(cursor)) return(if (package_local_member(workspace, document, cursor)) "")
        }
        token <- document$detect_call(point, signature = TRUE)
        member <- member_call_location(document, point, call = token)
        if (!is.null(member)) return(if (package_local_member(workspace, document, member$cursor)) "")
    }
    if (!is.null(token$package) || !length(token$token) || !nzchar(token$token) ||
            !check_scope(document$uri, document, point)) return("")
    token$token
}

#' @inheritParams server-objects
#' @noRd
package_request_uses_context <- function(request, document, capabilities, workspace) {
    method <- request$method
    if (identical(method, "textDocument/completion") && !is.null(document) && !is.null(request$params$position)) {
        point <- document$from_lsp_position(request$params$position)
        if (!is.null(completion_namespace_access(document, point))) return(FALSE)
    }
    if (package_local_provider(method, document, request$params$position, workspace)) return(FALSE)
    if (identical(method, "textDocument/prepareTypeHierarchy") && isTRUE(document$is_open) &&
            !is.null(request$params$position)) {
        parsed <- document$parse_data
        if (is.null(parsed) || !identical(document$version, parsed$version)) return(NA)
        point <- document$from_lsp_position(request$params$position)
        token <- member_navigation_token(parsed, point)
        if (token && !is.null(type_hierarchy_declaration(parsed$class_data$declarations, token))) return(FALSE)
    }
    if (identical(method, "textDocument/documentHighlight") && isTRUE(document$is_open) &&
            !highlight_parse_current(document)) return(FALSE)
    if (method %in% c("textDocument/definition", "textDocument/references", "textDocument/rename",
            "textDocument/documentHighlight", "textDocument/prepareRename") && !is.null(document) &&
            !is.null(request$params$position) && !is.null(document$parse_data) &&
            identical(document$version, document$parse_data$version)) {
        point <- document$from_lsp_position(request$params$position)
        parsed <- document$parse_data
        token <- member_navigation_token(parsed, point)
        highlight <- identical(method, "textDocument/documentHighlight")
        kinds <- if (highlight) c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_FORMALS") else "SYMBOL"
        if (token && parsed$syntax_data$token[[token]] %in% kinds && is.null(data_mask_site(parsed, point))) {
            name <- parsed$syntax_data$text[[token]]
            if (identical(method, "textDocument/definition") && isTRUE(document$is_open) &&
                    local_r6_generator(parsed, token)) return(FALSE)
            ref <- reference_index_at(parsed$reference_index, point, name)
            if (ref && (highlight || (isTRUE(startsWith(parsed$reference_index$definition_key[[ref]], "local:")) &&
                            !identical(parsed$reference_index$definition_kind[[ref]], "formal"))) &&
                    is.null(member_hover_location(document, point))) {
                return(highlight && highlight_uses_context(document, name, parsed$reference_index$definition_kind[[ref]]))
            }
        }
    }
    if (identical(method, "textDocument/codeAction")) {
        only <- request$params$context$only
        area <- request$params$range
        extract <- code_action_kind_requested(CodeActionKind$RefactorExtract, only) &&
            !identical(area$start, area$end)
        inline <- code_action_kind_requested(CodeActionKind$RefactorInline, only)
        if (!extract && !inline) return(FALSE)
        parsed <- document$parse_data
        if (is.null(parsed) || !identical(document$version, parsed$version) ||
                !identical(document$content, document$parsed_content)) return(NA)
        if (!extract && !is.null(area$start)) {
            point <- document$from_lsp_position(area$start)
            i <- refactor_occurrence_at_range(parsed$reference_index, list(start = point))
            return(!is.null(i) && identical(parsed$reference_index$definition_kind[[i]], "variable") &&
                    startsWith(parsed$reference_index$definition_key[[i]], paste0("local:", document$uri, ":")))
        }
    }
    if (identical(method, "textDocument/inlayHint") && !is.null(document) && !is.null(request$params$range)) {
        parsed <- document$parse_data
        if (is.null(parsed) || !identical(document$version, parsed$version)) return(NA)
        area <- request$params$range
        if (!isTRUE(parsed$parse_error) && !isTRUE(parsed$inlay_hint_incomplete) && !is.null(parsed$range_data)) {
            last <- area$end$line - as.integer(area$end$character == 0L)
            if (last < area$start$line ||
                    !length(range_line_indices(parsed$range_data$argument_lines, area$start$line, last))) return(FALSE)
        }
    }
    if (identical(method, "textDocument/codeLens")) {
        support <- capabilities$textDocument$codeLens$resolveSupport
        if (is.null(support) || "command" %in% support$properties) {
            parsed <- document$parse_data
            if (is.null(parsed) || !identical(document$version, parsed$version)) return(NA)
            # Lazy code lenses compute call counts on resolve. Only method
            # tags can consult another file when collecting their declarations.
            index <- member_navigation_syntax(parsed)
            tags <- index$value[index$value > 0L & index$kind == "tag"]
            return(any(parsed$syntax_data$function_close[tags] > 0L))
        }
    }
    if (identical(method, "textDocument/documentLink")) {
        parsed <- document$parse_data
        if (!is.null(parsed) && identical(parsed$version, document$version)) {
            return(any(parsed$range_data$calls$name %in% c("source", "sys.source")) &&
                    length(parsed$range_data$strings$line) > 0L)
        }
        return(any(grepl("source", document$content, fixed = TRUE)))
    }
    TRUE
}

#' @inheritParams server-objects
#' @noRd
package_definition_candidate <- function(index, document, position) {
    if (is.null(document) || is.null(position) || is.null(index$package_root_for_uri(document$uri))) return(NULL)
    parsed <- document$parse_data
    if (is.null(parsed) || isTRUE(parsed$parse_error) || !identical(document$version, parsed$version)) return(NULL)
    point <- document$from_lsp_position(position)
    token <- member_navigation_token(parsed, point)
    syntax <- parsed$syntax_data
    if (!token || !syntax$token[[token]] %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_FORMALS") ||
            !is.null(data_mask_site(parsed, point))) return(NULL)
    name <- syntax$text[[token]]
    ref <- reference_index_at(parsed$reference_index, point, name)
    if (ref && isTRUE(startsWith(parsed$reference_index$definition_key[[ref]], "local:")) &&
            !length(index$s4_declaration_uris(name)) && is.null(member_hover_location(document, point))) {
        return(character())
    }
    # A top-level binding (including the receiver in Box$new()) has a global
    # reference key even when the ordinary provider can resolve it in this
    # file. The completed catalog lets us rule out competing S4 registrations.
    if (isTRUE(document$is_open) && parsed$syntax_data$token[[token]] != "SYMBOL_FORMALS" &&
            navigation_bare_symbol(parsed$syntax_data, token) &&
            length(navigation_definitions(parsed, point$row + 1L, point$col + 1L, name, token = token, last = TRUE)) &&
            is.null(member_hover_location(document, point)) && identical(document$detect_token(point)$accessor, "")) {
        symbol <- reference_symbol_names(name)
        if (!length(index$s4_declaration_uris(symbol)) && !length(s4_definition_groups(symbol)) &&
                !s4_definition_replacement(parsed$syntax_data, token)) return(character())
    }
    direct <- syntax_query_rows(syntax,
        "select(r_node('SYMBOL_FUNCTION_CALL', .parent=r_node(), .prev=absent(r_node()),
            .next=absent(r_node()))@name, at=row(name))", roots = token)
    if (!length(direct$at)) return(NULL)
    if (index$multiple_definition_files(name)) return(NULL)
    owners <- package_named_sources(index, document, name, function_only = TRUE)
    if (length(owners) == 1L && isTRUE(index$summaries$get(owners[[1L]], NULL)$catalog_declarations)) owners
}

#' @inheritParams server-objects
#' @noRd
package_named_sources <- function(index, document, name, function_only) {
    if (!index$has_definition(name)) return(character())
    roots <- index$package_read_roots(document$uri)
    if (!length(roots)) return(character())
    found <- Filter(function(def) {
        is.null(def$containerName) && (!function_only || identical(def$type, "function")) &&
            isTRUE(index$package_root_for_uri(def$uri) %in% roots)
    }, index$definitions_for_query(name, exact = TRUE))
    unique(vapply(found, `[[`, character(1L), "uri"))
}

# Describe both eligible receivers with the same identifier capture. Immediate
# sibling constraints keep arguments, qualified constructors and extra operands
# out of the narrow package lookup.
package_r6_receiver_queries <- local({
    symbol <- "r_node(.child=r_node('SYMBOL', .prev=absent(r_node()), .next=absent(r_node()))@id)"
    receiver <- paste0("r_node(.prev=absent(r_node()), .child=r_node('SYMBOL',",
        " .prev=absent(r_node()), .next=absent(r_node()))@id)")
    generator <- paste0("r_node(.prev=absent(r_node()), .child=r_node(.text='$', .prev=", receiver,
        ", .next=r_node(.text='new', .next=absent(r_node()))))")
    instance <- paste0("r_node(.child=r_node(.text='(', .prev=", generator,
        ", .next=r_node(.text=')', .next=absent(r_node()))))")
    lhs <- paste0("either(", symbol, ",", instance, ")")
    statement <- "r_node(.parent=absent(r_node()))@root"
    # A complete method call places the same access in the callee position
    # of the top-level statement. Its arguments may continue on later lines.
    callee <- paste0("r_node(.prev=absent(r_node()), .next=r_node(.text='('), .parent=", statement, ")")
    prefix <- paste0("select(r_node(.text='$', .prev=", lhs, ", .next=r_node(.next=absent(r_node())), .parent=")
    c(access = paste0(prefix, statement, ")@operator, name=text(id), where=ordinal(operator)==2 & line(root)==end_line(root))"),
        call = paste0(prefix, callee, ")@operator, name=text(id), where=ordinal(operator)==2)"))
})

# Read the concrete receiver of a top-level generator or instance access.
# Checking the containing parsed statement excludes strings, nested scopes,
# computed receivers, assignments and earlier bindings that shadow the class.
#' @inheritParams server-objects
#' @noRd
package_r6_member_candidate <- function(index, document, position, call = FALSE, display = FALSE) {
    parsed <- document$parse_data
    if (is.null(parsed) || !identical(parsed$version, document$version) || document$is_rmarkdown ||
            !identical(document$content, document$parsed_content) || isTRUE(parsed$has_line_directive) ||
            isTRUE(index$truncated) || is.null(position)) return(NULL)
    point <- document$from_lsp_position(position)
    if (point$row < 0L || point$row >= document$nline) return(NULL)
    line <- document$line0(point$row)
    if (nchar(line, type = "bytes") > 4096L || !grepl("$", line, fixed = TRUE)) return(NULL)
    cursor <- member_cursor(document, point)
    if (!identical(cursor$accessor, "$") || cursor$operator_row != point$row) return(NULL)

    data <- parsed$member_data
    if (length(data$sources) || length(data$imports) || isTRUE(data$has_type_hints) ||
            (length(data$effects) && member_before(data$effects[[1L]]$end, c(point$row, 0L)))) return(NULL)
    if (isTRUE(parsed$parse_error)) {
        if (!identical(as.integer(parsed$partial_incomplete_lines), as.integer(point$row)) ||
                !document_tree_gap(document, point$row, TRUE)) return(NULL)
        access <- document_tree_access(document, point)
        name <- access$receiver
    } else {
        syntax <- parsed$syntax_data
        if (is.null(syntax)) return(NULL)
        row <- navigation_token(parsed, point$row + 1L, cursor$operator, prefer_start = "'$'")
        if (!row) return(NULL)
        query <- package_r6_receiver_queries[[if (call) "call" else "access"]]
        shape <- syntax_query_rows(syntax, query, roots = row)
        if (display && !is.null(shape) && !length(shape$name)) {
            shape <- syntax_query_rows(syntax, package_r6_receiver_queries[["call"]], roots = row)
        }
        if (length(shape$name) != 1L) return(NULL)
        name <- reference_symbol_names(shape$name)
    }

    # The preceding statement may have constructed the receiver in this
    # buffer. Require a single unmodified binding and a bare receiver so
    # that a second $new(), an alias or an intervening write cannot match.
    if (display && length(name) && length(data$bindings[[name]]) == 1L &&
            identical(trimws(substr(line, 1L, cursor$operator - 1L)), name)) {
        i <- member_history_position(data$items, c(point$row, cursor$operator - 1L))
        if (!i) return(NULL)
        prior <- data$items[[i]]$expr
        if (!(member_head(prior, "<-") || member_head(prior, "=")) || length(prior) != 3L ||
                !identical(prior[[2L]], as.name(name))) return(NULL)
        name <- package_r6_instance_generator(prior[[3L]])
    }
    if (!length(name) || !is.null(data$bindings[[name]]) || index$multiple_definition_files(name) ||
            is.null(index$package_root_for_uri(document$uri)) || !index$has_definition(name, document$uri)) return(NULL)
    found <- Filter(function(def) is.null(def$containerName), index$definitions_for_query(name, exact = TRUE))
    if (length(found) != 1L || !identical(found[[1L]]$kind, SymbolKind$Class)) return(NULL)
    uri <- found[[1L]]$uri
    summary <- index$summaries$get(uri, NULL)
    binding <- summary$definitions[[name]]
    if (!isTRUE(summary$catalog_declarations) || isTRUE(summary$parse_error) ||
            !identical(binding$type, "R6") || isTRUE(summary$has_type_hints) || isTRUE(summary$inherits_params)) return(NULL)
    # Showing a literal field or method needs no unrelated hint donors.
    # A custom initializer may compute fields using another file's types.
    if (!display && (index$package_has_hint_inheritance(document$uri) ||
                index$package_has_type_hints(document$uri))) return(NULL)
    for (cls in summary$class_declarations) {
        if (!isTRUE(cls$binding) || !identical(cls$name, name) || !identical(cls$type, "R6") ||
                !equal_range(binding$range, cls$range)) next
        if (display && "initialize" %in% vapply(cls$children, `[[`, "", "name")) return(NULL)
        return(uri)
    }
    NULL
}
