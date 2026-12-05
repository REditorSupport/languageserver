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

# Closed plain-declaration files already have complete workspace symbol records.
# Opaque calls, control flow and class declarations need the full R index.
#' @inheritParams server-objects
#' @noRd
package_load_document <- function(workspace, uri) {
    if (!identical(workspace$index$package_documents, "catalog") || workspace$documents$has(uri)) return(TRUE)
    summary <- workspace$index$summaries$get(uri, NULL)
    !is.null(summary) && !isTRUE(summary$catalog_declarations)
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
    "textDocument/inlayHint", "inlayHint/resolve", "textDocument/semanticTokens/full",
    "textDocument/semanticTokens/full/delta", "textDocument/semanticTokens/range"
)

#' @inheritParams server-objects
#' @noRd
package_request_uses_context <- function(request, document, capabilities, workspace) {
    method <- request$method
    if (identical(method, "textDocument/completion") && !is.null(document) && !is.null(request$params$position)) {
        point <- document$from_lsp_position(request$params$position)
        if (!is.null(completion_namespace_access(document, point))) return(FALSE)
    }
    if (package_local_provider(method, document, request$params$position, workspace)) return(FALSE)
    if (method %in% c("textDocument/definition", "textDocument/references", "textDocument/rename",
            "textDocument/documentHighlight", "textDocument/prepareRename") && !is.null(document) &&
            !is.null(request$params$position) && !is.null(document$parse_data) &&
            identical(document$version, document$parse_data$version)) {
        point <- document$from_lsp_position(request$params$position)
        parsed <- document$parse_data
        token <- member_navigation_token(parsed, point)
        if (token && parsed$syntax_data$token[[token]] == "SYMBOL" && is.null(data_mask_site(parsed, point))) {
            name <- parsed$syntax_data$text[[token]]
            ref <- reference_index_at(parsed$reference_index, point, name)
            if (ref && isTRUE(startsWith(parsed$reference_index$definition_key[[ref]], "local:")) &&
                    !identical(parsed$reference_index$definition_kind[[ref]], "formal") &&
                    is.null(member_hover_location(document, point))) return(FALSE)
        }
    }
    if (identical(method, "textDocument/codeAction")) {
        only <- request$params$context$only
        if (length(only) && !code_action_kind_requested(CodeActionKind$RefactorExtract, only) &&
                !code_action_kind_requested(CodeActionKind$RefactorInline, only)) return(FALSE)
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
    if (startsWith(method, "textDocument/semanticTokens/")) {
        config <- glue_highlight_config()
        if (!config$enabled) return(FALSE)
        parsed <- document$parse_data
        if (!is.null(parsed) && identical(document$version, parsed$version)) {
            return(!is.null(semantic_interpolation_config(parsed)))
        }
        # The initial request already tried the current syntax provider.
        # Wait for the requested file's interpolation facts before deciding
        # whether a peer is needed. Polling must not rescan the full buffer.
        return(NA)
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
pending_package_reply <- function(request, workspace, document) {
    if (is.null(document) || identical(document$version, document$parse_data$version)) return(NULL)
    method <- request$method
    params <- request$params
    if (identical(method, "textDocument/definition")) {
        return(pending_local_definition(request$id, workspace, document, document$from_lsp_position(params$position)))
    }
    if (!startsWith(method, "textDocument/semanticTokens/") ||
            !is.null(semantic_interpolation_config(document$parse_data))) return(NULL)
    switch(method,
        "textDocument/semanticTokens/range" = semantic_tokens_range_reply(request$id, document$uri,
            workspace, document, params$range),
        "textDocument/semanticTokens/full" = semantic_tokens_full_reply(request$id, document$uri, workspace, document),
        "textDocument/semanticTokens/full/delta" = semantic_tokens_delta_reply(request$id, document$uri,
            workspace, document, params$previousResultId))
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
    if (syntax$token[[token]] != "SYMBOL_FUNCTION_CALL" ||
            length(syntax_children(syntax, syntax$parent_row[[token]])) != 1L) return(NULL)
    if (index$multiple_definition_files(name) || !index$has_definition(name, document$uri)) return(NULL)
    found <- index$definitions_for_query(name, exact = TRUE)
    if (length(found) != 1L || !identical(found[[1L]]$type, "function")) return(NULL)
    uri <- found[[1L]]$uri
    if (isTRUE(index$summaries$get(uri, NULL)$catalog_declarations)) uri
}

# Read the concrete receiver of a top-level generator or instance access.
# Checking the containing parsed statement excludes strings, nested scopes,
# computed receivers, assignments and earlier bindings that shadow the class.
#' @inheritParams server-objects
#' @noRd
package_r6_member_candidate <- function(index, document, position) {
    parsed <- document$parse_data
    if (is.null(parsed) || !identical(parsed$version, document$version) || document$is_rmarkdown ||
            is.null(position)) return(NULL)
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
        row <- navigation_token(parsed, point$row + 1L, cursor$operator, prefer_start = "'$'")
        if (!row || syntax$token[[row]] != "'$'") return(NULL)
        root <- syntax$parent_row[[row]]
        if (!root || syntax$parent_row[[root]] || syntax$line1[[root]] != syntax$line2[[root]]) return(NULL)
        parts <- syntax_children(syntax, root)
        if (length(parts) != 3L || parts[[2L]] != row) return(NULL)
        lhs <- class_literal_row(syntax, parts[[1L]], "SYMBOL")
        if (!lhs) {
            # The only call with a source-local owner proved here is Class$new().
            call <- syntax_children(syntax, parts[[1L]])
            if (length(call) != 3L || !identical(syntax$text[call[-1L]], c("(", ")"))) return(NULL)
            generator <- syntax_children(syntax, call[[1L]])
            if (length(generator) != 3L || !identical(syntax$text[generator[-1L]], c("$", "new"))) return(NULL)
            lhs <- class_literal_row(syntax, generator[[1L]], "SYMBOL")
        }
        if (!lhs) return(NULL)
        name <- reference_symbol_names(syntax$text[[lhs]])
    }
    if (!length(name) || !is.null(data$bindings[[name]]) || index$multiple_definition_files(name) ||
            is.null(index$package_root_for_uri(document$uri)) || !index$has_definition(name, document$uri)) return(NULL)
    found <- Filter(function(def) is.null(def$containerName), index$definitions_for_query(name, exact = TRUE))
    if (length(found) != 1L || !identical(found[[1L]]$kind, SymbolKind$Class)) return(NULL)
    uri <- found[[1L]]$uri
    summary <- index$summaries$get(uri, NULL)
    # Inherited documentation may resolve formals/types in a third file.
    if (isTRUE(summary$has_type_hints) || isTRUE(summary$inherits_params) ||
            index$package_has_hint_inheritance(document$uri) || index$package_has_type_hints(document$uri)) return(NULL)
    if (isTRUE(summary$catalog_declarations) && any(vapply(summary$class_declarations, function(cls) {
        identical(cls$name, name) && identical(cls$type, "R6") && equal_range(found[[1L]]$range, cls$range)
    }, logical(1L)))) uri
}
