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
package_request_uses_context <- function(request, document, capabilities) {
    method <- request$method
    if (identical(method, "textDocument/completion") && !is.null(document) && !is.null(request$params$position)) {
        point <- document$from_lsp_position(request$params$position)
        if (!is.null(completion_namespace_access(document, point))) return(FALSE)
    }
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
