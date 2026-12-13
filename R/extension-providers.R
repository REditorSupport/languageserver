# Extension callbacks describe the schema at a literal. The server owns
# matching, the client's coordinate encoding and the exact replacement edit.
extension_completion_result <- function(site) {
    labels <- site$schema$names
    prefix <- site$token$prefix
    labels <- labels[match_with(labels, prefix)]
    limit <- lsp_settings$get("max_completions")
    selected <- completion_select_indices(labels, labels, prefix, limit)
    items <- lapply(labels[selected], function(label) {
        encoded <- encodeString(label, quote = site$token$quote)
        list(label = label, kind = CompletionItemKind$Field,
            textEdit = list(range = site$token$range, newText = substr(encoded, 2L, nchar(encoded) - 1L)))
    })
    list(isIncomplete = length(selected) < length(labels), items = unname(items))
}

# Immediately after didChange there may be no syntax tree for the new text.
# Identify only plausible selectors from the current buffer and re-dispatch
# the original request once the ordinary parse worker accepts that version.
extension_completion_request <- function(self, id, params, workspace, document, point) {
    if (!check_r_region(document, point) || !enclosed_by_quotes(document, point)) return(FALSE)
    providers <- lsp_settings$extension_providers
    if (!identical(document$version, document$parse_data$version)) {
        claimed <- extension_cursor_claims(extension_cursor_structure(document, point), providers = providers)
        if (identical(claimed, FALSE) || (is.null(claimed) && !extension_pending_selector(document, point, providers))) return(FALSE)
        enqueue_latest_reply(self, document$uri, "textDocument/completion",
            list(id = id, version = document$version, params = params, extension_parse_only = TRUE))
        return(TRUE)
    }
    site <- extension_analyze_site(workspace, document, point, providers)
    if (is.null(site)) return(FALSE)
    self$deliver(Response$new(id, result = extension_completion_result(site)))
    TRUE
}
