# Editors request these features as buffers and viewports are restored. Even
# when an answer needs broad context, that demand belongs to the request.
package_display_methods <- c("textDocument/inlayHint", "inlayHint/resolve", "textDocument/codeAction",
    "textDocument/codeLens", "codeLens/resolve", "textDocument/documentLink", "textDocument/documentHighlight",
    "textDocument/hover", "textDocument/signatureHelp", "textDocument/completion", "completionItem/resolve")

# Select package files that could affect the requested bindings, lexical calls
# or generated refactoring names. The regular provider verifies positive matches
# using current documents. Missing facts keep that file in the candidate set.
#' @inheritParams server-objects
#' @noRd
package_display_scope <- function(index, uri, references = FALSE) {
    root <- index$package_root_for_uri(uri)
    if (!is.null(root)) return(as.character(index$package_source_uris(root)))
    active <- as.character(index$active_package_source_uris())
    if (!index$contains_path(path_from_uri(uri))) return(active)
    scope <- index$source_closure(uri)
    if (references) scope <- union(scope, index$dependent_closure(uri))
    intersect(scope, active)
}

#' @inheritParams server-objects
#' @noRd
package_display_sources <- function(workspace, document, bindings = character(),
    calls = character(), extract = FALSE) {
    index <- workspace$index
    uri <- document$uri
    uris <- package_display_scope(index, uri, references = extract || length(calls) > 0L)
    open <- workspace_s4_open_uris(workspace, uri, workspace$documents$keys())
    if (length(calls) == 1L && !length(bindings) && !extract) {
        root <- index$package_root_for_uri(uri)
        hits <- if (!is.null(root)) index$lexical_candidates(root, calls, NULL)
        if (!is.null(hits)) uris <- intersect(uris, c(hits, names(open)))
    }
    keep <- vapply(uris, function(peer) {
        alias <- unname(open[peer])
        if (!is.na(alias)) {
            doc <- workspace$documents$get(alias)
            # The disk summary describes an earlier buffer until the overlay's
            # parse is accepted. Scope or imports can change after that parse.
            if (is.null(doc$parse_data) || !identical(doc$content, doc$parsed_content) ||
                    !identical(doc$version, doc$parse_data$version)) return(TRUE)
            if (length(bindings) && length(doc$parse_data$packages)) return(TRUE)
        }
        s <- index$summaries$get(peer, NULL)
        if (is.null(s) || isTRUE(s$parse_error)) return(TRUE)
        if (extract && !isFALSE(s$possible_refactor_name)) return(TRUE)
        if (length(bindings) && ((!isTRUE(s$catalog_declarations) && !isTRUE(s$closed_catalog_admitted)) ||
                    is.null(s$s3$index) || length(s$s3$index$imports) || any(bindings %in% names(s$definitions)))) return(TRUE)
        if (length(calls)) {
            possible <- s$global_calls
            if (is.null(possible) && isTRUE(s$catalog_declarations)) possible <- s$reference_names$names
            if (is.null(possible) || any(calls %in% possible)) return(TRUE)
        }
        FALSE
    }, logical(1L))
    uris[keep]
}

#' @inheritParams server-objects
#' @noRd
package_display_request_sources <- function(request, workspace, document, capabilities) {
    switch(request$method,
        "codeLens/resolve" = package_lens_candidates(workspace, document, request$params),
        "textDocument/inlayHint" = inlay_package_sources(workspace, document, request$params$range),
        "textDocument/documentLink" = package_display_sources(workspace, document, c("source", "sys.source", "file.path")),
        "textDocument/codeLens" = {
            if (!code_lens_eager(capabilities)) return(package_display_sources(workspace, document, c("list", "data.frame", "list2")))
            parsed <- document$parse_data
            if (is.null(parsed) || !identical(document$version, parsed$version)) return(NULL)
            idx <- member_navigation_syntax(parsed)
            rows <- idx$value[idx$value > 0L & idx$kind %in% c("field", "tag", "write")]
            if (any(parsed$syntax_data$function_close[rows] > 0L)) return(NULL)
            defs <- Filter(function(d) identical(d$type, "function"), parsed$definitions)
            package_display_sources(workspace, document, calls = as.character(names(defs)))
        },
        "textDocument/codeAction" = {
            area <- request$params$range
            only <- request$params$context$only
            extract <- code_action_kind_requested(CodeActionKind$RefactorExtract, only) && !identical(area$start, area$end)
            # Inlining literal arithmetic must check for source-defined and
            # attached operators. Other refactor dependencies are potential
            # collisions with the generated binding in the visible sources.
            ops <- if (code_action_kind_requested(CodeActionKind$RefactorInline, only)) c("+", "-", "*", "/", "^", "%%", "%/%")
            package_display_sources(workspace, document, ops, extract = extract)
        })
}
