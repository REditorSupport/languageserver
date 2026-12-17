# A bare generator such as Box in Box$new() needs the declaring source.
# Let the ordinary provider handle the request after loading just that file.
# A member, local binding or competing declaration needs the usual lookup.
#' @inheritParams server-objects
#' @noRd
package_class_candidate <- function(index, document, position, definition = FALSE) {
    if (is.null(position) || !isTRUE(document$is_open) || document$is_rmarkdown || isTRUE(index$truncated) ||
            is.null(index$package_root_for_uri(document$uri))) return(NULL)
    parsed <- document$parse_data
    if (is.null(parsed) || !identical(parsed$version, document$version) ||
            !identical(document$content, document$parsed_content) || isTRUE(parsed$parse_error) ||
            isTRUE(parsed$has_line_directive) || length(parsed$member_data$sources)) return(NULL)
    point <- document$from_lsp_position(position)
    token <- member_navigation_token(parsed, point)
    s <- parsed$syntax_data
    if (!token) return(NULL)
    kind <- s$token[[token]]
    if (kind != "SYMBOL" && (!definition || kind != "SYMBOL_FUNCTION_CALL" ||
                s4_definition_replacement(s, token))) return(NULL)
    if (!is.null(data_mask_site(parsed, point)) || !navigation_bare_symbol(s, token) ||
            !is.null(member_hover_location(document, point))) return(NULL)
    name <- reference_symbol_names(s$text[[token]])
    if (!index$has_definition(name, document$uri) || length(index$s4_declaration_uris(name)) ||
            length(s4_definition_groups(name)) || length(parsed$member_data$bindings[[name]]) ||
            length(navigation_definitions(parsed, point$row + 1L, point$col + 1L, name, token = token, last = TRUE))) return(NULL)
    owners <- package_named_sources(index, document, name, function_only = FALSE)
    if (length(owners) != 1L || owners == index_canonical_uri(document$uri)) return(NULL)
    summary <- index$summaries$get(owners, NULL)
    binding <- summary$definitions[[name]]
    if (is.null(binding) || isTRUE(summary$parse_error) || length(summary$sources)) return(NULL)
    # Go to Definition follows any ordinary generator binding. Limit
    # inference to R6. Other classes can require namespace metadata.
    if (!definition && !identical(binding$type, "R6")) return(NULL)
    for (cls in summary$class_declarations) {
        if (cls$kind == SymbolKind$Class && cls$binding && cls$name == name &&
                equal_range(cls$range, binding$range)) return(owners)
    }
    NULL
}

# Hierarchy items carrying a binding and physical range use the declaration
# catalog for both edges and shadowing. Only the selected source is needed
# for the legacy inherit= location when a parent is external to the package.
package_hierarchy_candidate <- function(index, item, parents) {
    definition <- item$data$definition
    if (isTRUE(index$truncated) || is.null(definition$binding) || is.null(definition$range) ||
            !identical(definition$uri, item$uri) ||
            !isTRUE(definition$classType %in% c("R6", "S4", "RefClass", "S7"))) return(NULL)
    uri <- index_canonical_uri(uri_escape_unicode(item$uri))
    if (is.null(index$package_root_for_uri(uri)) || !index$files$has(uri) || index$parse_failed(uri)) return(NULL)
    if (parents) uri else character()
}
