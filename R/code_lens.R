#' Return parse data only when it describes the current document version
#' @inheritParams server-objects
#' @noRd
current_parse_data <- function(uri, workspace, document) {
    parse_data <- workspace$get_parse_data(uri)
    if (is.null(parse_data) ||
            (!is.null(parse_data$version) &&
                    !isTRUE(parse_data$version == document$version))) {
        return(NULL)
    }
    parse_data
}

#' Find calls to a workspace function without resolving every symbol
#' @inheritParams server-objects
#' @noRd
function_call_locations <- function(workspace, symbol, context_uri = NULL,
    definition_key = paste0("global:", symbol)) {
    uris <- workspace_reference_document_uris(workspace, context_uri, context_uri)
    files <- lapply(uris, function(uri) {
        parsed <- workspace$get_parse_data(uri)
        if (is.null(parsed$reference_index)) return(function_call_xml_locations(workspace$documents$get(uri), parsed, symbol))
        selected <- function_call_indices(parsed$reference_index, symbol, definition_key)
        indexed_reference_locations(parsed$reference_index, uri, selected)
    })
    c(unlist(files, recursive = FALSE, use.names = FALSE), list())
}

function_call_indices <- function(index, symbol, definition_key) {
    selected <- reference_indices(index, symbol, definition_key)
    selected[index$token[selected] == "SYMBOL_FUNCTION_CALL" & !index$qualified_call[selected]]
}

function_call_xml_locations <- function(document, parse_data, symbol) {
    if (is.null(parse_data_xml(parse_data))) return(list())
    syntax <- refactor_syntax(parse_data)
    if (is.null(syntax)) return(list())
    uses <- syntax_query_rows(syntax, "select(r_node('SYMBOL_FUNCTION_CALL',
        .before=absent(r_node(c('NS_GET', 'NS_GET_INT'))))@fn,
        at=row(fn), where=text(fn) == param('symbol'))", list(symbol = symbol))
    rows <- uses$at
    if (is.null(uses)) {
        rows <- syntax$order[syntax$token[syntax$order] == "SYMBOL_FUNCTION_CALL" & syntax$text[syntax$order] == symbol]
        ns <- syntax$order[syntax$token[syntax$order] %in% c("NS_GET", "NS_GET_INT")]
        first <- match(syntax$parent_row[rows], syntax$parent_row[ns])
        rows <- rows[is.na(first) | syntax$order_rank[ns[first]] > syntax$order_rank[rows]]
    }
    lapply(rows, function(row) location(document$uri, navigation_range(document, syntax, row)))
}

#' Convert an LSP URI to the marshalled URI shape used by VS Code commands
#' @noRd
vscode_command_uri <- function(uri) {
    pattern <- paste0(
        "^([A-Za-z][A-Za-z0-9+.-]*):",
        r"((?://([^/?#]*))?([^?#]*)(?:\?([^#]*))?(?:#(.*))?$)"
    )
    parts <- regmatches(uri, regexec(pattern, uri, perl = TRUE))[[1L]]
    if (length(parts) != 6L) return(NULL)

    decode <- function(value) {
        value <- utils::URLdecode(value)
        Encoding(value) <- "UTF-8"
        value
    }
    result <- list(`$mid` = 1L, scheme = tolower(parts[[2L]]))
    if (nzchar(parts[[3L]])) result$authority <- decode(parts[[3L]])
    if (nzchar(parts[[4L]])) result$path <- decode(parts[[4L]])
    if (nzchar(parts[[5L]])) result$query <- decode(parts[[5L]])
    if (nzchar(parts[[6L]])) result$fragment <- decode(parts[[6L]])
    result
}

#' Convert LSP locations to the internal shapes accepted by VS Code commands
#' @noRd
vscode_command_position <- function(value) {
    list(
        lineNumber = value$line + 1L,
        column = value$character + 1L
    )
}

#' @noRd
vscode_command_range <- function(value) {
    list(
        startLineNumber = value$start$line + 1L,
        startColumn = value$start$character + 1L,
        endLineNumber = value$end$line + 1L,
        endColumn = value$end$character + 1L
    )
}

#' @noRd
vscode_command_location <- function(value) {
    list(
        uri = vscode_command_uri(value$uri),
        range = vscode_command_range(value$range)
    )
}

#' Resolve a function-reference code lens
#' @inheritParams server-objects
#' @noRd
resolve_function_code_lens <- function(workspace, lens) {
    symbol <- lens$data$symbol
    uri <- lens$data$uri
    if (is.null(symbol) || is.null(uri)) return(lens)

    def <- lens$data$memberDefinition
    locations <- if (is.null(def)) {
        function_call_locations(workspace, symbol, context_uri = uri)
    } else {
        owner <- workspace$documents$get(uri, NULL)
        if (is.null(owner) || !identical(owner$version, lens$data$version)) return(lens)
        member_navigation_calls(workspace, def, symbol, uri)
    }
    code_lens_command(lens, lapply(locations, vscode_command_location))
}

# The command embeds the actual Peek Locations payload, in source order.
code_lens_command <- function(lens, locations) {
    symbol <- lens$data$symbol
    uri <- lens$data$uri
    count <- length(locations)
    title <- sprintf("%d call%s", count, if (count == 1L) "" else "s")
    command <- list(
        title = title,
        tooltip = sprintf("Show calls to %s()", symbol),
        command = ""
    )
    anchor <- vscode_command_uri(uri)
    if (count && !is.null(anchor)) {
        command$command <- "editor.action.peekLocations"
        command$arguments <- list(
            anchor,
            vscode_command_position(lens$range$start),
            locations
        )
    }
    lens$command <- command
    lens
}

#' The response to a textDocument/codeLens request
#' @inheritParams server-objects
#' @noRd
code_lens_reply <- function(id, uri, workspace, document, client_capabilities = NULL) {
    parse_data <- current_parse_data(uri, workspace, document)
    if (is.null(parse_data)) return(NULL)

    definitions <- c(parse_data$definitions, member_navigation_methods(workspace, document))
    if (!length(definitions)) return(Response$new(id, result = list()))

    resolve_command <- !code_lens_eager(client_capabilities)

    lenses <- list()
    for (i in seq_along(definitions)) {
        definition <- definitions[[i]]
        symbol <- if (is.null(definition$name)) names(definitions)[[i]] else definition$name
        if (!identical(definition$type, "function")) next

        start <- definition$range$start
        lens <- list(
            range = range(
                position(start$line, start$character),
                position(start$line, start$character)
            ),
            data = list(
                uri = uri,
                symbol = symbol,
                version = document$version
            )
        )
        if (!is.null(definition$memberDefinition)) lens$data$memberDefinition <- definition$memberDefinition
        if (!resolve_command) {
            lens <- resolve_function_code_lens(workspace, lens)
        }
        lenses[[length(lenses) + 1L]] <- lens
    }

    Response$new(id, result = lenses)
}

code_lens_eager <- function(capabilities) {
    # Before LSP 3.18 clients relied on the server's resolveProvider flag.
    support <- capabilities$textDocument$codeLens$resolveSupport
    !is.null(support) && !"command" %in% support$properties
}

#' The response to a codeLens/resolve request
#' @inheritParams server-objects
#' @noRd
code_lens_resolve_reply <- function(id, workspace, lens) {
    Response$new(id, result = resolve_function_code_lens(workspace, lens))
}
