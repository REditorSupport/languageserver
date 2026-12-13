#' The response to a textDocument/inlineValue request
#' @inheritParams server-objects
#' @noRd
inline_value_reply <- function(id, uri, workspace, document, request_range) {
    parse_data <- read_range_parse_data(uri, workspace, document)
    if (is.null(parse_data)) return(NULL)
    indexed <- viewport_parse_index(parse_data, document$content)$variables
    if (!is.null(indexed)) {
        selected <- range_line_indices(
            indexed$line, request_range$start$line, request_range$end$line
        )
        selected <- selected[range_position_selected(
            indexed$line[selected], indexed$col[selected], request_range
        )]
        selected <- selected[nzchar(indexed$name[selected]) & indexed$name[selected] != "..."]
        # Construct the deduplication keys only for visible occurrences.
        selected <- selected[!duplicated(paste(
            indexed$line[selected], indexed$name[selected], sep = ":"
        ))]
        return(Response$new(id, result = lapply(selected, function(i) {
            list(
                range = range(
                    position(indexed$line[[i]], indexed$col[[i]]),
                    position(indexed$end_line[[i]], indexed$end_col[[i]])
                ),
                variableName = indexed$name[[i]],
                caseSensitiveLookup = TRUE
            )
        })))
    }

    Response$new(id, result = list())
}
