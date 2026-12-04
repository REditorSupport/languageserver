# A standalone member-name edit cannot change literal or block locations.
# A section can end on this line, so a width change can still move the end
# of its DocumentSymbol. The provider records these endpoint lines.
read_edit_cache_key <- function(cache, previous, content) {
    if (!is.null(cache) && identical(cache$content, previous)) cache$content <- content
    cache
}

#' @inheritParams server-objects
#' @noRd
rekey_read_edit_caches <- function(document, parsed, edit) {
    if (!is.list(edit) || !isTRUE(edit$standalone) || !is.environment(parsed)) return(invisible(NULL))
    previous <- document$parsed_content
    content <- document$content
    symbols <- parsed$document_symbols_cache
    for (kind in names(symbols)) {
        cache <- symbols[[kind]]
        if (edit$old_width == edit$width ||
                (!is.null(cache$section_ends) && !edit$row %in% cache$section_ends)) {
            symbols[[kind]] <- read_edit_cache_key(cache, previous, content)
        }
    }
    if (length(symbols)) parsed$document_symbols_cache <- symbols
    for (name in c("folding_ranges_cache", "colors_cache", "link_strings_cache", "linked_editing_cache")) {
        cache <- parsed[[name]]
        if (!is.null(cache)) parsed[[name]] <- read_edit_cache_key(cache, previous, content)
    }
    invisible(NULL)
}

# Carry only results which describe the accepted content and whose input
# summaries still agree. The new worker may have used different class metadata.
#' @inheritParams server-objects
#' @noRd
accept_read_edit_caches <- function(document, parsed) {
    edit <- document$read_edit
    old <- document$parse_data
    if (!is.list(edit) || !isTRUE(edit$standalone) || !is.environment(parsed) ||
            !identical(document$version, parsed$version) || isTRUE(parsed$parse_error) ||
            isTRUE(parsed$has_line_directive) || is.null(old)) return(invisible(NULL))
    content <- document$content
    if (identical(old$outline_data$blocks, parsed$outline_data$blocks) &&
            identical(old$outline_data$comments, parsed$outline_data$comments)) {
        fold <- old$folding_ranges_cache
        if (!is.null(fold) && identical(fold$content, content)) parsed$folding_ranges_cache <- fold
        if ((length(old$document_symbols_cache) || !is.null(old$linked_editing_cache)) &&
                !length(old$class_data$declarations) && !length(parsed$class_data$declarations) &&
                isTRUE(old$class_data$bytes == 0) && isTRUE(parsed$class_data$bytes == 0) &&
                identical(old$definitions, parsed$definitions) &&
                identical(old$outline_data$nested_functions, parsed$outline_data$nested_functions)) {
            if (length(old$document_symbols_cache)) {
                parsed$document_symbols_cache <- Filter(function(cache) identical(cache$content, content),
                    old$document_symbols_cache)
            }
            linked <- old$linked_editing_cache
            if (!is.null(linked) && identical(linked$content, content)) parsed$linked_editing_cache <- linked
        }
    }
    if (identical(old$range_data$strings, parsed$range_data$strings)) {
        for (name in c("colors_cache", "link_strings_cache")) {
            cache <- old[[name]]
            if (!is.null(cache) && identical(cache$content, content)) parsed[[name]] <- cache
        }
    }
    invisible(NULL)
}
