#' The response to a textDocument/documentColor Request
#'
#' @inheritParams server-objects
#' @noRd
document_color_reply <- function(id, uri, workspace, document) {
    result <- NULL

    parse_data <- read_range_parse_data(uri, workspace, document)

    cache <- document$tree_cache
    retained <- is.null(parse_data) && isTRUE(document$is_open) && identical(cache$owner, document)
    cached <- if (retained) cache$colors else parse_data$colors_cache
    if (!is.null(cached) && identical(cached$content, document$content)) {
        return(Response$new(id, result = cached$result))
    }
    strings <- color_query_document(document, parse_data)
    if (is.null(strings)) {
        if (is.null(parse_data)) return(NULL)
        strings <- viewport_parse_index(parse_data, document$content)$strings
    }
    if (!is.null(strings)) {
        keep <- strings$col2 > strings$col1 + 3L
        str_line1 <- strings$line[keep]
        str_col1 <- strings$col1[keep]
        str_col2 <- strings$col2[keep]
        str_expr <- substr(document$content[str_line1], str_col1, str_col2)
        str_texts <- substring(str_expr, 2L, nchar(str_expr) - 1L)
        escaped <- which(grepl("\\", str_texts, fixed = TRUE) & !grepl("^[rR]", str_expr))
        if (length(escaped)) {
            str_texts[escaped] <- tryCatch(as.character(str2expression(str_expr[escaped])),
                error = function(e) "")
        }

        if (length(str_texts)) {
            short_hex <- grepl("^#[0-9a-fA-F]{3,4}$", str_texts)
            if (any(short_hex) && is.null(tryCatch(grDevices::col2rgb("#abc"), error = function(e) NULL))) {
                short_hex[] <- FALSE
            }
            color_names <- chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz",
                gsub(" ", "", str_texts, fixed = TRUE))
            is_color <- !grepl("^[rR]", str_expr) &
                (grepl("^#[0-9a-fA-F]{6}([0-9a-fA-F]{2})?$", str_texts) |
                        short_hex | str_texts == "transparent" | color_names %in% grDevices::colors())
            color_texts <- str_texts[is_color]
            color_line1 <- str_line1[is_color]
            columns <- syntax_unit_columns(document$content, color_line1,
                str_col1[is_color], str_col2[is_color] - 1L)
            distinct <- unique(color_texts)
            rgb <- grDevices::col2rgb(distinct, alpha = TRUE) / 255
            colors <- lapply(seq_along(distinct), function(i) as.list(rgb[, i]))
            color <- match(color_texts, distinct)
            result <- lapply(seq_along(color), function(i) {
                line <- color_line1[[i]] - 1
                list(range = range(position(line, columns$start[[i]]), position(line, columns$end[[i]])),
                    color = colors[[color[[i]]]])
            })
        }
    }
    cached <- list(content = document$content, result = result)
    if (is.environment(parse_data)) parse_data$colors_cache <- cached
    if (retained) {
        cache$colors <- cached
        document$tree_cache <- cache
    }
    Response$new(id, result = result)
}

#' The response to a textDocument/colorPresentation Request
#'
#' @inheritParams server-objects
#' @noRd
color_presentation_reply <- function(id, uri, workspace, document, color) {
    if (color$alpha == 1) {
        hex_color <- grDevices::rgb(color$red, color$green, color$blue)
    } else {
        hex_color <- grDevices::rgb(color$red, color$green, color$blue, color$alpha)
    }
    result <- list(
        list(label = tolower(hex_color)),
        list(label = hex_color)
    )
    Response$new(id, result = result)
}
