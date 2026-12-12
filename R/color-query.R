# A complete standalone script has one physical source map. R's worker token
# columns use physical code points, and Tree-sitter's retained source uses
# UTF-8 bytes. Return the same original one-based, inclusive literal columns.
color_query_literals <- function(index, lines) {
    if (!identical(index$status, "complete")) return(NULL)
    result <- syntax_query_execute(syntax_query_plan("select(string()@s,
        from=start(s), to=end(s))"), index)
    if (!identical(result$status, "complete")) return(NULL)
    spans <- result$rows
    first <- spans$from
    last <- spans$to
    lines <- enc2utf8(lines)
    bytes <- nchar(lines, type = "bytes")
    starts <- c(0L, cumsum(bytes + 1L))
    row <- findInterval(first, starts)
    keep <- row <= length(lines) & findInterval(last - 1L, starts) == row
    row <- row[keep]
    from <- first[keep] - starts[row]
    to <- last[keep] - starts[row]
    nonascii <- which(bytes != nchar(lines, type = "chars"))
    convert <- which(row %in% nonascii)
    for (i in split(convert, row[convert])) {
        scalars <- utf8ToInt(enc2utf8(lines[[row[i[1L]]]]))
        boundaries <- c(0L, cumsum(1L + (scalars > 127L) + (scalars > 2047L) + (scalars > 65535L)))
        from[i] <- match(from[i], boundaries) - 1L
        to[i] <- match(to[i], boundaries) - 1L
    }
    width <- to - from
    keep <- which(width > 2L & width <= 257L)
    list(line = as.integer(row[keep]), col1 = as.integer(from[keep] + 1L), col2 = as.integer(to[keep]))
}

color_query_document <- function(document, parsed) {
    if (!is.null(parsed$range_data$strings) && !length(parsed$range_data$strings$line)) {
        return(parsed$range_data$strings)
    }
    lines <- document$content
    if (isTRUE(document$is_rmarkdown) || length(lines) > 2048L ||
            sum(nchar(lines, type = "bytes") + 1L) > 32768L ||
            any(startsWith(lines, "#line")) || any(grepl("\r", lines, fixed = TRUE))) return(NULL)
    if (is.null(parsed)) {
        cache <- document$tree_cache
        if (!isTRUE(document$is_open) || !identical(cache$owner, document)) return(NULL)
        tree <- cache$trees[["0"]]
        if (!isTRUE(.Call("ls_tree_ready", tree, PACKAGE = "languageserver"))) return(NULL)
        # The grammar also admits e.g. repeated formals and invalid escapes.
        # The accepted R semantics can recover only portions of those inputs.
        valid <- tryCatch({
            suppressWarnings(parse(text = enc2utf8(lines), keep.source = FALSE))
            TRUE
        }, error = function(e) FALSE)
        if (!valid) return(NULL)
        index <- syntax_query_snapshot(tree)
    } else {
        if (!identical(parsed$version, document$version) ||
                !identical(document$parsed_content, lines) || isTRUE(parsed$parse_error) ||
                length(parsed$partial_incomplete_lines) || isTRUE(parsed$has_line_directive)) return(NULL)
        s <- parsed$syntax_data
        if (is.null(s)) return(NULL)
        data <- list2DF(s[c("id", "token", "text", "terminal", "line1", "col1", "line2", "col2")])
        data$parent <- c(0L, s$id)[s$parent_row + 1L]
        # Whitespace tabs in a worker's normalized input are each one
        # physical column and byte. Quoted text is read from original lines.
        index <- syntax_query_snapshot(normalize_parse_content(lines), data)
    }
    color_query_literals(index, lines)
}
