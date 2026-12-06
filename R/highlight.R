DocumentHighlightKind <- list(
    Text = 1,
    Read = 2,
    Write = 3
)

highlight_parse_current <- function(document) {
    !is.null(document$parse_data) && identical(document$version, document$parse_data$version) &&
        identical(document$content, document$parsed_content)
}

# A lexical highlight can include argument tags and interpolations in this
# document whose bindings are supplied by another source in the package.
highlight_uses_context <- function(document, name, kind) {
    parsed <- document$parse_data
    if (length(parsed$glue_templates)) {
        catalog <- glue_reference_catalog(document)
        if (is.null(catalog) || length(glue_reference_groups(catalog, name))) return(TRUE)
    }
    if (!identical(kind, "formal")) return(FALSE)

    # Package requests are polled while peers load. The call-site proof
    # depends only on this parse and can be shared by all uses of the name.
    cache <- parsed$navigation_data$cache
    if (is.null(cache$highlight_formals)) cache$highlight_formals <- new.env(parent = emptyenv())
    needs_context <- get0(name, cache$highlight_formals, inherits = FALSE)
    if (is.null(needs_context)) {
        needs_context <- highlight_formal_uses_context(parsed, name)
        assign(name, needs_context, cache$highlight_formals)
    }
    needs_context
}

highlight_formal_uses_context <- function(parsed, name) {
    members <- member_navigation_syntax(parsed)
    tags <- member_navigation_formal_tags(members, name)
    syntax <- parsed$syntax_data
    for (expr in unique(members$expr[tags])) {
        head <- class_literal_row(syntax, expr, "SYMBOL_FUNCTION_CALL")
        if (!head) return(TRUE)
        # Direct calls prefer a lexical declaration. Their workspace lookup
        # can only select this document if it defines the callee at top level.
        callee <- syntax$text[[head]]
        if (!is.null(parsed$definitions[[callee]])) {
            point <- member_navigation_point(syntax, head)
            if (!length(navigation_definitions(parsed, point$row + 1L, point$col + 1L,
                        callee, token = head, last = TRUE))) return(TRUE)
        }
    }
    FALSE
}

document_highlight_xpath <- paste(
    "//SYMBOL[not(preceding-sibling::OP-DOLLAR) and text() = '{token_quote}']",
    "//SYMBOL_FUNCTION_CALL[not(preceding-sibling::OP-DOLLAR) and text() = '{token_quote}']",
    "//SYMBOL_FORMALS[not(preceding-sibling::OP-DOLLAR) and text() = '{token_quote}']",
    sep = " | ")

#' The response to a textDocument/documentHighlight Request
#'
#' @inheritParams server-objects
#' @noRd
document_highlight_reply <- function(id, uri, workspace, document, point) {
    if (!check_r_region(document, point)) {
        return(Response$new(id))
    }

    if (length(document$parse_data$glue_templates)) {
        embedded <- glue_reference_site(workspace, document, point)
        if (!is.null(embedded)) {
            hits <- glue_site_locations(workspace, document, embedded)
            return(Response$new(id, result = lapply(Filter(function(x) identical(x$uri, uri), hits),
                        function(loc) list(range = loc$range, kind = DocumentHighlightKind$Text))))
        }
    }

    mask <- data_mask_site(document$parse_data, point)
    if (!is.null(mask) && !mask$env) return(Response$new(id))
    member <- if (is.null(mask)) member_navigation_at(workspace, document, point)
    if (!is.null(member)) {
        if (!is.null(member$definition) && member$formal) {
            matches <- member_navigation_references(id, workspace, document, member, TRUE, FALSE)$result
            matches <- Filter(function(x) identical(x$uri, uri), matches)
        } else {
            matches <- member_navigation_occurrences(workspace, member$definition, member$name, uri)
            if (!is.null(member$definition$range) && length(document$parse_data$glue_templates)) {
                matches <- glue_member_locations(workspace, member$definition, member$name, uri, matches)
            }
        }
        if (!length(matches)) return(Response$new(id))
        return(Response$new(id, result = lapply(matches, function(ref) {
            role <- attr(ref, "role")
            write <- !is.null(role) && role %in% c("declaration", "write")
            list(range = ref$range, kind = if (write) DocumentHighlightKind$Write else DocumentHighlightKind$Read)
        })))
    }

    result <- NULL
    parse_data <- workspace$get_parse_data(uri)
    index <- parse_data$reference_index
    detected <- reference_token_at(document, parse_data, point, mask)
    if (!is.null(index) && nzchar(detected$token)) {
        token_point <- list(
            row = detected$range$start$row,
            col = detected$range$start$col
        )
        definition_key <- reference_key_at(index, token_point, detected$token)
        if (!is.null(definition_key)) {
            selected <- reference_indices(index, detected$token, definition_key)
            result <- lapply(selected, function(i) {
                list(
                    range = range(
                        position(index$line[[i]], index$col[[i]]),
                        position(index$end_line[[i]], index$end_col[[i]])
                    ),
                    kind = DocumentHighlightKind$Text
                )
            })
            formal <- member_navigation_formal_owner(parse_data, uri, detected$token, definition_key)
            if (!is.null(formal)) {
                tags <- member_navigation_occurrences(workspace, formal, detected$token, uri,
                    formal = TRUE, declarations = FALSE)
                result <- c(result, lapply(tags, function(x) list(range = x$range, kind = DocumentHighlightKind$Read)))
            }
            if (length(parse_data$glue_templates)) {
                locations <- lapply(result, function(x) location(uri, x$range))
                result <- lapply(glue_overlay_locations(workspace, document, detected$token, definition_key,
                        locations), function(loc) list(range = loc$range, kind = DocumentHighlightKind$Text))
            }
            return(Response$new(id, result = result))
        }
    }

    syntax <- parse_data$syntax_data
    if (!is.null(syntax)) {
        row <- navigation_token(parse_data, point$row + 1L, point$col + 1L)
        if (!row) return(Response$new(id))
        type <- syntax$token[[row]]
        if (type %in% c("SYMBOL_PACKAGE", "FUNCTION", "NUM_CONST", "STR_CONST")) {
            rows <- syntax$terminals[syntax$token[syntax$terminals] == type]
            # Match XML text semantics, including raw strings with control
            # characters, without building an XML tree for a cursor movement.
            text <- gsub("[\001-\b\v-\037]", "", enc2utf8(syntax$text[c(row, rows)]), useBytes = TRUE)
            selected <- rows[text[-1L] == text[[1L]]]
            result <- lapply(selected, function(i) {
                list(range = navigation_range(document, syntax, i), kind = DocumentHighlightKind$Text)
            })
            return(Response$new(id, result = result))
        }
        if (!type %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_FORMALS")) return(Response$new(id))
        siblings <- syntax_children(syntax, syntax$parent_row[[row]])
        preceding <- siblings[syntax$order_rank[siblings] < syntax$order_rank[[row]]]
        if (any(syntax$token[preceding] %in% c("'$'", "OP-DOLLAR"))) return(Response$new(id))
        rows <- syntax$terminals[syntax$token[syntax$terminals] %in%
                c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_FORMALS")]
        rows <- rows[syntax$text[rows] == syntax$text[[row]]]
        dollars <- which(syntax$token %in% c("'$'", "OP-DOLLAR"))
        dollar <- match(syntax$parent_row[rows], syntax$parent_row[dollars])
        rows <- rows[is.na(dollar) | syntax$order_rank[rows] < syntax$order_rank[dollars[dollar]]]
        if (!length(rows)) return(Response$new(id))
        return(Response$new(id, result = lapply(rows, function(i) {
            list(range = navigation_range(document, syntax, i), kind = DocumentHighlightKind$Text)
        })))
    }

    xdoc <- parse_data_xml(parse_data)
    if (!is.null(xdoc)) {
        row <- point$row + 1
        col <- point$col + 1
        token <- xdoc_find_token(xdoc, row, col)
        if (length(token)) {
            token_name <- xml_name(token)
            if (token_name == "COMMENT") {
                # ignore comments
            } else {
                token_text <- xml_text(token)
                token_quote <- xml_single_quote(token_text)
                logger$info("highlight: ", token_name, token_text)

                tokens <- NULL
                if (token_name %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_FORMALS")) {
                    if (xml_find_lgl_(token, "not(preceding-sibling::OP-DOLLAR)")) {
                        xpath <- glue(document_highlight_xpath, token_quote = token_quote)
                        tokens <- xml_find_all_(xdoc, xpath)
                    }
                } else if (token_name %in% c(
                    "SYMBOL_PACKAGE", "FUNCTION", "NUM_CONST", "STR_CONST")) {
                    # Compare text directly: XML entities do not escape quotes
                    # inside XPath string literals (for example, 'a string').
                    tokens <- xml_find_all_(xdoc, paste0("//", token_name))
                    tokens <- tokens[xml_text(tokens) == token_text]
                }

                if (length(tokens)) {
                    result <- lapply(tokens, function(token) {
                        list(
                            range = range(
                                start = document$to_lsp_position(
                                    row = as.integer(xml_attr(token, "line1")) - 1,
                                    col = as.integer(xml_attr(token, "col1")) - 1),
                                end = document$to_lsp_position(
                                    row = as.integer(xml_attr(token, "line2")) - 1,
                                    col = as.integer(xml_attr(token, "col2")))
                            ),
                            kind = DocumentHighlightKind$Text
                        )
                    })
                }
            }
        }
    }

    if (is.null(result)) {
        Response$new(id)
    } else {
        Response$new(
            id,
            result = result
        )
    }
}
