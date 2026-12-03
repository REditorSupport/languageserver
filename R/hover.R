hover_xpath <- paste(
    "(FUNCTION | OP-LAMBDA)[following-sibling::SYMBOL_FORMALS[text() = '{token_quote}' and @line1 <= {row}]]/parent::expr",
    "(* | descendant-or-self::expr | descendant-or-self::expr_or_assign_or_help)[(LEFT_ASSIGN | EQ_ASSIGN)[preceding-sibling::expr[count(*)=1]/SYMBOL[text() = '{token_quote}' and @line1 <= {row}] and following-sibling::expr[@start > {start} or @end < {end}]]]",
    "(* | descendant-or-self::expr | descendant-or-self::expr_or_assign_or_help)[RIGHT_ASSIGN[following-sibling::expr[count(*)=1]/SYMBOL[text() = '{token_quote}' and @line1 <= {row}] and preceding-sibling::expr[@start > {start} or @end < {end}]]]",
    "forcond/SYMBOL[text() = '{token_quote}' and @line1 <= {row}]",
    sep = "|")

#' Format hover contents for a function argument
#' @inheritParams workspace-view
#' @noRd
function_argument_hover_contents <- function(workspace, funct, package, parameter,
    uri = NULL) {
    doc <- if (is.null(uri)) {
        workspace$get_documentation(funct, package, isf = TRUE)
    } else {
        call_with_optional_uri(
            workspace$get_documentation,
            funct, package, isf = TRUE, uri = uri)
    }
    if (!is.list(doc)) return(NULL)
    sig <- if (is.null(uri)) workspace$get_signature(funct, package)
    else call_with_optional_uri(
        workspace$get_signature, funct, package, uri = uri)
    argument_hover_contents(doc, sig, parameter)
}

#' @param doc (`character | list | NULL`) Help text or parsed argument documentation, when available.
#' @noRd
argument_hover_contents <- function(doc, sig, parameter) {
    if (!is.list(doc)) return(NULL)
    doc_string <- doc$arguments[[parameter]]
    if (is.null(doc_string)) {
        doc_string <- doc$arguments$...
        parameter <- "..."
    }
    if (is.null(doc_string)) return(NULL)
    if (is.null(sig)) return(doc_string)

    c(
        sprintf("```r\n%s\n```", str_trunc(sig, 300)),
        sprintf("`%s` - %s", parameter, doc_string)
    )
}

#' The response to a textDocument/hover Request
#'
#' When hovering on a symbol, if it is a function, return its help text
#' if it exists in the current [Workspace].
#' @inheritParams server-objects document
#' @inheritParams workspace-view
#' @noRd
hover_reply <- function(id, uri, workspace, document, point, embedded = FALSE) {
    context <- if (!embedded) glue_cursor_context(document, point, workspace)
    if (!is.null(context)) return(glue_hover_reply(id, uri, workspace, context))
    if (isTRUE(lsp_settings$get("member_completion"))) {
        location <- member_hover_location(document, point)
        if (is.null(location)) location <- member_argument_location(document, point)
        if (!is.null(location)) {
            return(member_hover_reply(id, uri, workspace, document, location))
        }
        location <- if (member_symbol_required(workspace, document)) {
            found <- member_argument_location(document, point, symbols = TRUE)
            if (is.null(found)) found <- member_symbol_location(document, point)
            found
        }
        symbol <- if (!is.null(location)) member_symbol(uri, workspace, document, location)
        if (!is.null(symbol$value$s7_generator) || !is.null(symbol$value$s7_dispatch_args) ||
                isTRUE(symbol$value$s4_constructor) || !is.null(symbol$value$r6_role) ||
                !is.null(symbol$value$r6_owner) || !is.null(symbol$value$refclass_instance) || isTRUE(symbol$value$extracted_callable)) {
            return(member_hover_reply(id, uri, workspace, document, location, symbol))
        }
    }
    if (!check_scope(uri, document, point)) {
        return(Response$new(id))
    }

    s3 <- tryCatch(resolve_s3_call(uri, workspace, document, point, hover = TRUE),
        error = function(e) {
            logger$info("S3 hover:", e)
            NULL
        })
    if (!is.null(s3)) {
        reply <- s3_hover_reply(id, workspace, document, point, s3)
        if (!is.null(reply)) return(reply)
    }
    token_result <- document$detect_token(point)
    range <- token_result$range

    contents <- NULL
    resolved <- FALSE

    version <- workspace$get_parse_data(uri)$version
    logger$info("hover:", list(uri = uri, version = version, token = token_result))

    parse_data <- workspace$get_parse_data(uri)
    syntax <- parse_data$syntax_data
    if (token_result$accessor == "" && !is.null(syntax)) {
        local <- navigation_hover(uri, workspace, document, parse_data, point$row + 1L, point$col + 1L)
        contents <- local$contents
        resolved <- local$resolved
    }
    xdoc <- if (is.null(syntax)) parse_data_xml(parse_data)

    if (token_result$accessor == "" && !is.null(xdoc)) {
        row <- point$row + 1
        col <- point$col + 1
        token <- xdoc_find_token(xdoc, row, col)
        if (length(token)) {
            token_name <- xml_name(token)
            token_text <- xml_text(token)
            token_start <- as.integer(xml_attr(token, "start"))
            token_end <- as.integer(xml_attr(token, "end"))
            logger$info(token_name, token_text)
            if (token_name %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL")) {
                # symbol
                if (xml_find_lgl_(token, "not(preceding-sibling::OP-DOLLAR)")) {
                    xpath <- glue(hover_xpath,
                        row = row, start = token_start, end = token_end,
                        token_quote = xml_single_quote(token_text))
                    all_defs <- xdoc_find_definitions(xdoc, row, col, token_text, xpath)
                    if (length(all_defs)) {
                        last_def <- all_defs[[length(all_defs)]]
                        def_func <- xml_find_first_(last_def,
                            "expr[(FUNCTION or OP-LAMBDA) and parent::*[LEFT_ASSIGN or RIGHT_ASSIGN or EQ_ASSIGN]]")
                        if (length(def_func)) {
                            func_line1 <- as.integer(xml_attr(def_func, "line1"))
                            def_text <- local_function_signature(document, def_func, token_text)
                            def_line1 <- func_line1
                        } else {
                            def_line1 <- as.integer(xml_attr(last_def, "line1"))
                            def_line2 <- def_line1
                            def_text <- trimws(
                                paste0(document$content[def_line1:def_line2],
                                    collapse = "\n")
                            )
                        }
                        doc_string <- NULL
                        doc_line1 <- detect_comments(document$content, def_line1 - 1) + 1
                        if (doc_line1 < def_line1) {
                            comment <- document$content[doc_line1:(def_line1 - 1)]
                            doc <- analysis_documentation(document, comment)
                            if (is.character(doc)) {
                                doc_string <- doc
                            } else if (is.list(doc)) {
                                if (is.null(doc$markdown)) {
                                    doc_string <- doc$description
                                } else {
                                    doc_string <- doc$markdown
                                }
                            }
                        }
                        contents <- c(sprintf("```r\n%s\n```", def_text), doc_string)
                        resolved <- TRUE
                    }
                }
            } else if (token_name == "SYMBOL_SUB") {
                # function parameter
                funct <- xml_find_chr_(token, "string(preceding-sibling::expr/SYMBOL_FUNCTION_CALL)")
                if (nzchar(funct)) {
                    package <- xml_find_chr_(token, "string(preceding-sibling::expr/SYMBOL_PACKAGE)")
                    if (!nzchar(package)) {
                        package <- NULL
                        xpath <- glue(signature_xpath, row = row,
                            token_quote = xml_single_quote(funct))
                        all_defs <- xdoc_find_definitions(xdoc, row, col, funct, xpath)
                        if (length(all_defs)) {
                            last_def <- all_defs[[length(all_defs)]]
                            func_line1 <- as.integer(xml_attr(last_def, "line1"))
                            sig <- local_function_signature(document, last_def, funct)
                            doc_string <- NULL

                            doc_line1 <- detect_comments(document$content, func_line1 - 1) + 1
                            if (doc_line1 < func_line1) {
                                comment <- document$content[doc_line1:(func_line1 - 1)]
                                doc <- analysis_documentation(document, comment)
                                if (is.list(doc)) {
                                    doc_string <- doc$arguments[[token_text]]
                                    if (!is.null(doc_string)) {
                                        contents <- c(
                                            sprintf("```r\n%s\n```", sig),
                                            sprintf("`%s` - %s", token_text, doc_string))
                                    }
                                }
                            }

                            resolved <- TRUE
                        }
                    }

                    if (!resolved) {
                        contents <- function_argument_hover_contents(
                            workspace, funct, package, token_text, uri = uri)
                        resolved <- TRUE
                    }
                }
            } else if (token_name == "SYMBOL_FORMALS") {
                # function formals
                funct <- xml_find_first_(token, "parent::expr[FUNCTION or OP-LAMBDA]")
                func_line1 <- as.integer(xml_attr(funct, "line1"))
                doc_line1 <- detect_comments(document$content, func_line1 - 1) + 1

                if (doc_line1 < func_line1) {
                    comment <- document$content[doc_line1:(func_line1 - 1)]
                    doc <- analysis_documentation(document, comment)
                    if (is.list(doc)) {
                        doc_string <- doc$arguments[[token_text]]
                        if (!is.null(doc_string)) {
                            contents <- sprintf("`%s` - %s", token_text, doc_string)
                        }
                    }
                }

                resolved <- TRUE
            } else if (token_name == "SYMBOL_PACKAGE") {
                # package
                if (length(find.package(token_text, quiet = TRUE))) {
                    desc <- utils::packageDescription(token_text, fields = c("Title", "Description"))
                    description <- gsub("\\s*\n\\s*", " ", desc$Description)
                    contents <- sprintf("**%s**\n\n%s", desc$Title, description)
                } else {
                    contents <- sprintf("Package `%s` is not installed.", token_text)
                }
                resolved <- TRUE
            } else if (token_name == "SLOT") {
                # S4 slot
                resolved <- TRUE
            } else if (token_name == "NUM_CONST") {
                # logical, integer, double
                # contents <- "number"
                # resolved <- TRUE
            } else if (token_name == "STR_CONST") {
                # string literal
                # contents <- "string"
                resolved <- TRUE
            } else if (token_name == "COMMENT") {
                # comment
                resolved <- TRUE
            } else if (startsWith(token_name, "OP-")) {
                # operators
                resolved <- TRUE
            }
        }
    }

    if (!resolved) {
        contents <- call_with_optional_uri(
            workspace$get_help,
            token_result$token, token_result$package, uri = uri)
        if (is.null(contents)) {
            def_text <- NULL

            doc <- call_with_optional_uri(
                workspace$get_documentation,
                token_result$token, token_result$package, uri = uri)
            signs <- if (is.null(token_result$package)) {
                call_with_optional_uri(
                    workspace$guess_namespace, token_result$token, uri = uri)
            } else {
                token_result$package
            }
            sig <- call_with_optional_uri(
                workspace$get_signature,
                token_result$token, signs,
                exported_only = token_result$accessor != ":::", uri = uri)

            if (is.null(sig)) {
                def <- call_with_optional_uri(
                    workspace$get_definition,
                    token_result$token, token_result$package,
                    exported_only = token_result$accessor != ":::", uri = uri)
                if (!is.null(def)) {
                    def_doc <- workspace$documents$get(def$uri)
                    def_line1 <- def$range$start$line + 1
                    def_text <- def_doc$line(def_line1)
                }
            } else {
                def_text <- sig
            }

            doc_string <- NULL
            if (is.character(doc)) {
                doc_string <- doc
            } else if (is.list(doc)) {
                if (is.null(doc$markdown)) {
                    doc_string <- doc$description
                } else {
                    doc_string <- doc$markdown
                }
            }
            contents <- c(
                if (!is.null(def_text)) sprintf("```r\n%s\n```", def_text),
                doc_string
            )
        }
    }

    if (is.null(contents)) {
        Response$new(id)
    } else {
        Response$new(
            id,
            result = list(
                contents = contents,
                range = range(
                    start = document$to_lsp_position(row = range$start$row, col = range$start$col),
                    end = document$to_lsp_position(row = range$end$row, col = range$end$col)
                )
            )
        )
    }
}
