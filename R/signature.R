signature_xpath <- "(* | descendant-or-self::expr | descendant-or-self::expr_or_assign_or_help)[(LEFT_ASSIGN | EQ_ASSIGN)/preceding-sibling::expr[count(*)=1]/SYMBOL[text() = '{token_quote}' and @line1 <= {row}]]/expr[FUNCTION or OP-LAMBDA]"

#' Format local function arguments without reparsing the function body
#' @param document (`Document`) Source document containing the function header indexed by `node`.
#' @noRd
local_function_signature <- function(document, node, symbol) {
    closing <- xml_find_first_(node, "OP-RIGHT-PAREN")
    text <- get_range_text(document$content,
        line1 = as.integer(xml_attr(node, "line1")),
        col1 = as.integer(xml_attr(node, "col1")),
        line2 = as.integer(xml_attr(closing, "line2")),
        col2 = as.integer(xml_attr(closing, "col2")))
    # Only the formals are used by get_signature(). A large body contributes
    # no signature information and need not be allocated or parsed again.
    analysis_function_header(document, text, symbol)$signature
}

#' Parse a signature once for both parameter names and LSP label ranges
#' @noRd
signature_info <- local({
    previous_signature <- NULL
    previous_info <- NULL
    function(signature) {
        if (!identical(signature, previous_signature)) {
            previous_info <<- .Call(
                "signature_info_c", PACKAGE = "languageserver", signature)
            previous_signature <<- signature
        }
        previous_info
    }
})

#' Extract parameter names from a function signature
#' @noRd
extract_parameter_names <- function(signature) {
    signature_info(signature)$names
}

#' Parse UTF-16 parameter label ranges from a function signature
#' @noRd
parse_signature_parameters <- function(signature) {
    signature_info(signature)$parameters
}

#' Detect the active positional or named argument without evaluating source
#' @noRd
detect_active_parameter <- function(content, start_row, start_col,
    end_row, end_col, signature = NULL, no_active_parameter = FALSE, completion = FALSE) {
    if (start_row < 0L || start_row >= length(content) || end_row < start_row) {
        return(0L)
    }
    last_row <- min(end_row, length(content) - 1L)
    lines <- content[seq.int(start_row + 1L, last_row + 1L)]
    missing_line <- match(TRUE, is.na(lines), nomatch = 0L)
    if (missing_line) lines <- utils::head(lines, missing_line - 1L)
    if (!length(lines)) return(0L)

    # Cursor columns are code points here (the document converts LSP units).
    # Restrict the final line before removing the opening bracket on the first.
    if (start_row + length(lines) - 1L == end_row) {
        lines[[length(lines)]] <- substr(lines[[length(lines)]], 1L, end_col)
    }
    lines[[1L]] <- substring(lines[[1L]], start_col + 2L)
    parameters <- if (is.null(signature)) character() else signature_info(signature)$names
    .Call("active_parameter_c", PACKAGE = "languageserver",
        paste0(lines, collapse = "\n"), parameters, content,
        as.integer(start_row), as.integer(start_col),
        isTRUE(no_active_parameter) && !is.null(signature), completion)
}

local_signature_information <- function(signature, doc) {
    text <- if (is.character(doc)) doc else if (is.list(doc)) {
        if (is.null(doc$markdown)) doc$description else doc$markdown
    }
    documentation <- if (is.null(doc)) "" else list(kind = "markdown", value = if (is.null(text)) "" else text)
    list(label = signature, documentation = documentation, parameters = parse_signature_parameters(signature))
}

signature_no_active_parameter_support <- function(client_capabilities) {
    isTRUE(client_capabilities$textDocument$signatureHelp$signatureInformation$noActiveParameterSupport)
}

#' the response to a textDocument/signatureHelp Request
#'
#' If the symbol at the current position is a function, return its arguments
#' (as with [base::args()]).
#'
#' @param workspace Workspace for `uri`, or its list view for an embedded glue expression.
#' @param document (`Document`) Source document containing the call at `point`.
#' @param call Optional call information already obtained from `document$detect_call()`.
#' @returns (`Response`) Signature help for the call, with no signatures when none are known.
#' @noRd
signature_reply <- function(id, uri, workspace, document, point, client_capabilities = NULL,
    call = NULL, embedded = FALSE) {
    context <- if (!embedded) glue_cursor_context(document, point, workspace)
    if (!is.null(context)) return(glue_signature_reply(id, uri, workspace, context, client_capabilities))

    no_active_parameter <- signature_no_active_parameter_support(client_capabilities)

    if (!check_r_region(document, point)) {
        return(Response$new(id, list(signatures = NULL)))
    }

    result <- if (is.null(call)) document$detect_call(point, signature = TRUE) else call
    if (isTRUE(lsp_settings$get("member_completion"))) {
        location <- member_call_location(document, point, result,
            symbols = member_symbol_required(workspace, document))
        symbol <- member_call_symbol(uri, workspace, document, location)
        if (!is.null(symbol)) {
            sig <- symbol$signature
            if (is.null(sig)) {
                return(Response$new(id, list(signatures = list())))
            }
            doc <- member_symbol_documentation(workspace, symbol, uri)
            description <- if (is.character(doc)) doc else if (is.list(doc)) doc$description
            return(Response$new(id, result = list(
                signatures = list(list(
                    label = sig,
                    documentation = list(kind = "markdown", value = if (is.null(description)) "" else description),
                    parameters = parse_signature_parameters(sig)
                )),
                activeSignature = 0L,
                activeParameter = detect_active_parameter(
                    document$content,
                    result$opening$row, result$opening$col, point$row, point$col, sig,
                    no_active_parameter
                )
            )))
        }
    }

    s3 <- tryCatch(resolve_s3_call(uri, workspace, document, point, call = result),
        error = function(e) {
            logger$info("S3 signature:", e)
            NULL
        })
    if (!is.null(s3)) return(s3_signature_reply(id, workspace, document, point, s3, client_capabilities))

    SignatureInformation <- list()
    activeSignature <- NULL
    activeParameter <- NULL
    sig <- NULL

    if (nzchar(result$token)) {
        parse_data <- workspace$get_parse_data(uri)
        syntax <- parse_data$syntax_data
        if (result$accessor == "" && !is.null(syntax)) {
            found <- navigation_definitions(parse_data, point$row + 1L, point$col + 1L,
                result$token, "signature", last = TRUE)
            if (length(found)) {
                declaration <- found[[1L]]
                sig <- navigation_signature(document, parse_data, declaration, result$token)
                doc <- navigation_documentation(document, parse_data, syntax$line1[[declaration]])
                SignatureInformation <- list(local_signature_information(sig, doc))
                activeSignature <- 0
            }
        }
        xdoc <- if (is.null(syntax)) parse_data_xml(parse_data)
        if (result$accessor == "" && !is.null(xdoc)) {
            row <- point$row + 1
            col <- point$col + 1
            xpath <- glue(signature_xpath, row = row,
                token_quote = xml_single_quote(result$token))
            all_defs <- xdoc_find_definitions(xdoc, row, col, result$token, xpath)
            if (length(all_defs)) {
                last_def <- all_defs[[length(all_defs)]]
                func_line1 <- as.integer(xml_attr(last_def, "line1"))
                sig <- local_function_signature(document, last_def, result$token)
                documentation <- ""

                doc_line1 <- detect_comments(document$content, func_line1 - 1) + 1
                if (doc_line1 < func_line1) {
                    comment <- document$content[doc_line1:(func_line1 - 1)]
                    doc <- analysis_documentation(document, comment)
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

                    if (is.null(doc_string)) {
                        doc_string <- ""
                    }

                    documentation <- list(kind = "markdown", value = doc_string)
                }

                parameters <- parse_signature_parameters(sig)
                SignatureInformation <- list(list(
                    label = sig,
                    documentation = documentation,
                    parameters = parameters
                ))
                activeSignature <- 0
            }
        }

        if (is.null(sig)) {
            sig <- call_with_optional_uri(
                workspace$get_signature,
                result$token, result$package,
                exported_only = result$accessor != ":::", uri = uri)
            logger$info("sig: ", sig)
            if (!is.null(sig)) {
                doc <- call_with_optional_uri(
                    workspace$get_documentation,
                    result$token, result$package, isf = TRUE, uri = uri)
                doc_string <- NULL

                if (is.character(doc)) {
                    doc_string <- doc
                } else if (is.list(doc)) {
                    doc_string <- doc$description
                }

                if (is.null(doc_string)) {
                    doc_string <- ""
                }

                documentation <- list(kind = "markdown", value = doc_string)

                parameters <- parse_signature_parameters(sig)
                SignatureInformation <- list(list(
                    label = sig,
                    documentation = documentation,
                    parameters = parameters
                ))
                activeSignature <- 0
            }
        }
    }

    # Calculate activeParameter if we have a valid signature
    if (!is.null(activeSignature) && nzchar(result$token) && !is.null(result$opening)) {
        logger$info("Calculating activeParameter for token: ", result$token)
        activeParameter <- detect_active_parameter(
            document$content,
            result$opening$row,
            result$opening$col,
            point$row,
            point$col,
            sig,
            no_active_parameter
        )
        logger$info("activeParameter set to: ", activeParameter)
    }

    response_result <- list(signatures = SignatureInformation)
    response_result$activeSignature <- activeSignature
    # Assign through a list slice so an explicit null survives serialization.
    if (!is.null(activeParameter) || (no_active_parameter && !is.null(activeSignature))) {
        response_result["activeParameter"] <- list(activeParameter)
    }
    
    logger$info("signature_reply result: activeSignature=", activeSignature,
        ", activeParameter=", activeParameter)

    Response$new(id, result = response_result)
}
