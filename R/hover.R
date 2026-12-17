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

# Show the declaration selected by Go to Definition. A masked name may
# belong to an unknown table, so a missing declaration does not prove that
# the caller's variable or a package topic is the right source of help.
#' @inheritParams server-objects document
#' @inheritParams workspace-view
#' @noRd
data_column_hover <- function(id, workspace, document, site) {
    proof <- data_column_definition(workspace, document, site, proof = TRUE)
    if (is.null(proof)) return(Response$new(id))
    syntax <- document$parse_data$syntax_data
    value <- proof$value
    first <- syntax$line1[[value]]
    # Bound the preview even when a literal vector spans many lines.
    start <- syntax$col1[[value]]
    multiline <- syntax$line2[[value]] > first
    end <- if (multiline) start + 300L else min(syntax$col2[[value]], start + 300L)
    rhs <- substr(document$line(first), start, end)
    name <- quote_completion_name(class_token_text(syntax$text[[site$row]]))
    text <- str_trunc(paste0(name, " = ", rhs, if (multiline) "..."), 300L)
    Response$new(id, list(contents = sprintf("```r\n%s\n```", text),
            range = navigation_range(document, syntax, site$row)))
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
    site <- data_mask_navigation_site(document, point)
    if (!is.null(site)) {
        if (!identical(document$version, document$parse_data$version) || !check_r_region(document, point)) return(Response$new(id))
        if (!site$env) return(data_column_hover(id, workspace, document, site))
    }
    if (is.null(site) && isTRUE(lsp_settings$get("member_completion"))) {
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

    s3 <- if (is.null(site)) tryCatch(resolve_s3_call(uri, workspace, document, point, hover = TRUE),
        error = function(e) {
            logger$info("S3 hover:", e)
            NULL
        })
    if (!is.null(s3)) {
        reply <- s3_hover_reply(id, workspace, document, point, s3)
        if (!is.null(reply)) return(reply)
    }
    token_result <- if (is.null(site)) document$detect_token(point) else
        reference_token_at(document, document$parse_data, point, site)
    range <- token_result$range

    contents <- NULL
    resolved <- FALSE

    version <- workspace$get_parse_data(uri)$version
    logger$info("hover:", list(uri = uri, version = version, token = token_result))

    if (token_result$accessor == "") {
        parse_data <- navigation_snapshot(workspace$get_parse_data(uri))
        if (!is.null(parse_data)) {
            local <- navigation_hover(uri, workspace, document, parse_data, point$row + 1L, point$col + 1L,
                env_row = site$row)
            contents <- local$contents
            resolved <- local$resolved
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
