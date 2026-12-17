definition_xpath <- paste(
    "(FUNCTION | OP-LAMBDA)/following-sibling::SYMBOL_FORMALS[text() = '{token_quote}' and @line1 <= {row}]",
    "(* | descendant-or-self::expr | descendant-or-self::expr_or_assign_or_help)[(LEFT_ASSIGN | EQ_ASSIGN)[preceding-sibling::expr[count(*)=1]/SYMBOL[text() = '{token_quote}' and @line1 <= {row}] and following-sibling::expr[@start > {start} or @end < {end}]]]",
    "(* | descendant-or-self::expr | descendant-or-self::expr_or_assign_or_help)[RIGHT_ASSIGN[following-sibling::expr[count(*)=1]/SYMBOL[text() = '{token_quote}' and @line1 <= {row}] and preceding-sibling::expr[@start > {start} or @end < {end}]]]",
    "forcond/SYMBOL[text() = '{token_quote}' and @line1 <= {row}]",
    sep = "|")

# A current, plain read can select a declaration from the accepted version
# when the edits changed no binding or scope. Check only the cursor's name;
# never publish the old navigation index as the current semantic snapshot.
#' @inheritParams server-objects
#' @noRd
pending_local_definition <- function(id, workspace, document, point) {
    parsed <- document$parse_data
    row <- document$single_edit_line
    nav <- parsed$navigation_data
    if (is.null(row) || !identical(as.integer(point$row), row) || !isTRUE(document$is_open) || document$is_rmarkdown ||
            isTRUE(parsed$parse_error) || isTRUE(parsed$has_line_directive) || !is.null(document$superseded_parse_data) ||
            !isTRUE(attr(nav, "simple_bindings", exact = TRUE)) || length(parsed$class_data$declarations)) return(NULL)
    old <- document$parsed_content[[row + 1L]]
    scope <- semantic_read_scope(parsed, old, row)
    if (is.null(scope)) return(NULL)
    text <- document$line0(row)
    spans <- tree_read_fragment(text, scope)
    if (is.null(spans)) return(NULL)
    col <- code_point_to_unit(text, point$col)
    starts <- spans[1L, ]
    ends <- starts + spans[2L, ]
    identifiers <- spans[3L, ] <= 1L
    i <- which(identifiers & starts <= col & col < ends)
    if (!length(i)) {
        # Immediately after an identifier the accepted provider can instead
        # choose an adjacent operator. Defer those shared boundaries.
        if (col %in% starts) return(NULL)
        i <- which(identifiers & ends == col)
    }
    if (length(i) != 1L) return(NULL)
    name <- substr(text, code_point_from_unit(text, starts[[i]]) + 1L, code_point_from_unit(text, ends[[i]]))

    assignments <- get0(name, nav$by_name, inherits = FALSE)
    formal <- spans[3L, i] == 1L
    if (formal && length(assignments)) return(NULL)
    s <- parsed$syntax_data
    if (!formal) {
        # A single preceding unconditional scalar assignment is independent
        # of attachment order. Competing writes or other documents may
        # introduce a different binding or an S4 registration.
        if (length(assignments) != 1L) return(NULL)
        node <- nav$node[[assignments]]
        if (s$parent_row[[node]] || s$line2[[node]] > row ||
                !identical(s$text[[nav$name[[assignments]]]], name)) return(NULL)
        if (!class_literal_row(s, nav$value[[assignments]])) return(NULL)
        if (!is.null(workspace$documents) && workspace$documents$size() != 1L) return(NULL)
        index <- workspace$index
        if (isTRUE(index$enabled) && (index$discovering || index$files$size() != 1L ||
                !index$files$has(index_canonical_uri(document$uri)) || !is.null(index$package_root_for_uri(document$uri)))) {
            return(NULL)
        }
    }
    # All columns in the old isolated read share a lexical scope. Probe its
    # first token to reuse the normal shadowing and formal-parameter rules.
    anchor <- as.integer(regexpr("[^[:blank:]]", old))
    token <- navigation_token(parsed, row + 1L, anchor, prefer_start = TRUE)
    found <- navigation_definitions(parsed, row + 1L, anchor, name, token = token, last = TRUE)
    if (length(found) != 1L || (formal && (s$token[[found]] != "SYMBOL_FORMALS" ||
            !identical(s$text[[found]], name))) || (!formal && found != node)) return(NULL)
    Response$new(id, result = list(uri = document$uri, range = navigation_range(document, s, found)))
}

#' Find definition locations for the symbol at the cursor
#'
#' If the function is not found in a file but is found in a loaded package,
#' returns a generated read-only document when supported by the client,
#' otherwise writes the function definition to a temporary file.
#' @inheritParams server-objects document
#' @inheritParams workspace-view
#' @param text_document_content (`TextDocumentContent | NULL`) Store for generated package sources
#'   when the client supports reading them as virtual documents.
#' @returns A `Response` with the definition locations, or a list with `waiting_helpers`
#'   giving the helper URIs whose index entries are pending.
#' @noRd
definition_reply <- function(id, uri, workspace, document, point,
    rootPath = get_root_path_for_uri(uri, workspace$root),
    context_uri = uri, text_document_content = NULL, embedded = FALSE) {
    context <- if (!embedded) glue_cursor_context(document, point, workspace)
    if (!is.null(context)) return(glue_definition_reply(id, uri, workspace, context, rootPath, text_document_content))

    if (!check_r_region(document, point)) {
        return(Response$new(id))
    }

    site <- data_mask_site(document$parse_data, point)
    if (!is.null(site)) {
        if (site$env) return(symbol_definition_reply(id, uri, workspace, document, point,
                rootPath, context_uri, text_document_content, project_helpers = TRUE, mask = site))
        return(Response$new(id, result = data_column_definition(workspace, document, site)))
    }

    if (isTRUE(lsp_settings$get("member_completion"))) {
        member <- member_definition_location(uri, workspace, document, point)
        if (!is.null(member)) {
            if (!is.null(member$body)) {
                member$result <- package_body_location(member$package, member$key, deparse(member$body), text_document_content)
            }
            return(Response$new(id, result = member$result))
        }
        parsed <- document$parse_data
        row <- member_navigation_token(parsed, point)
        if (row && parsed$syntax_data$token[[row]] %in% c("SYMBOL_SUB", "STR_CONST")) {
            tag <- member_navigation_at(workspace, document, point)
            if (!is.null(tag$definition) && tag$kind %in% c("tag", "property_alias")) {
                return(Response$new(id, result = tag$definition))
            }
        }
        if (is.null(parsed$syntax_data)) {
            formal <- xml_argument_definition(document, parsed, point)
            if (!is.null(formal)) return(Response$new(id, result = formal))
        }
    }

    s4 <- s4_definition_at(uri, workspace, document, point)
    if (length(s4)) return(Response$new(id, result = s4))

    symbol_definition_reply(id, uri, workspace, document, point, rootPath, context_uri, text_document_content,
        project_helpers = TRUE, mask = site)
}

# In Box$new(), Box is the receiver, even if another source registers an
# S4 generic named Box. Check the actual preceding assignment so a shadowing
# formal, reassignment or an unrelated field cannot claim the class.
local_r6_generator <- function(parsed, token) {
    s <- parsed$syntax_data
    if (isTRUE(parsed$parse_error) || length(parsed$member_data$sources) ||
            !length(parsed$class_data$declarations) || s$token[[token]] != "SYMBOL") return(FALSE)
    receiver <- s$parent_row[[token]]
    if (!receiver || !identical(syntax_children(s, receiver), token)) return(FALSE)
    access <- s$parent_row[[receiver]]
    if (!access) return(FALSE)
    parts <- syntax_children(s, access)
    if (length(parts) != 3L || parts[[1L]] != receiver ||
            !identical(s$text[parts[2:3]], c("$", "new"))) return(FALSE)
    name <- class_token_text(s$text[[token]])
    # An explicit registration here can replace the binding in source order.
    if (length(parsed$s4_declarations[[name]])) return(FALSE)
    nav <- parsed$navigation_data
    value <- class_binding_value(s, nav, token)
    if (!value) return(FALSE)
    matches <- nav$by_name[[name]]
    binding <- nav$name[matches[nav$value[matches] == value]]
    for (cls in parsed$class_data$declarations) {
        if (cls$type == "R6" && cls$binding && cls$name_row %in% binding) return(TRUE)
    }
    FALSE
}

# Older parse snapshots have XML instead of the compact navigation index.
#' @inheritParams server-objects
#' @noRd
xml_argument_definition <- function(document, parsed, point) {
    xdoc <- parse_data_xml(parsed)
    if (is.null(xdoc)) return(NULL)
    row <- point$row + 1L
    col <- point$col + 1L
    token <- xdoc_find_token(xdoc, row, col)
    if (!identical(xml_name(token), "SYMBOL_SUB")) return(NULL)
    name <- xml_find_chr_(token, "string(../expr[1][count(*)=1]/SYMBOL_FUNCTION_CALL)")
    if (!nzchar(name)) return(NULL)
    xpath <- glue(signature_xpath, row = row, token_quote = xml_single_quote(name))
    fns <- xdoc_find_definitions(xdoc, row, col, name, xpath)
    if (!length(fns)) return(NULL)
    args <- xml_find_all_(fns[[length(fns)]], "SYMBOL_FORMALS")
    i <- match(xml_text(token), xml_text(args))
    if (!is.na(i)) location(document$uri, get_element_range(document, args[[i]]))
}

s4_definition_operators <- c("SPECIAL", "'+'", "'-'", "'*'", "'/'", "'^'", "':'", "'!'",
    "AND", "OR", "LT", "LE", "GT", "GE", "EQ", "NE", "'['", "LBB")

# An S4 call may have several source definitions. Only Go to Definition takes
# this path: providers that identify a lexical binding need a single location.
#' @inheritParams server-objects document
#' @inheritParams workspace-view
#' @noRd
s4_definition_at <- function(uri, workspace, document, point) {
    parsed <- workspace$get_parse_data(uri)
    syntax <- parsed$syntax_data
    if (is.null(syntax)) return(NULL)
    row <- point$row + 1L
    col <- point$col + 1L
    # On x[f(i)], selecting the bracket and selecting the first letter of f
    # refer to different calls even when both have S4 methods.
    token <- navigation_token(parsed, row, col, c("SYMBOL", "SYMBOL_FUNCTION_CALL", s4_definition_operators))
    if (!token) return(NULL)
    kind <- syntax$token[[token]]
    if (kind == "STR_CONST") {
        name <- s4_definition_literal(parsed, token)
        if (is.null(name)) return(NULL)
    } else {
        name <- syntax$text[[token]]
        if (kind %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL")) {
            # Qualified names, slots and member calls belong to their receiver.
            if (!navigation_bare_symbol(syntax, token)) return(NULL)
            name <- reference_symbol_names(name)
        } else if (!kind %in% s4_definition_operators) {
            return(NULL)
        } else if (kind == "'^'") {
            name <- "^" # R also spells this operator **.
        }
        if (kind %in% c("SYMBOL_FUNCTION_CALL", "'['", "LBB") && s4_definition_replacement(syntax, token)) {
            name <- paste0(name, "<-")
        }
    }

    direct <- workspace_s4_definitions(workspace, uri, name)
    targets <- direct
    for (group in s4_definition_groups(name)) {
        targets <- c(targets, workspace_s4_definitions(workspace, uri, group, methods_only = TRUE))
    }
    if (!length(targets)) return(NULL)
    if (kind != "STR_CONST") {
        if (local_r6_generator(parsed, token)) return(NULL)
        binding <- s4_masking_definition(workspace, document, point, token, name, direct)
        if (!is.null(binding)) return(binding)
    }
    if (length(targets) == 1L) targets[[1L]] else targets
}

#' Find a lexical symbol's definition for navigation, references, rename, and call hierarchy
#' References, rename, and call hierarchy use this lookup to track lexical bindings separately
#' from member declarations.
#' @inheritParams server-objects document
#' @inheritParams workspace-view
#' @param context_uri URI used for package and project lookup when following a symbol into another file.
#' @param text_document_content (`TextDocumentContent | NULL`) Store for generated package sources.
#' @returns A `Response` with the lexical definition, or a list with `waiting_helpers` when
#'   project helper lookup must wait for indexing.
#' @noRd
symbol_definition_reply <- function(id, uri, workspace, document, point,
    rootPath = get_root_path_for_uri(uri, workspace$root),
    context_uri = uri, text_document_content = NULL, project_helpers = FALSE, mask = data_mask_site(parse_data, point)) {
    if (!check_r_region(document, point)) return(Response$new(id))
    parse_data <- workspace$get_parse_data(uri)
    if (!is.null(mask) && !mask$env) return(Response$new(id))
    token_result <- reference_token_at(document, parse_data, point, mask)
    resolved <- FALSE
    result <- NULL
    token_name <- NULL

    syntax <- parse_data$syntax_data
    if (token_result$accessor == "" && !is.null(syntax)) {
        row <- point$row + 1L
        col <- point$col + 1L
        token <- if (isTRUE(mask$env)) mask$row else navigation_token(parse_data, row, col,
            prefer_start = c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_FORMALS"))
        if (token) {
            token_name <- syntax$token[[token]]
            token_text <- syntax$text[[token]]
            if (token_name %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_FORMALS")) {
                if (isTRUE(mask$env) || !navigation_after_dollar(syntax, token)) {
                    found <- navigation_definitions(parse_data, row, col, token_text,
                        token = token, last = TRUE)
                    if (length(found)) {
                        result <- list(uri = uri, range = navigation_range(document, syntax, found[[1L]]))
                        resolved <- TRUE
                    }
                }
            } else if (token_name == "STR_CONST") {
                first <- syntax$line1[[token]]
                if (first == syntax$line2[[token]]) {
                    text <- substr(document$content[[first]], syntax$col1[[token]], syntax$col2[[token]])
                    text <- tryCatch(as.character(str2lang(text)), error = function(e) NULL)
                    if (!is.null(rootPath) && is.character(text) && with_wd(rootPath,
                            file.exists(text) && !dir.exists(text) && is_text_file(text))) {
                        result <- list(uri = path_to_uri(fs::path_abs(text, rootPath)),
                            range = range(position(0, 0), position(0, 0)))
                    }
                }
                resolved <- TRUE
            } else {
                resolved <- TRUE
            }
        }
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
            logger$info("definition: ", token_name, token_text)
            if (token_name %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_FORMALS")) {
                # symbol
                if (xml_find_lgl_(token, "not(preceding-sibling::OP-DOLLAR)")) {
                    xpath <- glue(definition_xpath,
                        row = row, start = token_start, end = token_end,
                        token_quote = xml_single_quote(token_text))
                    all_defs <- xdoc_find_definitions(
                        xdoc, row, col, token_text, xpath)
                    if (length(all_defs)) {
                        last_def <- all_defs[[length(all_defs)]]
                        result <- list(
                            uri = uri,
                            range = range(
                                start = document$to_lsp_position(
                                    row = as.integer(xml_attr(last_def, "line1")) - 1,
                                    col = as.integer(xml_attr(last_def, "col1")) - 1),
                                end = document$to_lsp_position(
                                    row = as.integer(xml_attr(last_def, "line2")) - 1,
                                    col = as.integer(xml_attr(last_def, "col2")))
                            )
                        )
                        logger$info("definition: ", result)
                        resolved <- TRUE
                    }
                }
            } else if (token_name == "STR_CONST") {
                str_line1 <- as.integer(xml_attr(token, "line1"))
                str_line2 <- as.integer(xml_attr(token, "line2"))
                if (str_line1 == str_line2) {
                    str_col1 <- as.integer(xml_attr(token, "col1"))
                    str_col2 <- as.integer(xml_attr(token, "col2"))
                    str_expr <- substr(document$content[str_line1], str_col1, str_col2)
                    str_text <- tryCatch(as.character(str2lang(str_expr)),
                        error = function(e) NULL)
                    if (!is.null(rootPath) && is.character(str_text)) {
                        if (with_wd(rootPath, file.exists(str_text) && !dir.exists(str_text) && is_text_file(str_text))) {
                            path <- fs::path_abs(str_text, rootPath)
                            result <- list(
                                uri = path_to_uri(path),
                                range = range(
                                    start = position(0, 0),
                                    end = position(0, 0)
                                )
                            )
                        }
                    }
                }
                resolved <- TRUE
            } else {
                resolved <- TRUE
            }
        }
    }

    if (!resolved && check_scope(uri, document, point)) {
        if (project_helpers && length(workspace$index$helper_rules) &&
                identical(token_result$accessor, "") && length(token_name) &&
                token_name %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL")) {
            bare <- if (!is.null(syntax)) navigation_bare_symbol(syntax, token) else
                xml_find_lgl_(token, "count(../*) = 1")
            if (bare || isTRUE(mask$env)) {
                reply <- project_helper_definition(id, workspace, context_uri, token_result$token)
                if (!is.null(reply)) return(reply)
            }
        }
        arguments <- list(token_result$token, token_result$package,
            exported_only = token_result$accessor != ":::", uri = context_uri)
        parameters <- names(formals(workspace$get_definition))
        if (!is.null(text_document_content) &&
                ("content_scheme" %in% parameters || "..." %in% parameters)) {
            arguments$content_scheme <- text_document_content$scheme
        }
        result <- do.call(call_with_optional_uri,
            c(list(workspace$get_definition), arguments))
        text <- attr(result, "text_document_content")
        if (!is.null(text)) {
            if (!text_document_content$set(result$uri, text)) {
                # Bodies exceeding the cache budget still have a usable
                # definition, using the same fallback as legacy clients.
                arguments$content_scheme <- NULL
                result <- do.call(call_with_optional_uri,
                    c(list(workspace$get_definition), arguments))
            } else {
                attr(result, "text_document_content") <- NULL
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
