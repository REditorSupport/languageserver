# TODO: group the completions into different catagories according to
# https://github.com/wch/r-source/blob/trunk/src/library/utils/R/completion.R

CompletionItemKind <- list(
    Text = 1,
    Method = 2,
    Function = 3,
    Constructor = 4,
    Field = 5,
    Variable = 6,
    Class = 7,
    Interface = 8,
    Module = 9,
    Property = 10,
    Unit = 11,
    Value = 12,
    Enum = 13,
    Keyword = 14,
    Snippet = 15,
    Color = 16,
    File = 17,
    Reference = 18,
    Folder = 19,
    EnumMember = 20,
    Constant = 21,
    Struct = 22,
    Event = 23,
    Operator = 24,
    TypeParameter = 25
)

InsertTextFormat <- list(
    PlainText = 1,
    Snippet = 2
)

quote_completion_name <- function(name) {
    if (identical(make.names(name), name)) name else encodeString(name, quote = "`")
}

completion_source_name <- function(name) {
    # Source indexes retain backticks and escapes; namespace names are already
    # decoded and must not pass through this conversion.
    if (!startsWith(name, "`")) return(name)
    tryCatch({
        symbol <- str2lang(name)
        if (is.symbol(symbol)) as.character(symbol) else name
    }, error = function(e) name)
}

completion_source_names <- function(names) {
    vapply(names, completion_source_name, character(1L), USE.NAMES = FALSE)
}

completion_matching_name <- function(item) {
    if (is.null(item$data$matching_name)) item$label else item$data$matching_name
}

completion_matching_names <- function(items) {
    vapply(items, completion_matching_name, character(1L))
}

completion_label_details_enabled <- function(capabilities) {
    isTRUE(lsp_settings$get("completion_label_details")) &&
        isTRUE(capabilities$completionItem$labelDetailsSupport)
}

completion_label_details_resolve_enabled <- function(capabilities) {
    completion_label_details_enabled(capabilities) &&
        "labelDetails" %in% capabilities$completionItem$resolveSupport$properties
}

completion_client_capabilities <- function(server) {
    capabilities <- server$ClientCapabilities$textDocument$completion
    # LSP has no standard command to request completion after accepting an item.
    if (isTRUE(grepl("^(Visual Studio Code|Code - OSS|VSCodium)( |$)", server$ClientInfo$name))) {
        capabilities$triggerNamespaceCompletion <- TRUE
    }
    capabilities
}

completion_item_label_details <- function(item, signature = NULL, tip = NULL, description = NULL) {
    suffix <- tip$suffix
    if (!is.null(signature)) {
        signature <- trimws(signature, which = "right")
        name <- if (startsWith(signature, paste0(item$label, "("))) {
            item$label
        } else {
            name <- if (is.null(item$data$matching_name)) item$label else item$data$matching_name
            if (!is.null(item$data$uri)) name <- completion_source_name(name)
            quote_completion_name(name)
        }
        suffix <- substring(signature, nchar(name) + 1L)
    }
    if (is.null(description)) description <- if (!is.null(signature)) "static" else tip$certainty
    item$labelDetails <- list(detail = suffix, description = description)
    if (is.null(suffix)) item$labelDetails$detail <- NULL
    if (is.null(description)) item$labelDetails$description <- NULL
    item
}

#' Find the operator being typed at the cursor, such as `%in`
#'
#' @inheritParams server-objects
#' @param point Cursor position as a zero-based row and code-point column.
#' @returns (`integer | NULL`) The zero-based columns of its opening percent sign and of the end
#'   of its closing one, which is `NA` if it has none.
#' @noRd
completion_operator <- function(document, point) {
    if (!grepl("%", document$line0(point$row), fixed = TRUE)) return(NULL)
    bounds <- document_r_bounds(document, point$row)
    if (is.null(bounds)) return(NULL)
    # Signature help's lexer knows raw strings and strings that began on an earlier line.
    scan <- document_open_bracket(document, point, bounds)
    # Older native builds return only the bracket location and character.
    if (length(scan) >= 3L) scan[[3L]]
}

#' Replace the name being completed
#'
#' Without an edit, a client replaces what it considers a word. In R Markdown that can
#' end at a dot, so accepting `is.na` after `is.` would insert `is.is.na`.
#'
#' @inheritParams server-objects
#' @param point Cursor position as a zero-based row and code-point column.
#' @param token Token found by `completion_token()`.
#' @returns (`list`) The items, with an edit for those that had none.
#' @noRd
completion_token_edits <- function(items, document, point, token, capabilities) {
    if (isTRUE(token$quoted) || !nzchar(token$token)) return(items)
    operator <- completion_operator(document, point)
    start <- if (is.null(operator)) point$col - nchar(token$token) else operator[[1L]]
    start <- document$to_lsp_position(point$row, start)
    insert <- range(start, document$to_lsp_position(point$row, point$col))
    replace <- if (isTRUE(capabilities$completionItem$insertReplaceSupport)) {
        end <- if (is.null(operator)) NA else operator[[2L]]
        if (is.na(end)) end <- point$col + nchar(document$find_token(point$row, point$col)$right_token)
        range(start, document$to_lsp_position(point$row, end))
    }
    lapply(items, function(item) {
        if (!is.null(item$textEdit)) return(item)
        inserted <- if (is.null(item$insertText)) item$label else item$insertText
        # Neovim before 0.12 inserts a plain edit only up to the first space, so `x = ` would
        # become `x`. It has no InsertReplaceEdit support; leave `insertText` to such clients.
        if (is.null(replace) && !identical(item$insertTextFormat, InsertTextFormat$Snippet) &&
                grepl("[[:space:]]", inserted)) return(item)
        item$textEdit <- if (is.null(replace)) {
            text_edit(insert, inserted)
        } else {
            list(newText = inserted, insert = insert, replace = replace)
        }
        item
    })
}

#' @inheritParams server-objects
#' @noRd
completion_context_data <- function(items, uri, document, point) {
    for (i in seq_along(items)) {
        if (!isTRUE(items[[i]]$data$type %in% c("function", "nonfunction", "scope"))) next
        items[[i]]$data$context_uri <- uri
        items[[i]]$data$completion_position <- point
        items[[i]]$data$completion_version <- document$version
    }
    items
}

escape_completion_snippet <- function(text) {
    text <- gsub("\\", "\\\\", text, fixed = TRUE)
    text <- gsub("$", "\\$", text, fixed = TRUE)
    gsub("}", "\\}", text, fixed = TRUE)
}

sort_prefixes <- list(
    arg = "0-",
    scope = "1-",
    workspace = "2-",
    imported = "3-",
    global = "4-",
    token = "5-"
)

constants <- c("TRUE", "FALSE", "NULL",
    "NA", "NA_integer_", "NA_real_", "NA_complex_", "NA_character_",
    "Inf", "NaN")

#' Build the symbol indexes used by completion providers
#'
#' This runs with the document parser so completion requests do not have to
#' repeatedly walk the complete XML parse tree. All values stored here are
#' ordinary R vectors and can therefore be returned by the parse subprocess.
#' @noRd
completion_parse_data <- function(data, syntax = NULL, masked = NULL) {
    empty_scope <- function() {
        list(
            name = character(),
            line = integer(),
            definition_line1 = integer(),
            definition_col1 = integer(),
            definition_line2 = integer(),
            definition_col2 = integer(),
            line1 = integer(),
            col1 = integer(),
            line2 = integer(),
            col2 = integer()
        )
    }

    if (is.null(data) || !nrow(data)) {
        return(list(
            tokens = character(),
            empty_tokens = character(),
            symbols = empty_scope(),
            functions = empty_scope(),
            formals = empty_scope()
        ))
    }

    index <- .Call(
        "completion_parse_index_c",
        PACKAGE = "languageserver",
        data$id,
        data$parent,
        data$token,
        data$line1,
        data$col1,
        data$line2,
        data$col2,
        syntax
    )

    make_records <- function(name_rows, range_rows) {
        if (length(masked) && length(name_rows)) {
            keep <- !name_rows %in% masked
            name_rows <- name_rows[keep]
            range_rows <- range_rows[keep]
        }
        if (!length(name_rows)) {
            return(empty_scope())
        }
        list(
            name = data$text[name_rows],
            line = data$line1[name_rows],
            definition_line1 = data$line1[name_rows],
            definition_col1 = data$col1[name_rows],
            definition_line2 = data$line2[name_rows],
            definition_col2 = data$col2[name_rows],
            line1 = data$line1[range_rows],
            col1 = data$col1[range_rows],
            line2 = data$line2[range_rows],
            col2 = data$col2[range_rows]
        )
    }

    list(
        tokens = unique(data$text[index$token]),
        empty_tokens = unique(data$text[index$empty_token]),
        symbols = make_records(index$symbol_name, index$symbol_range),
        functions = make_records(index$function_name, index$function_range),
        formals = make_records(index$formal_name, index$formal_range)
    )
}

#' Complete language constants
#' @noRd
constant_completion <- function(token) {
    consts <- constants[match_with(constants, token)]
    completions <- lapply(consts, function(const) {
        list(label = const,
            kind = CompletionItemKind$Constant,
            sortText = paste0(sort_prefixes$global, const),
            data = list(type = "constant")
        )
    })
}

#' Complete a package name
#' @noRd
installed_package_names <- local({
    previous_paths <- NULL
    previous_stamp <- NULL
    packages <- character()
    function(lib_paths = .libPaths()) {
        # Installing/removing packages changes the library directory. Avoid
        # checking metadata inside every package directory on each request.
        stamp <- file.info(lib_paths, extra_cols = FALSE)[c("mtime", "ctime")]
        if (!identical(lib_paths, previous_paths) ||
                !identical(stamp, previous_stamp)) {
            packages <<- .packages(all.available = TRUE, lib.loc = lib_paths)
            previous_paths <<- lib_paths
            previous_stamp <<- stamp
        }
        packages
    }
})

#' @noRd
package_completion <- function(token, installed_packages, edit, namespace = FALSE,
    trigger_suggest = FALSE, string = FALSE, backticked = FALSE) {
    if (is.null(installed_packages)) installed_packages <- installed_package_names()
    token_packages <- installed_packages[match_with(installed_packages, token)]
    lapply(token_packages, function(package) {
        suffix <- if (namespace) "::" else ""
        spelling <- if (string) package else quote_completion_name(package)
        inserted <- paste0(spelling, suffix)
        item <- list(label = paste0(package, suffix),
            kind = CompletionItemKind$Module,
            sortText = paste0(sort_prefixes$global, package),
            insertText = inserted,
            textEdit = text_edit(edit, inserted),
            data = list(type = "package", matching_name = package)
        )
        if (backticked) item$filterText <- encodeString(package, quote = "`")
        if (namespace && trigger_suggest) {
            item$command <- list(title = "Trigger Suggestions", command = "editor.action.triggerSuggest")
        }
        item
    })
}

package_loader_formals <- lapply(list(
    library = base::library,
    require = base::require,
    loadNamespace = base::loadNamespace,
    requireNamespace = base::requireNamespace
), function(loader) names(formals(loader)))

package_loader_parameters <- function(name, package) {
    if (identical(name, "p_load")) {
        if (identical(package, "pacman")) c("...", "char", "install", "update", "character.only")
    } else if (is.null(package) || identical(package, "base")) {
        package_loader_formals[[name]]
    }
}

package_loader_arguments <- function(name) {
    switch(name, library = c("package", "help"), p_load = c("...", "char"), "package")
}

# Match the package argument, including named arguments that come after the
# cursor. For parsed source, also check that the name is the direct argument.
#' @inheritParams server-objects
#' @noRd
completion_package_argument <- function(document, point) {
    parsed <- document$parse_data
    syntax <- parsed$syntax_data
    if (identical(parsed$version, document$version) && !is.null(syntax)) {
        row <- navigation_token(parsed, point$row + 1L, point$col + 1L, prefer_start = TRUE)
        if (row && syntax$line1[[row]] == point$row + 1L && syntax$col1[[row]] == point$col + 1L) {
            if (!syntax$token[[row]] %in% c("SYMBOL", "STR_CONST")) return(FALSE)
            argument <- syntax$parent_row[[row]]
            parent <- if (argument) syntax$parent_row[[argument]] else 0L
            if (!parent) return(FALSE)
            args <- syntax_call_arguments(syntax, parent)
            if (is.null(args)) return(FALSE)
            parameters <- package_loader_parameters(args$name, args$package)
            if (is.null(parameters)) return(FALSE)
            if (is.null(args$package) && length(navigation_definitions(
                parsed, syntax$line1[[parent]], syntax$col1[[parent]], args$name, last = TRUE))) return(FALSE)
            args <- syntax_pipe_arguments(syntax, parent, args)
            matched <- class_matched_arguments(args, parameters)
            matched[["..."]] <- as.list(matched[["..."]])
            return(argument %in% unlist(matched[package_loader_arguments(args$name)], use.names = FALSE))
        }
    }

    call <- document$detect_call(point, signature = TRUE)
    if (!isTRUE(call$accessor %in% c("", "::", ":::"))) return(FALSE)
    parameters <- package_loader_parameters(call$token, call$package)
    if (is.null(parameters)) return(FALSE)
    opening <- call$opening
    first <- 0L
    content <- document$content
    if (document$is_rmarkdown) {
        bounds <- document_r_bounds(document, point$row)
        first <- bounds[[1L]]
        content <- content[seq.int(first + 1L, bounds[[2L]] + 1L)]
    }
    signature <- paste0("f(", paste(parameters, collapse = ", "), ")")
    active <- detect_active_parameter(content, opening$row - first, opening$col, point$row - first, point$col, signature,
        no_active_parameter = TRUE)
    length(active) > 0L && parameters[active + 1L] %in% package_loader_arguments(call$token)
}

#' @inheritParams server-objects
#' @noRd
completion_package_has_namespace <- function(document, start, end) {
    row <- start$row
    line <- document$line0(row)
    rest <- substring(line, end + 1L)
    if (grepl("^[[:blank:]]*::", rest)) return(TRUE)

    parsed <- document$parse_data
    syntax <- parsed$syntax_data
    if (identical(parsed$version, document$version) && !is.null(syntax)) {
        token <- navigation_token(parsed, row + 1L, start$col + 1L, prefer_start = "SYMBOL_PACKAGE")
        if (token && syntax$token[[token]] == "SYMBOL_PACKAGE" &&
                syntax$line1[[token]] == row + 1L && syntax$col1[[token]] == start$col + 1L) return(TRUE)
        if (!isTRUE(parsed$parse_error)) return(FALSE)
    }

    # Across a newline, R can continue a namespace expression inside a
    # parenthesis or subscript. Look ahead within the same R code region.
    blank_or_comment <- "^[[:blank:]]*(#.*)?$"
    if (!grepl(blank_or_comment, rest)) return(FALSE)
    bounds <- document_r_bounds(document, row)
    if (is.null(bounds) || row >= bounds[[2L]]) return(FALSE)
    last_row <- min(row + 128L, bounds[[2L]])
    following <- document$content[seq.int(row + 2L, last_row + 1L)]
    next_line <- match(FALSE, grepl(blank_or_comment, following), nomatch = 0L)
    if (!next_line || !grepl("^[[:blank:]]*::", following[[next_line]])) return(FALSE)
    if (!document_open_bracket(document, start, bounds)[[2L]] %in% c("(", "[")) return(FALSE)

    # Only the comment scanner needs to revisit the start of the R region.
    preceding <- c(line, following[seq_len(next_line - 1L)])
    if (!any(grepl("#", preceding, fixed = TRUE))) return(TRUE)
    lines <- document_uncomment_lines(document, row, row + next_line - 1L, bounds)
    if (end > nchar(lines[[1L]])) return(FALSE)
    lines[[1L]] <- substring(lines[[1L]], end + 1L)
    all(grepl("^[[:blank:]]*$", lines))
}

#' @inheritParams server-objects
#' @inheritParams workspace-view
#' @noRd
completion_package_names <- function(document, point, token, workspace, capabilities) {
    if (!nzchar(token$token) || !identical(token$accessor, "")) return(list())
    start <- token$range$start
    end <- if (isTRUE(token$quoted)) {
        token$range$end$col
    } else {
        point$col + nchar(document$find_token(point$row, point$col)$right_token)
    }
    edit <- range(document$to_lsp_position(start$row, start$col), document$to_lsp_position(point$row, end))
    package_completion(token$token, workspace$package_context$installed, edit,
        namespace = !completion_package_has_namespace(document, start, end) && !completion_package_argument(document, start),
        trigger_suggest = isTRUE(capabilities$triggerNamespaceCompletion), backticked = isTRUE(token$quoted))
}

#' @inheritParams server-objects
#' @inheritParams workspace-view
#' @noRd
completion_quoted_packages <- function(document, point, workspace) {
    if (!check_r_region(document, point)) return(NULL)
    line <- document$line0(point$row)
    key <- .Call("scan_string_completion_c", line, as.integer(point$col), PACKAGE = "languageserver")
    if (is.null(key) || (key$closed && point$col >= key$end) || !grepl("^[[:alnum:].]*$", key$token)) return(NULL)
    if (key$start > 0L && substr(line, key$start, key$start) %in% c("r", "R")) return(NULL)
    if (!completion_package_argument(document, list(row = point$row, col = key$start))) return(NULL)
    end <- key$end - as.integer(key$closed)
    if (!key$closed) {
        suffix <- regexpr("^[[:alnum:].]*", substring(line, end + 1L))
        end <- end + attr(suffix, "match.length")
    }
    edit <- range(document$to_lsp_position(point$row, key$start + 1L), document$to_lsp_position(point$row, end))
    items <- package_completion(key$token, workspace$package_context$installed, edit, string = TRUE)
    limit <- lsp_settings$get("max_completions")
    incomplete <- length(items) > limit
    if (incomplete) {
        labels <- completion_matching_names(items)
        items <- items[completion_select_indices(labels, labels, key$token, limit)]
    }
    list(isIncomplete = incomplete, items = items)
}

#' Extract string values from a default argument expression
#' @param default_expr the default value expression from formals()
#' @return character vector of values, or NULL if not applicable
#' @noRd
extract_default_values <- function(default_expr) {
    # If missing, no default value
    if (missing(default_expr) || is.name(default_expr) && as.character(default_expr) == "") {
        return(NULL)
    }
    
    literal_call <- function(expr, name) {
        if (!is.call(expr)) return(FALSE)
        head <- expr[[1L]]
        if (is.symbol(head)) return(identical(as.character(head), name))
        # Namespace-qualified calls have a language object as their head.
        # Recognize only the base helpers and never evaluate other callees.
        is.call(head) && length(head) == 3L &&
            identical(head[[1L]], quote(`::`)) &&
            identical(head[[2L]], quote(base)) && identical(head[[3L]], as.name(name))
    }
    if (literal_call(default_expr, "c") && length(default_expr) > 1L) {
        # Language objects use pairlists; repeated [[i]] also walks/copies the
        # argument chain. Convert once and collect literals before flattening.
        args <- as.list(default_expr)[-1L]
        values <- vector("list", length(args))
        for (i in seq_along(args)) {
            if (identical(args[[i]], quote(expr = ))) next
            arg <- args[[i]]
            if (is.character(arg)) {
                values[[i]] <- arg
            } else if (literal_call(arg, "I") && length(arg) == 2L &&
                    !identical(arg[[2L]], quote(expr = )) && is.character(arg[[2L]])) {
                values[[i]] <- arg[[2L]]
            }
        }
        values <- unlist(values, use.names = FALSE)
        if (length(values)) return(values)
    }
    
    # If it's a simple string, return it
    if (is.character(default_expr) && length(default_expr) == 1) {
        return(default_expr)
    }
    
    NULL
}

#' Complete argument values based on default parameter values
#' @param workspace (`Workspace | list | environment | NULL`) Supplies `get_formals()` when the caller has not already provided `formals_list`.
#' @noRd
argument_value_completion <- function(workspace, funct, package, arg_name, token,
    exported_only = TRUE, formals_list = NULL, uri = NULL) {
    # Reuse formals already resolved by the caller when completing multiple
    # arguments from the same function.
    if (is.null(formals_list)) {
        formals_list <- if (is.null(uri)) {
            workspace$get_formals(
                funct, package, exported_only = exported_only)
        } else {
            call_with_optional_uri(
                workspace$get_formals,
                funct, package, exported_only = exported_only, uri = uri)
        }
    }
    
    if (is.null(formals_list) || !is.list(formals_list)) {
        return(list())
    }
    
    # Get the default value for the specific argument
    if (!arg_name %in% names(formals_list)) {
        return(list())
    }
    
    default_value <- formals_list[[arg_name]]
    
    argument_value_items(extract_default_values(default_value), funct, package,
        arg_name, token, uri)
}

argument_value_items <- function(values, funct, package, arg_name, token, uri) {
    if (is.null(values) || length(values) == 0) {
        return(list())
    }
    
    # Filter values that match the token
    matching_values <- values[match_with(values, token)]
    
    # Create completion items
    completions <- lapply(matching_values, function(value) {
        list(
            label = value,
            kind = CompletionItemKind$Value,
            detail = paste0("value for ", arg_name),
            sortText = paste0(sort_prefixes$arg, value),
            insertText = encodeString(value, quote = "\""),
            insertTextFormat = InsertTextFormat$PlainText,
            data = list(
                type = "argument_value",
                funct = funct,
                package = package,
                argument = arg_name,
                context_uri = uri
            )
        )
    })
    
    completions
}

#' Complete argument values based on function call context
#' @inheritParams workspace-view
#' @inheritParams optional-server-objects document
#' @noRd
arg_value_completion <- function(uri, workspace, document, point, token, funct, package = NULL, exported_only = TRUE) {
    # Get the package context
    package_for_call <- package
    if (is.null(package_for_call)) {
        package_for_call <- call_with_optional_uri(
            workspace$guess_namespace, funct, isf = TRUE, uri = uri)
    }
    
    # Try to get the formals - works with NULL package for user-defined functions
    formals_list <- call_with_optional_uri(
        workspace$get_formals,
        funct, package_for_call, exported_only = exported_only, uri = uri)
    
    if (is.null(formals_list) || !is.list(formals_list) || length(formals_list) == 0) {
        return(list())
    }
    
    # Get all parameters with character vector defaults
    param_names <- names(formals_list)
    if (is.null(param_names)) return(list())
    all_completions <- lapply(seq_along(formals_list), function(i) {
        argument_value_items(extract_default_values(formals_list[[i]]),
            funct, package_for_call, param_names[[i]], token, uri)
    })
    items <- unlist(all_completions, recursive = FALSE, use.names = FALSE)
    if (length(items)) items else list()
}

#' Complete a function argument
#' @inheritParams workspace-view
#' @noRd
arg_completion <- function(uri, workspace, point, token, funct, package = NULL, exported_only = TRUE) {
    token_args <- NULL
    token_data <- NULL

    if (is.null(package)) {
        parse_data <- workspace$get_parse_data(uri)
        syntax <- parse_data$syntax_data
        if (!is.null(syntax)) {
            found <- navigation_definitions(parse_data, point$row + 1L, point$col + 1L,
                funct, "signature", last = TRUE)
            if (length(found)) {
                declaration <- found[[1L]]
                args <- navigation_formals(syntax, declaration)$name
                token_args <- args[match_with(args, token)]
                token_data <- list(type = "parameter", funct = funct, uri = uri,
                    line = syntax$line1[[declaration]])
            }
        }
        xdoc <- if (is.null(syntax)) parse_data_xml(parse_data)
        if (!is.null(xdoc)) {
            row <- point$row + 1
            col <- point$col + 1
            xpath <- glue(signature_xpath, row = row,
                token_quote = xml_single_quote(funct))
            all_defs <- xdoc_find_definitions(xdoc, row, col, funct, xpath)
            if (length(all_defs)) {
                last_def <- all_defs[[length(all_defs)]]
                func_line1 <- as.integer(xml_attr(last_def, "line1"))
                args <- xml_text(xml_find_all_(last_def, "SYMBOL_FORMALS"))
                token_args <- args[match_with(args, token)]
                token_data <- list(
                    type = "parameter",
                    funct = funct,
                    uri = uri,
                    line = func_line1
                )
            }
        }

        if (is.null(token_args)) {
            package <- call_with_optional_uri(
                workspace$guess_namespace, funct, isf = TRUE, uri = uri)
        }
    }

    if (!is.null(package)) {
        args <- names(call_with_optional_uri(
            workspace$get_formals,
            funct, package, exported_only = exported_only, uri = uri))

        if (package == "base" && funct == "options") {
            args <- c(args, names(.Options))
        }

        if (is.character(args)) {
            token_args <- args[match_with(args, token)]
            token_data <- list(
                type = "parameter",
                funct = funct,
                package = package,
                context_uri = uri
            )
        }
    }

    argument_name_items(token_args, token_data)
}

argument_name_items <- function(token_args, token_data) {
    .mapply(function(arg, sort_text) {
        # XML formals already include source backticks; namespace formals do not.
        inserted <- if (is.null(token_data$uri)) quote_completion_name(arg) else arg
        data <- token_data
        if (!is.null(data$uri)) data$matching_name <- completion_source_name(arg)
        list(label = arg,
            kind = CompletionItemKind$Variable,
            detail = "parameter",
            sortText = sort_text,
            insertText = paste0(inserted, " = "),
            insertTextFormat = InsertTextFormat$PlainText,
            data = data
        )
    }, list(token_args, sprintf("%s%03d", sort_prefixes$arg, seq_along(token_args))), NULL)
}


ns_function_completion <- function(ns, token, exported_only, snippet_support) {
    nsname <- ns$package_name
    functs <- ns$get_symbols(want_functs = TRUE, exported_only = exported_only)
    functs <- functs[match_with(functs, token)]
    if (nsname == WORKSPACE) {
        tag <- "[workspace]"
        sort_prefix <- sort_prefixes$workspace
    } else {
        tag <- paste0("{", nsname, "}")
        sort_prefix <- sort_prefixes$global
    }
    if (isTRUE(snippet_support)) {
        completions <- lapply(functs, function(object) {
            list(label = object,
                kind = CompletionItemKind$Function,
                detail = tag,
                sortText = paste0(sort_prefix, object),
                insertText = paste0(escape_completion_snippet(quote_completion_name(object)), "($0)"),
                insertTextFormat = InsertTextFormat$Snippet,
                data = list(
                    type = "function",
                    package = nsname
            ))
        })
    } else {
        completions <- lapply(functs, function(object) {
            inserted <- quote_completion_name(object)
            item <- list(label = object,
                kind = CompletionItemKind$Function,
                detail = tag,
                sortText = paste0(sort_prefix, object),
                data = list(
                    type = "function",
                    package = nsname
            ))
            if (!identical(inserted, object)) item$insertText <- inserted
            item
        })
    }
    completions
}

#' @param workspace (`Workspace | environment`) Supplies the import map and the namespace for each imported name.
#' @noRd
imported_object_completion <- function(workspace, token, snippet_support) {
    keys <- workspace$imported_objects$keys()
    completions <- vector("list", length(keys))
    idx <- 0L
    for (object in keys) {
        if (!match_with(object, token)) {
            next
        }
        nsname <- workspace$imported_objects$get(object)
        ns <- workspace$get_namespace(nsname)
        if (is.null(ns)) {
            next
        }
        if (ns$exists_funct(object)) {
            if (isTRUE(snippet_support)) {
                item <- list(label = object,
                    kind = CompletionItemKind$Function,
                    detail = paste0("{", nsname, "}"),
                    sortText = paste0(sort_prefixes$imported, object),
                    insertText = paste0(escape_completion_snippet(quote_completion_name(object)), "($0)"),
                    insertTextFormat = InsertTextFormat$Snippet,
                    data = list(
                        type = "function",
                        package = nsname
                ))
            } else {
                inserted <- quote_completion_name(object)
                item <- list(label = object,
                    kind = CompletionItemKind$Function,
                    detail = paste0("{", nsname, "}"),
                    sortText = paste0(sort_prefixes$imported, object),
                    data = list(
                        type = "function",
                        package = nsname
                ))
                if (!identical(inserted, object)) item$insertText <- inserted
            }
            idx <- idx + 1L
            completions[[idx]] <- item
        }
    }
    if (idx == 0L) {
        return(NULL)
    }
    if (idx < length(completions)) {
        completions <- completions[seq_len(idx)]
    }
    completions
}

#' Select the best completion candidates without constructing completion items
#' @noRd
completion_select_indices <- function(matching_names, sort_text, token, limit) {
    if (length(matching_names) <= limit) {
        return(seq_along(matching_names))
    }
    selected <- .Call(
        "completion_select_c",
        PACKAGE = "languageserver",
        matching_names,
        sort_text,
        token,
        as.integer(limit)
    )
    if (is.null(selected)) {
        candidate_order <- order(
            !startsWith(matching_names, token), sort_text, method = "radix")
        selected <- candidate_order[seq_len(limit)]
    }
    selected
}


# A pending resolve task will publish the document's attachment order. Until
# then, ordinary name and argument completion can use the workspace and its
# already constructed namespaces without loading a package on the server thread.
#' @inheritParams server-objects
#' @noRd
completion_ready_namespaces <- function(workspace, uri) {
    packages <- if (is.function(workspace$loaded_packages_for_context)) workspace$loaded_packages_for_context(uri) else workspace$loaded_packages
    lookup <- function(name, uri = NULL) {
        if (!identical(name, WORKSPACE)) {
            ns <- workspace$namespaces$get(name, NULL)
            if (is.null(ns) || (inherits(ns, "PackageNamespace") && !isNamespaceLoaded(name))) return(NULL)
        }
        call_with_optional_uri(workspace$get_namespace, name, uri = uri)
    }
    # Argument completion needs a verified callee. A missing attachment can
    # mask lower search-path entries; let the client's retrigger refine it.
    guess <- function(object, isf = FALSE, uri = NULL) {
        for (pkg in c(WORKSPACE, rev(packages))) {
            ns <- lookup(pkg, uri)
            if (is.null(ns)) return(NULL)
            found <- if (isf) ns$exists_funct(object) else ns$exists(object)
            if (found) return(pkg)
        }
        workspace$imported_objects$get(object, NULL)
    }
    list(loaded_packages = packages, package_context = workspace$package_context,
        imported_objects = workspace$imported_objects, get_parse_data = workspace$get_parse_data,
        get_namespace = lookup, guess_namespace = guess,
        get_formals = function(funct, pkgname, exported_only, uri = NULL) {
            ns <- if (!is.null(pkgname)) lookup(pkgname, uri)
            if (!is.null(ns)) ns$get_formals(funct, exported_only = exported_only)
        })
}

#' Complete any object in the workspace
#' @inheritParams workspace-view
#' @noRd
workspace_completion <- function(workspace, token,
    package = NULL, exported_only = TRUE, snippet_support = NULL, limit = Inf,
    uri = NULL, catalog = NULL) {
    candidates <- list()
    truncated <- FALSE
    matching <- function(live, known) {
        selected <- live[match_with(live, token)]
        if (length(known)) union(selected, known[match_with(known, token)]) else selected
    }
    get_namespace <- function(name) {
        if (is.null(uri)) workspace$get_namespace(name)
        else call_with_optional_uri(workspace$get_namespace, name, uri = uri)
    }

    append_candidates <- function(objects, kind, detail, sort_prefix,
        type, package, is_function = FALSE) {
        if (!length(objects)) {
            return(NULL)
        }
        selected <- NULL
        if (length(objects) > limit) {
            # Every group shares a sort prefix, so candidates outside its
            # best `limit` cannot appear in the combined best `limit` either.
            # Trim before expanding metadata or allocating sort strings.
            selected <- completion_select_indices(objects, objects, token, limit)
            objects <- objects[selected]
            truncated <<- TRUE
        }
        size <- length(objects)
        recycle <- function(value) {
            if (length(value) == 1L) {
                rep.int(value, size)
            } else if (!is.null(selected)) {
                value[selected]
            } else {
                value
            }
        }
        candidates[[length(candidates) + 1L]] <<- list(
            label = objects,
            kind = recycle(kind),
            detail = recycle(detail),
            sort_text = paste0(sort_prefix, objects),
            type = recycle(type),
            package = recycle(package),
            is_function = recycle(is_function)
        )
        NULL
    }

    if (is.null(package)) {
        loaded_packages <- if (is.null(uri) ||
                !is.function(workspace$loaded_packages_for_context)) {
            workspace$loaded_packages
        } else {
            workspace$loaded_packages_for_context(uri)
        }
        packages <- c(WORKSPACE, if (is.null(workspace$package_context)) loaded_packages else rev(loaded_packages))
    } else {
        packages <- c(package)
    }

    if (is.null(package) || exported_only) {
        for (nsname in packages) {
            ns <- get_namespace(nsname)
            local_catalog <- if (nsname == WORKSPACE) catalog
            if (is.null(ns) && is.null(local_catalog)) {
                next
            }
            if (nsname == WORKSPACE) {
                tag <- "[workspace]"
                sort_prefix <- sort_prefixes$workspace
            } else {
                tag <- paste0("{", nsname, "}")
                sort_prefix <- sort_prefixes$global
            }

            functs <- if (!is.null(ns)) ns$get_symbols(want_functs = TRUE, exported_only = TRUE) else character()
            functs <- matching(functs, local_catalog$functions)
            append_candidates(
                functs, CompletionItemKind$Function, tag, sort_prefix,
                "function", nsname, is_function = TRUE)

            nonfuncts <- if (!is.null(ns)) ns$get_symbols(want_functs = FALSE, exported_only = TRUE) else character()
            nonfuncts <- matching(nonfuncts, local_catalog$fields)
            append_candidates(
                nonfuncts, CompletionItemKind$Field, tag, sort_prefix,
                "nonfunction", nsname)

            lazydata <- if (!is.null(ns)) ns$get_lazydata() else character()
            lazydata <- lazydata[match_with(lazydata, token)]
            append_candidates(
                lazydata, CompletionItemKind$Field, tag, sort_prefix,
                "lazydata", nsname)
        }
    } else {
        ns <- get_namespace(package)
        if (!is.null(ns)) {
            tag <- paste0("{", package, "}")
            functs <- ns$get_symbols(want_functs = TRUE, exported_only = FALSE)
            functs <- functs[match_with(functs, token)]
            append_candidates(
                functs, CompletionItemKind$Function, tag, sort_prefixes$global,
                "function", package, is_function = TRUE)

            nonfuncts <- ns$get_symbols(want_functs = FALSE, exported_only = FALSE)
            nonfuncts <- nonfuncts[match_with(nonfuncts, token)]
            append_candidates(
                nonfuncts, CompletionItemKind$Field, tag, sort_prefixes$global,
                "nonfunction", package)
        }
    }

    if (is.null(package)) {
        keys <- as.character(workspace$imported_objects$keys())
        keys <- keys[match_with(keys, token)]
        imported_labels <- character(length(keys))
        imported_packages <- character(length(keys))
        imported_count <- 0L
        for (object in keys) {
            nsname <- workspace$imported_objects$get(object)
            ns <- workspace$get_namespace(nsname)
            if (!is.null(ns) && ns$exists_funct(object)) {
                imported_count <- imported_count + 1L
                imported_labels[[imported_count]] <- object
                imported_packages[[imported_count]] <- nsname
            }
        }
        if (imported_count) {
            selected <- seq_len(imported_count)
            imported_labels <- imported_labels[selected]
            imported_packages <- imported_packages[selected]
            append_candidates(
                imported_labels,
                CompletionItemKind$Function,
                paste0("{", imported_packages, "}"),
                sort_prefixes$imported,
                "function",
                imported_packages,
                is_function = TRUE
            )
        }
    }

    if (!length(candidates)) {
        return(list())
    }

    combine <- function(name) {
        unlist(lapply(candidates, "[[", name), use.names = FALSE)
    }
    labels <- combine("label")
    sort_text <- combine("sort_text")
    truncated <- truncated || length(labels) > limit
    selected <- completion_select_indices(labels, sort_text, token, limit)

    labels <- labels[selected]
    kinds <- combine("kind")[selected]
    details <- combine("detail")[selected]
    sort_text <- sort_text[selected]
    types <- combine("type")[selected]
    packages <- combine("package")[selected]
    functions <- combine("is_function")[selected]

    completions <- unname(Map(function(label, kind, detail, sort_text,
        type, package, is_function) {
        inserted <- quote_completion_name(label)
        data <- list(type = type, package = package)
        if (!is.null(uri)) data$context_uri <- uri
        if (isTRUE(snippet_support) && is_function) {
            list(
                label = label,
                kind = kind,
                detail = detail,
                sortText = sort_text,
                insertText = paste0(escape_completion_snippet(inserted), "($0)"),
                insertTextFormat = InsertTextFormat$Snippet,
                data = data
            )
        } else {
            item <- list(
                label = label,
                kind = kind,
                detail = detail,
                sortText = sort_text,
                data = data
            )
            if (!identical(inserted, label)) item$insertText <- inserted
            item
        }
    }, labels, kinds, details, sort_text, types, packages, functions))

    if (truncated) {
        attr(completions, "truncated") <- TRUE
    }

    completions
}

scope_completion_symbols_xpath <- paste(
    "(FUNCTION | OP-LAMBDA)/following-sibling::SYMBOL_FORMALS",
    "(* | descendant-or-self::expr | descendant-or-self::expr_or_assign_or_help)/LEFT_ASSIGN[not(following-sibling::expr[FUNCTION or OP-LAMBDA])]/preceding-sibling::expr[count(*)=1]/SYMBOL",
    "(* | descendant-or-self::expr | descendant-or-self::expr_or_assign_or_help)/RIGHT_ASSIGN[not(preceding-sibling::expr[FUNCTION or OP-LAMBDA])]/following-sibling::expr[count(*)=1]/SYMBOL",
    "(* | descendant-or-self::expr | descendant-or-self::expr_or_assign_or_help)/EQ_ASSIGN[not(following-sibling::expr[FUNCTION or OP-LAMBDA])]/preceding-sibling::expr[count(*)=1]/SYMBOL",
    "forcond/SYMBOL",
    sep = "|")

scope_completion_functs_xpath <- paste(
    "(* | descendant-or-self::expr | descendant-or-self::expr_or_assign_or_help)/LEFT_ASSIGN[following-sibling::expr[FUNCTION or OP-LAMBDA]]/preceding-sibling::expr[count(*)=1]/SYMBOL",
    "(* | descendant-or-self::expr | descendant-or-self::expr_or_assign_or_help)/RIGHT_ASSIGN[preceding-sibling::expr[FUNCTION or OP-LAMBDA]]/following-sibling::expr[count(*)=1]/SYMBOL",
    "(* | descendant-or-self::expr | descendant-or-self::expr_or_assign_or_help)/EQ_ASSIGN[following-sibling::expr[FUNCTION or OP-LAMBDA]]/preceding-sibling::expr[count(*)=1]/SYMBOL",
    sep = "|")

#' Complete bindings supplied by the enclosing execution context
#' @inheritParams workspace-view
#' @noRd
context_scope_completion <- function(uri, workspace, token, point,
    snippet_support, limit, exclude) {
    if (!isTRUE(lsp_settings$get("member_completion"))) return(list())
    document <- if (!is.null(workspace$documents)) workspace$documents$get(uri, NULL)
    if (is.null(document) || !check_scope(uri, document, point)) return(list())
    if (!member_scope_required(workspace, document, point)) return(list())
    if (!is.null(member_cursor(document, point))) return(list())
    semantic <- document$parse_data$semantic_data
    col <- document$to_lsp_position(point$row, point$col)$character
    if (semantic_in_comment_or_string(semantic, point$row, col)) return(list())
    token_data <- completion_token(document, point)
    if (!is.null(token_data$package) || token_data$accessor %in% c("$", "@")) return(list())
    start <- token_data$range$start$col
    rest <- substring(document$line0(point$row), point$col + 1L)
    suffix <- regexpr("^[[:alnum:]_.]*", rest, perl = TRUE)
    end <- if (isTRUE(token_data$quoted)) {
        token_data$range$end$col
    } else {
        point$col + attr(suffix, "match.length")[[1L]]
    }
    cursor <- list(
        operator = start + 1L, operator_row = point$row,
        start = start, end = end,
        accessor = NULL, before = substr(document$line0(point$row), 1L, start)
    )
    resolved <- tryCatch(member_resolve_cursor(uri, workspace, document, point, cursor),
        error = function(e) {
            logger$info("context scope completion:", e)
            NULL
        })
    if (is.null(resolved$value)) return(list())
    fields <- resolved$value$fields
    labels <- names(fields)
    # Indexed definitions include source backticks; inferred bindings do not.
    exclude <- vapply(exclude, function(name) {
        if (!startsWith(name, "`")) return(name)
        tryCatch(as.character(str2lang(name)), error = function(e) name)
    }, character(1L))
    # Source-indexed candidates still need inferred class information. Resolve
    # a bounded set in the same lexical environment, so aliases and shadowing
    # agree with hover rather than falling back to a global binding.
    candidates <- exclude[match_with(exclude, token)]
    selected <- completion_select_indices(candidates, candidates, token, limit)
    class_info <- list()
    for (label in candidates[selected]) {
        if (isTRUE(resolved$budget$exhausted)) break
        value <- if (label %in% names(fields)) {
            member_completion_value(fields[[label]], resolved$index, resolved$budget)
        } else {
            member_infer(as.name(label), resolved$index, resolved$bindings, budget = resolved$budget)
        }
        description <- member_r6_description(value)
        if (!is.null(description)) class_info[[label]] <- description
    }
    # R6 execution-context bindings hide enclosing declarations. Retain them
    # here even if the source index found an outer symbol with the same name.
    context_names <- resolved$value$context_bindings
    labels <- setdiff(labels[match_with(labels, token)], setdiff(exclude, context_names))
    selected <- completion_select_indices(labels, labels, token, limit)
    items <- lapply(labels[selected], function(label) {
        value <- member_completion_value(fields[[label]], resolved$index, resolved$budget)
        is_function <- !is.null(value$function_expr) || !is.null(value$function_key) ||
            "function" %in% value$type
        inserted <- quote_completion_name(label)
        description <- member_r6_description(value)
        item <- list(
            label = label,
            kind = if (is_function) CompletionItemKind$Function else CompletionItemKind$Field,
            detail = paste(c("[scope]", if (!is.null(description)) gsub("`", "", description, fixed = TRUE)), collapse = " "),
            documentation = if (!is.null(description)) list(kind = "markdown", value = description),
            sortText = paste0(sort_prefixes$scope, label),
            data = list(type = "scope", context_uri = uri)
        )
        if (is_function && isTRUE(snippet_support)) {
            item$insertText <- paste0(escape_completion_snippet(inserted), "($0)")
            item$insertTextFormat <- InsertTextFormat$Snippet
        } else if (!identical(inserted, label)) {
            item$insertText <- inserted
        }
        item
    })
    attr(items, "class_info") <- class_info
    attr(items, "member_context") <- resolved
    if (length(labels) > limit || resolved$budget$exhausted) attr(items, "truncated") <- TRUE
    items
}

#' @inheritParams workspace-view
#' @noRd
scope_completion <- function(uri, workspace, token, point,
    snippet_support = NULL, limit = Inf) {
    parse_data <- workspace$get_parse_data(uri)
    completion_data <- parse_data$completion_data
    row <- point$row + 1L
    col <- point$col + 1L

    contains_point <- function(records) {
        (records$line1 < row |
                records$line1 == row & records$col1 <= col) &
            (records$line2 > row |
                    records$line2 == row & records$col2 >= col - 1L)
    }

    if (!is.null(completion_data)) {
        symbol_selector <- contains_point(completion_data$symbols)
        formal_selector <- contains_point(completion_data$formals)
        scope_symbol_names <- c(
            completion_data$symbols$name[symbol_selector],
            completion_data$formals$name[formal_selector]
        )
        scope_symbol_lines <- c(
            completion_data$symbols$line[symbol_selector],
            completion_data$formals$line[formal_selector]
        )

        function_selector <- contains_point(completion_data$functions)
        scope_funct_names <- completion_data$functions$name[function_selector]
        scope_funct_lines <- completion_data$functions$line[function_selector]
    } else {
        xdoc <- parse_data_xml(parse_data)
        if (is.null(xdoc)) {
            return(context_scope_completion(
                uri, workspace, token, point, snippet_support, limit, character()))
        }
        enclosing_scopes <- xdoc_find_enclosing_scopes(xdoc, row, col)
        # Scope candidates outside a function come from the containing
        # top-level statement. Skip bare braces that merely group siblings.
        enclosing_scopes <- xml_find_all_(enclosing_scopes, paste0(
            "self::*[not(OP-LEFT-BRACE) or ancestor::*[self::expr or self::expr_or_assign_or_help]",
            "[not(OP-LEFT-BRACE)]]"))

        in_lexical_scope <- function(nodes) {
            vapply(nodes, function(node) {
                scope <- xml_find_first_(node, "ancestor::expr[FUNCTION or OP-LAMBDA][1]")
                if (inherits(scope, "xml_missing")) return(TRUE)
                contains_point(list(
                    line1 = as.integer(xml_attr(scope, "line1")),
                    col1 = as.integer(xml_attr(scope, "col1")),
                    line2 = as.integer(xml_attr(scope, "line2")),
                    col2 = as.integer(xml_attr(scope, "col2"))
                ))
            }, logical(1L))
        }
        scope_symbol_nodes <- xml_find_all_(enclosing_scopes,
            scope_completion_symbols_xpath)
        scope_symbol_nodes <- scope_symbol_nodes[in_lexical_scope(scope_symbol_nodes)]
        scope_symbol_names <- xml_text(scope_symbol_nodes)
        scope_symbol_lines <- as.integer(xml_attr(scope_symbol_nodes, "line1"))

        scope_funct_nodes <- xml_find_all_(enclosing_scopes,
            scope_completion_functs_xpath)
        scope_funct_nodes <- scope_funct_nodes[in_lexical_scope(scope_funct_nodes)]
        scope_funct_names <- xml_text(scope_funct_nodes)
        scope_funct_lines <- as.integer(xml_attr(scope_funct_nodes, "line1"))
    }

    scope_symbol_selector <- match_with(scope_symbol_names, token)
    scope_symbol_names <- rev(scope_symbol_names[scope_symbol_selector])
    scope_symbol_lines <- rev(scope_symbol_lines[scope_symbol_selector])
    scope_symbol_selector <- !duplicated(scope_symbol_names)

    scope_symbol_names <- scope_symbol_names[scope_symbol_selector]
    scope_symbol_lines <- scope_symbol_lines[scope_symbol_selector]

    scope_funct_selector <- match_with(scope_funct_names, token)
    scope_funct_names <- rev(scope_funct_names[scope_funct_selector])
    scope_funct_lines <- rev(scope_funct_lines[scope_funct_selector])
    scope_funct_selector <- !duplicated(scope_funct_names)

    scope_funct_names <- scope_funct_names[scope_funct_selector]
    scope_funct_lines <- scope_funct_lines[scope_funct_selector]

    candidate_names <- c(scope_symbol_names, scope_funct_names)
    candidate_matching_names <- completion_source_names(candidate_names)
    context_completions <- context_scope_completion(
        uri, workspace, token, point, snippet_support, limit, candidate_names)
    context <- attr(context_completions, "member_context")
    # Drop enclosing candidates hidden by the method context. For source
    # locals, use the final lexical value to choose the function/field item;
    # this also removes duplicates when a local changes an outer binding kind.
    keep_source <- function(names, functions) {
        vapply(completion_source_names(names), function(name) {
            if (name %in% context$value$context_bindings) return(FALSE)
            value <- context$value$fields[[name]]
            if (!is.null(value$binding_cache)) {
                value <- member_completion_value(value, context$index, context$budget)
            }
            if (is.null(value)) return(TRUE)
            if (!length(value$type) && is.null(value$function_expr) && is.null(value$function_key)) {
                # A method-local binding hides an outer function even when
                # its value is opaque. Do not resurrect the outer call snippet.
                if (name %in% context$value$context_locals) return(!functions)
                if (!identical(value$reason, "formal")) return(TRUE)
            }
            is_function <- !is.null(value$function_expr) || !is.null(value$function_key) ||
                "function" %in% value$type
            identical(is_function, functions)
        }, logical(1L))
    }
    # Classify ranked batches until the limit is filled, with one extra
    # visible candidate to detect truncation. Hidden candidates do not consume
    # slots, and rejected batches never repeat lexical binding inference.
    symbol_count <- length(scope_symbol_names)
    pending <- seq_along(candidate_names)
    keep <- integer()
    if (is.null(context$value)) {
        truncated <- length(pending) > limit
        keep <- completion_select_indices(candidate_matching_names, candidate_names, token, limit)
    } else {
        target <- limit + 1L
        ranked <- FALSE
        first <- 1L
        while (first <= length(pending) && length(keep) < target) {
            batch <- if (ranked) {
                last <- min(length(pending), first + target - length(keep) - 1L)
                selected <- pending[seq.int(first, last)]
                first <- last + 1L
                selected
            } else {
                names <- candidate_names[pending]
                matching_names <- candidate_matching_names[pending]
                pending[completion_select_indices(matching_names, names, token, target - length(keep))]
            }
            functions <- batch > symbol_count
            visible <- logical(length(batch))
            visible[!functions] <- keep_source(candidate_names[batch[!functions]], FALSE)
            visible[functions] <- keep_source(candidate_names[batch[functions]], TRUE)
            keep <- c(keep, batch[visible])
            if (!ranked && length(keep) < target) {
                # Rank the remainder once if refilling is necessary, so a
                # long run of hidden candidates cannot trigger repeated sorts.
                pending <- pending[!pending %in% batch]
                names <- candidate_names[pending]
                matching_names <- candidate_matching_names[pending]
                pending <- pending[order(!startsWith(matching_names, token), names, method = "radix")]
                ranked <- TRUE
            }
        }
        truncated <- length(keep) > limit
        if (truncated) {
            names <- candidate_names[keep]
            matching_names <- candidate_matching_names[keep]
            keep <- keep[completion_select_indices(matching_names, names, token, limit)]
        }
    }
    symbol_keep <- keep[keep <= symbol_count]
    function_keep <- keep[keep > symbol_count] - symbol_count
    scope_symbol_names <- scope_symbol_names[symbol_keep]
    scope_symbol_lines <- scope_symbol_lines[symbol_keep]
    scope_funct_names <- scope_funct_names[function_keep]
    scope_funct_lines <- scope_funct_lines[function_keep]
    scope_symbol_completions <- .mapply(function(symbol, line) {
        list(
            label = symbol,
            kind = CompletionItemKind$Field,
            sortText = paste0(sort_prefixes$scope, symbol),
            detail = "[scope]",
            data = list(
                type = "nonfunction",
                uri = uri,
                line = line,
                matching_name = completion_source_name(symbol)
            )
        )
    }, list(scope_symbol_names, scope_symbol_lines), NULL)

    if (isTRUE(snippet_support)) {
        scope_funct_completions <- .mapply(function(symbol, line) {
            list(
                label = symbol,
                kind = CompletionItemKind$Function,
                detail = "[scope]",
                sortText = paste0(sort_prefixes$scope, symbol),
                insertText = paste0(escape_completion_snippet(symbol), "($0)"),
                insertTextFormat = InsertTextFormat$Snippet,
                data = list(
                    type = "function",
                    uri = uri,
                    line = line,
                    matching_name = completion_source_name(symbol)
                )
            )
        }, list(scope_funct_names, scope_funct_lines), NULL)
    } else {
        scope_funct_completions <- .mapply(function(symbol, line) {
            list(
                label = symbol,
                kind = CompletionItemKind$Function,
                sortText = paste0(sort_prefixes$scope, symbol),
                detail = "[scope]",
                data = list(
                    type = "function",
                    uri = uri,
                    line = line,
                    matching_name = completion_source_name(symbol)
                )
            )
        }, list(scope_funct_names, scope_funct_lines), NULL)
    }

    completions <- c(scope_symbol_completions, scope_funct_completions, context_completions)
    class_info <- attr(context_completions, "class_info")
    for (i in seq_along(completions)) {
        label <- completions[[i]]$label
        if (startsWith(label, "`")) label <- tryCatch(as.character(str2lang(label)), error = function(e) label)
        description <- class_info[[label]]
        if (!is.null(description)) {
            completions[[i]]$detail <- paste("[scope]", gsub("`", "", description, fixed = TRUE))
            completions[[i]]$documentation <- list(kind = "markdown", value = description)
        }
    }
    truncated <- truncated || isTRUE(attr(context_completions, "truncated")) ||
        length(completions) > limit
    if (length(completions) > limit) {
        matching_names <- completion_matching_names(completions)
        sort_text <- vapply(completions, `[[`, character(1L), "sortText")
        completions <- completions[completion_select_indices(matching_names, sort_text, token, limit)]
    }
    if (truncated) {
        attr(completions, "truncated") <- TRUE
    }
    attr(completions, "member_context") <- context
    completions
}

#' @inheritParams workspace-view
#' @noRd
token_completion <- function(uri, workspace, token, exclude = NULL, limit = Inf) {
    parse_data <- workspace$get_parse_data(uri)
    completion_data <- parse_data$completion_data
    if (!is.null(completion_data)) {
        symbols <- if (nzchar(token)) {
            completion_data$tokens
        } else {
            completion_data$empty_tokens
        }
        symbols <- symbols[startsWith(symbols, token)]
    } else {
        xdoc <- parse_data_xml(parse_data)
        if (is.null(xdoc)) {
            return(list())
        }

        token_quote <- xml_single_quote(token)

        symbols <- xml_text(xml_find_all_(
            xdoc,
            glue(
                "//SYMBOL[preceding-sibling::OP-DOLLAR and starts-with(text(),'{token_quote}')] |
                //SYMBOL_SUB[starts-with(text(),'{token_quote}')]",
                token_quote = token_quote
            )
        ))

        if (nzchar(token)) {
            symbols <- c(symbols, xml_text(xml_find_all_(
                xdoc,
                glue(
                    "//SYMBOL[starts-with(text(),'{token_quote}')] |
                    //SYMBOL_SUB[starts-with(text(),'{token_quote}')] |
                    //SYMBOL_FORMALS[starts-with(text(),'{token_quote}')] |
                    //SYMBOL_FUNCTION_CALL[starts-with(text(),'{token_quote}')]",
                    token_quote = token_quote
                )
            )))
        }
    }

    symbols <- setdiff(symbols, exclude)
    truncated <- length(symbols) > limit
    if (truncated) {
        selected <- completion_select_indices(symbols, symbols, token, limit)
        symbols <- symbols[selected]
    }
    completions <- lapply(symbols, function(symbol) {
        list(
            label = symbol,
            kind = CompletionItemKind$Text,
            sortText = paste0(sort_prefixes$token, symbol)
        )
    })
    if (truncated) {
        attr(completions, "truncated") <- TRUE
    }
    completions
}

#' Find the token being completed, including a backtick-quoted name
#' @inheritParams server-objects
#' @param point Cursor position as a zero-based row and code-point column.
#' @noRd
completion_token <- function(document, point) {
    result <- document$detect_token(point, forward = FALSE)
    line <- document$line0(point$row)
    quoted <- .Call("scan_backtick_completion_c", line, as.integer(point$col),
        PACKAGE = "languageserver")
    if (is.null(quoted)) return(result)

    before <- substr(line, 1L, quoted$start)
    # Member providers handle their own quoted names and replacement ranges.
    if (grepl("[$@][ \\t]*$", before)) return(result)
    namespace <- document$detect_token(
        list(row = point$row, col = quoted$start), forward = FALSE)
    result$package <- namespace$package
    result$accessor <- namespace$accessor
    result$full_token <- paste0("`", quoted$token)
    result$token <- tryCatch(
        as.character(str2lang(paste0("`", quoted$token, "`"))),
        error = function(e) quoted$token
    )
    result$range <- list(
        start = list(row = point$row, col = quoted$start),
        end = list(row = point$row, col = quoted$end)
    )
    result$quoted <- TRUE
    result
}

#' @inheritParams server-objects
#' @noRd
completion_has_call_parens <- function(document, token_result) {
    line_text <- document$line0(token_result$range$end$row)
    rest_of_line <- substr(
        line_text,
        token_result$range$end$col + 1L,
        nchar(line_text)
    )
    startsWith(trimws(rest_of_line), "(")
}

#' Collect ordinary global declarations without evaluating source or function bodies
#' @noRd
completion_global_outline <- function(parsed, previews = FALSE) {
    bindings <- new.env(hash = TRUE, parent = emptyenv())
    controls <- c("{", "(", "if", "for", "while", "repeat", names(base_wrapper_arguments))
    walk <- function(expr, ref = NULL, uncertain = FALSE) {
        if (is.expression(expr) || is.list(expr)) {
            refs <- attr(expr, "srcref")
            for (i in seq_along(expr)) walk(expr[[i]], if (length(refs) >= i) refs[[i]] else ref, uncertain)
        } else if (is_simple_call(expr)) {
            head <- if (is.symbol(expr[[1L]])) as.character(expr[[1L]]) else fun_string(expr[[1L]])
            if (head %in% c("<-", "=")) {
                if (length(expr) == 3L && is.symbol(expr[[2L]])) {
                    name <- as.character(expr[[2L]])
                    binding <- list(name = name, function_kind = member_head(expr[[3L]], "function"),
                        line = if (is.null(ref)) 1L else ref[[1L]])
                    if (previews) {
                        binding$column <- if (is.null(ref)) 1L else ref[[5L]]
                        binding$uncertain <- uncertain
                        if (!uncertain && !is.call(expr[[3L]]) && !is.symbol(expr[[3L]]) &&
                                !is.object(expr[[3L]])) binding$value <- member_literal(expr[[3L]])
                    }
                    assign(name, binding, envir = bindings)
                    walk(expr[[3L]], ref, uncertain)
                }
            } else if (head %in% controls) {
                if (head == "for" && is.symbol(expr[[2L]])) {
                    name <- as.character(expr[[2L]])
                    assign(name, list(name = name, function_kind = FALSE,
                            line = if (is.null(ref)) 1L else ref[[1L]]), envir = bindings)
                }
                children <- as.list(expr)[-1L]
                refs <- attr(expr, "srcref")
                for (i in seq_along(children)) {
                    if (!identical(children[[i]], quote(expr = ))) {
                        walk(children[[i]], if (length(refs) >= i + 1L) refs[[i + 1L]] else ref,
                            uncertain || !head %in% c("{", "("))
                    }
                }
            }
        }
        invisible(NULL)
    }
    walk(parsed)
    as.list(bindings)
}

#' Build only lexical completion facts from the current buffer
#' @inheritParams server-objects
#' @noRd
completion_outline <- function(document, label_details = FALSE) {
    cached <- document$completion_outline
    if (!is.null(cached) && identical(cached$version, document$version) &&
            identical(cached$label_details, label_details)) return(cached$data)
    # Bound synchronous work to the open buffer, independently of workspace
    # size. Larger or incomplete buffers retain the queued current-parse path.
    result <- NULL
    if (length(document$content) <= 20000L &&
            sum(nchar(document$content, type = "bytes")) <= 1024^2) {
        content <- normalize_parse_content(document$content, document$is_rmarkdown, parseable_only = FALSE)
        parsed <- tryCatch(parse(text = content, keep.source = TRUE), error = function(e) NULL)
        if (!is.null(parsed)) {
            data <- utils::getParseData(parsed)
            # Execution and class contexts need the full scope provider.
            contexts <- c("R6Class", member_s7_intrinsics, "with", "within", "local", "evalq",
                "assign", "delayedAssign", "makeActiveBinding")
            if (!any(data$token == "SYMBOL_FUNCTION_CALL" & data$text %in% contexts)) {
                result <- tryCatch({
                    syntax <- syntax_parse_data(data)
                    outline <- list(completion_data = completion_parse_data(data, syntax),
                        globals = completion_global_outline(parsed, label_details), sources = index_source_specs(parsed))
                    if (label_details) {
                        outline$version <- document$version
                        outline$inline_outline <- TRUE
                        outline$syntax_data <- syntax
                        outline$navigation_data <- navigation_parse_data(syntax)
                    }
                    outline
                }, error = function(e) NULL)
            }
        }
    }
    document$completion_outline <- list(version = document$version, label_details = label_details, data = result)
    result
}

#' Complete current lexical declarations and cached packages before full parsing
#' @inheritParams server-objects
#' @returns (`Response | NULL`) An incomplete completion list in a response, or `NULL`
#'   when the request needs the full parse.
#' @noRd
basic_name_completion_reply <- function(id, workspace, document, point, capabilities) {
    if (!check_scope(document$uri, document, point)) return(NULL)
    line <- document$line0(point$row)
    if (!grepl("^[[:blank:]]*[[:alpha:]_.][[:alnum:]_.]*[[:blank:]]*$", line)) return(NULL)
    token <- completion_token(document, point)
    if (!nzchar(token$token) || !is.null(token$package) || !identical(token$accessor, "")) return(NULL)
    if (!is.null(member_cursor(document, point)) ||
            !is.null(member_call_location(document, point, symbols = TRUE))) return(NULL)
    if (is.null(workspace$namespaces)) return(NULL)
    inline <- completion_label_details_enabled(capabilities)
    outline <- completion_outline(document, inline)
    if (is.null(outline)) return(NULL)
    if (isTRUE(workspace$index$enabled) && length(outline$sources)) return(NULL)
    # The first response must contain current local declarations: clients do
    # not refresh a displayed list merely because its full parse finishes.
    loaded <- loadedNamespaces()
    ready <- list(loaded_packages = intersect(workspace$startup_packages, loaded),
        imported_objects = collections::dict(),
        namespaces = workspace$namespaces, member_metadata = workspace$member_metadata,
        get_namespace = function(package) workspace$namespaces$get(package, NULL),
        get_parse_data = function(...) outline)
    snippets <- isTRUE(capabilities$completionItem$snippetSupport) && lsp_settings$get("snippet_support")
    limit <- lsp_settings$get("max_completions")
    locals <- scope_completion(document$uri, ready, token$token, point, snippets, limit)
    globals <- Filter(function(binding) match_with(binding$name, token$token), outline$globals)
    global_names <- vapply(globals, `[[`, "", "name")
    globals <- globals[completion_select_indices(global_names, global_names, token$token, limit)]
    globals <- lapply(globals, function(binding) {
        item <- list(label = binding$name,
            kind = if (binding$function_kind) CompletionItemKind$Function else CompletionItemKind$Field,
            detail = "[workspace]", sortText = paste0(sort_prefixes$workspace, binding$name),
            data = list(type = if (binding$function_kind) "function" else "nonfunction",
                uri = document$uri, line = binding$line))
        inserted <- quote_completion_name(binding$name)
        if (binding$function_kind && snippets) {
            item$insertText <- paste0(escape_completion_snippet(inserted), "($0)")
            item$insertTextFormat <- InsertTextFormat$Snippet
        } else if (!identical(inserted, binding$name)) {
            item$insertText <- inserted
        }
        item
    })
    local_names <- vapply(locals, function(item) {
        name <- item$label
        if (!startsWith(name, "`")) return(name)
        tryCatch(as.character(parse(text = name)[[1L]]), error = function(e) name)
    }, "")
    globals <- Filter(function(item) !item$label %in% local_names, globals)
    locals <- c(locals, globals)
    local_names <- c(local_names, vapply(globals, `[[`, "", "label"))
    catalog <- if (is.function(workspace$index$package_completion_labels)) workspace$index$package_completion_labels(document$uri)
    packages <- workspace_completion(ready, token$token, snippet_support = snippets, limit = limit, catalog = catalog)
    packages <- Filter(function(item) !item$label %in% local_names, packages)
    items <- c(locals, packages, completion_package_names(document, point, token, workspace, capabilities))
    if (!length(items)) return(NULL)
    matching_names <- completion_matching_names(items)
    sort_text <- vapply(items, `[[`, "", "sortText")
    items <- items[completion_select_indices(matching_names, sort_text, token$token, limit)]
    if (inline) {
        names <- completion_matching_names(items)
        syntax <- outline$syntax_data
        for (i in seq_along(items)) {
            if (!identical(items[[i]]$data$uri, document$uri)) next
            name <- completion_source_name(names[[i]])
            row <- navigation_definitions(outline, point$row + 1L, point$col + 1L, name, last = TRUE)
            if (!length(row) || !row || syntax$token[[row]] == "SYMBOL_FORMALS") next
            record <- match(row, outline$navigation_data$node, nomatch = 0L)
            name_row <- if (record) outline$navigation_data$name[[record]] else row
            assignment <- if (record) row else syntax$parent_row[[syntax$parent_row[[row]]]]
            binding <- outline$globals[[name]]
            uncertain <- isTRUE(binding$uncertain) && binding$line == syntax$line1[[name_row]]
            parent <- syntax$parent_row[[assignment]]
            while (parent && !uncertain) {
                tokens <- syntax$token[syntax_children(syntax, parent)]
                if (any(tokens %in% c("FUNCTION", "OP-LAMBDA"))) break
                uncertain <- any(tokens %in% c("IF", "FOR", "WHILE", "REPEAT"))
                parent <- syntax$parent_row[[parent]]
            }
            if (uncertain) next
            function_row <- navigation_definitions(outline, point$row + 1L, point$col + 1L,
                name, mode = "signature", last = TRUE)
            if (length(function_row) && function_row && syntax$parent_row[[function_row]] == assignment) {
                items[[i]]$data$signature <- navigation_signature(document, outline, function_row, quote_completion_name(name))
            } else {
                if (!is.null(binding$value) && binding$line == syntax$line1[[name_row]] &&
                        binding$column == syntax$col1[[name_row]]) {
                    items[[i]]$data$tip <- member_completion_tip(binding$value)
                }
            }
        }
        items <- completion_symbol_info(document$uri, ready, document, point, token, items, parse_data = outline, catalog = catalog)
    }
    items <- completion_token_edits(items, document, point, token, capabilities)
    items <- completion_context_data(items, document$uri, document, point)
    Response$new(id, result = list(isIncomplete = TRUE, items = unname(items)))
}

# Qualified candidates depend on the receiver even when R source has spaces
# around the namespace operator. Both dispatchers use the live cursor tree.
#' @inheritParams server-objects
#' @noRd
completion_namespace_access <- function(document, point) {
    if (!isTRUE(document$is_open) ||
            !grepl("::[[:blank:]]*[[:alnum:]_.]*$", substr(document$line0(point$row), 1L, point$col))) return(NULL)
    # Hosts can overlay the R providers onto an earlier binary without trees.
    if (!exists("document_tree_access", mode = "function")) return(NULL)
    access <- document_tree_access(document, point)
    if (isTRUE(access$operator %in% c("::", ":::")) && !identical(access$receiver, WORKSPACE)) access
}

#' The response to a textDocument/completion request
#' @inheritParams server-objects document
#' @inheritParams workspace-view
#' @param point Cursor position in `document` as a zero-based row and code-point column.
#' @returns (`Response`) Completion items and an indication of whether the list is incomplete.
#' @noRd
completion_reply <- function(id, uri, workspace, document, point, capabilities, embedded = FALSE,
    namespace = if (!embedded) completion_namespace_access(document, point), pending_namespaces = FALSE, extensions = TRUE) {
    context <- if (!embedded && is.null(namespace)) glue_cursor_context(document, point, workspace)
    if (!is.null(context)) return(glue_completion_reply(id, uri, workspace, context, capabilities))
    if (!embedded && is.null(namespace) && extensions && !isFALSE(lsp_settings$get("package_semantics")) &&
            !length(lsp_settings$extension_providers)) {
        result <- spec_completion(workspace, document, point, capabilities)
        if (!is.null(result)) return(Response$new(id, result = result))
    }
    if (is.null(namespace) && !check_scope(uri, document, point) &&
            (!isTRUE(lsp_settings$get("member_completion")) || is.null(member_cursor(document, point)))) {
        packages <- completion_quoted_packages(document, point, workspace)
        if (!is.null(packages)) return(Response$new(id, result = packages))
        paths <- source_path_completion(document, point, workspace)
        if (!is.null(paths)) return(Response$new(id, result = paths))
        if (extensions && length(lsp_settings$extension_providers) && check_r_region(document, point)) {
            site <- extension_analyze_site(workspace, document, point, lsp_settings$extension_providers)
            if (!is.null(site)) return(Response$new(id, result = extension_completion_result(site)))
        }
        quoted <- if (isTRUE(lsp_settings$get("member_completion")) && check_r_region(document, point)) {
            member_call_arguments(uri, workspace, document, point, "", document$detect_call(point, signature = TRUE), quoted = TRUE)
        }
        if (is.null(quoted) && isTRUE(lsp_settings$get("s3_dispatch")) && check_r_region(document, point)) {
            quoted <- s3_quoted_values(workspace, document, point)
        }
        if (!is.null(quoted)) return(Response$new(id, result = list(isIncomplete = FALSE, items = unname(quoted))))
        return(Response$new(
            id,
            result = list(
                isIncomplete = FALSE,
                items = list()
            )))
    }

    t0 <- Sys.time()
    if (is.null(namespace) && isTRUE(lsp_settings$get("member_completion"))) {
        members <- tryCatch(member_completion_reply(id, uri, workspace, document, point, capabilities),
            error = function(e) {
                logger$info("static member completion:", e)
                NULL
            })
        if (!is.null(members)) return(members)
    }

    snippet_support <- isTRUE(capabilities$completionItem$snippetSupport) &&
        lsp_settings$get("snippet_support")
    nmax <- lsp_settings$get("max_completions")
    token_result <- if (is.null(namespace)) completion_token(document, point) else list(
        package = namespace$receiver, accessor = namespace$operator, token = namespace$prefix,
        full_token = paste0(namespace$receiver, namespace$operator, namespace$prefix),
        range = list(start = list(row = point$row, col = point$col - nchar(namespace$prefix)), end = point))

    full_token <- token_result$full_token
    token <- token_result$token
    package <- token_result$package
    function_snippet_support <- snippet_support &&
        !completion_has_call_parens(document, token_result)

    completions <- list()
    catalog <- if (is.null(package) && identical(token_result$accessor, "") &&
            is.function(workspace$index$package_completion_labels)) workspace$index$package_completion_labels(uri)
    ordinary <- if (pending_namespaces && is.null(package) && identical(token_result$accessor, "") &&
            !is.null(workspace$namespaces)) completion_ready_namespaces(workspace, uri) else workspace
    providers_incomplete <- pending_namespaces || isTRUE(catalog$incomplete)
    member_context <- FALSE

    if (is.null(package)) {
        scope_completions <- scope_completion(uri, workspace, token, point,
            function_snippet_support, nmax)
        member_context <- attr(scope_completions, "member_context")
        if (is.null(member_context)) member_context <- FALSE
        providers_incomplete <- providers_incomplete ||
            isTRUE(attr(scope_completions, "truncated"))
        completions <- c(completions, scope_completions)
    }
    if (nzchar(full_token)) {
        if (is.null(package)) {
            completions <- c(completions, constant_completion(token),
                completion_package_names(document, point, token_result, workspace, capabilities))
        }
        workspace_completions <- workspace_completion(
            ordinary, token, package, token_result$accessor == "::",
            function_snippet_support, nmax, uri = uri, catalog = catalog)
        providers_incomplete <- providers_incomplete ||
            isTRUE(attr(workspace_completions, "truncated"))
        completions <- c(completions, workspace_completions)
    }

    if (token_result$accessor == "") {
        call_result <- document$detect_call(point)
        # An unresolved member access must not fall back to arguments of its
        # enclosing call. Check before a quoted name so that operators within
        # the name do not hide an accessor on the preceding line.
        member_point <- if (isTRUE(token_result$quoted)) token_result$range$start else point
        if (!is.null(call_result$opening)) {
            string <- .Call("scan_closed_string_completion_c", document$line0(point$row),
                as.integer(point$col), PACKAGE = "languageserver")
            if (!is.null(string)) member_point <- list(row = point$row, col = string$start)
        }
        if (!is.null(call_result$opening) && is.null(member_cursor(document, member_point))) {
            member_args <- if (isTRUE(lsp_settings$get("member_completion"))) {
                member_call_arguments(uri, workspace, document, point, token, call_result)
            }
            if (!is.null(member_args)) {
                completions <- c(completions, member_args)
            } else {
                s3 <- tryCatch(resolve_s3_call(uri, workspace, document, point), error = function(e) {
                    logger$info("S3 completion:", e)
                    NULL
                })
                if (!is.null(s3)) {
                    completions <- c(completions, s3_arguments(s3, token), s3_argument_values(s3, token))
                } else if (nzchar(call_result$token)) {
                    arguments <- if (is.null(call_result$package)) ordinary else workspace
                    completions <- c(completions,
                        arg_completion(uri, arguments, point, token, call_result$token,
                            call_result$package, exported_only = call_result$accessor != ":::"),
                        arg_value_completion(uri, arguments, document, point, token, call_result$token,
                            call_result$package, exported_only = call_result$accessor != ":::"))
                }
            }
        }
    }

    if (is.null(token_result$package)) {
        existing_symbols <- vapply(completions, "[[", character(1), "label")
        token_completions <- token_completion(
            uri, workspace, token, existing_symbols, nmax)
        providers_incomplete <- providers_incomplete ||
            isTRUE(attr(token_completions, "truncated"))
        completions <- c(
            completions,
            token_completions
        )
    }

    init_count <- length(completions)

    if (providers_incomplete || init_count > nmax) {
        isIncomplete <- TRUE
        matching_names <- completion_matching_names(completions)
        sort_text <- vapply(completions, "[[", character(1), "sortText")
        selected <- completion_select_indices(
            matching_names, sort_text, token, nmax)
        completions <- completions[selected]
    } else {
        isIncomplete <- FALSE
    }

    if (isTRUE(lsp_settings$get("member_completion"))) {
        completions <- member_class_completion_info(uri, workspace, document, point, token_result, completions,
            resolved = member_context)
    }

    if (isTRUE(token_result$quoted)) {
        edit_range <- range(
            document$to_lsp_position(point$row, token_result$range$start$col),
            document$to_lsp_position(point$row, token_result$range$end$col)
        )
        completions <- lapply(completions, function(item) {
            if (identical(item$data$type, "package")) return(item)
            inserted <- if (is.null(item$insertText)) item$label else item$insertText
            item$textEdit <- text_edit(edit_range, inserted)
            item$filterText <- if (is.null(item$data$package) && startsWith(item$label, "`")) {
                item$label
            } else {
                encodeString(item$label, quote = "`")
            }
            item
        })
    } else if (!embedded) {
        completions <- completion_token_edits(completions, document, point, token_result, capabilities)
    }

    completions <- completion_context_data(completions, uri, document, point)
    if (completion_label_details_enabled(capabilities)) {
        completions <- completion_symbol_info(uri, workspace, document, point, token_result, completions,
            resolved = member_context, catalog = catalog)
    }

    t1 <- Sys.time()

    logger$info("completions: ", list(
        init_count = init_count,
        final_count = length(completions),
        time = as.numeric(t1 - t0),
        isIncomplete = isIncomplete
    ))

    Response$new(
        id,
        result = list(
            isIncomplete = isIncomplete,
            items = completions
        )
    )
}

#' The response to a completionItem/resolve request
#' @inheritParams server-objects
#' @returns (`Response`) The completion item with the details available for this client.
#' @noRd
completion_item_resolve_reply <- function(id, workspace, params, capabilities) {
    resolved <- FALSE
    initial_label_details <- params$labelDetails
    if (isTRUE(params$data$type %in% c("function", "nonfunction", "scope")) &&
            !is.null(params$data$completion_position) && !is.null(workspace$documents)) {
        document <- workspace$documents$get(params$data$context_uri, NULL)
        package <- params$data$package
        package_symbol <- !is.null(package) && !package %in% c("", WORKSPACE)
        verified <- NULL
        if (isTRUE(params$data$glue_identifier_edit)) {
            current <- !is.null(document) && identical(document$version, params$data$completion_version)
            if (current && !identical(document$version, document$parse_data$version)) {
                verified <- glue_identifier_context(workspace, document, params$data$completion_position)
                current <- !is.null(verified)
            }
            if (!current) {
                params$data <- NULL
                return(Response$new(id, params))
            }
        }
        if (!is.null(document) && identical(document$version, params$data$completion_version) &&
                (package_symbol || !is.null(verified) || identical(document$version, document$parse_data$version))) {
            point <- params$data$completion_position
            context <- if (!isTRUE(params$data$glue_host_scope)) {
                if (!is.null(verified)) verified else glue_cursor_context(document, point, workspace)
            } else if (!is.null(verified)) {
                document <- verified$host
                point <- verified$host_point
                NULL
            }
            info_workspace <- workspace
            if (!is.null(context)) {
                info_workspace <- glue_provider_workspace(workspace, context)
                document <- context$document
                point <- context$point
            }
            params <- completion_symbol_info(params$data$context_uri, info_workspace, document, point,
                completion_token(document, point), list(params))[[1L]]
        }
    }
    if (is.null(params$data) || is.null(params$data$type)) {
    } else {
        if (params$data$type == "s3_parameter") {
            params <- s3_resolve_parameter(workspace, params)
            resolved <- TRUE
        } else if (params$data$type %in% c("member", "member_value")) {
            if (completion_label_details_resolve_enabled(capabilities) &&
                    params$data$type == "member" && !is.null(params$data$signature) && is.null(params$data$parameter) &&
                    is.null(params$labelDetails$detail)) params$labelDetails$detail <-
                substring(params$data$signature, nchar(quote_completion_name(params$label)) + 1L)
            doc <- member_symbol_documentation(workspace, params$data, params$data$context_uri)
            parameter <- if (params$data$type == "member_value") params$data$argument else params$data$parameter
            help <- if (is.list(doc)) {
                if (is.null(parameter)) doc$description else doc$arguments[[parameter]]
            } else if (is.null(parameter)) {
                doc
            }
            if (!is.null(help)) params$documentation <- list(kind = "markdown",
                value = paste(unique(c(params$documentation$value, help)), collapse = "\n\n"))
            resolved <- TRUE
        } else if (params$data$type == "package") {
            package <- completion_matching_name(params)
            if ((is.null(workspace$package_context) || package %in% workspace$package_context$installed) &&
                    length(find.package(package, quiet = TRUE))) {
                desc <- utils::packageDescription(package, fields = c("Title", "Description"))
                description <- gsub("\\s*\n\\s*", " ", desc$Description)
                params$documentation <- list(
                    kind = "markdown",
                    value = sprintf("**%s**\n\n%s", desc$Title, description)
                )
                resolved <- TRUE
            }
        } else if (params$data$type == "parameter") {
            doc <- NULL
            doc_string <- NULL
            if (is.null(params$data$uri)) {
                doc <- call_with_optional_uri(
                    workspace$get_documentation,
                    params$data$funct, params$data$package, isf = TRUE,
                    uri = params$data$context_uri)
            } else {
                document <- workspace$documents$get(params$data$uri)
                func_line1 <- params$data$line
                doc_line1 <- detect_comments(document$content, func_line1 - 1) + 1
                if (doc_line1 < func_line1) {
                    comment <- document$content[doc_line1:(func_line1 - 1)]
                    doc <- convert_comment_to_documentation(comment)
                }
            }
            if (is.list(doc)) {
                doc_string <- doc$arguments[[params$label]]
                if (!is.null(doc_string)) {
                    params$documentation <- list(kind = "markdown", value = doc_string)
                    resolved <- TRUE
                }
            }
        } else if (params$data$type %in% c("constant", "function", "nonfunction", "lazydata")) {
            if (completion_label_details_resolve_enabled(capabilities) && is.null(params$labelDetails$detail) &&
                    is.null(params$data$completion_position)) {
                if (params$data$type == "function") {
                    sig <- call_with_optional_uri(
                        workspace$get_signature,
                        params$label, params$data$package,
                        uri = params$data$context_uri)
                    if (!is.null(sig)) {
                        params <- completion_item_label_details(params, signature = sig)
                    }
                }
            }

            doc <- NULL
            doc_string <- NULL
            if (is.null(params$data$uri)) {
                doc <- call_with_optional_uri(
                    workspace$get_documentation,
                    params$label, params$data$package,
                    isf = params$data$type == "function",
                    uri = params$data$context_uri)
            } else {
                document <- workspace$documents$get(params$data$uri)
                token_line1 <- params$data$line
                doc_line1 <- detect_comments(document$content, token_line1 - 1) + 1
                if (doc_line1 < token_line1) {
                    comment <- document$content[doc_line1:(token_line1 - 1)]
                    doc <- convert_comment_to_documentation(comment)
                }
            }

            if (is.character(doc)) {
                doc_string <- doc
            } else if (is.list(doc)) {
                doc_string <- doc$description
            }

            if (!is.null(doc_string)) {
                params$documentation <- list(kind = "markdown",
                    value = paste(c(params$documentation$value, doc_string), collapse = "\n\n"))
                resolved <- TRUE
            }
        }
    }

    if (!completion_label_details_resolve_enabled(capabilities)) params$labelDetails <- initial_label_details
    params$data <- NULL
    Response$new(
        id,
        result = params
    )
}
