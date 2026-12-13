references_xpath <- "//SYMBOL[text() = '{token_quote}'] | //SYMBOL_FUNCTION_CALL[text() = '{token_quote}'] | //SYMBOL_FORMALS[text() = '{token_quote}']"

#' Decode quoted symbol spellings without evaluating document code
#' @noRd
reference_symbol_names <- function(names) {
    quoted <- which(!is.na(names) & startsWith(names, "`"))
    if (!length(quoted)) return(names)
    spellings <- unique(names[quoted])
    decoded <- vapply(spellings, function(name) {
        symbol <- tryCatch(str2lang(name), error = function(e) NULL)
        if (is.symbol(symbol)) as.character(symbol) else name
    }, character(1L), USE.NAMES = FALSE)
    names[quoted] <- decoded[match(names[quoted], spellings)]
    names
}

#' Look up a masked occurrence at the editor cursor
#' @noRd
data_mask_site <- function(parsed, point) {
    mask <- parsed$data_mask
    if (!length(mask$column) && !length(mask$env)) return(NULL)
    row <- member_navigation_token(parsed, point)
    if (row %in% mask$env) return(list(row = row, env = TRUE))
    receiver <- data_mask_receiver(mask, row)
    if (!is.null(receiver)) list(row = row, env = FALSE, receiver = receiver)
}

#' Preserve the complete range and name of a backtick or .env identifier
#' @inheritParams server-objects
#' @param point Zero-based row and code-point column within that document.
#' @noRd
reference_token_at <- function(document, parse_data, point, mask_site = data_mask_site(parse_data, point)) {
    detected <- document$detect_token(point)
    syntax <- parse_data$syntax_data
    if (!is.null(syntax)) {
        env <- isTRUE(mask_site$env)
        row <- if (env) mask_site$row else navigation_token(parse_data, point$row + 1L, point$col + 1L,
            prefer_start = c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_FORMALS"))
        if (!row || !syntax$token[[row]] %in%
                c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_FORMALS")) return(detected)
        text <- syntax$text[[row]]
        if (!env && !startsWith(text, "`")) return(detected)
        if (env) {
            detected$accessor <- ""
            detected$package <- NULL
        }
        first <- list(row = syntax$line1[[row]] - 1L, col = syntax$col1[[row]] - 1L)
        last <- list(row = syntax$line2[[row]] - 1L, col = syntax$col2[[row]])
    } else {
        xdoc <- parse_data_xml(parse_data)
        if (is.null(xdoc)) return(detected)
        token <- xdoc_find_token(xdoc, point$row + 1L, point$col + 1L)
        if (!xml_name(token) %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_FORMALS")) return(detected)
        text <- xml_text(token)
        if (!startsWith(text, "`")) return(detected)
        first <- list(row = as.integer(xml_attr(token, "line1")) - 1L,
            col = as.integer(xml_attr(token, "col1")) - 1L)
        last <- list(row = as.integer(xml_attr(token, "line2")) - 1L,
            col = as.integer(xml_attr(token, "col2")))
    }
    detected$token <- reference_symbol_names(text)
    detected$range <- list(start = first, end = last)
    detected
}

#' Classify bare magrittr stages as calls without changing source positions
#' @noRd
reference_call_tokens <- function(data, syntax = NULL) {
    tokens <- data$token
    pipes <- which(tokens == "SPECIAL" & data$text %in% c("%>%", "%<>%", "%T>%"))
    if (!length(pipes)) return(tokens)
    if (is.null(syntax)) syntax <- syntax_parse_data(data)
    hits <- syntax_query_rows(syntax, "select(r_node(.next_code=r_node('expr', .child=either(
        r_node('SYMBOL', .prev_code=absent(r_node()), .next_code=absent(r_node()))@stage,
        r_node('SYMBOL', .next_code=absent(r_node()), .prev_code=r_node(c('NS_GET','NS_GET_INT'),
            .prev_code=r_node('SYMBOL_PACKAGE', .prev_code=absent(r_node()))))@stage))),
        stage=row(stage), where=text(stage) != '.')", roots = pipes)
    if (!is.null(hits)) {
        tokens[hits$stage] <- "SYMBOL_FUNCTION_CALL"
        return(tokens)
    }
    # Only a bare name or a qualified name is an implicit call. Classify the
    # complete set of candidate pipes from the accepted adjacency on exhaustion.
    for (pipe in pipes) {
        rhs <- syntax$next_sibling[[pipe]]
        while (rhs && tokens[[rhs]] == "COMMENT") rhs <- syntax$next_sibling[[rhs]]
        if (!rhs || tokens[[rhs]] != "expr") next
        children <- syntax_children(syntax, rhs)
        children <- children[tokens[children] != "COMMENT"]
        qualified <- length(children) == 3L && tokens[[children[[1L]]]] == "SYMBOL_PACKAGE" &&
            tokens[[children[[2L]]]] %in% c("NS_GET", "NS_GET_INT")
        if (length(children) == 1L || qualified) {
            stage <- utils::tail(children, 1L)
            if (tokens[[stage]] == "SYMBOL" && data$text[[stage]] != ".") tokens[[stage]] <- "SYMBOL_FUNCTION_CALL"
        }
    }
    tokens
}

#' Build the symbol occurrence index used by references and call providers
#'
#' The completion parser already records the lexical range of local
#' definitions. Reusing those ranges lets us associate occurrences with a
#' definition once in the background instead of rerunning XPath definition
#' resolution for every occurrence in an interactive request.
#' @noRd
reference_parse_data <- function(data, content, completion_data, uri,
    global_definitions, syntax = NULL, mask = NULL) {
    empty <- list(
        name = character(),
        token = character(),
        line = integer(),
        col = integer(),
        end_line = integer(),
        end_col = integer(),
        code_point_col = integer(),
        code_point_end_col = integer(),
        definition_key = character(),
        is_definition = logical(),
        definition_kind = character(),
        qualified_call = logical(),
        call_package = character()
    )
    if (is.null(data) || !nrow(data)) return(empty)

    call_tokens <- reference_call_tokens(data, syntax)

    if (is.null(syntax)) syntax <- syntax_parse_data(data)
    symbols <- syntax_query_rows(syntax, "select(r_node(c('SYMBOL','SYMBOL_FUNCTION_CALL','SYMBOL_FORMALS'))@name,
        token=row(name))")
    if (is.null(symbols)) {
        rows <- which(data$terminal & data$token %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_FORMALS"))
    } else rows <- sort.int(symbols$token)
    if (!length(rows)) return(empty)

    # A property's symbol is a direct sibling of the accessor. Its receiver
    # sits inside its own expression, even across whitespace and line breaks.
    properties <- syntax_query_rows(syntax, r"(select(r_node("'$'", .parent=r_node(
        .child=r_node(c("SYMBOL","SYMBOL_FUNCTION_CALL","SYMBOL_FORMALS"))@key)), key=row(key)))",
        roots = which(data$token == "'$'"))
    member <- if (is.null(properties)) data$parent[rows] %in% data$parent[data$token == "'$'"] else rows %in% properties$key
    if (length(mask$env)) member <- member & !rows %in% mask$env
    if (length(mask$column)) member <- member | rows %in% mask$column
    rows <- rows[!member]
    if (!length(rows)) return(empty)

    combine_records <- function(records, kinds) {
        list(
            name = unlist(lapply(records, `[[`, "name"), use.names = FALSE),
            line = unlist(lapply(records, `[[`, "line"), use.names = FALSE),
            definition_line1 = unlist(lapply(
                records, `[[`, "definition_line1"), use.names = FALSE),
            definition_col1 = unlist(lapply(
                records, `[[`, "definition_col1"), use.names = FALSE),
            definition_line2 = unlist(lapply(
                records, `[[`, "definition_line2"), use.names = FALSE),
            definition_col2 = unlist(lapply(
                records, `[[`, "definition_col2"), use.names = FALSE),
            line1 = unlist(lapply(records, `[[`, "line1"), use.names = FALSE),
            col1 = unlist(lapply(records, `[[`, "col1"), use.names = FALSE),
            line2 = unlist(lapply(records, `[[`, "line2"), use.names = FALSE),
            col2 = unlist(lapply(records, `[[`, "col2"), use.names = FALSE),
            kind = rep(kinds, lengths(lapply(records, `[[`, "name")))
        )
    }
    definitions <- combine_records(
        list(
            completion_data$symbols,
            completion_data$functions,
            completion_data$formals
        ),
        c("variable", "function", "formal")
    )
    definitions$name <- reference_symbol_names(definitions$name)

    names <- reference_symbol_names(data$text[rows])
    definition_positions <- paste(
        definitions$name, definitions$definition_line1, definitions$definition_col1,
        definitions$definition_line2, definitions$definition_col2, sep = ":"
    )
    occurrence_positions <- paste(
        names, data$line1[rows], data$col1[rows], data$line2[rows], data$col2[rows], sep = ":"
    )
    definition_at <- match(definition_positions, occurrence_positions, nomatch = 0L)
    is_definition <- logical(length(rows))
    is_definition[definition_at] <- TRUE

    global_lines <- vapply(global_definitions, function(definition) {
        as.integer(definition$range$start$line + 1L)
    }, integer(1L))
    global <- match(definitions$name, names(global_lines))
    is_global <- !is.na(global) & definitions$line == unname(global_lines[global])
    if (!is.null(syntax$scope_row)) {
        found <- which(definition_at > 0L)
        tokens <- rows[definition_at[found]]
        outer <- syntax$function_scope[tokens] == 0L
        # The workspace retains only the last definition of each name. Earlier
        # assignments and loop variables in bare braces bind the same name.
        parents <- syntax$parent_row[tokens]
        statement <- syntax$parent_row[parents]
        direct <- statement == syntax$scope_row[tokens] + 1L & outer
        known <- !is.na(global[found]) | syntax$token[parents] == "forcond"
        # Keep declarations recognized by the document parser in control flow.
        # On a shared line the name must actually fall inside that definition.
        check <- which(outer & !direct & is_global[found])
        is_global[found] <- direct & known
        for (i in check) {
            token <- tokens[[i]]
            line <- data$line1[[token]]
            def <- global_definitions[[global[[found[[i]]]]]]$range
            col <- code_point_to_unit(content[[line]], data$col1[[token]] - 1L)
            is_global[found[[i]]] <- col >= def$start$character &&
                (line - 1L < def$end$line || col < def$end$character)
        }
    }
    local <- which(!is_global)

    definition_keys <- paste0("global:", names)
    definition_kinds <- rep("global", length(rows))
    if (length(local)) {
        local_names <- unique(definitions$name[local])
        selected <- .Call(
            "reference_resolve_local_c",
            PACKAGE = "languageserver",
            match(names, local_names),
            data$line1[rows], data$col1[rows],
            match(definitions$name[local], local_names),
            definitions$line1[local], definitions$col1[local],
            definitions$line2[local], definitions$col2[local]
        )
        local_keys <- paste(
            "local", uri, definitions$name[local],
            definitions$line[local],
            definitions$line1[local], definitions$col1[local],
            definitions$line2[local], definitions$col2[local],
            sep = ":"
        )
        resolved <- which(selected > 0L)
        definition_keys[resolved] <- local_keys[selected[resolved]]
        definition_kinds[resolved] <- definitions$kind[local[selected[resolved]]]
    }

    cols <- as.integer(data$col1[rows] - 1L)
    end_cols <- as.integer(data$col2[rows])
    non_ascii_lines <- nchar(content, type = "bytes") !=
        nchar(content, type = "chars")
    units <- syntax_unit_columns(content, data$line1[rows], cols, end_cols, non_ascii_lines)
    cols <- units$start
    end_cols <- units$end
    multiline <- which(data$line1[rows] != data$line2[rows])
    if (length(multiline)) {
        ending <- data$col2[rows[multiline]]
        end_cols[multiline] <- syntax_unit_columns(content, data$line2[rows[multiline]],
            ending, ending, non_ascii_lines)$end
    }

    package_rows <- which(data$token == "SYMBOL_PACKAGE")
    package_match <- match(data$parent[rows], data$parent[package_rows])
    qualified <- which(!is.na(package_match))
    qualified_call <- !is.na(package_match) & call_tokens[rows] == "SYMBOL_FUNCTION_CALL"
    call_package <- rep("", length(rows))
    call_package[qualified] <- data$text[package_rows[package_match[qualified]]]
    definition_keys[qualified] <- paste(
        "package", call_package[qualified], names[qualified], sep = ":")

    list(
        name = names,
        token = call_tokens[rows],
        line = as.integer(data$line1[rows] - 1L),
        col = cols,
        end_line = as.integer(data$line2[rows] - 1L),
        end_col = end_cols,
        code_point_col = as.integer(data$col1[rows] - 1L),
        code_point_end_col = as.integer(data$col2[rows]),
        definition_key = definition_keys,
        is_definition = is_definition,
        definition_kind = definition_kinds,
        qualified_call = qualified_call,
        call_package = call_package,
        by_name = list2env(
            split(seq_along(names), names),
            hash = TRUE, parent = emptyenv()
        )
    )
}

#' Select occurrences without scanning unrelated symbols in the document
#' @noRd
reference_indices <- function(index, name, definition_key = NULL) {
    if (is.null(index) || !length(index$name)) return(integer())
    if (length(name) != 1L || is.na(name) || !nzchar(name)) return(integer())
    selected <- if (is.environment(index$by_name)) {
        get0(name, envir = index$by_name, inherits = FALSE, ifnotfound = integer())
    } else {
        which(index$name == name)
    }
    if (is.null(definition_key)) return(selected)
    selected[index$definition_key[selected] == definition_key]
}

#' Find the indexed occurrence at an internal document position
#' @noRd
reference_index_at <- function(index, point, name) {
    selected <- reference_indices(index, name)
    candidates <- selected[
        index$line[selected] == point$row &
            index$code_point_col[selected] <= point$col &
            index$code_point_end_col[selected] >= point$col
    ]
    if (length(candidates)) candidates[[1L]] else 0L
}

reference_key_at <- function(index, point, name) {
    row <- reference_index_at(index, point, name)
    if (row) index$definition_key[[row]]
}

#' Find sourced files that can change the owner of a reference
#'
#' Ordinary globals share an index key. A sequence of source() calls can put
#' declarations from different files behind that key in the same environment.
#' @param index (`WorkspaceIndex`) Source dependencies and definition summaries for the workspace.
#' @returns The source closure, newly encountered hint files and whether multiple files define
#'   the name, or `NULL` when the caller needs no further inspection.
#' @noRd
reference_source_files <- function(index, uri, name, missing_hints, multiple) {
    if (!length(index$source_edges$get(uri, character()))) return(NULL)
    files <- index$source_closure(uri)
    added <- intersect(missing_hints, files)
    split <- multiple && sum(vapply(files, function(file) {
        name %in% names(index$summaries$get(file, NULL)$definitions)
    }, logical(1L))) > 1L
    if (split || length(added)) list(files = files, added = added, multiple = split)
}

reference_hint_uris <- function(index, name, new_name = NULL) {
    if (is.function(index$type_hint_uris)) unique(unlist(lapply(c(name, new_name), index$type_hint_uris), use.names = FALSE))
}

reference_hint_callers <- function(index, consumers, visited) {
    if (!length(consumers) || !is.function(index$dependent_closure)) return(character())
    others <- setdiff(unique(unlist(lapply(consumers, index$dependent_closure), use.names = FALSE)), c(visited, consumers))
    if (!length(others)) return(character())
    # A nested script inherits the state of the importing root. Check that
    # root's complete sequence, not the nested script in isolation.
    others[!vapply(others, function(uri) length(index$reverse_edges$get(uri, character())) > 0L, logical(1L))]
}

#' @inheritParams server-objects
#' @noRd
reference_source_contexts <- function(workspace, callers, name, hint_uris = character(), multiple = TRUE, check_callers = TRUE) {
    contexts <- list()
    callers <- unlist(callers, use.names = FALSE)
    missing_hints <- setdiff(hint_uris, callers)
    if (!multiple && !length(missing_hints)) return(contexts)
    shared <- if (multiple && check_callers) reference_shared_readers(workspace, callers, name)
    for (uri in callers) {
        doc <- workspace$documents$get(uri, NULL)
        if (!is.null(doc$parse_data) && !length(doc$parse_data$member_data$sources)) next
        needed <- reference_source_files(workspace$index, uri, name, missing_hints, multiple)
        if (is.null(needed)) next
        if (is.null(doc) || !identical(doc$version, doc$parse_data$version)) {
            contexts[[uri]] <- list(complete = FALSE, multiple = needed$multiple, files = needed$files, extra = needed$added)
            next
        }
        split <- needed$multiple
        added <- needed$added
        view <- member_workspace_view(workspace, doc, positions = TRUE)
        bindings <- if (is.null(view$bindings)) doc$parse_data$member_data$bindings else view$bindings
        if (isTRUE(view$positions_complete)) {
            added <- intersect(added, names(view$positions))
            if (split) {
                writes <- Filter(function(entry) is.null(entry$first_write) || identical(entry$expr, quote(.__unknown_branch_write__)),
                    bindings[[name]])
                declared <- vapply(writes, function(entry) if (is.null(entry$declaration)) uri else entry$declaration$uri, "")
                split <- length(unique(declared)) > 1L
            }
            if (!split && !length(added)) next
        }
        contexts[[uri]] <- list(bindings = bindings, positions = view$positions, complete = isTRUE(view$positions_complete),
            files = union(needed$files, c(uri, names(view$positions))), multiple = split,
            extra = if (split) names(view$positions) else added)
    }
    if (multiple && check_callers && (length(contexts) || length(shared$readers) || length(shared$pending))) {
        contexts <- reference_source_shared_contexts(workspace, contexts, c(shared$readers, shared$pending))
    }
    if (check_callers && length(missing_hints)) {
        shared <- intersect(missing_hints, unlist(lapply(contexts, `[[`, "extra"), use.names = FALSE))
        others <- reference_hint_callers(workspace$index, shared, union(callers, names(contexts)))
        if (length(others)) {
            verified <- reference_source_contexts(workspace, others, name, shared, multiple = FALSE, check_callers = FALSE)
            contexts <- c(contexts, verified)
        }
    }
    contexts
}

# A shared reader may run under two entry scripts which each source only one
# declaration. Examine just their shared subtrees and only hydrate other entry
# scripts after the reader's own parse has confirmed a matching use.
#' @inheritParams server-objects
#' @noRd
reference_shared_readers <- function(workspace, callers, name) {
    index <- workspace$index
    if (!isTRUE(index$shared_source_count > 0L)) return(NULL)
    callers <- as.character(unlist(callers, use.names = FALSE))
    roots <- callers[vapply(callers, function(uri) {
        length(index$source_edges$get(uri, character())) && !length(index$reverse_edges$get(uri, character()))
    }, logical(1L))]
    if (!length(roots)) return(NULL)
    scope <- unique(unlist(lapply(roots, index$source_closure), use.names = FALSE))
    joins <- scope[vapply(scope, function(uri) length(index$reverse_edges$get(uri, character())) > 1L, logical(1L))]
    shared <- unique(unlist(lapply(joins, index$source_closure), use.names = FALSE))
    if (!length(shared)) return(NULL)
    key <- paste0("global:", name)
    reads <- vapply(shared, function(uri) {
        doc <- workspace$documents$get(uri, NULL)
        data <- doc$parse_data
        if (is.null(data) || !identical(doc$version, data$version) || !identical(doc$content, doc$parsed_content)) return(NA)
        indexed <- data$reference_index
        rows <- reference_indices(indexed, name, key)
        if (any(!indexed$is_definition[rows]) || isTRUE(data$parse_error) || length(data$partial_incomplete_lines)) return(TRUE)
        if (!length(data$glue_templates) && !length(attr(data$glue_templates, "unmapped"))) return(FALSE)
        catalog <- glue_reference_catalog(doc)
        length(catalog$uncertain) > 0L || !is.null(catalog$by_name[[name]]) || length(attr(data$glue_templates, "unmapped")) > 0L
    }, logical(1L))
    list(readers = shared[which(reads)], pending = shared[is.na(reads)])
}

# A shared script can also run from an entry point which never imports the
# requested declaration. Its reads must agree across all known executions.
reference_source_other_roots <- function(index, files) {
    if (!length(files)) return(character())
    parents <- function(uri) index$reverse_edges$get(uri, character())
    outside <- setdiff(unique(unlist(lapply(files, parents), use.names = FALSE)), files)
    if (!length(outside)) return(character())
    unique(unlist(lapply(outside, function(uri) {
        candidates <- index$dependent_closure(uri)
        roots <- candidates[lengths(lapply(candidates, parents)) == 0L]
        # A rootless cycle still represents a possible execution.
        if (length(roots)) roots else uri
    }), use.names = FALSE))
}

#' @inheritParams server-objects
#' @noRd
reference_source_shared_contexts <- function(workspace, contexts, readers) {
    split <- Filter(function(context) context$multiple, contexts)
    files <- unique(c(readers, unlist(lapply(split, `[[`, "files"), use.names = FALSE)))
    idx <- workspace$index
    for (root in reference_source_other_roots(idx, files)) {
        shared <- intersect(idx$source_closure(root), files)
        doc <- workspace$documents$get(root, NULL)
        view <- if (!is.null(doc$parse_data) && identical(doc$version, doc$parse_data$version)) {
            member_workspace_view(workspace, doc, positions = TRUE)
        }
        if (isTRUE(view$positions_complete)) shared <- intersect(shared, names(view$positions))
        if (!length(shared)) next
        positions <- view$positions[intersect(names(view$positions), shared)]
        if (!is.null(contexts[[root]])) {
            positions <- view$positions
            shared <- union(contexts[[root]]$files, shared)
        }
        contexts[[root]] <- list(bindings = view$bindings, positions = positions, multiple = TRUE,
            files = shared, complete = isTRUE(view$positions_complete), extra = names(positions))
    }
    contexts
}

#' @inheritParams server-objects
#' @noRd
reference_source_owner <- function(contexts, doc, row, name) {
    data <- doc$parse_data
    indexed <- data$reference_index
    at <- c(indexed$line[[row]], indexed$code_point_col[[row]])
    point <- list(row = at[[1L]], col = at[[2L]])
    token <- member_navigation_token(data, point)
    reference_source_site_owner(contexts, doc, name, at, token, indexed$is_definition[[row]])
}

# A function body, formula or argument promise can observe a later global
# assignment. The receiver or callee of an immediate top-level call is eager.
reference_source_deferred <- function(syntax, token) {
    if (rename_binding_scopes(syntax, token) != 0L) return(TRUE)
    # A non-callee child of a call may be forced after later definitions.
    promise <- r"(r_node(.before=r_node('expr', .prev_code=absent(r_node()), .next_code=r_node("'('"))))"
    formula <- r"(r_node(.ancestor=r_node(.child=r_node(c("'~'", "SPECIAL")))))"
    query <- paste0("select(either(", formula, ",", promise, ",r_node(.ancestor=", promise,
        "))@site, token=row(site))")
    hits <- syntax_query_rows(syntax, query, roots = token)
    is.null(hits) || nrow(hits) != 0L
}

#' @inheritParams server-objects
#' @noRd
reference_source_site_owner <- function(contexts, doc, name, at, token, definition = FALSE) {
    data <- doc$parse_data
    if (!token || reference_source_deferred(data$syntax_data, token)) return(NULL)
    items <- data$member_data$items
    item <- member_history_position(items, at) + 1L
    if (item > length(items) || !member_before(items[[item]]$start, at)) return(NULL)
    expr <- items[[item]]$expr
    direct <- (member_head(expr, "<-") || member_head(expr, "=") || member_head(expr, ":=")) &&
        identical(member_name(expr[[2L]]), name)
    if (definition) {
        if (direct) return(doc$uri)
        return(NULL)
    }
    if (name %in% member_assigned_names(if (direct) expr[[3L]] else expr)) return(NULL)
    reference_source_position_owner(contexts, doc, name, at, item)$uri
}

#' @inheritParams server-objects
#' @noRd
reference_source_position_owner <- function(contexts, doc, name, at, item) {
    owners <- character()
    cases <- list()
    for (root in names(contexts)) {
        context <- contexts[[root]]
        if (!doc$uri %in% context$files) next
        if (!context$complete) return(list(uri = NULL))
        positions <- if (identical(root, doc$uri)) {
            list(at)
        } else {
            visits <- context$positions[[doc$uri]]
            if (!length(visits)) return(list(uri = NULL))
            lapply(visits, function(visit) c(visit$anchor, visit$offsets[[item]]))
        }
        for (position in positions) {
            if (anyNA(position)) return(list(uri = NULL))
            owner <- member_history_owner(context$bindings[[name]], position, root)
            if (is.null(owner)) return(list(uri = NULL))
            owners <- union(owners, owner)
            cases[[length(cases) + 1L]] <- list(uri = root, at = position)
        }
    }
    if (length(cases)) list(uri = if (length(owners) == 1L) owners[[1L]], cases = cases)
}

#' @inheritParams server-objects
#' @noRd
reference_source_hint_owner <- function(contexts, document, site, name) {
    if (!length(contexts)) return(NULL)
    at <- c(site$function_row, site$function_col)
    data <- document$parse_data
    fn <- navigation_token(data, at[[1L]] + 1L, at[[2L]] + 1L, prefer_start = c("FUNCTION", r"('\\')"))
    if (!isTRUE(fn > 0L) || rename_binding_scopes(data$syntax_data, data$syntax_data$parent_row[[fn]]) != 0L) {
        return(list(uri = NULL))
    }
    items <- data$member_data$items
    item <- member_history_position(items, at) + 1L
    if (item > length(items) || !member_before(items[[item]]$start, at)) return(list(uri = NULL))
    reference_source_position_owner(contexts, document, name, at, item)
}

reference_source_ambiguous <- function(id) {
    ResponseErrorMessage$new(id, "RequestFailed", "Different sourced declarations may supply this global reference")
}

#' @inheritParams server-objects
#' @noRd
reference_source_glue_owner <- function(contexts, document, site) {
    row <- site$call_row
    syntax <- document$parse_data$syntax_data
    at <- c(syntax$line1[[row]] - 1L, syntax$col1[[row]] - 1L)
    reference_source_site_owner(contexts, document, site$name, at, row)
}

#' @inheritParams server-objects
#' @noRd
reference_source_glue_site <- function(workspace, document, site) {
    target <- site$target
    if (!identical(target$kind, "lexical") || !length(target$key) || !startsWith(target$key, "global:") ||
            !isTRUE(workspace$index$enabled) || !is.function(workspace$index$multiple_definition_files) ||
            !workspace$index$multiple_definition_files(site$name)) return(site)
    callers <- workspace_reference_document_uris(workspace, target$uri, document$uri, target$key)
    contexts <- reference_source_contexts(workspace, callers, site$name)
    contexts <- Filter(function(context) document$uri %in% context$files, contexts)
    if (!length(contexts)) return(site)
    owner <- reference_source_glue_owner(contexts, document, site)
    if (identical(owner, target$uri)) return(site)
    doc <- if (!is.null(owner)) workspace$documents$get(owner, NULL)
    index <- doc$parse_data$reference_index
    rows <- reference_indices(index, site$name, target$key)
    rows <- rows[index$is_definition[rows]]
    if (!length(rows)) {
        site$key <- NULL
        site$target <- list(kind = "unknown", writable = FALSE)
    } else {
        site$target$uri <- owner
        site$target$range <- indexed_reference_locations(index, owner, rows[[length(rows)]])[[1L]]$range
    }
    site
}

# Local edits can use a whole expression whose original enclosing scope was
# parsed, even when a different expression in the file is incomplete.
partial_root_contains <- function(parsed, start, end = start) {
    if (!isTRUE(parsed$parse_error) && !length(parsed$partial_incomplete_lines)) return(TRUE)
    roots <- parsed$partial_complete_roots
    syntax <- parsed$syntax_data
    starts_before <- syntax$line1[roots] < start$row + 1L |
        (syntax$line1[roots] == start$row + 1L & syntax$col1[roots] <= start$col + 1L)
    ends_after <- syntax$line2[roots] > end$row + 1L |
        (syntax$line2[roots] == end$row + 1L & syntax$col2[roots] >= end$col)
    any(starts_before & ends_after)
}

#' Create reference locations from an indexed selection
#' @noRd
indexed_reference_locations <- function(index, uri, selected) {
    lapply(selected, function(i) {
        location(
            uri,
            range(
                position(index$line[[i]], index$col[[i]]),
                position(index$end_line[[i]], index$end_col[[i]])
            )
        )
    })
}

#' Find source locations for a reference or rename request
#' @inheritParams server-objects
#' @param point Zero-based row and code-point column of the occurrence.
#' @returns (`Response`) Reference locations, or an error response if a rename cannot proceed.
#' @noRd
references_reply <- function(id, uri, workspace, document, point,
    include_declaration = TRUE, for_rename = FALSE, new_name = NULL, glue_site = TRUE, formal_uris = NULL) {

    if (!check_r_region(document, point)) {
        return(Response$new(id, result = list()))
    }

    if (glue_site && !for_rename && length(document$parse_data$glue_templates)) {
        embedded <- glue_reference_site(workspace, document, point)
        if (!is.null(embedded)) return(Response$new(id, result = glue_site_locations(workspace, document,
                    embedded, include_declaration)))
    }
    mask <- data_mask_site(document$parse_data, point)
    if (!is.null(mask) && !mask$env) {
        if (for_rename) return(data_column_rename_error(id))
        return(Response$new(id, result = list()))
    }
    member <- if (is.null(mask)) member_navigation_at(workspace, document, point)
    if (!is.null(member)) {
        reply <- member_navigation_references(id, workspace, document, member, include_declaration, for_rename, new_name)
        if (!for_rename && !isTRUE(member$formal) && length(member$definition$range)) {
            uris <- member_navigation_uris(workspace, member$definition, uri)
            reply$result <- glue_member_locations(workspace, member$definition, member$name, uris, reply$result, include_declaration)
        }
        return(reply)
    }
    site <- s4_reference_site(document$parse_data, point)
    sources <- if (!is.null(site)) s4_reference_sources(workspace, site$name)
    s4 <- s4_reference_target(workspace, document, point, include_binding = TRUE, site = site, candidates = sources)
    if (!is.null(s4$binding) && for_rename && s4_reference_promotes_binding(workspace, s4)) return(s4_reference_rename_error(id))
    if (!is.null(s4) && is.null(s4$binding)) {
        if (for_rename) return(s4_reference_rename_error(id))
        return(Response$new(id, result = s4_reference_locations(workspace, s4, include_declaration)))
    }
    parse_data <- workspace$get_parse_data(uri)
    token <- reference_token_at(document, parse_data, point, mask)
    if (!nzchar(token$token) || !check_scope(uri, document, point)) {
        return(Response$new(id, result = list()))
    }
    defn <- symbol_definition_reply(NULL, uri, workspace, document, point, mask = mask)
    if (for_rename && !member_navigation_writable(workspace, defn$result)) {
        return(Response$new(id, result = list()))
    }

    logger$info("references_reply: ", list(
        uri = uri,
        token = token,
        defn = defn$result
    ))

    result <- list()

    if (length(defn$result)) {
        token_point <- list(
            row = token$range$start$row,
            col = token$range$start$col
        )
        definition_key <- reference_key_at(
            parse_data$reference_index, token_point, token$token)
        scope_key <- if (is.null(s4$binding)) definition_key else paste0("global:", token$token)
        doc_uris <- workspace_reference_document_uris(workspace, defn$result$uri, uri, scope_key)
        if (!is.null(definition_key)) {
            contexts <- list()
            global <- startsWith(definition_key, "global:")
            if (global && is.null(s4$binding) && isTRUE(workspace$index$enabled) && is.function(workspace$index$multiple_definition_files)) {
                multiple <- workspace$index$multiple_definition_files(token$token)
                hints <- reference_hint_uris(workspace$index, token$token, new_name)
                contexts <- reference_source_contexts(workspace, doc_uris, token$token, hints, multiple)
                split <- Filter(function(x) x$multiple && uri %in% x$files, contexts)
                if (length(split)) {
                    row <- reference_index_at(parse_data$reference_index, token_point, token$token)
                    owner <- reference_source_owner(split, document, row, token$token)
                    if (is.null(owner)) return(if (for_rename) reference_source_ambiguous(id) else Response$new(id, result = list()))
                    if (!identical(owner, defn$result$uri)) {
                        defn$result$uri <- owner
                        if (for_rename && !member_navigation_writable(workspace, defn$result)) return(reference_source_ambiguous(id))
                        doc_uris <- workspace_reference_document_uris(workspace, owner, uri, scope_key)
                        contexts <- reference_source_contexts(workspace, doc_uris, token$token, hints, multiple)
                    }
                }
                if (length(contexts)) {
                    if (for_rename && any(!vapply(contexts, `[[`, logical(1L), "complete"))) return(reference_source_ambiguous(id))
                    # A script between two source calls can read the first
                    # binding without declaring it or importing either file.
                    doc_uris <- union(unlist(doc_uris, use.names = FALSE),
                        unique(unlist(lapply(contexts, `[[`, "extra"), use.names = FALSE)))
                }
            }
            if (for_rename) doc_uris <- rename_ordered_uris(doc_uris)
            check_capture <- for_rename && !is.null(new_name) && !identical(new_name, token$token)
            owner_scope <- if (check_capture) rename_target_scope(workspace$get_parse_data(defn$result$uri), token$token, scope_key)
            indexed_new <- check_capture && identical(owner_scope, 0L) && isTRUE(workspace$index$enabled) &&
                is.function(workspace$index$has_definition) && workspace$index$has_definition(new_name)
            if (global && !identical(site$name, token$token)) sources <- s4_reference_sources(workspace, token$token)
            for (doc_uri in doc_uris) {
                if (for_rename) {
                    doc <- workspace$documents$get(doc_uri, NULL)
                    problem <- rename_lexical_document_error(id, doc, uri, token, scope_key)
                    if (!is.null(problem)) return(problem)
                    indexed <- doc$parse_data$reference_index
                } else {
                    indexed <- workspace$get_parse_data(doc_uri)$reference_index
                }
                if (is.null(indexed)) next
                relevant <- if (length(contexts)) Filter(function(context) doc_uri %in% context$files, contexts)
                split <- if (length(relevant)) Filter(function(context) context$multiple, relevant)
                selected <- reference_indices(indexed, token$token, definition_key)
                if (!is.null(s4$binding)) {
                    selected <- reference_indices(indexed, token$token)
                    selected <- s4_reference_lexical_indices(workspace, workspace$documents$get(doc_uri), selected, token$token, s4)
                } else if (global && !is.null(sources) && length(selected)) {
                    doc <- workspace$documents$get(doc_uri)
                    selected <- s4_reference_lexical_indices(workspace, doc, selected, token$token, candidates = sources)
                }
                if (length(split) && length(selected)) {
                    doc <- workspace$documents$get(doc_uri)
                    owners <- lapply(selected, function(row) reference_source_owner(split, doc, row, token$token))
                    if (for_rename && any(!lengths(owners))) return(reference_source_ambiguous(id))
                    selected <- selected[vapply(owners, identical, logical(1L), defn$result$uri)]
                }
                if (check_capture && rename_lexical_conflict(workspace, workspace$documents$get(doc_uri),
                        selected, new_name, defn$result$uri, owner_scope, indexed_new)) {
                    return(ResponseErrorMessage$new(id, "RequestFailed", "The new name would change an existing lexical binding"))
                }
                if (!isTRUE(include_declaration)) {
                    selected <- selected[!indexed$is_definition[selected]]
                }
                locations <- indexed_reference_locations(indexed, doc_uri, selected)
                doc <- workspace$documents$get(doc_uri, NULL)
                type_sites <- attr(doc$parse_data$member_data$type_hints, "occurrences", exact = TRUE)
                if (!is.null(type_sites) || (for_rename && length(doc$parse_data$member_data$damaged_type_blocks))) {
                    hints <- roxygen_type_references(workspace, doc, type_sites, token$token, definition_key,
                        defn$result$uri, for_rename, if (check_capture) new_name, owner_scope, source_contexts = relevant)
                    if (!is.null(hints$problem)) return(ResponseErrorMessage$new(id, "RequestFailed", hints$problem))
                    locations <- c(locations, hints$locations)
                }
                fragments <- doc$parse_data$glue_templates
                if (length(fragments) || length(attr(fragments, "unmapped", exact = TRUE))) {
                    occurrences <- glue_reference_occurrences(workspace, doc, token$token)
                    if (length(split)) {
                        keep <- rep(TRUE, length(occurrences))
                        for (i in seq_along(occurrences)) {
                            site <- occurrences[[i]]
                            if (!identical(site$key, definition_key)) next
                            owner <- reference_source_glue_owner(split, doc, site)
                            if (for_rename && is.null(owner)) return(reference_source_ambiguous(id))
                            keep[[i]] <- identical(owner, defn$result$uri)
                        }
                        occurrences <- occurrences[keep]
                    }
                    if (for_rename) {
                        problem <- glue_rename_problem(workspace, doc, token$token, definition_key, new_name, sites = occurrences)
                        if (!is.null(problem)) return(ResponseErrorMessage$new(id, "RequestFailed", problem))
                    }
                    locations <- glue_overlay_locations(workspace, doc, token$token, definition_key, locations,
                        include_declaration, occurrences)
                }
                result <- c(result, locations)
            }
            formal <- if (startsWith(definition_key, "local:")) {
                member_navigation_formal_owner(parse_data, uri, token$token, definition_key)
            }
            if (!is.null(formal)) {
                if (for_rename && !is.null(new_name) && !identical(new_name, token$token)) {
                    formal_row <- member_navigation_token(parse_data, document$from_lsp_position(formal$range$start))
                    syntax <- parse_data$syntax_data
                    names <- reference_symbol_names(navigation_formals(syntax, syntax$parent_row[[formal_row]])$name)
                    if (new_name %in% names) return(ResponseErrorMessage$new(id, "RequestFailed",
                            "Another parameter of this function already has the new name"))
                }
                scope <- reference_formal_call_scope(parse_data, document, formal)
                uris <- if (identical(scope, "workspace")) {
                    if (is.null(formal_uris)) member_navigation_uris(workspace, formal, uri) else formal_uris
                } else if (identical(scope, "document")) {
                    uri
                } else {
                    character()
                }
                if (for_rename) {
                    uris <- rename_ordered_uris(uris)
                    for (doc_uri in setdiff(uris, uri)) {
                        if (!rename_document_complete(workspace$documents$get(doc_uri), uri, token, "formal")) {
                            return(rename_incomplete_error(id))
                        }
                    }
                }
                if (for_rename && !is.null(new_name) && !identical(new_name, token$token) &&
                        member_navigation_formal_conflict(workspace, uris, formal, token$token, new_name)) {
                    return(ResponseErrorMessage$new(id, "RequestFailed", "A named argument would match a different parameter"))
                }
                if (for_rename) for (doc_uri in union(uris, uri)) {
                    doc <- workspace$documents$get(doc_uri, NULL)
                    if (length(doc$parse_data$data_mask$column) &&
                            member_masked_formal_conflict(doc, document, formal, token$token, new_name)) {
                        return(ResponseErrorMessage$new(id, "RequestFailed", "A named argument in a data mask may refer to this parameter"))
                    }
                    problem <- glue_rename_formal_problem(workspace, doc, formal, token$token, new_name)
                    if (!is.null(problem)) return(ResponseErrorMessage$new(id, "RequestFailed", problem))
                }
                tags <- member_navigation_occurrences(workspace, formal, token$token, uris,
                    formal = TRUE, declarations = FALSE)
                if (!for_rename) tags <- lapply(tags, function(x) location(x$uri, x$range))
                result <- c(result, tags)
                for (doc_uri in setdiff(uris, doc_uris)) {
                    doc <- workspace$documents$get(doc_uri, NULL)
                    if (length(doc$parse_data$glue_templates)) result <- c(result, glue_overlay_locations(
                        workspace, doc, token$token, definition_key, list(), include_declaration))
                }
                if (for_rename) attr(result, "rename_formal") <- formal
            }
            if (for_rename && global) attr(result, "rename_topic") <- list(name = token$token, uri = defn$result$uri)
            return(Response$new(id, result = result))
        }

        if (for_rename) {
            doc_uris <- rename_ordered_uris(doc_uris)
            for (doc_uri in doc_uris) {
                doc <- workspace$documents$get(doc_uri, NULL)
                problem <- rename_lexical_document_error(id, doc, uri, token, NULL, new_name)
                if (!is.null(problem)) return(problem)
            }
        }
        doc_results <- lapply(doc_uris, function(doc_uri) {
            doc <- workspace$documents$get(doc_uri)
            parsed <- workspace$get_parse_data(doc_uri)
            xdoc <- parse_data_xml(parsed)
            if (is.null(xdoc)) {
                return(list())
            }

            symbols <- xml_find_all_(xdoc, "//SYMBOL | //SYMBOL_FUNCTION_CALL | //SYMBOL_FORMALS")
            symbols <- symbols[reference_symbol_names(xml_text(symbols)) == token$token]
            if (length(symbols) == 0) {
                return(list())
            }

            line1 <- as.integer(xml_attr(symbols, "line1"))
            col1 <- as.integer(xml_attr(symbols, "col1"))
            line2 <- as.integer(xml_attr(symbols, "line2"))
            col2 <- as.integer(xml_attr(symbols, "col2"))

            matches <- vector("list", length(symbols))
            idx <- 0L
            for (i in seq_along(symbols)) {
                if (!isTRUE(include_declaration)) {
                    is_declaration <- xml_name(symbols[[i]]) == "SYMBOL_FORMALS" || (
                        xml_name(symbols[[i]]) == "SYMBOL" && xml_find_lgl_(symbols[[i]],
                            "boolean(parent::forcond or parent::expr[count(*)=1 and (following-sibling::LEFT_ASSIGN or following-sibling::EQ_ASSIGN or preceding-sibling::RIGHT_ASSIGN)])")
                    )
                    if (is_declaration) next
                }
                symbol_point <- list(row = line1[[i]] - 1, col = col1[[i]])
                mask <- data_mask_site(parsed, symbol_point)
                if (!isTRUE(mask$env) && xml_find_lgl_(symbols[[i]], "boolean(preceding-sibling::OP-DOLLAR)")) next
                symbol_defn <- symbol_definition_reply(
                    NULL, doc_uri, workspace, doc, symbol_point,
                    context_uri = uri, mask = mask)
                if (identical(symbol_defn$result, defn$result) &&
                        is.null(s4_reference_target(workspace, doc, symbol_point))) {
                    idx <- idx + 1L
                    matches[[idx]] <- list(
                        uri = doc_uri,
                        range = range(
                            start = doc$to_lsp_position(
                                row = line1[[i]] - 1,
                                col = col1[[i]] - 1
                            ),
                            end = doc$to_lsp_position(
                                row = line2[[i]] - 1,
                                col = col2[[i]]
                            )
                        )
                    )
                }
            }

            if (idx == 0L) {
                return(list())
            }
            if (idx < length(matches)) {
                matches <- matches[seq_len(idx)]
            }
            matches
        })

        if (length(doc_results)) {
            result <- do.call(c, doc_results)
            # XML-era indexes do not record a formal's reference key. The
            # lexical definition still identifies its exact source location.
            if (for_rename && length(result)) {
                attr(result, "rename_formal") <- defn$result
                target <- workspace$documents$get(defn$result$uri, NULL)
                if (!is.null(target) && length(attr(target$parse_data$member_data$type_hints, "topics", exact = TRUE))) {
                    s <- target$parse_data$syntax_data
                    row <- member_navigation_token(target$parse_data, target$from_lsp_position(defn$result$range$start))
                    if (row && s$token[[row]] == "SYMBOL" && !rename_binding_scopes(s, row)) {
                        attr(result, "rename_topic") <- list(name = token$token, uri = defn$result$uri)
                    }
                }
            }
        }
    }

    logger$info("references_reply: ", result)

    Response$new(
        id,
        result = result
    )
}

#' @inheritParams server-objects
#' @noRd
reference_source_scope <- function(workspace, uri, callers = FALSE) {
    index <- workspace$index
    if (isTRUE(index$enabled) && index$contains_path(path_from_uri(uri))) {
        root <- index$package_root_for_uri(uri)
        if (!is.null(root)) return(union(uri, index$package_source_uris(root)))
        if (callers) return(index$dependent_closure(uri))
        return(index$source_closure(uri))
    }
    if (callers) workspace_reference_document_uris(workspace, uri, uri) else workspace_document_uris(workspace, uri)
}

# Named arguments can reference an assigned function or a named function
# member. An anonymous callback has no source callee for tag matching.
#' @inheritParams server-objects
#' @noRd
reference_formal_call_scope <- function(parsed, document, definition) {
    row <- member_navigation_token(parsed, document$from_lsp_position(definition$range$start))
    if (!row) return(NULL)
    syntax <- parsed$syntax_data
    fn <- syntax$parent_row[[row]]
    declaration <- rename_function_declaration(syntax, row)
    if (!declaration || declaration == fn) {
        value <- fn
        repeat {
            group <- syntax_query_rows(syntax, r"(select(r_node(
                .prev_code=r_node("'('", .prev_code=absent(r_node())),
                .next_code=r_node("')'", .next_code=absent(r_node())), .parent=r_node()@group),
                group=row(group)))", roots = value)
            if (NROW(group)) {
                value <- group$group[[1L]]
                next
            }
            field <- syntax_query_rows(syntax, "select(r_node(.prev_code=r_node('EQ_SUB'), .parent=r_node(
                .child=r_node(.prev_code=absent(r_node()), .child=r_node(.next=absent(r_node()))@name))),
                name=text(name))", roots = value)
            if (!NROW(field) || !reference_symbol_names(field$name[[1L]]) %in% c("list", "list2", "data.frame")) return(NULL)
            # A factory can return this named field to another document.
            return("workspace")
        }
    }
    assignment <- syntax_query_rows(syntax, navigation_assignment_pattern, roots = declaration)
    if (NROW(assignment) != 1L || syntax$text[[assignment$op]] %in% c("<<-", "->>")) return("workspace")
    if (isTRUE(rename_binding_scopes(syntax, fn) > 0L)) "document" else "workspace"
}

# A standalone string has one expression wrapper. Only double-bracket keys
# and slot/prop arguments can be member uses in that position. Quoted tags
# and direct $ or @ names are unwrapped children and need full classification.
reference_member_literal_candidate <- function(syntax, row) {
    if (!syntax$parent_row[[row]]) return(FALSE)
    if (!navigation_bare_symbol(syntax, row)) return(TRUE)
    # Amongst wrapped literals, only an argument of [[ or of a modeled
    # property/slot reader can be a key. Unusual comments request full analysis.
    structure <- syntax_query_rows(syntax, r"(select(r_node(.parent=r_node(.parent=r_node(
        .child=r_node(.prev=absent(r_node()), .next=r_node()@open)@head))@value),
        value=row(value), head=row(head), opener=kind(open), first=kind(head)))", roots = row)
    if (is.null(structure)) return(TRUE)
    if (!nrow(structure)) return(FALSE)
    if ("COMMENT" %in% c(structure$first, structure$opener)) return(TRUE)
    if (structure$head == structure$value) return(FALSE)
    if (structure$opener == "LBB") return(TRUE)
    if (structure$opener != "'('") return(FALSE)
    callee <- syntax_query_rows(syntax, "select(r_node(.child=r_node(.next=absent(r_node()))@name),
        type=kind(name), name=text(name))", roots = structure$head)
    if (is.null(callee)) return(TRUE)
    NROW(callee) > 0L && (callee$type == "COMMENT" || (callee$type == "SYMBOL_FUNCTION_CALL" &&
        reference_symbol_names(callee$name) %in% c(names(member_key_formals), "new_property", "deprecated_property")))
}

#' @inheritParams server-objects
#' @noRd
reference_literal_needs_workspace <- function(document, point) {
    parsed <- document$parse_data
    if (length(parsed$glue_templates) && !is.null(glue_fragment_at(parsed, point))) return(TRUE)
    row <- member_navigation_token(parsed, point)
    if (!row || parsed$syntax_data$token[[row]] != "STR_CONST") return(FALSE)
    if (!is.null(s4_definition_literal(parsed, row))) return(TRUE)
    reference_member_literal_candidate(parsed$syntax_data, row) && row %in% member_navigation_syntax(parsed)$row
}

#' Find the documents needed to resolve a reference or rename request
#' @inheritParams server-objects
#' @param new_name Proposed spelling for a rename, or `NULL` when no new name was supplied.
#' @noRd
reference_request_documents <- function(workspace, doc, point, new_name = NULL) {
    embedded <- glue_reference_site(workspace, doc, point)
    if (!is.null(embedded)) {
        if (length(embedded$key) && !startsWith(embedded$key, "global:") &&
                !isTRUE(embedded$target$formal) && !identical(embedded$target$kind, "field")) return(doc$uri)
        target <- embedded$target$uri
        scope <- reference_source_scope(workspace, doc$uri)
        callers <- if (length(target)) reference_source_scope(workspace, target, callers = TRUE)
        name <- if (length(embedded$key) && startsWith(embedded$key, "global:")) embedded$name
        return(unique(c(scope, callers, reference_source_dependencies(workspace, callers, name, new_name))))
    }
    mask <- data_mask_site(doc$parse_data, point)
    if (!is.null(mask) && !mask$env) return(doc$uri)
    member <- if (is.null(mask)) member_navigation_at(workspace, doc, point)
    s4 <- if (is.null(member)) s4_reference_target(workspace, doc, point)
    definition <- if (!is.null(member)) {
        member$definition$uri
    } else if (!is.null(s4)) {
        s4$anchor
    } else {
        symbol_definition_reply(NULL, doc$uri, workspace, doc, point, mask = mask)$result$uri
    }
    # A member can originate in an unopened source() dependency. Parse these
    # first; the request manager asks again after their source edges settle.
    scope <- if (!is.null(member) || !is.null(s4)) reference_source_scope(workspace, doc$uri)
    callers <- if (!is.null(s4)) {
        s4_reference_files(workspace, s4)
    } else if (!is.null(definition)) {
        reference_source_scope(workspace, definition, callers = TRUE)
    }
    name <- if (is.null(member) && is.null(s4) && length(callers)) {
        token <- reference_token_at(doc, doc$parse_data, point)
        key <- reference_key_at(doc$parse_data$reference_index, token$range$start, token$token)
        if (length(key) && startsWith(key, "global:")) token$token
    }
    unique(c(scope, callers, reference_source_dependencies(workspace, callers, name, new_name)))
}

# Hydrate a caller's literal source graph only when a competing owner or a
# documented sibling needs its execution order to resolve the selected name.
#' @inheritParams server-objects
#' @noRd
reference_source_dependencies <- function(workspace, callers, name, new_name) {
    index <- workspace$index
    if (!length(name) || !isTRUE(index$enabled) || !is.function(index$multiple_definition_files)) return(character())
    multiple <- index$multiple_definition_files(name)
    hints <- setdiff(reference_hint_uris(index, name, new_name), callers)
    if (!multiple && !length(hints)) return(character())
    readers <- if (multiple) reference_shared_readers(workspace, callers, name)
    found <- lapply(callers, function(uri) reference_source_files(index, uri, name, hints, multiple))
    shared <- unique(unlist(lapply(found, `[[`, "added"), use.names = FALSE))
    others <- reference_hint_callers(index, shared, callers)
    split <- Filter(function(source) isTRUE(source$multiple), found)
    files <- unique(c(readers$readers, unlist(lapply(split, `[[`, "files"), use.names = FALSE)))
    others <- union(others, reference_source_other_roots(index, files))
    unique(c(readers$pending, files, unlist(lapply(found, `[[`, "files"), use.names = FALSE), unlist(lapply(others, index$source_closure), use.names = FALSE)))
}
