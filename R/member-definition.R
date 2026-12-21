# The R AST drops positions of named arguments and written member keys. Join
# those declarations to their parser tokens. The resulting attributes travel
# with inferred fields without retaining a srcfile or parse tree.
member_origin_tree <- function(data, syntax = NULL) {
    if (!length(data$token)) return(list())
    if (is.null(syntax)) syntax <- syntax_parse_data(data)
    token <- syntax$token
    callees <- syntax_query_rows(syntax, "
        select(r_node('SYMBOL_FUNCTION_CALL', .parent=r_node(.parent=r_node()@site)@head)@callee,
            name=text(callee), token=row(callee), head=row(head), site=row(site))")
    parent <- syntax$parent_row
    if (is.null(callees)) {
        rows <- syntax$order[token[syntax$order] == "SYMBOL_FUNCTION_CALL" & parent[syntax$order] > 0L]
        rows <- rows[parent[parent[rows]] > 0L]
        callees <- list(name = syntax$text[rows], token = rows, head = parent[rows], site = parent[parent[rows]])
    }
    names <- reference_symbol_names(callees$name)
    classes <- names %in% c("R6Class", "setClass", "setRefClass", "new_class", "deprecated_class")
    class_calls <- callees$site[classes]
    property_calls <- callees$site[names %in% names(class_s7_property_formals)]
    containers <- callees$site[names %in% c("list", "list2", "data.frame", "c", "representation")]
    calls <- if (length(containers)) syntax_query_rows(syntax, "
        select(r_node(.child=r_node('EQ_SUB'))@call, site=row(call))", roots = containers)$site

    accesses <- syntax_query_rows(syntax, r"(select(r_node(c("'$'","LBB"), .parent=r_node()@access),
        site=row(access)))")$site
    if (length(containers) && is.null(calls)) calls <- intersect(containers, parent[token == "EQ_SUB"])
    if (is.null(accesses)) accesses <- unique(parent[token %in% c("'$'", "LBB") & parent > 0L])
    writes <- control_calls <- integer()
    if (length(accesses)) {
        writes <- syntax_query_rows(syntax, "
            select(r_node(.parent=r_node(.child=r_node(c('LEFT_ASSIGN','RIGHT_ASSIGN','EQ_ASSIGN'))))@access,
                site=row(access))", roots = accesses)$site
        if (is.null(writes)) {
            assignments <- parent[token %in% c("LEFT_ASSIGN", "RIGHT_ASSIGN", "EQ_ASSIGN")]
            writes <- accesses[parent[accesses] %in% assignments]
        }
        set_calls <- callees$site[names == "set" & callees$head %in% accesses]
        subscript_calls <- syntax_query_rows(syntax, r"(select(
            r_node(.child=r_node('STR_CONST', .text=c('"set"',"'set'")),
                .parent=r_node(.child=r_node('LBB'), .parent=r_node()@call)), site=row(call)))")$site
        if (is.null(subscript_calls)) {
            literal <- which(token == "STR_CONST" & syntax$text %in% c('"set"', "'set'") & parent > 0L)
            access <- intersect(parent[parent[literal]], parent[token == "LBB"])
            subscript_calls <- parent[access[access > 0L]]
        }
        control_calls <- unique(c(set_calls, subscript_calls))
    }
    property_name <- if (length(property_calls)) {
        positions <- integer(length(token))
        for (row in property_calls) {
            call <- syntax_call_arguments(syntax, row)
            literal <- if (!is.null(call)) class_s7_property_literals(syntax, call)$name
            if (length(literal)) positions[[row]] <- literal
        }
        positions
    }
    class_token <- if (any(classes)) {
        positions <- integer(length(token))
        positions[class_calls] <- callees$token[classes]
        positions
    }
    targets <- unique(c(calls, writes, class_calls, control_calls, which(property_name > 0L)))
    targets <- targets[targets > 0L]
    if (!length(targets)) return(list())
    ancestors <- syntax_query_rows(syntax, "
        select(r_node(.ancestor=r_node()@outer), site=row(outer))", roots = targets)$site
    needed <- logical(length(token))
    needed[c(targets, ancestors)] <- TRUE
    if (is.null(ancestors)) {
        # Visit each marked row once in reverse preorder, marking its parent.
        for (row in rev(syntax$order)) if (needed[[row]] && parent[[row]]) needed[[parent[[row]]]] <- TRUE
    }
    named <- write <- logical(length(token))
    named[calls] <- TRUE
    write[writes] <- TRUE
    controls <- if (length(control_calls)) seq_along(token) %in% control_calls
    placeholders <- syntax_query_rows(syntax,
        "select(r_node('PLACEHOLDER', .parent=r_node()@value), site=row(value))")$site
    if (is.null(placeholders)) placeholders <- unique(parent[token == "PLACEHOLDER" & parent > 0L])
    list(syntax = syntax, needed = needed, named = named, write = write, class_token = class_token, controls = controls,
        property_name = property_name, placeholders = placeholders,
        roots = syntax$roots[token[syntax$roots] %in% c("expr", "expr_or_assign_or_help")])
}

member_source_origins <- function(parsed, data, uri, row_offset = 0L, col_offset = 0L,
    tree = NULL, edit = NULL, source_document = NULL) {
    if (is.null(tree)) tree <- member_origin_tree(if (is.null(data)) utils::getParseData(parsed) else data)
    if (!length(tree)) return(parsed)
    syntax <- tree$syntax
    token <- syntax$token
    needed <- tree$needed
    roots <- tree$roots
    if (anyNA(roots) || length(roots) != length(parsed) || !any(needed[roots])) return(parsed)
    origin <- function(i) {
        first <- syntax$line1[[i]]
        last <- syntax$line2[[i]]
        start <- syntax$col1[[i]] - 1L + if (first == 1L) col_offset else 0L
        end <- syntax$col2[[i]] + if (last == 1L) col_offset else 0L
        first <- row_offset + first - 1L
        last <- row_offset + last - 1L
        if (!is.null(edit) && first <= edit$row && edit$row <= last &&
                (edit$row < last || end > edit$start)) {
            if (first < edit$row || start < edit$start + edit$inserted) return(NULL)
            shift <- edit$inserted - (edit$end - edit$start)
            start <- start - shift
            if (last == edit$row) end <- end - shift
        }
        if (!is.null(source_document)) {
            return(location(uri, range(source_document$to_lsp_position(first, start), source_document$to_lsp_position(last, end))))
        }
        result <- list(uri = uri, range = c(first, start, end))
        if (first != last) result$end_row <- last
        result
    }
    expr_tokens <- c("expr", "expr_or_assign_or_help")
    walk <- function(node, row, inserted = 0L) {
        if (!needed[[row]] || !is.call(node)) return(node)
        if (!is.null(tree$class_token) && tree$class_token[[row]]) attr(node, "class_origin") <- origin(tree$class_token[[row]])
        if (!is.null(tree$property_name) && tree$property_name[[row]]) attr(node, "property_origin") <- origin(tree$property_name[[row]])
        children <- syntax_children(syntax, row)
        children <- children[token[children] != "COMMENT"]
        kinds <- token[children]
        if (tree$named[[row]] && !is.null(names(node))) {
            equals <- which(kinds == "EQ_SUB")
            argument <- cumsum(kinds == "','") + 1L + inserted
            tags <- lapply(children[equals - 1L], origin)
            names(tags) <- as.character(argument[equals])
            attr(node, "member_origins") <- tags
        }
        positions <- which(kinds %in% expr_tokens)
        if (!is.null(tree$controls) && tree$controls[[row]] && length(positions) == length(node) &&
                !is.null(member_r6_control(node))) {
            args <- as.list(node)[-1L]
            arg <- member_s7_match(stats::setNames(as.list(seq_along(args)), names(args)),
                c("which", "name", "value", "overwrite"))$args$name
            if (!is.null(arg) && is.character(args[[arg]])) {
                key <- syntax_children(syntax, children[[positions[[arg + 1L]]]])
                if (length(key) == 1L && token[[key]] == "STR_CONST") attr(node, "member_origin") <- origin(key)
            }
        }
        if (tree$write[[row]]) {
            if (member_head(node, "$")) {
                attr(node, "member_origin") <- origin(utils::tail(children, 1L))
            } else if (member_head(node, "[[") && length(positions) == 2L && length(node) == 3L &&
                    is.character(node[[3L]])) {
                key <- syntax_children(syntax, children[[positions[[2L]]]])
                key <- key[token[key] == "STR_CONST"]
                if (length(key) == 1L) attr(node, "member_origin") <- origin(key)
            }
        }
        if ("forcond" %in% kinds) {
            cond <- syntax_children(syntax, children[kinds == "forcond"][[1L]])
            rows <- c(cond[token[cond] %in% expr_tokens], children[positions])
            if (length(rows) == 2L) {
                for (i in which(needed[rows])) node[[i + 2L]] <- walk(node[[i + 2L]], rows[[i]])
            }
            return(node)
        }
        rows <- children[positions]
        if (!any(needed[rows])) return(node)
        if (member_head(node, "function")) {
            defaults <- which(!vapply(as.list(node[[2L]]), identical, logical(1L), quote(expr = )))
            if (length(rows) == length(defaults) + 1L) {
                for (i in which(needed[rows])) {
                    if (i > length(defaults)) {
                        node[[3L]] <- walk(node[[3L]], rows[[i]])
                    } else {
                        formal <- defaults[[i]]
                        node[[2L]][[formal]] <- walk(node[[2L]][[formal]], rows[[i]])
                    }
                }
            }
            return(node)
        }
        if ("PIPE" %in% kinds) {
            # In the AST a native pipe has become its right-hand call. The
            # left-hand expression occupies a named placeholder or a new arg.
            right <- syntax_children(syntax, rows[[2L]])
            right <- right[token[right] != "COMMENT"]
            if (length(right) < 2L || token[right[[2L]]] != "'('") return(node)
            place <- which(right %in% tree$placeholders)
            added <- as.integer(!length(place))
            argument <- if (added) 2L else 2L + sum(token[right[seq_len(place[[1L]])]] == "','")
            if (argument > length(node)) return(node)
            if (needed[[rows[[1L]]]]) node[[argument]] <- walk(node[[argument]], rows[[1L]])
            return(walk(node, rows[[2L]], inserted = added))
        }
        if (length(kinds) >= 2L && kinds[[1L]] %in% expr_tokens && kinds[[2L]] %in% c("'('", "'['", "LBB")) {
            first <- if (kinds[[2L]] == "'('") 1L else 2L
            argument <- cumsum(kinds == "','") + first + 1L + inserted
            indices <- c(first, argument[positions[-1L]])
        } else if (member_head(node, "$") || member_head(node, "@")) {
            indices <- 2L
        } else {
            indices <- seq_along(node)[-1L]
            # R parses value -> target as target <- value. The token rows
            # still follow the source spelling, so visit the operands in reverse.
            if ("RIGHT_ASSIGN" %in% kinds) indices <- rev(indices)
        }
        if (length(rows) != length(indices) || any(indices > length(node))) return(node)
        for (i in which(needed[rows])) node[[indices[[i]]]] <- walk(node[[indices[[i]]]], rows[[i]])
        node
    }
    for (i in which(needed[roots])) parsed[[i]] <- walk(parsed[[i]], roots[[i]])
    parsed
}

# Only the originating statement needs coordinates. Reuse its accepted syntax
# tree or reparse the known-good statement from an otherwise incomplete file.
# Keep this memo on the definition request, bounded by the inference budget.
#' @inheritParams server-objects
#' @noRd
member_declaration_expr <- function(document, i, budget) {
    item <- document$parse_data$member_data$items[[i]]
    node <- item$expr
    if (is.null(budget$origin_name) || !is.call(node)) return(node)
    memo <- budget$declarations[[document$uri]]
    if (is.null(memo)) {
        memo <- new.env(parent = emptyenv())
        syntax <- document$parse_data$syntax_data
        if (!isTRUE(document$parse_data$parse_error) && length(syntax$roots)) {
            memo$tree <- member_origin_tree(syntax, syntax)
        }
        budget$declarations[[document$uri]] <- memo
    }
    key <- as.character(i)
    if (exists(key, memo, inherits = FALSE)) return(memo[[key]])
    tree <- memo$tree
    if (!is.null(tree)) {
        if (!length(tree)) return(node)
        if (isTRUE(document$parse_data$member_data$has_blocks)) {
            # Block children are indexed individually. Join the item to its
            # syntax by physical range rather than the ordinal of a root.
            syntax <- tree$syntax
            rows <- .Call("syntax_enclosing_c", syntax, as.integer(item$start + 1L), PACKAGE = "languageserver")
            rows <- unique(c(rows, syntax$parent_row[rows]))
            rows <- rows[rows > 0L]
            tree$roots <- rows[syntax$line1[rows] == item$start[[1L]] + 1L &
                syntax$col1[rows] == item$start[[2L]] + 1L & syntax$line2[rows] == item$end[[1L]] + 1L &
                syntax$col2[rows] == item$end[[2L]]][1L]
        } else {
            tree$roots <- tree$roots[i]
        }
        expr <- member_source_origins(as.expression(list(node)), NULL, document$uri, tree = tree)
    } else {
        start <- item$start
        end <- item$end
        if (start[[1L]] < 0L || end[[1L]] >= document$nline) return(node)
        lines <- get_range_text(document$content, start[[1L]] + 1L, start[[2L]] + 1L, end[[1L]] + 1L, end[[2L]])
        parsed <- tryCatch(parse(text = normalize_parse_content(lines), keep.source = TRUE), error = function(e) NULL)
        if (length(parsed) != 1L) return(node)
        expr <- member_source_origins(as.expression(list(node)), utils::getParseData(parsed), document$uri,
            start[[1L]], start[[2L]])
    }
    memo[[key]] <- expr[[1L]]
    expr[[1L]]
}

member_binding_declaration <- function(entry, budget) {
    if (is.null(budget$origin_name) || (is.null(entry$field) && !is.call(entry$expr))) return(entry)
    source <- entry$declaration
    document <- if (is.null(source)) budget$document else budget$documents$get(source$uri, NULL)
    if (is.null(document)) return(entry)
    i <- if (is.null(source)) member_history_position(document$parse_data$member_data$items, entry$end) else source$item
    if (!i) return(entry)
    expr <- member_declaration_expr(document, i, budget)
    if (identical(entry$setter, "r6_control")) {
        entry$expr <- member_r6_control(expr)$call
    } else if (member_head(expr, ":=")) {
        # The binding resolver still verifies the operator before naming its RHS.
        entry$expr <- expr
    } else if (member_head(expr, "<-") || member_head(expr, "=")) {
        entry$expr <- expr[[3L]]
        if (!is.null(entry$field)) entry$origin <- attr(expr[[2L]], "member_origin", exact = TRUE)
    }
    entry
}

# Recovery normally needs only an AST. Collect member token ranges when that
# fragment contains a potential declaration; its first line may start mid-line.
member_parse_recovered <- function(lines, uri, row, col = 0L, edit = NULL, type_hints = NULL, hint_comments = NULL, imports = FALSE) {
    assignments <- (!is.null(uri) || imports) && any(grepl("=|<-|->", lines))
    origins <- assignments && !is.null(uri)
    positioned <- assignments && imports && any(grepl("library|require", lines))
    # A bounded fragment may begin inside a multiline literal. Only comments
    # actually seen by the document's lexer can add types during repair.
    local_hints <- length(hint_comments) > 0L && (roxygen_has_type_span(lines) || roxygen_has_inheritance(lines))
    typed <- ((length(type_hints) || local_hints) && any(grepl("function|\\\\", lines))) ||
        ((length(attr(type_hints, "classes", exact = TRUE)) || local_hints) &&
                any(grepl("R6Class|setClass|new_class|new_generic", lines)))
    if (!origins && !positioned && !typed) return(str2expression(lines))
    parsed <- parse(text = normalize_parse_content(lines), keep.source = TRUE)
    if (typed) {
        parsed <- member_attach_type_hints(parsed, type_hints, row, col)
        # A fragment can recover a declaration omitted from the document's
        # partial syntax. Its own comment tokens and srcrefs use local offsets.
        if (local_hints) {
            local <- member_roxygen_type_index(attr(parsed, "srcfile")$lines, utils::getParseData(parsed), row,
                allowed_comments = hint_comments - row, uri = attr(type_hints, "uri", exact = TRUE), col_offset = col)
            # The verified document index can lack a function whose body has
            # not closed yet. Its recovered header supplies its own local tags;
            # donor topics still come from the document/workspace index.
            missing <- setdiff(names(local), names(attr(type_hints, "topics", exact = TRUE)))
            for (key in missing) {
                if (isTRUE(attr(local[[key]], "roxygen_inherits"))) {
                    attr(local[[key]], "roxygen_record") <- attr(local, "topics", exact = TRUE)[[key]]
                }
            }
            parsed <- member_attach_type_hints(parsed, local, row, col)
        }
    }
    if (positioned) parsed <- member_mark_statement_positions(parsed, row, col)
    if (origins) parsed <- member_source_origins(parsed, NULL, uri, row, col, edit = edit)
    member_strip_srcref(parsed)
}

# Recover only the lexical prefix of a documented function. Its own unfinished
# body cannot affect the enclosing binding. Start at a verified top-level or
# cell boundary; skipping an uncertain outer scope could select the wrong class.
#' @inheritParams server-objects
#' @noRd
roxygen_partial_type_scope <- function(document, site, complete, items, i) {
    point <- c(site$function_row, site$function_col)
    before <- complete[complete < i]
    start <- if (length(before)) items[[before[[length(before)]]]]$end else c(0L, 0L)
    if (document$is_rmarkdown) {
        cell <- literate_r_cell_at(document$regions, point[[1L]])
        if (is.null(cell)) return(NULL)
        if (start[[1L]] < cell$body_start - 1L) start <- c(cell$body_start - 1L, 0L)
    }
    if (point[[1L]] - start[[1L]] > 128L || !member_before(start, point)) return(NULL)
    lines <- document$content[seq.int(start[[1L]], point[[1L]]) + 1L]
    if (sum(nchar(lines, type = "bytes")) > 65536L) return(NULL)
    sentinel <- ".__roxygen_type_scope__"
    if (any(grepl(sentinel, lines, fixed = TRUE))) return(NULL)
    last <- length(lines)
    keyword <- substring(lines[[last]], point[[2L]] + 1L)
    if (!startsWith(keyword, "function") && !startsWith(keyword, "\\")) return(NULL)
    lines[[last]] <- paste0(substr(lines[[last]], 1L, point[[2L]]), "function() ", sentinel)
    lines[[1L]] <- sub("^\\h*;", "", substring(lines[[1L]], start[[2L]] + 1L), perl = TRUE)
    lines[[last]] <- paste0(lines[[last]], missing_closing_delimiters(lines))
    expr <- tryCatch(str2expression(lines), error = function(e) NULL)
    path <- member_cursor_path(expr, sentinel, NULL)
    if (length(path)) list(expr = expr, path = path, start = start, sentinel = sentinel)
}

# Resolve a class spelling at the owning function, before its formals shadow
# the enclosing scope. Classification needs only ordinary source ASTs. Share
# the memo across one request to reuse paths and stable generator bindings.
#' @inheritParams server-objects
#' @noRd
roxygen_type_generator_at <- function(workspace, document, site, name, declarations = new.env(parent = emptyenv())) {
    parsed <- document$parse_data
    data <- parsed$member_data
    unknown <- member_value(reason = "incomplete_type_hint")
    if (is.null(data$type_hints) || !identical(document$version, parsed$version) ||
            !identical(document$content, document$parsed_content)) return(unknown)
    point <- c(site$function_row, site$function_col)
    if (isTRUE(site$doc_only)) {
        budget <- member_request_budget()
        index <- member_context_index(workspace, document$uri, document, point, referenced = member_type_dependencies(site$type))
        parts <- strsplit(site$type, "::", fixed = TRUE)[[1L]]
        value <- member_type_generator(name, if (length(parts) == 2L) parts[[1L]], index, list(.__member_position__ = point), budget)
        if (isTRUE(budget$exhausted) || isTRUE(budget$transient) ||
                identical(value$reason, "binding_recursion")) return(member_value(reason = "type_hint_budget"))
        return(value)
    }
    i <- member_history_position(data$items, point) + 1L
    item <- if (i <= length(data$items)) data$items[[i]]
    valid <- length(item) && member_before(item$start, point)
    if (isTRUE(parsed$parse_error) || length(parsed$partial_incomplete_lines)) {
        complete <- member_complete_item_ids(parsed)
        valid <- valid && i %in% complete
    }
    sentinel <- ".__roxygen_type__"
    source <- NULL
    if (!valid) {
        if (!isTRUE(parsed$parse_error) && !length(parsed$partial_incomplete_lines)) return(unknown)
        recovered <- roxygen_partial_type_scope(document, site, complete, data$items, i)
        if (is.null(recovered)) return(unknown)
        expr <- recovered$expr
        path <- recovered$path
        start <- recovered$start
        sentinel <- recovered$sentinel
    } else {
        expr <- as.expression(list(item$expr))
        memo <- declarations[[document$uri]]
        if (is.null(memo)) {
            memo <- new.env(parent = emptyenv())
            declarations[[document$uri]] <- memo
        }
        item_key <- paste0("hint-paths:", i)
        paths <- memo[[item_key]]
        class <- attr(data$type_hints, "classes", exact = TRUE)[[paste(point + 1L, collapse = ":")]]
        if (!is.null(class)) {
            anchor <- paste(item$start + 1L, collapse = ":")
            if (!anchor %in% names(class$anchors)) return(unknown)
            path <- c(1L, class$anchors[[anchor]])
        } else if (is.null(paths)) {
            hints <- data$type_hints
            offset <- if (is.null(item$hint_row_offset)) 0L else item$hint_row_offset
            plan <- .Call("member_hint_paths_c", expr, attr(hints, "rows"), attr(hints, "cols"),
                c(offset, 0L), PACKAGE = "languageserver")
            hits <- which(plan[, 3L] != 0L)
            depths <- integer(nrow(plan))
            for (step in seq_along(depths)[-1L]) depths[[step]] <- depths[[plan[step, 1L]]] + 1L
            paths <- lapply(hits, function(step) {
                path <- integer(depths[[step]])
                while (step > 1L) {
                    path[[depths[[step]]]] <- plan[step, 2L]
                    step <- plan[step, 1L]
                }
                path
            })
            names(paths) <- names(hints)[plan[hits, 3L]]
            memo[[item_key]] <- paths
        }
        if (is.null(class)) path <- paths[[paste(point + 1L, collapse = ":")]]
        if (!length(path)) return(unknown)
        start <- item$start
    }
    cache_key <- NULL
    if (valid && !length(data$sources) && identical(path, c(1L, 3L)) &&
            (member_head(item$expr, "<-") || member_head(item$expr, "=")) &&
            !grepl("::", site$type, fixed = TRUE)) {
        # Direct top-level functions have the same lexical generator while its
        # defining assignment is visible. Writes, aliases, sourced bindings
        # and local scopes keep their ordinary per-site inference.
        history <- data$bindings[[name]]
        pos <- member_history_position(history, start)
        if (pos && !isTRUE(attr(history, "member_aliases"))) {
            entry <- history[[pos]]
            head <- if (is.call(entry$expr)) entry$expr[[1L]]
            if (is.null(entry$first_write) && (identical(head, quote(R6::R6Class)) ||
                        identical(head, quote(methods::setRefClass)) || identical(head, quote(methods::setClass)) ||
                        identical(head, quote(S7::new_class)))) {
                cache_key <- paste("hint-generator", name, pos, sep = ":")
                if (!is.null(memo[[cache_key]])) return(memo[[cache_key]])
            }
        }
    }
    budget <- member_request_budget()
    if (valid) source <- member_item_source(document, data, i)
    referenced <- union(name, member_source_names(expr, source, path, name, NULL))
    index <- member_context_index(workspace, document$uri, document, start, referenced = referenced)
    parts <- strsplit(site$type, "::", fixed = TRUE)[[1L]]
    if (length(parts) == 2L) {
        value <- member_type_generator(name, parts[[1L]], index, list(), budget)
    } else {
        value <- member_cursor_value(expr, sentinel, index, list(.__member_position__ = start), budget,
            name = name, accessor = NULL, path = path, source = source, before_formals = valid)
    }
    if (isTRUE(budget$exhausted) || isTRUE(budget$transient) || identical(value$reason, "binding_recursion")) {
        return(member_value(reason = "type_hint_budget"))
    }
    if (!is.null(cache_key) && member_is_class_generator(value)) memo[[cache_key]] <- value
    value
}

#' @inheritParams server-objects document
#' @inheritParams workspace-view
#' @noRd
member_definition_location <- function(uri, workspace, document, point, audit = NULL) {
    location <- member_hover_location(document, point)
    if (is.null(location)) return(NULL)
    if (!is.null(audit)) audit$fields <- NULL
    resolved <- member_resolve_cursor(uri, workspace, document, location$point,
        location$cursor, location$cursor$token, origins = TRUE, audit = audit)
    if (is.null(resolved) && !check_scope(uri, document, point)) return(NULL)
    origin <- resolved$value$origin
    if (!is.null(audit)) {
        # Only the parser's physical (row, column, end-column) origin can
        # participate in cross-request member-navigation proofs. Installed
        # metadata, on-disk srcrefs and inconclusive budgets are rechecked.
        audit$source <- !is.null(origin) && is.numeric(origin$range) && length(origin$range) == 3L &&
            is.null(origin$source_text) && !isTRUE(resolved$budget$exhausted) &&
            !isTRUE(resolved$budget$transient) && !isTRUE(resolved$value$possible_receiver)
        if (!audit$source) audit$fields <- NULL
    }
    if (is.null(origin) && !is.null(resolved$value$function_key) && !is.null(resolved$value$metadata)) {
        owner <- member_package_context(resolved$index, resolved$value$metadata)
        key <- resolved$value$r6_static_id %s3_or% resolved$value$function_key
        origin <- member_lookup(owner$locations, key)
        if (isTRUE(origin) && !isTRUE(resolved$value$possible_receiver) && !isTRUE(resolved$budget$exhausted)) {
            fn <- member_definition(owner$definitions, resolved$value$function_key)
            if (member_head(fn, "function")) {
                # Only explicit Go to Definition materializes this body. References
                # and rename require a physical source identity in result.
                return(list(result = NULL, package = owner$package, key = key, body = fn))
            }
        }
    }
    result <- NULL
    if (is.list(origin) && !is.null(origin$uri)) {
        if (!is.null(origin$source_text)) {
            result <- member_file_definition(origin, workspace)
        } else {
            target <- if (identical(origin$uri, uri)) document else workspace$documents$get(origin$uri, NULL)
            at <- origin$range
            if (is.list(at) && !is.null(at$start)) {
                result <- list(uri = origin$uri, range = at)
            } else if (!is.null(target) && length(at) == 3L) {
                last <- if (is.null(origin$end_row)) at[[1L]] else origin$end_row
                if (at[[1L]] >= 0L && last < target$nline) {
                    result <- list(uri = origin$uri, range = range(target$to_lsp_position(at[[1L]], at[[2L]]),
                            target$to_lsp_position(last, at[[3L]])))
                }
            }
        }
    }
    # A recognized property owns this request even if it has no definition.
    # A generic symbol lookup could jump to an unrelated package or local.
    list(result = result)
}

# Retain a physical source reference only from an ordinary srcfile binding.
# Verify its text again on navigation; installed packages often point to a
# build machine or to a source tree that has since changed.
member_function_origin <- function(fn) {
    ref <- attr(fn, "srcref", exact = TRUE)
    if (!inherits(ref, "srcref") || !is.integer(ref)) return(NULL)
    ref <- unclass(ref)
    if (length(ref) < 6L) return(NULL)
    file <- attr(ref, "srcfile", exact = TRUE)
    if (!is.environment(file)) return(NULL)
    binding <- function(key) {
        value <- member_binding(file, key)
        if (identical(value[[1L]], "value")) value[[2L]]
    }
    path <- binding("filename")
    if (!identical(binding("isFile"), TRUE) || !is.character(path) || is.object(path) || length(path) != 1L ||
            is.na(path) || !nzchar(path)) return(NULL)
    if (!fs::is_absolute_path(path)) {
        wd <- binding("wd")
        if (!is.character(wd) || is.object(wd) || length(wd) != 1L || is.na(wd) || !fs::is_absolute_path(wd)) return(NULL)
        path <- file.path(wd, path)
    }
    lines <- binding("lines")
    bounds <- if (length(ref) >= 8L) ref[c(7L, 8L)] else ref[c(1L, 3L)]
    if (!is.character(lines) || is.object(lines) || anyNA(bounds) || any(bounds < 1L) ||
            bounds[[1L]] > bounds[[2L]] || bounds[[2L]] > length(lines) || !file.exists(path)) return(NULL)
    line <- enc2utf8(lines[[bounds[[1L]]]])
    # Depending on how the package was sourced, the R parser counts either
    # UTF-8 bytes or characters in columns and expands tabs to eight stops.
    # Locate the function keyword only when its physical position is unique.
    spelling <- gregexpr(r"(function|\\)", line, perl = TRUE)[[1L]]
    if (spelling[[1L]] < 0L) return(NULL)
    positions <- as.integer(spelling) - 1L
    display_width <- function(prefix, type) {
        parts <- strsplit(paste0(prefix, " "), "\t", fixed = TRUE)[[1L]]
        widths <- nchar(parts, type = type)
        col <- 0L
        for (width in utils::head(widths, -1L)) col <- ((col + width) %/% 8L + 1L) * 8L
        col + utils::tail(widths, 1L) - 1L
    }
    matches <- vapply(positions, function(col) {
        prefix <- substr(line, 1L, col)
        display_width(prefix, "chars") == ref[[5L]] - 1L || display_width(prefix, "bytes") == ref[[5L]] - 1L
    }, logical(1L))
    if (sum(matches) != 1L) return(NULL)
    start <- code_point_to_unit(line, positions[matches])
    end <- start + attr(spelling, "match.length")[matches]
    list(uri = path_to_uri(path), range = range(position(bounds[[1L]] - 1L, start),
            position(bounds[[1L]] - 1L, end)), source_end = bounds[[2L]],
        source_text = digest::digest(enc2utf8(lines[seq.int(bounds[[1L]], bounds[[2L]])]), algo = "xxhash64"))
}

#' @inheritParams workspace-view
#' @noRd
member_file_definition <- function(origin, workspace) {
    start <- origin$range$start$line + 1L
    end <- origin$source_end
    open <- workspace$documents$get(origin$uri, NULL)
    lines <- if (!is.null(open) && isTRUE(open$is_open)) {
        open$content
    } else {
        path <- path_from_uri(origin$uri)
        if (!fs::is_file(path) || file.access(path, 4L) != 0L) return(NULL)
        tryCatch(readLines(path, n = end, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
    }
    if (length(lines) < end ||
            !identical(digest::digest(enc2utf8(lines[seq.int(start, end)]), algo = "xxhash64"), origin$source_text)) return(NULL)
    list(uri = origin$uri, range = origin$range)
}
