# The public handles in an analysis context belong to one accepted syntax tree.
# The host keeps parser row numbers, position encodings and document caches private.
extension_infix <- c("+", "-", "*", "/", "^", "%%", "%/%", ">", "<", ">=", "<=", "==", "!=", "&", "|")

extension_call_view <- function(tree, node, binding = NULL) {
    call <- spec_call(tree, node)
    if (is.null(call)) return(NULL)
    if (call$kind == "operator") {
        if (!call$name %in% c("(", extension_infix)) return(NULL)
        # The callback API exposes infix expressions as calls on their operands.
        call$receiver <- NULL
    }
    operator <- if (!is.null(call$receiver)) "$" else if (!is.null(call$package)) "::" else call$name
    if (!is.null(binding) && operator %in% c("$", "::", "(", extension_infix) &&
            binding(operator, node) != 0L) return(NULL)
    call$args <- lapply(call$args, function(arg) list(name = arg$name,
        node = if (arg$node) arg$node, tag = if (arg$tag) arg$tag))
    call[c("name", "node", "package", "receiver", "args")]
}

extension_selector_indices <- function(providers, name, qualified = FALSE) {
    index <- attr(providers, if (qualified) "by_function" else "by_selector", exact = TRUE)
    if (!is.null(index)) return(index[[name]])
    field <- if (qualified) "functions" else "selectors"
    which(vapply(providers, function(provider) name %in% provider[[field]], logical(1L)))
}

extension_reference_token <- function(document, point, s, row, open = FALSE) {
    if (!row || s$token[[row]] != "STR_CONST" || s$line1[[row]] != point$row + 1L ||
            s$line1[[row]] != s$line2[[row]]) return(NULL)
    first <- s$col1[[row]]
    last <- s$col2[[row]] - 1L
    if (point$col < first || point$col > last) return(NULL)
    line <- document$line0(point$row)
    quote <- substr(line, first, first)
    if (!quote %in% c("'", '"') || (!open && substr(line, last + 1L, last + 1L) != quote)) return(NULL)
    decode <- function(text) {
        if (!grepl("\\", text, fixed = TRUE)) return(text)
        tryCatch(str2lang(paste0(quote, text, quote)), error = function(e) NULL)
    }
    value <- decode(substr(line, first + 1L, last))
    prefix <- decode(substr(line, first + 1L, point$col))
    if (!is.character(value) || !is.character(prefix)) return(NULL)
    list(value = value, prefix = prefix, quote = quote, range = range(
        document$to_lsp_position(point$row, first), document$to_lsp_position(point$row, last)))
}

extension_pending_selector <- function(document, point, providers) {
    line <- document$line0(point$row)
    if (!length(providers) || nchar(line, type = "bytes") > 16384L) return(FALSE)
    key <- .Call("scan_string_completion_c", line, as.integer(point$col), PACKAGE = "languageserver")
    if (is.null(key)) return(FALSE)
    opener <- list(row = point$row, col = key$start)
    active <- document$detect_call(opener, signature = TRUE)
    if (identical(active$accessor, "::") && nzchar(active$token)) {
        candidates <- extension_selector_indices(providers, active$token, TRUE)
        return(any(vapply(providers[candidates], function(p) identical(p$target, active$package), logical(1L))))
    }
    if (is.null(active$opening)) return(FALSE)
    cursor <- member_cursor(document, active$opening)
    !is.null(cursor) && identical(cursor$accessor, "$") &&
        length(extension_selector_indices(providers, cursor$token)) > 0L
}

# A current parse may contain only the statements preceding an unfinished call.
# Repair delimiters in a small R prefix, keeping all physical source coordinates.
extension_repair_site <- function(document, point, providers) {
    if (document$is_rmarkdown || point$row >= 128L || !extension_pending_selector(document, point, providers)) return(NULL)
    line <- document$line0(point$row)
    key <- .Call("scan_string_completion_c", line, as.integer(point$col), PACKAGE = "languageserver")
    if (!key$closed && point$col != nchar(line)) return(NULL)
    lines <- document$content[seq_len(point$row + 1L)]
    if (sum(nchar(lines, type = "bytes")) > 16384L) return(NULL)
    quote <- substr(line, key$start + 1L, key$start + 1L)
    if (!key$closed) lines[[length(lines)]] <- paste0(line, quote)
    source <- c(normalize_parse_content(lines), missing_closing_delimiters(lines))
    expr <- tryCatch(parse(text = source, keep.source = TRUE), error = function(e) NULL)
    if (is.null(expr)) return(NULL)
    s <- syntax_parse_data(utils::getParseData(expr))
    list(syntax_data = s, navigation_data = navigation_parse_data(s), open = !key$closed, extension_source = source,
        member_data = document$parse_data$member_data, reference_index = document$parse_data$reference_index)
}

extension_ancestor_calls <- function(tree, site, binding) {
    result <- list()
    id <- tree$ids[[site]]
    for (depth in seq_len(64L)) {
        if (!id) break
        child_role <- tree$roles[[id]]
        id <- tree$parents[[id]]
        if (!id) break
        kind <- tree$kinds[[id]]
        if (kind == "argument") next
        if (kind == "member" && child_role == "receiver" && tree$spellings[[id]] == "$" &&
                binding("$", tree$rows[[id]]) == 0L) next
        view <- extension_call_view(tree, tree$rows[[id]], binding)
        if (is.null(view)) break
        if (kind == "call" && child_role == "callee") {
            if (is.null(view$receiver)) break
        } else result[[length(result) + 1L]] <- view
    }
    result
}

# Only a syntactically unconditional attachment can establish an unqualified root.
# A competing or dynamic attachment keeps the answer unknown until its exports are known.
extension_attached_root <- function(workspace, document, parsed, binding, target, name, row) {
    s <- parsed$syntax_data
    if (!is.null(parsed$member_data$document_package) && !is.null(workspace$imported_objects) &&
            workspace$imported_objects$has(name)) return(identical(workspace$imported_objects$get(name), target))
    imports <- parsed$member_data$imports
    at <- c(s$line1[[row]] - 1L, s$col1[[row]] - 1L)
    n <- member_history_position(imports, at)
    if (!n || n > 128L) return(FALSE)
    # Include dynamic search path changes and assignments made by name.
    # Look up only indexed names, independent of the number of unrelated lines.
    index <- parsed$reference_index
    if (is.environment(index$by_name)) {
        events <- mget(c("attach", "detach", "source", "sys.source", "assign", "rm", "remove", "load"),
            index$by_name, ifnotfound = list(integer()), inherits = FALSE)
        ids <- unlist(events, use.names = FALSE)
        if (any(index$token[ids] == "SYMBOL_FUNCTION_CALL" &
                (index$line[ids] < at[[1L]] | (index$line[ids] == at[[1L]] & index$code_point_col[ids] < at[[2L]])))) return(FALSE)
    }
    # Repeated library() calls do not change search order.
    seen <- character()
    owner <- NULL
    for (i in seq_len(n)) {
        item <- imports[[i]]
        package <- if (!isTRUE(item$uncertain)) member_name(item$expr[[2L]])
        if (!length(package)) return(FALSE)
        if (package %in% seen) next
        seen <- c(seen, package)
        if (!isTRUE(item$qualified)) {
            head <- member_name(item$expr[[1L]])
            token <- navigation_token(parsed, item$start[[1L]] + 1L, item$start[[2L]] + 1L)
            if (!length(token) || !token || binding(head, token) != 0L) return(FALSE)
        }
        if (name %in% document$attachment_exclusions[[package]]) next
        if (identical(package, target)) {
            owner <- target
        } else {
            ns <- if (!is.null(workspace$namespaces)) workspace$namespaces$get(package, NULL)
            if (is.null(ns) || ns$exists(name)) owner <- NULL
        }
    }
    identical(owner, target)
}

# Calls that change bindings by string do not have a lexical assignment record.
# Search only the indexed names and the interval between the declaration and read.
extension_binding_written <- function(parsed, scope_at) {
    s <- parsed$syntax_data
    index <- parsed$reference_index
    writers <- if (is.environment(index$by_name)) {
        mget(c("assign", "rm", "remove", "source", "sys.source", "load"), index$by_name,
            ifnotfound = list(integer()), inherits = FALSE)
    }
    if (sum(lengths(writers)) > 2048L) return(function(...) TRUE)
    ids <- unlist(writers, use.names = FALSE)
    ids <- ids[index$token[ids] == "SYMBOL_FUNCTION_CALL"]
    function(name, rhs, at) {
        begin <- c(s$line2[[rhs]] - 1L, s$col2[[rhs]])
        end <- c(s$line1[[at]] - 1L, s$col1[[at]] - 1L)
        between <- function(lines, cols) {
            (lines > begin[[1L]] | (lines == begin[[1L]] & cols >= begin[[2L]])) &
                (lines < end[[1L]] | (lines == end[[1L]] & cols < end[[2L]]))
        }
        if (length(ids)) {
            if (any(between(index$line[ids], index$code_point_col[ids]))) return(TRUE)
        }
        scope <- scope_at(at)
        # Closures can run after their enclosing scope has changed its bindings.
        if (scope != scope_at(rhs)) return(TRUE)
        if (scope) {
            # The installed top-level write history excludes function bodies.
            # Check only occurrences of this local between its binding and use.
            uses <- reference_indices(index, name)
            if (length(uses) > 256L) return(TRUE)
            uses <- uses[index$token[uses] == "SYMBOL" & between(index$line[uses], index$code_point_col[uses])]
            for (use in uses) {
                row <- navigation_token(parsed, index$line[[use]] + 1L, index$code_point_col[[use]] + 1L, "SYMBOL")
                while (row && row != scope) {
                    if (member_replacement_rhs(s, row)) return(TRUE)
                    row <- s$parent_row[[row]]
                }
            }
            return(FALSE)
        }
        history <- parsed$member_data$bindings[[name]]
        last <- member_history_position(history, end)
        if (!last) return(FALSE)
        item <- history[[last]]
        if (!is.null(item$writer) && member_before(begin, item$start)) return(TRUE)
        alias <- item$aliases
        if (is.null(alias)) return(FALSE)
        writes <- alias$group$items
        last <- member_history_position(writes, end)
        last > alias$skip && member_before(begin, writes[[last]]$start)
    }
}

extension_context <- function(workspace, document, parsed, tree, provider, binding, written) {
    s <- parsed$syntax_data
    memo <- new.env(parent = emptyenv())
    remaining <- 128L
    inferred <- function(node) {
        if (!length(node) || !node || remaining <= 0L) return(NULL)
        key <- as.character(node)
        if (exists(key, memo, inherits = FALSE)) return(memo[[key]])
        remaining <<- remaining - 1L
        # Install an unknown result first so a callback may query its own node.
        memo[[key]] <- NULL
        call <- extension_call_view(tree, node, binding)
        if (!is.null(call)) {
            value <- provider$infer_call(call, ctx)
            # Intermediate facts stay private to this callback chain. A
            # schema-preserving method can return its receiver's fact unchanged.
            # Validate and copy individual locations only at the host boundary.
            if (!is.null(value) && !extension_schema_shape(value)) value <- NULL
        } else {
            symbol <- class_literal_row(s, node, "SYMBOL")
            name <- if (symbol) class_token_text(s$text[[symbol]])
            rhs <- if (symbol) binding(name, symbol) else 0L
            value <- if (rhs > 0L && !written(name, rhs, symbol)) inferred(rhs)
        }
        memo[[key]] <- value
        value
    }
    is_root <- function(node, name, depth = 0L) {
        if (!length(node) || !node || depth > 16L || !isTRUE(name %in% provider$roots)) return(FALSE)
        id <- tree$ids[[node]]
        if (id && tree$kinds[[id]] == "namespace" && tree$spellings[[id]] == "::") {
            parts <- spec_children(tree, id)
            return(identical(class_token_text(tree$spellings[[parts[[1L]]]]), provider$target) &&
                    identical(class_token_text(tree$spellings[[parts[[2L]]]]), name) &&
                    binding("::", tree$tokens[[id]]) == 0L)
        }
        id <- class_literal_row(s, node, "SYMBOL")
        if (!id) return(FALSE)
        symbol <- class_token_text(s$text[[id]])
        rhs <- binding(symbol, id)
        if (rhs > 0L) return(!written(symbol, rhs, id) && is_root(rhs, name, depth + 1L))
        rhs == 0L && identical(symbol, name) &&
            extension_attached_root(workspace, document, parsed, binding, provider$target, name, id)
    }
    ctx <- list(call = function(node) extension_call_view(tree, node, binding), is_root = is_root, infer = inferred,
        is_scalar = function(node) class_literal_row(s, node, c("STR_CONST", "NUM_CONST")) != 0L,
        literal = function(node) {
            id <- class_literal_row(s, node, "STR_CONST")
            if (id) class_token_text(s$text[[id]])
        },
        origin = function(node) {
            if (!length(node) || !node) return(NULL)
            selection <- navigation_range(document, s, node)
            id <- if (s$token[[node]] == "STR_CONST") node else class_literal_row(s, node, "STR_CONST")
            if (id) selection <- class_literal_range(selection, s$text[[id]])
            location(document$uri, selection)
        })
    ctx
}

extension_schema_shape <- function(schema) {
    is.list(schema) && !is.object(schema) && is.character(schema$names) && length(schema$names) <= 4096L &&
        !anyNA(schema$names) && all(nzchar(schema$names)) && !anyDuplicated(schema$names) &&
        is.logical(schema$complete) && length(schema$complete) == 1L && !is.na(schema$complete) &&
        is.list(schema$origins) && length(schema$origins) == length(schema$names)
}

extension_schema <- function(schema) {
    if (!extension_schema_shape(schema)) return(NULL)
    position_ok <- function(p) {
        all(vapply(c("line", "character"), function(key) {
            n <- p[[key]]
            is.numeric(n) && length(n) == 1L && is.finite(n) && n >= 0 && n <= .Machine$integer.max && n == floor(n)
        }, logical(1L)))
    }
    origins <- vector("list", length(schema$origins))
    for (i in seq_along(origins)) {
        origin <- schema$origins[[i]]
        if (is.null(origin)) next
        if (!is.list(origin) || !extension_string(origin$uri) || !nzchar(origin$uri) || !is.list(origin$range)) return(NULL)
        a <- origin$range$start
        b <- origin$range$end
        if (!is.list(a) || !is.list(b) || !position_ok(a) || !position_ok(b) ||
                a$line > b$line || (a$line == b$line && a$character > b$character)) return(NULL)
        origins[[i]] <- location(as.vector(origin$uri), range(position(as.integer(a$line), as.integer(a$character)),
            position(as.integer(b$line), as.integer(b$character))))
    }
    # Keep callback-private fields, closures, and attributes out of document caches.
    list(names = as.vector(schema$names), origins = origins, complete = isTRUE(schema$complete))
}

extension_analyze_site <- function(workspace, document, point, providers) {
    if (!length(providers)) return(NULL)
    parsed <- document$parse_data
    if (is.null(parsed$syntax_data) || !identical(parsed$version, document$version) ||
            isTRUE(parsed$has_line_directive) || !check_r_region(document, point)) return(NULL)
    locate_token <- function(p) navigation_token(p, point$row + 1L, point$col + 1L, "STR_CONST")
    row <- locate_token(parsed)
    open <- FALSE
    if (!row || parsed$syntax_data$token[[row]] != "STR_CONST") {
        if (!isTRUE(parsed$parse_error) && !length(parsed$partial_incomplete_lines)) return(NULL)
        parsed <- extension_repair_site(document, point, providers)
        if (is.null(parsed)) return(NULL)
        row <- locate_token(parsed)
        open <- parsed$open
    }
    s <- parsed$syntax_data
    if (!row || s$token[[row]] != "STR_CONST") return(NULL)
    tree <- spec_query_structure(document, parsed)
    if (is.null(tree)) return(NULL)
    leaf <- tree$ids[[row]]
    if (!leaf || tree$roles[[leaf]] != "value") return(NULL)
    slot <- tree$parents[[leaf]]
    if (!slot || tree$kinds[[slot]] != "argument") return(NULL)
    owner <- tree$parents[[slot]]
    if (!owner || tree$kinds[[owner]] != "call") return(NULL)
    node <- tree$rows[[owner]]
    arg <- tree$rows[[leaf]]
    call <- extension_call_view(tree, node)
    if (is.null(call) || (is.null(call$receiver) && is.null(call$package))) return(NULL)
    qualified <- !is.null(call$package)
    indices <- extension_selector_indices(providers, call$name, qualified)
    if (!length(indices)) return(NULL)
    token <- extension_reference_token(document, point, s, row, open)
    if (is.null(token)) return(NULL)
    context <- list(version = document$version, parse = document$parse_data$navigation_data$cache, providers = providers,
        imports = workspace$namespace_file_mt, metadata = workspace$s3_revision)
    cache <- analysis_cache(document, "extension-references", context, max_bytes = 1024^2, max_entries = 64L)
    key <- paste(s$line1[[row]], s$col1[[row]], sep = ":")
    cached <- analysis_cache_get(cache, key)
    if (cached$hit) return(if (!is.null(cached$value)) list(schema = cached$value, token = token))
    argument <- which(vapply(call$args, function(a) identical(a$node, arg), logical(1L)))
    if (length(argument) != 1L) return(NULL)
    # The worker strips its full per-row scope array from serialized snapshots.
    # Recover only the scopes of identifiers visited in this request.
    scope_at <- function(rows) vapply(rows, function(node) {
        repeat {
            node <- s$parent_row[[node]]
            if (!node || s$function_close[[node]]) return(node)
        }
    }, integer(1L))
    lookup <- data_mask_bindings(parsed, scope_at)
    binding <- function(name, at) {
        if (length(parsed$navigation_data$by_name[[name]]) > 256L) return(-1L)
        lookup(name, at)
    }
    if (binding(if (qualified) "::" else "$", tree$tokens[[spec_children(tree, owner)[[1L]]]]) != 0L) return(NULL)
    site <- list(call = call, ancestors = extension_ancestor_calls(tree, node, binding), argument = argument)
    schema <- NULL
    written <- extension_binding_written(parsed, scope_at)
    for (i in indices) {
        provider <- providers[[i]]
        if (qualified && !identical(call$package, provider$target)) next
        value <- tryCatch({
            ctx <- extension_context(workspace, document, parsed, tree, provider, binding, written)
            owns <- qualified || any(vapply(provider$roots, function(root) ctx$is_root(call$receiver, root), logical(1L)))
            if (owns) extension_schema(provider$locate_reference(site, ctx))
        }, error = function(e) {
            logger$info("analysis extension:", provider$target, conditionMessage(e))
            NULL
        })
        if (!is.null(value)) {
            schema <- value
            break
        }
    }
    analysis_cache_set(cache, key, schema)
    if (!is.null(schema)) list(schema = schema, token = token)
}
