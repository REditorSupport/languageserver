# The dirty tree is a structural interest gate, never evidence of package
# ownership. R Markdown and Quarto retain one tree per executable R chunk.
# Query only literals at the current caret, including in nested expressions.
extension_cursor_structure <- function(document, point, budget = 8192L) {
    session <- document_tree_session(document, point$row)
    if (is.null(session)) return(NULL)
    where <- tree_byte_point(list(row = session$row, col = point$col),
        document$line0(point$row), document$position_cache)
    byte <- .Call("ls_tree_byte_offset", session$tree, where, PACKAGE = "languageserver")
    if (is.null(byte)) return(NULL)
    plan <- syntax_query_plan("select(string(.ancestor=either(
        call(callee=either(identifier()@name, namespace(name=identifier()@name),
                           member(name=identifier()@name))@callee),
        subscript()@name@callee))@value,
        name=text(name), kind=kind(callee), operator=text(callee),
        where=start(value)<param('point') & end(value)>param('point'))")
    syntax_query_execute(plan, syntax_query_snapshot(session$tree), list(point = byte), budget)
}

# A failed or unavailable projection can include an unfinished quote. The
# caller may wait for the accepted analysis or use bounded EOF repair.
extension_cursor_claims <- function(result, registry = NULL, providers = NULL) {
    if (is.null(result) || identical(result$status, "unavailable")) return(NULL)
    if (!identical(result$status, "complete")) return(FALSE)
    rows <- result$rows
    for (i in seq_len(nrow(rows))) {
        kind <- rows$kind[[i]]
        member <- kind == "member" && rows$operator[[i]] == "$"
        name <- class_token_text(rows$name[[i]])
        if (!is.null(providers)) {
            if ((member || (kind == "namespace" && rows$operator[[i]] == "::")) &&
                    length(extension_selector_indices(providers, name, !member))) return(TRUE)
        } else {
            # A bare callee can be an alias of any modeled export. Its newly
            # edited binding is established by the worker, never the old model.
            if (kind == "identifier" && (is.null(registry) || isTRUE(registry$has_call_rules))) return(TRUE)
            if (kind == "namespace" && rows$operator[[i]] != "::") next
            event <- switch(kind, member = if (member) "member" else "operator", subscript = "operator", "call")
            if (is.null(registry) || length(spec_candidates(registry, event, name))) return(TRUE)
        }
    }
    FALSE
}

# Offer only source-backed schema/member candidates claimed by the effective rules.
spec_completion <- function(workspace, document, point, capabilities = list()) {
    if (!check_r_region(document, point)) return(NULL)
    registry <- spec_runtime_registry(workspace, document)
    site <- if (!is.null(registry)) spec_site(workspace, document, point, registry)
    partial <- isTRUE(document$parse_data$parse_error) || length(document$parse_data$partial_incomplete_lines) > 0L
    if (is.null(site$mark$schema) && (partial || (document$is_rmarkdown &&
            point$col == nchar(document$line0(point$row))))) {
        # An incomplete statement elsewhere in the document does not turn a
        # complete current chunk/cell into a repair candidate.
        session <- document_tree_session(document, point$row)
        if (is.null(session) || !identical(syntax_query_snapshot(session$tree)$status, "complete")) {
            site <- spec_recover_site(workspace, document, point, registry)
        }
    }
    if (is.null(site$mark$schema)) return(NULL)
    prefix <- site$token$prefix
    if (startsWith(prefix, "`")) prefix <- substring(prefix, 2L)
    labels <- site$mark$schema$names
    labels <- labels[match_with(labels, prefix)]
    selected <- completion_select_indices(labels, labels, prefix, lsp_settings$get("max_completions"))
    items <- lapply(labels[selected], function(label) {
        quote <- site$token$quote
        inserted <- if (is.null(quote)) quote_completion_name(label) else {
            encoded <- encodeString(label, quote = quote)
            substr(encoded, 2L, nchar(encoded) - 1L)
        }
        list(label = label, kind = CompletionItemKind$Field,
            textEdit = list(range = site$token$range, newText = inserted))
    })
    native_incomplete <- FALSE
    if (identical(site$mark$kind, "class-member") && isTRUE(lsp_settings$get("member_completion"))) {
        quoted <- !is.null(site$token$quote)
        native <- if (quoted) member_call_arguments(document$uri, workspace, document, point, "",
            document$detect_call(point, signature = TRUE), quoted = TRUE)
        if (!length(native)) {
            snippets <- isTRUE(capabilities$completionItem$snippetSupport) && isTRUE(lsp_settings$get("snippet_support"))
            native <- member_completion(document$uri, workspace, document, point, snippets,
                lsp_settings$get("max_completions"), completion_label_details_enabled(capabilities))
        }
        native_incomplete <- isTRUE(attr(native, "truncated"))
        if (length(native)) {
            ids <- match(vapply(items, `[[`, "", "label"), vapply(native, `[[`, "", "label"))
            same <- which(!is.na(ids))
            # Keep resolver IDs, method snippets, types and documentation from
            # the native provider whenever it knows the same member.
            items[same] <- native[ids[same]]
            if (!isTRUE(site$mark$schema$complete)) items <- c(items, native[setdiff(seq_along(native), ids[same])])
        }
    }
    limit <- lsp_settings$get("max_completions")
    truncated <- length(items) > limit
    if (truncated) items <- utils::head(items, limit)
    list(isIncomplete = length(selected) < length(labels) || truncated || native_incomplete, items = unname(items))
}

# Recover short unfinished expressions using the normal R parser and exactly the
# text before the cursor. All edits produced by the virtual snapshot are clipped
# to the real buffer. Package data and user expressions are never evaluated.
spec_recover_site <- function(workspace, document, point, registry) {
    if (point$row >= 2048L || point$col != nchar(document$line0(point$row)) ||
            is.null(document_r_bounds(document, point$row))) return(NULL)
    line <- document$line0(point$row)
    literal <- .Call("scan_string_completion_c", line, as.integer(point$col), PACKAGE = "languageserver")
    after_accessor <- is.null(literal) && grepl("[$@][[:blank:]]*$", line)
    cache <- document$spec_repaired
    if (!is.null(cache) && identical(cache$point, point)) {
        virtual <- cache$virtual
    } else {
        rows <- seq_len(point$row + 1L)
        lines <- document$content[rows]
        if (document$is_rmarkdown) lines[document$regions$line_type[rows] != "r"] <- ""
        if (sum(nchar(lines, type = "bytes")) > 65536L) return(NULL)
        i <- length(lines)
        if (after_accessor) lines[[i]] <- paste0(line, ".r_semantic_cursor")
        if (!is.null(literal) && !literal$closed) {
            lines[[i]] <- paste0(line, substr(line, literal$start + 1L, literal$start + 1L))
        }
        closer <- missing_closing_delimiters(lines)
        if (!after_accessor && is.null(literal) && !nzchar(closer)) return(NULL)
        lines <- c(lines, closer)
        uri <- if (document$is_rmarkdown) paste0(document$uri, ".R") else document$uri
        virtual <- Document$new(uri, language = "r", version = document$version, content = lines)
        parsed <- parse_document(uri, lines, include_xml = FALSE)
        if (isTRUE(parsed$parse_error) || length(parsed$partial_incomplete_lines)) return(NULL)
        parsed$version <- document$version
        virtual$update_parse_data(parsed)
        document$spec_repaired <- list(point = point, virtual = virtual)
    }
    if (is.null(registry)) registry <- spec_runtime_registry(workspace, virtual)
    if (is.null(registry)) return(NULL)
    site <- spec_site(workspace, virtual, point, registry)
    if (!is.null(site) && after_accessor) {
        here <- document$to_lsp_position(point$row, point$col)
        site$token <- list(prefix = "", range = range(here, here))
    }
    site
}

spec_completion_request <- function(self, id, params, workspace, document, point) {
    if (!check_r_region(document, point)) return(FALSE)
    if (!identical(document$version, document$parse_data$version)) {
        # Pair insertion and the first $/@ trigger can precede a debounced
        # parse. The accepted previous snapshot supplies only the interest gate.
        trigger <- params$context$triggerCharacter
        if (!(enclosed_by_quotes(document, point) || isTRUE(trigger %in% c("$", "@")))) return(FALSE)
        registry <- spec_runtime_registry(workspace, document)
        if (is.null(registry)) {
            # A newly opened or pasted buffer may have no earlier package index.
            code <- utils::tail(document$content[seq_len(point$row + 1L)], 32L)
            if (!any(grepl("::|\\b(library|require)\\s*\\(", code, perl = TRUE))) return(FALSE)
        }
        if (enclosed_by_quotes(document, point) &&
                identical(extension_cursor_claims(extension_cursor_structure(document, point), registry), FALSE)) return(FALSE)
        enqueue_latest_reply(self, document$uri, "textDocument/completion",
            list(id = id, version = document$version, params = params, extension_parse_only = TRUE))
        return(TRUE)
    }
    result <- spec_completion(workspace, document, point, self$ClientCapabilities$textDocument$completion)
    if (is.null(result)) return(FALSE)
    self$deliver(Response$new(id, result = result))
    TRUE
}
