# Only a plain top-level assignment has a single name by which an ordinary
# call can resolve to this function's source range. Other formal owners use
# the complete workspace, including member and factory declarations.
#' @inheritParams server-objects
#' @noRd
reference_package_formal <- function(document, formal, name) {
    parsed <- document$parse_data
    if (isTRUE(parsed$parse_error) || document$is_rmarkdown) return(NULL)
    row <- member_navigation_token(parsed, document$from_lsp_position(formal$range$start))
    syntax <- parsed$syntax_data
    if (!row) return(NULL)
    owner <- syntax_query_rows(syntax, "select(r_node(.parent=r_node(
        .parent=r_node(.parent=absent(r_node())), .next_code=absent(r_node()),
        .prev_code=r_node(.text=c('<-','='), .prev_code=r_node(.prev_code=absent(r_node()),
            .child=r_node('SYMBOL', .prev=absent(r_node()), .next=absent(r_node()))@name)))),
        callee=text(name))", roots = row)
    if (length(owner$callee) != 1L) return(NULL)
    callee <- owner$callee
    if (!grepl("^[a-zA-Z.][a-zA-Z0-9._]*$", callee)) return(NULL)
    query <- new.env(parent = emptyenv())
    query$callee <- callee
    query$formal <- name
    query
}

# A nested function's parameter and its argument tags are confined to this
# document. For a plain top-level function return both the callee name and
# the formal so the package catalog can rule out unrelated callers.
#' @inheritParams server-objects
#' @noRd
package_reference_formal_scope <- function(document, position) {
    parsed <- document$parse_data
    if (is.null(parsed) || isTRUE(parsed$parse_error) || document$is_rmarkdown ||
            !identical(document$version, parsed$version)) return(NULL)
    point <- document$from_lsp_position(position)
    row <- member_navigation_token(parsed, point)
    if (!row || !parsed$syntax_data$token[[row]] %in% c("SYMBOL_FORMALS", "SYMBOL") ||
            !is.null(data_mask_site(parsed, point)) || !is.null(member_hover_location(document, point))) return(NULL)
    name <- reference_symbol_names(parsed$syntax_data$text[[row]])
    idx <- parsed$reference_index
    i <- reference_index_at(idx, point, name)
    if (!i || !identical(idx$definition_kind[[i]], "formal") || !startsWith(idx$definition_key[[i]], "local:")) return(NULL)
    formal <- member_navigation_formal_owner(parsed, document$uri, name, idx$definition_key[[i]])
    if (is.null(formal)) return(NULL)
    scope <- reference_formal_call_scope(parsed, document, formal)
    if (!identical(scope, "workspace")) return("document")
    reference_package_formal(document, formal, name)
}

index_buffer_reference_tags <- function(contents) {
    lapply(contents, function(content) {
        expr <- tryCatch(parse(text = content, keep.source = FALSE), error = function(e) NULL)
        index_reference_tags(expr)
    })
}

# Discovery queues full parses for all package sources. Fill gaps in the
# shallow index from those same buffers on its worker. Concurrent requests
# share a batch, and an edit invalidates only the changed document.
#' @inheritParams server-objects
#' @noRd
reference_package_tags <- function(server, workspace, docs, complete) {
    key <- paste0("reference-callers-", workspace$root)
    manager <- server$index_task_manager
    if (manager$has(key)) return(FALSE)
    missing <- list()
    for (doc in docs) {
        if (!is.null(doc$reference_tags)) next
        tags <- if (identical(doc$content, doc$parsed_content) &&
                identical(doc$version, doc$parse_data$version)) doc$parse_data$reference_tags
        if (is.null(tags)) {
            summary <- workspace$index$summaries$get(doc$uri, NULL)
            if (!is.null(summary$reference_tags) && identical(summary$content_hash, get_content_hash(doc$content))) {
                tags <- summary$reference_tags
            }
        }
        if (!is.null(tags)) doc$reference_tags <- tags
        else missing[[length(missing) + 1L]] <- doc
    }
    if (!length(missing)) return(TRUE)
    if (complete) return(FALSE)
    # Bound the number of buffers and bytes transferred in one worker turn.
    # A larger file already has a full parse queued that will supply its tags.
    missing <- utils::head(missing, 256L)
    sizes <- vapply(missing, function(doc) as.numeric(utils::object.size(doc$content)), 0)
    missing <- missing[cumsum(sizes) <= 4 * 1024^2]
    if (!length(missing)) return(FALSE)
    contents <- lapply(missing, `[[`, "content")
    accept <- function(tags) {
        for (i in seq_along(missing)) {
            doc <- missing[[i]]
            if (identical(doc$content, contents[[i]])) doc$reference_tags <- tags[[i]]
        }
    }
    task <- create_task(package_call(index_buffer_reference_tags), list(contents = contents),
        callback = accept, error = function(e) accept(rep(list(FALSE), length(missing))), profiles = FALSE)
    manager$add_task(key, task)
    FALSE
}

reference_package_callers <- function(server, request, complete) {
    query <- request$formal_query
    index <- request$workspace_index
    if (isTRUE(query$fallback) || !isTRUE(index$full_started) || index$discovering || index$truncated) return(NULL)
    workspace <- request$workspace
    if (is.null(query$required)) {
        root <- index$package_root_for_uri(request$uri)
        if (is.null(root)) {
            query$fallback <- TRUE
            return(NULL)
        }
        uris <- index$package_source_uris(root)
        scope <- workspace$document_uris_for_references(request$uri)
        if (!request$uri %in% uris || !setequal(scope, uris)) return(NULL)
        docs <- lapply(scope, workspace$documents$get)
        if (any(vapply(docs, `[[`, logical(1L), "is_rmarkdown"))) {
            query$fallback <- TRUE
            return(NULL)
        }
        possible <- logical(length(docs))
        for (i in seq_along(docs)) {
            doc <- docs[[i]]
            # Keep both callers and competing definitions, including literal
            # assignment targets. Numeric escapes can encode an ASCII name.
            possible[[i]] <- any(grepl(query$callee, doc$content, fixed = TRUE)) ||
                any(grepl("\\\\([0-7]|[uxU])", doc$content))
        }
        query$required <- union(request$uri, scope[possible])
        query$uris <- scope
        query$docs <- docs
        query$contents <- lapply(docs, `[[`, "content")
    }
    ready <- TRUE
    for (uri in query$required) {
        doc <- workspace$documents$get(uri, NULL)
        if (is.null(doc$parse_data) || !identical(doc$version, doc$parse_data$version) ||
                !identical(doc$content, doc$parsed_content)) {
            if (is.function(server$parse_task_manager$promote)) server$parse_task_manager$promote(uri)
            ready <- FALSE
        }
    }
    if (!isTRUE(query$screened)) {
        if (!reference_package_tags(server, workspace, query$docs, complete)) return(NULL)
        for (doc in query$docs) {
            tags <- doc$reference_tags
            if (isFALSE(tags) || any(startsWith(query$formal, tags))) {
                query$fallback <- TRUE
                return(NULL)
            }
        }
        query$screened <- TRUE
    }
    if (!ready) return(NULL)
    # A file event or peer edit can arrive while a caller's parse is in flight.
    scope <- workspace$document_uris_for_references(request$uri)
    root <- index$package_root_for_uri(request$uri)
    if (is.null(root) || !identical(scope, query$uris) || !setequal(scope, index$package_source_uris(root)) ||
            !identical(query$docs, lapply(scope, workspace$documents$get)) ||
            !identical(query$contents, lapply(query$docs, `[[`, "content"))) {
        query$fallback <- TRUE
        return(NULL)
    }
    if (!complete && index$source_reads_pending(scope)) return(NULL)
    intersect(scope, query$required)
}

# A missing certificate always requires the full source. Only simple package
# files use this negative filter. The AST walker includes decoded backtick names
# and function defaults, but excludes tags and string literals. Templates and
# string-valued names have additional guards in Rename. Keep unknown data
# off the negative path and use full semantic checks for all positive files.
index_reference_names <- function(expr, content) {
    if (!is.expression(expr) || length(content) > 65536L || sum(nchar(content, "bytes")) > 1024^2) return(NULL)
    names <- member_syntax_names(expr)
    if (length(names) > 2048L || sum(nchar(names, "bytes")) > 32768L) return(NULL)
    # Memoize each decoded symbol once, including escaped identifiers. An
    # opaque call in a function body can only add a *lexical* occurrence of
    # this binding if its name actually appears in R syntax. String-generated
    # names are deliberately outside lexical References. Glue parses embedded
    # R inside strings, so it always requires examination of the full source.
    if (any(names %in% names(glue_template_packages))) return(NULL)
    dynamic <- c(data_mask_base, data_mask_dplyr, data_mask_table_calls, "data.table",
        ".data", ".env", ":=", "assign", "delayedAssign", "makeActiveBinding", "get", "mget",
        "match.fun", "do.call")
    list(names = names, lexical_only = any(names %in% dynamic))
}

# A lexical use of a unique package function has source identity independent
# of package jobs. Every unavailable, complex or potentially relevant source
# is promoted. Source graphs, class registrations and documentation may add
# other owners and stay with the complete semantic lookup.
#' @inheritParams server-objects
#' @noRd
package_reference_candidates <- function(workspace, document, params, formal = NULL) {
    index <- workspace$index
    parsed <- document$parse_data
    if (is.null(parsed) || isTRUE(parsed$parse_error) || document$is_rmarkdown || is.null(params$position) ||
            !identical(document$version, parsed$version) || !identical(document$content, document$parsed_content)) return(NULL)
    uri <- document$uri
    root <- index$package_root_for_uri(uri)
    if (is.null(root) || isTRUE(index$truncated)) return(NULL)
    new <- params$newName
    if (!is.null(new) && (!is.character(new) || length(new) != 1L || is.na(new) ||
                !grepl("^[A-Za-z.][A-Za-z0-9._]*$", new))) return(NULL)
    if (!is.null(formal)) {
        # Direct named calls contain the callee even when the tag is partial
        # or quoted. An indirect tag matching either spelling invalidates
        # this restriction. Normal argument matching checks every candidate.
        if (length(parsed$glue_templates) || length(attr(parsed$glue_templates, "unmapped")) ||
                index$multiple_definition_files(formal$callee) ||
                length(index$s4_declaration_uris(formal$callee))) return(NULL)
        return(package_lexical_source_candidates(workspace, document, root, formal$callee, new, formal$formal))
    }
    point <- document$from_lsp_position(params$position)
    row <- member_navigation_token(parsed, point)
    syntax <- parsed$syntax_data
    if (!row || !syntax$token[[row]] %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL") ||
            !check_scope(uri, document, point) || !is.null(data_mask_site(parsed, point)) ||
            !is.null(member_navigation_at(workspace, document, point))) return(NULL)
    token <- reference_token_at(document, parsed, point)
    name <- token$token
    if (!identical(token$accessor, "") || !grepl("^[A-Za-z.][A-Za-z0-9._]*$", name) ||
            !identical(reference_key_at(parsed$reference_index, point, name), paste0("global:", name)) ||
            index$multiple_definition_files(name) || !index$has_definition(name, uri) ||
            length(index$s4_declaration_uris(name))) return(NULL)
    package_lexical_source_candidates(workspace, document, root, name, new)
}

#' @inheritParams server-objects
#' @noRd
package_lens_candidates <- function(workspace, document, lens) {
    uri <- lens$data$uri
    name <- lens$data$symbol
    if (is.null(document) || !identical(document$uri, uri) || !is.null(lens$data$memberDefinition) ||
            !is.character(name) || length(name) != 1L || is.na(name)) return(NULL)
    # An ordinary lens counts unqualified lexical calls. Different owners of
    # the spelling, roxygen inheritance and source edges don't invalidate a
    # negative call-name filter in an otherwise unrelated file.
    package_display_sources(workspace, document, calls = name)
}

#' @inheritParams server-objects
#' @noRd
package_lexical_source_candidates <- function(workspace, document, root, name, new = NULL, formal = NULL) {
    index <- workspace$index
    uri <- document$uri
    found <- index$definitions_for_query(name, exact = TRUE)
    if (length(found) != 1L || !identical(found[[1L]]$type, "function") || !is.null(found[[1L]]$kind)) return(NULL)
    owner <- found[[1L]]$uri
    keys <- c(name, new)
    for (key in keys) {
        if (length(index$type_hint_uris(key)) || length(index$roxygen_inherit_uris(key))) return(NULL)
    }
    if (!is.null(formal) && !identical(owner, index_canonical_uri(uri))) return(NULL)
    parameters <- if (!is.null(formal)) c(formal, new)
    peers <- index$lexical_candidates(root, keys, owner, parameters)
    if (is.null(peers)) return(NULL)
    # Every open editor buffer must be current even when its disk certificate
    # excludes the spelling. The ordinary resolver will still see that buffer.
    overlay <- workspace_s4_open_uris(workspace, uri, workspace_document_uris(workspace, uri))
    overlay <- overlay[!duplicated(names(overlay))]
    for (i in seq_along(overlay)) {
        canonical <- names(overlay)[[i]]
        if (!identical(index$files$get(canonical, NULL)$package_root, root)) next
        doc <- workspace$documents$get(overlay[[i]], NULL)
        if (is.null(doc$parse_data) || !identical(doc$version, doc$parse_data$version) ||
                !identical(doc$content, doc$parsed_content)) return(NULL)
    }
    peers <- setdiff(peers, names(overlay))
    keep <- vapply(peers, function(peer) {
        doc <- workspace$documents$get(peer, NULL)
        is.null(doc$parse_data) || index$document_pending(peer) ||
            !identical(doc$index_content_hash, index$summaries$get(peer, NULL)$content_hash)
    }, logical(1L))
    # A template host without a negative tag proof enters the candidate set. Its
    # decoded expressions can rule out named calls. If an argument tag
    # could be present, even a seemingly unrelated peer can change the
    # glue environment or supply a callable alias. Use the full lookup.
    if (!is.null(formal) && !any(keep)) {
        for (peer in c(peers, unname(overlay))) {
            fragments <- workspace$documents$get(peer, NULL)$parse_data$glue_templates
            if (length(attr(fragments, "unmapped"))) return(NULL)
            if (length(fragments) && any(vapply(fragments, function(f) {
                any(grepl("=", f$content, fixed = TRUE))
            }, logical(1L)))) return(NULL)
        }
    }
    peers[keep]
}
