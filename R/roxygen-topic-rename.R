# Index the package files that actually consume a topic. Updates, removals and
# closed-buffer refreshes replace the previous set for just this URI.
roxygen_update_uri_membership <- function(store, uri, old, new) {
    if (!length(old) && !length(new)) return(invisible(NULL))
    for (name in setdiff(old, new)) {
        rest <- setdiff(store$get(name, character()), uri)
        if (length(rest)) store$set(name, rest) else store$remove(name)
    }
    for (name in setdiff(new, old)) store$set(name, c(store$get(name, character()), uri))
    invisible(NULL)
}

# Index local donor names for Rename. Qualified references point to installed
# help and stay in the topic record for inference to handle in source order.
roxygen_topic_uses <- function(hints, content, partial = FALSE, verified = NULL) {
    uses <- list()
    if (roxygen_has_topic_uses(hints)) {
        for (record in attr(hints, "topics", exact = TRUE)) {
            for (i in seq_along(record$inherit)) {
                edge <- record$inherit[[i]]
                if (grepl("::", edge$topic, fixed = TRUE)) next
                if (!is.null(record$param_order) && !i %in% record$param_order && !isTRUE(record$unverified_owner)) edge$params <- FALSE
                if (!isTRUE(record$unverified_owner) && !isTRUE(edge$unverified) && !is.null(record$inherit_ranges)) edge$range <- record$inherit_ranges[i, ]
                edge$needed <- setdiff(record$formals, record$documented)
                name <- edge$topic
                uses[[name]] <- c(uses[[name]], list(edge))
            }
        }
    }
    if (!partial || !roxygen_has_inheritance(content)) return(uses)
    # The lexer can keep the documentation while dropping an unfinished
    # declaration. An unclaimed matching use prevents a partial workspace edit.
    lines <- if (is.null(verified)) grep("^\\s*#'", content) else sort(unique(verified))
    tags <- lines[grepl("^\\s*#'\\s*@inherit(?:Params)?(?:\\s|$)", content[lines], perl = TRUE)]
    for (line in tags) {
        general <- grepl("^\\s*#'\\s*@inherit(?:\\s|$)", content[[line]], perl = TRUE)
        value <- sub("^\\s*#'\\s*@inherit(?:Params)?\\s*", "", content[[line]], perl = TRUE)
        while (!nzchar(trimws(value)) && line < length(content)) {
            line <- line + 1L
            if (!nzchar(trimws(content[[line]]))) next
            if (!line %in% lines) {
                if (grepl("^\\s*#(?!')", content[[line]], perl = TRUE)) next
                break
            }
            value <- sub("^\\s*#'\\s*", "", content[[line]], perl = TRUE)
        }
        target <- roxygen_inherit_target(trimws(value), general)
        topic <- target$name
        if (!length(topic) || !nzchar(topic) || grepl("::", topic, fixed = TRUE)) next
        found <- any(vapply(uses[[topic]], function(edge) length(edge$range) && edge$range[[1L]] == line - 1L, logical(1L)))
        if (!found) uses[[topic]] <- c(uses[[topic]], list(list(topic = topic, uncertain = TRUE)))
    }
    uses
}

# A topic name is a documentation identity, independent of lexical aliases and
# source() execution order. Standalone scripts share topics only within a file.
#' @inheritParams server-objects workspace
#' @inheritParams optional-server-objects document
#' @noRd
roxygen_topic_rename <- function(workspace, document, old, new, formal = NULL, owner_uri = document$uri) {
    if (identical(old, new)) return(NULL)
    if (is.null(document)) {
        index <- workspace$index
        if (!length(old) || !length(owner_uri) || !isTRUE(index$enabled)) return(NULL)
        key <- index_canonical_uri(owner_uri)
        summary <- index$summaries$get(key, NULL)
        donor <- any(vapply(summary$roxygen_topics[[old]], function(t) {
            identical(t$topic, old) && !isTRUE(t$fixed_name) && !is.null(t$formals)
        }, logical(1L)))
        if (!donor) return(NULL)
        names <- c(old, new)
        root <- summary$package_root
        consumers <- unique(unlist(lapply(names, index$roxygen_inherit_uris), use.names = FALSE))
        in_scope <- function(uri) identical(uri, key) || (!is.null(root) && identical(index$package_root_for_uri(uri), root))
        if (any(vapply(consumers, in_scope, logical(1L))) || index$package_topics_pending(root)) {
            return(list(problem = "A current donor declaration is needed to verify documentation inheritance before renaming"))
        }
        return(NULL)
    }
    parsed <- document$parse_data
    data <- parsed$member_data
    records <- attr(data$type_hints, "topics", exact = TRUE)
    if (!length(records)) return(NULL)
    if (is.null(formal)) {
        local <- roxygen_document_topics(document)[[old]]
        affected <- Filter(function(t) identical(t$topic, old) && !isTRUE(t$fixed_name) && !is.null(t$formals), local)
        if (!length(affected)) return(NULL)
        record <- affected[[1L]]
    } else {
        row <- member_navigation_token(parsed, document$from_lsp_position(formal$range$start))
        s <- parsed$syntax_data
        if (!row || s$token[[row]] != "SYMBOL_FORMALS") return(NULL)
        old <- reference_symbol_names(s$text[[row]])
        if (identical(old, new)) return(NULL)
        owner <- s$parent_row[[row]]
        record <- records[[paste(s$line1[[owner]], s$col1[[owner]], sep = ":")]]
        if (is.null(record)) return(NULL)
    }
    idx <- workspace$index
    pkg <- data$document_package
    root <- if (isTRUE(idx$enabled)) idx$package_root_for_uri(document$uri)
    failure <- function(msg) list(problem = msg)
    if (!is.null(root) && idx$package_topics_pending(root)) return(failure("Package documentation is still being indexed"))
    if (is.null(root) && !is.null(pkg) && !isTRUE(idx$enabled)) {
        # Index-off package workspaces retain their R sources. A missing peer
        # could contain a directive that an edit to this topic would invalidate.
        paths <- list.files(dirname(path_from_uri(document$uri)), pattern = "[.][Rr]$", full.names = TRUE)
        scanned <- vapply(paths, path_to_uri, "")
    } else {
        scanned <- character()
    }
    here <- index_canonical_uri(document$uri)
    open <- if (length(scanned) || !is.null(root)) workspace_s4_open_uris(workspace, document$uri, workspace_document_uris(workspace, document$uri))
    overlay <- if (!is.null(root)) {
        keys <- unique(names(open))
        keys[vapply(keys, function(uri) identical(idx$package_root_for_uri(uri), root), logical(1L))]
    }
    cache <- new.env(parent = emptyenv())
    snapshot <- function(uri) {
        if (exists(uri, cache, inherits = FALSE)) return(cache[[uri]])
        if (sum(names(open) == uri) > 1L) return(NULL)
        summary <- if (!is.null(root)) idx$summaries$get(uri, NULL)
        aliases <- unique(c(if (identical(uri, here)) document$uri, unname(open[which(names(open) == uri)]), summary$roxygen_uri, uri))
        doc <- NULL
        for (alias in aliases) {
            doc <- workspace$documents$get(alias, NULL)
            if (!is.null(doc)) break
        }
        content <- NULL
        if (!is.null(doc) && !isTRUE(doc$is_open) && !identical(uri, here) && !is.null(summary)) {
            # A retained package document may still have its discarded editor
            # contents while the close/reload is being processed.
            content <- tryCatch(read_text_lines(path_from_uri(uri)), error = function(e) NULL)
            if (is.null(content) || !identical(get_content_hash(content), summary$content_hash)) return(NULL)
            doc <- NULL
        }
        if (!is.null(doc)) {
            if (is.null(roxygen_hint_document(workspace, doc$uri, doc))) return(NULL)
            pd <- doc$parse_data
            uses <- roxygen_topic_uses(pd$member_data$type_hints, doc$content,
                isTRUE(pd$parse_error) || length(pd$partial_incomplete_lines) > 0L, as.integer(pd$member_data$hint_comments))
            value <- list(uri = doc$uri, topics = roxygen_document_topics(doc), uses = uses, content = doc$content)
        } else if (!is.null(summary) && (!isFALSE(summary$cacheable) || !is.null(content))) {
            if (is.null(content)) content <- tryCatch(read_text_lines(path_from_uri(uri)), error = function(e) NULL)
            if (is.null(content) || !identical(get_content_hash(content), summary$content_hash)) return(NULL)
            value <- list(uri = uri, topics = summary$roxygen_topics, uses = summary$inherit_uses, content = content)
        } else {
            return(NULL)
        }
        cache[[uri]] <- value
        value
    }
    peers <- function(names, consumers) {
        found <- character()
        if (!is.null(root)) {
            lookup <- if (consumers) idx$roxygen_inherit_uris else idx$roxygen_topic_uris
            found <- unique(unlist(lapply(names, lookup), use.names = FALSE))
            found <- found[vapply(found, function(uri) identical(idx$package_root_for_uri(uri), root), logical(1L))]
        }
        unique(c(here, overlay, scanned, found))
    }
    lookup <- function(name) {
        rows <- list()
        for (uri in peers(name, FALSE)) {
            file <- snapshot(uri)
            if (is.null(file)) return(list(NULL))
            rows <- c(rows, lapply(file$topics[[name]], function(x) {
                x$uri <- uri
                x
            }))
        }
        rows
    }
    resolve <- function(name) {
        if (grepl("::", name, fixed = TRUE)) return(NULL)
        matches <- lookup(name)
        if (any(vapply(matches, is.null, logical(1L)))) return(NULL)
        owners <- Filter(function(t) identical(t$topic, name), matches)
        if (length(owners) != 1L) return(NULL)
        owner <- owners[[1L]]
        if (!identical(name, owner$page)) matches <- lookup(owner$page)
        if (!any(vapply(matches, is.null, logical(1L))) &&
                sum(vapply(matches, function(t) identical(t$page, owner$page), logical(1L))) == 1L) owner
    }
    if (!is.null(formal) && roxygen_inherits_params(record) && !old %in% record$documented) {
        may_inherit <- function(topic, name) {
            inherited <- roxygen_inherited_groups(topic, here, resolve)
            !inherited$complete || name %in% unlist(lapply(inherited$groups, `[[`, "names"), use.names = FALSE)
        }
        after <- record
        after$formals[after$formals == old] <- new
        if (may_inherit(record, old) || may_inherit(after, new)) {
            return(failure("Renaming this parameter may change inherited parameter documentation"))
        }
    }
    if (is.null(record$topic)) return(NULL)
    names <- if (is.null(formal)) c(old, new) else record$topic
    result <- list()
    checked <- FALSE
    for (uri in peers(names, TRUE)) {
        file <- snapshot(uri)
        if (is.null(file)) return(failure("A current package source is needed to verify documentation inheritance before renaming"))
        for (ref in intersect(names(file$uses), names)) {
            edges <- file$uses[[ref]]
            if (!is.null(formal)) {
                edges <- Filter(function(edge) !isFALSE(edge$params), edges)
                if (!length(edges)) next
            }
            if (!checked) {
                owner <- resolve(record$topic)
                if (is.null(owner) || !identical(owner$uri, here)) return(failure("An inheritance donor has ambiguous source documentation"))
                if (is.null(formal)) {
                    conflict <- lookup(new)
                    changes_target <- function(t) {
                        is.null(t) || identical(t$topic, new) || (!isTRUE(record$fixed_page) && identical(t$page, new))
                    }
                    if (any(vapply(conflict, changes_target, logical(1L)))) {
                        return(failure("The new name conflicts with another documentation topic or page"))
                    }
                    if (!grepl(roxygen_topic_name_pattern, new, perl = TRUE)) return(failure("The new name cannot be written in a roxygen inheritance directive"))
                }
                checked <- TRUE
            }
            if (is.null(formal) && !identical(ref, old)) {
                return(failure("The new name would capture an existing inheritance reference"))
            }
            for (edge in edges) {
                span <- edge$range
                if (!length(span)) return(failure("Incomplete or unsupported source prevents verifying an inheritance directive"))
                if (!is.null(formal)) {
                    spelling <- c(old, new, sub("^[.]", "", c(old, new)), paste0(".", c(old, new)))
                    terms <- strsplit(edge$selector, "[^[:alnum:]_.]+", perl = TRUE)[[1L]]
                    if (any(c(old, new) %in% terms)) return(failure("Renaming this parameter would invalidate an @inheritParams selector"))
                    if (!any(edge$needed %in% spelling) || !old %in% record$documented) next
                    available <- unlist(record$groups, use.names = FALSE)
                    selected <- roxygen_selected_params(available, edge$selector)
                    if (is.null(selected) || any(vapply(record$groups, function(group) old %in% group && any(group %in% selected), logical(1L)))) {
                        return(failure("Renaming this parameter would change inherited parameter documentation"))
                    }
                    next
                }
                line <- file$content[[span[[1L]] + 1L]]
                if (!identical(substr(line, span[[2L]] + 1L, span[[3L]]), old)) return(failure("The source range of an inheritance directive has changed"))
                loc <- location(file$uri, range(position(span[[1L]], code_point_to_unit(line, span[[2L]])),
                        position(span[[1L]], code_point_to_unit(line, span[[3L]]))))
                attr(loc, "roxygen_label") <- new
                result[[length(result) + 1L]] <- loc
            }
        }
    }
    list(locations = result)
}
