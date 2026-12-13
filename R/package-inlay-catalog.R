# A generic call with an arbitrary factory/dispatch input can require a
# compacted body in a peer's S3 source summary. Restrict that path to atomic
# literals or an undecorated local formal (including ordinary field/subset
# reads of that formal). An annotated, rebound, or externally computed value
# keeps the existing full source preparation.
inlay_local_dispatch_input <- function(document, calls, id, peers, descriptor, def) {
    parsed <- document$parse_data
    syntax <- parsed$syntax_data
    opening <- document$from_lsp_position(position(calls$opening_line[[id]], calls$opening_col[[id]]))
    token <- navigation_token(parsed, opening$row + 1L, opening$col + 1L, prefer_start = "'('")
    if (!token || syntax$token[[token]] != "'('") return(FALSE)
    call <- syntax_call_arguments(syntax, syntax$parent_row[[token]])
    if (!length(call$values) || names(call$values)[[1L]] != "" || calls$implicit_argument[[id]]) return(FALSE)
    # Match against the actual UseMethod dispatch formal (it may be named
    # or differ from the first declared parameter).
    if (is.null(descriptor) || !identical(descriptor$name, calls$name[[id]])) return(FALSE)
    matched <- s3_match_arguments(def, as.list(call$values))
    dispatch <- match(descriptor$formal, names(def))
    if (is.na(dispatch) || !identical(which(unname(matched) == dispatch), 1L)) return(FALSE)
    value <- call$values[[1L]]
    if (!value) return(FALSE)
    leaf <- class_literal_row(syntax, value)
    if (leaf) return(TRUE)
    leaves <- refactor_leaves(syntax, value)
    kinds <- syntax$token[leaves]
    if (!length(kinds) || kinds[1L] != "SYMBOL" ||
            !all(kinds %in% c("SYMBOL", "NUM_CONST", "STR_CONST", "'$'", "'['", "']'", "LBB", "','"))) return(FALSE)
    ref <- parsed$reference_index
    target <- syntax$text[[leaves[[1L]]]]
    pos <- function(row) list(row = syntax$line1[[row]] - 1L, col = syntax$col1[[row]] - 1L)
    i <- reference_index_at(ref, pos(leaves[[1L]]), target)
    if (!i || !identical(ref$definition_kind[[i]], "formal")) return(FALSE)
    decl <- reference_indices(ref, target, ref$definition_key[[i]])
    decl <- decl[ref$is_definition[decl]]
    if (length(decl) != 1L) return(FALSE)
    formal <- navigation_token(parsed, ref$line[[decl]] + 1L, ref$code_point_col[[decl]] + 1L, prefer_start = TRUE)
    if (!formal || syntax$token[[formal]] != "SYMBOL_FORMALS") return(FALSE)
    default <- syntax_query_rows(syntax, "select(r_node(.next_code=r_node('EQ_FORMALS')@eq),
        at=row(eq))", roots = formal)
    if (is.null(default) || length(default$at)) return(FALSE)
    fn <- syntax$parent_row[[formal]]
    if (syntax$line2[[fn]] - syntax$line1[[fn]] > 128L) return(FALSE)
    # Exclude a rebinding or side-effecting write in the enclosing function.
    # A different function elsewhere in the file can reuse the same name.
    nav <- parsed$navigation_data
    writes <- nav$name[nav$by_name[[target]]]
    if (any(syntax$order_rank[writes] >= syntax$order_rank[[fn]] &
                syntax$order_rank[writes] < syntax$order_rank[[token]])) return(FALSE)
    hints <- parsed$member_data$type_hints[[paste(syntax$line1[[fn]], syntax$col1[[fn]], sep = ":")]]
    if (!is.null(hints)) return(FALSE)
    # Only the base of the field/subset chain determines its class.
    # Other operands may include index vectors but may not introduce calls,
    # rebind the receiver, or overload the extraction operators.
    fn_rows <- refactor_leaves(syntax, fn)
    indirect <- syntax$text[fn_rows[syntax$token[fn_rows] == "SYMBOL_FUNCTION_CALL"]]
    if (any(indirect %in% c("assign", "delayedAssign", "makeActiveBinding", "rm", "remove",
                "load", "eval", "evalq", "source", "sys.source"))) return(FALSE)
    write_ops <- c("LEFT_ASSIGN", "RIGHT_ASSIGN", "EQ_ASSIGN")
    writes <- fn_rows[syntax$token[fn_rows] %in% write_ops & syntax$order_rank[fn_rows] < syntax$order_rank[[token]]]
    for (op in writes) {
        sides <- syntax_children(syntax, syntax$parent_row[[op]])
        sides <- sides[syntax$token[sides] != "COMMENT"]
        at <- match(op, sides)
        side <- if (syntax$token[[op]] == "RIGHT_ASSIGN") at + 1L else at - 1L
        if (side < 1L || side > length(sides) || target %in% syntax$text[refactor_leaves(syntax, sides[[side]])]) return(FALSE)
    }
    operators <- intersect(syntax$text[leaves], c("$", "[", "[["))
    !any(vapply(c(list(parsed), peers), function(p) any(operators %in% names(p$definitions)), logical(1L)))
}

# A member call can reuse the same local receiver or unique indexed R6
# owner that signature help and navigation use.
inlay_member_sources <- function(workspace, document, calls, i) {
    opening <- document$from_lsp_position(position(calls$opening_line[[i]], calls$opening_col[[i]]))
    point <- list(row = opening$row, col = opening$col + 1L)
    location <- member_call_location(document, point)
    if (is.null(location$cursor)) return(NULL)
    if (package_local_member(workspace, document, location$cursor)) return(character())
    index <- workspace$index
    at <- document$to_lsp_position(location$point$row, location$point$col)
    r6 <- package_r6_member_candidate(index, document, at, call = TRUE)
    if (!is.null(r6)) return(r6)
    # A named list of literal functions in a peer has the same member
    # formals after loading its owner. Check the receiver and the binding
    # history so an alias, mutation or rebinding takes the general path.
    cursor <- location$cursor
    if (!identical(cursor$accessor, "$")) return(NULL)
    parsed <- document$parse_data
    point <- navigation_token(parsed, cursor$operator_row + 1L, cursor$operator, prefer_start = "'$'")
    if (!point) return(NULL)
    syntax <- parsed$syntax_data
    receiver <- syntax_query_rows(syntax, "select(r_node(\"'$'\", .prev_code=r_node('expr',
        .child=r_node('SYMBOL', .prev=absent(r_node()), .next=absent(r_node()))@name)), name=text(name))", roots = point)
    if (NROW(receiver) != 1L) return(NULL)
    name <- reference_symbol_names(receiver$name)
    data <- parsed$member_data
    if (length(data$bindings[[name]]) || length(data$sources) ||
            isTRUE(data$has_type_hints) || index$has_definition("$", document$uri)) return(NULL)
    if (length(data$effects)) {
        context <- member_context_index(workspace, document$uri, document, c(cursor$operator_row, cursor$operator - 1L), referenced = name)
        if (length(context$registration_rules)) return(NULL)
    }
    owners <- package_named_sources(index, document, name, function_only = FALSE)
    if (length(owners) != 1L) return(NULL)
    summary <- index$summaries$get(owners[[1L]], NULL)
    doc <- package_open_alias(workspace, owners[[1L]])
    source <- if (is.null(doc)) summary$s3 else s3_source_view(doc)
    history <- source$index$histories[[name]]
    if (length(history) != 1L || !identical(history[[1L]]$kind, "binding")) return(NULL)
    expr <- source$items[[history[[1L]]$item]]$expr
    if (length(expr) != 3L || !identical(expr[[2L]], as.name(name))) return(NULL)
    rhs <- expr[[3L]]
    if (!is.call(rhs) || !(identical(rhs[[1L]], quote(base::list)) ||
                (member_head(rhs, "list") && !index$has_definition("list", document$uri) &&
                        identical(workspace$guess_namespace("list", isf = TRUE, uri = document$uri), "base")))) return(NULL)
    fields <- as.list(rhs)[-1L]
    if (is.null(names(fields)) || any(!nzchar(names(fields))) || anyDuplicated(names(fields)) ||
            !all(vapply(fields, function(x) !missing(x) && (is.atomic(x) || member_head(x, "function")), logical(1L)))) return(NULL)
    owners
}

# Return the closed source owners needed by this viewport. A provisional set
# must be reclassified after its parses and metadata finish. NULL asks the
# normal loader for complete context when the dependencies are ambiguous.
inlay_package_sources <- function(workspace, document, area) {
    index <- workspace$index
    parsed <- document$parse_data
    if (is.null(area) || !isTRUE(document$is_open) || document$is_rmarkdown || is.null(parsed$range_data) ||
            isTRUE(index$truncated) || isTRUE(parsed$parse_error) || isTRUE(parsed$inlay_hint_incomplete) ||
            !identical(document$version, parsed$version) || !identical(document$content, document$parsed_content)) return(NULL)
    data <- parsed$range_data
    args <- data$arguments
    calls <- data$calls
    visible <- inlay_visible_arguments(data, area)
    ids <- unique(args$call[visible[args$present[visible] & is.na(args$name[visible])]])
    minimum <- inlay_minimum_arguments()
    ids <- ids[vapply(ids, function(i) {
        group <- seq.int(calls$first_argument[[i]], calls$last_argument[[i]])
        sum(args$present[group]) + calls$implicit_argument[[i]] >= minimum
    }, logical(1L))]
    member <- isTRUE(lsp_settings$get("member_completion"))
    if (!member) ids <- ids[!calls$member[ids]]
    if (!length(ids)) return(character())
    dispatch <- isTRUE(lsp_settings$get("s3_dispatch"))
    if (dispatch && (!is.function(workspace$s3_metadata$has) || !workspace$s3_metadata$has("base"))) return(NULL)
    root <- index$package_root_for_uri(document$uri)
    if (is.null(root)) return(NULL)
    uris <- as.character(index$package_source_uris(root))
    open <- workspace_s4_open_uris(workspace, document$uri, workspace_document_uris(workspace, document$uri))
    current <- lapply(uris, function(uri) {
        key <- unname(open[uri])
        doc <- workspace$documents$get(if (!is.na(key)) key else uri, NULL)
        if (!is.null(doc$parse_data) && identical(doc$version, doc$parse_data$version) &&
                identical(doc$content, doc$parsed_content)) doc
    })
    hidden <- uris[vapply(current, is.null, logical(1L))]
    peers <- lapply(hidden, function(uri) index$summaries$get(uri, NULL))
    # Open overlays may be mid-parse. A file with an effect or attachment
    # that the catalog cannot describe needs its own parse and metadata.
    # Neither condition makes the other, certified declarations dependencies.
    uncertain <- hidden %in% names(open) | vapply(peers, function(p) {
        !isTRUE(p$cacheable) || isTRUE(p$parse_error) || is.null(p$s3$index) ||
            (!isTRUE(p$catalog_declarations) && !isTRUE(p$closed_catalog_admitted)) ||
            length(p$s3$index$imports) > 0L || length(p$s3$index$registrations) > 0L
    }, logical(1L))
    if (any(uncertain)) {
        # A failed peer is already settled. Keep classifying the remaining
        # calls so their available source owners can still be prepared.
        needed <- setdiff(hidden[uncertain], index$failed_parse_uris())
        if (length(needed)) return(structure(needed, recheck = TRUE))
    }
    # The resolution worker for a known attachment may still change which
    # function an unqualified call means. The scheduler reclassifies after
    # waiting on these sources' metadata.
    owners <- character()
    if (any(is.na(calls$package[ids]))) {
        owners <- vapply(Filter(function(doc) length(doc$requested_packages$packages) > 0L, current), `[[`, "", "uri")
    }
    candidates <- if (member) inlay_symbol_candidates(workspace, document)
    named_bind <- member && any(calls$named_bind[ids]) && inlay_s7_bind_possible(workspace, document)
    for (i in ids) {
        if (isTRUE(calls$member[[i]])) {
            source <- inlay_member_sources(workspace, document, calls, i)
            if (is.null(source)) return(NULL)
            owners <- union(owners, source)
            next
        }
        name <- calls$name[[i]]
        pkg <- calls$package[[i]]
        if (is.na(pkg)) pkg <- NULL
        source <- if (is.null(pkg)) package_named_sources(index, document, name, function_only = FALSE)
        if (length(source) > 1L) return(NULL)
        generic <- dispatch && (!is.null(parsed$member_data$s3$functions[[name]]) ||
                (is.null(pkg) && name %in% parsed$member_data$s3$aliases) || workspace$s3_metadata$may_dispatch(name))
        bound <- named_bind && isTRUE(calls$named_bind[[i]])
        if (!is.null(candidates) && !identical(candidates(name, pkg, calls$line[[i]], bound, ordinary = !generic), FALSE)) {
            return(NULL)
        }
        if (length(source)) {
            s <- index$summaries$get(source[[1L]], NULL)
            if (!is.function(s$functions[[name]]) || !is.null(s$s3$index$functions[[name]]) ||
                    name %in% s$s3$index$aliases || generic) return(NULL)
            owners <- union(owners, source)
        } else if (generic) {
            owner <- if (is.null(pkg)) workspace$guess_namespace(name, isf = TRUE, uri = document$uri) else pkg
            if (is.null(owner) || identical(owner, WORKSPACE) || !workspace$s3_metadata$has(owner)) return(NULL)
            info <- workspace$s3_metadata$get(owner)$functions[[name]]
            ns <- s3_namespace_snapshot(root, workspace)
            if (!isTRUE(ns$valid) || any(vapply(ns$records, function(x) identical(x$generic, name), logical(1L))) ||
                    !is.null(parsed$member_data$s3$functions[[name]]) || name %in% parsed$member_data$s3$aliases ||
                    any(vapply(peers, function(p) any(startsWith(as.character(names(p$definitions)), paste0(name, "."))), logical(1L))) ||
                    !inlay_local_dispatch_input(document, calls, i, peers, info$generic, info$formals)) return(NULL)
        }
        # For an ordinary call the provider reads the formals by callee name.
        # The catalog excludes a hidden workspace definition or attachment.
        # This covers installed functions, local functions and unknown names
        # alike, including a piped call's implicit first argument.
    }
    owners
}
