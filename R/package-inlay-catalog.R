# A generic call with an arbitrary factory/dispatch input can require a
# compacted body in a peer's S3 source summary. Restrict that path to atomic
# literals or an undecorated local formal (including ordinary field/subset
# reads of that formal). An annotated, rebound, or externally computed value
# keeps the existing full source preparation.
inlay_local_dispatch_input <- function(document, calls, id, peers) {
    parsed <- document$parse_data
    syntax <- parsed$syntax_data
    opening <- document$from_lsp_position(position(calls$opening_line[[id]], calls$opening_col[[id]]))
    token <- navigation_token(parsed, opening$row + 1L, opening$col + 1L, prefer_start = "'('")
    if (!token || syntax$token[[token]] != "'('") return(FALSE)
    call <- syntax_call_arguments(syntax, syntax$parent_row[[token]])
    if (!length(call$values) || names(call$values)[[1L]] != "" || calls$implicit_argument[[id]]) return(FALSE)
    # Match against the actual UseMethod dispatch formal (it may be named
    # or differ from the first declared parameter).
    generic <- get0(calls$name[[id]], baseenv(), mode = "function", inherits = FALSE)
    if (!is.function(generic) || is.primitive(generic)) return(FALSE)
    def <- formals(generic)
    descriptor <- s3_generic_descriptor(as.call(list(quote(`function`), def, body(generic))))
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
    if (length(syntax_query_rows(syntax, "select(r_node(.next_code=r_node('EQ_FORMALS')@eq),
        at=row(eq))", roots = formal)$at)) return(FALSE)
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

# Return the closed source owners needed by this viewport. NULL asks the
# normal loader to finish the whole package. Empty means the current parse,
# installed namespaces and already materialized owners suffice.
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
    if (!length(ids)) return(character())
    if (length(ids) > 128L || any(calls$member[ids]) || any(calls$named_bind[ids]) || any(calls$implicit_argument[ids])) return(NULL)
    if (isTRUE(lsp_settings$get("s3_dispatch")) &&
            (!is.function(workspace$s3_metadata$has) || !workspace$s3_metadata$has("base"))) return(NULL)
    root <- index$package_root_for_uri(document$uri)
    if (is.null(root)) return(NULL)
    uris <- as.character(index$package_source_uris(root))
    if (length(uris) > 512L) return(NULL)
    open <- workspace_s4_open_uris(workspace, document$uri, workspace_document_uris(workspace, document$uri))
    current <- lapply(uris, function(uri) {
        key <- unname(open[uri])
        doc <- workspace$documents$get(if (!is.na(key)) key else uri, NULL)
        if (!is.null(doc$parse_data) && identical(doc$version, doc$parse_data$version) &&
                identical(doc$content, doc$parsed_content)) doc
    })
    hidden <- uris[vapply(current, is.null, logical(1L))]
    # A peer that attaches packages can change the binding of an unqualified
    # callee when its resolution worker finishes (including Depends).
    if (any(is.na(calls$package[ids])) &&
            any(vapply(current, function(doc) length(doc$requested_packages$packages) > 0L, logical(1L)))) return(NULL)
    if (any(hidden %in% names(open))) return(NULL)
    peers <- lapply(hidden, function(uri) index$summaries$get(uri, NULL))
    # A simple source file may still attach a package with library()/require().
    # Its claims about ordinary names or dispatch cannot be answered by bare
    # declaration postings alone. Opaque effects require the existing gate.
    if (any(vapply(peers, function(p) {
        !isTRUE(p$cacheable) || isTRUE(p$parse_error) || is.null(p$s3$index) ||
            (!isTRUE(p$catalog_declarations) && !isTRUE(p$closed_catalog_admitted)) ||
            length(p$s3$index$imports) > 0L || length(p$s3$index$registrations) > 0L
    }, logical(1L)))) return(NULL)
    owners <- character()
    candidates <- if (isTRUE(lsp_settings$get("member_completion"))) inlay_symbol_candidates(workspace, document)
    for (i in ids) {
        name <- calls$name[[i]]
        pkg <- calls$package[[i]]
        if (is.na(pkg)) pkg <- NULL
        # Installed functions from other namespaces may themselves be class
        # constructors. Defer to full context until their identity is known.
        if (!is.null(pkg) && pkg != "base") return(NULL)
        source <- if (is.null(pkg)) package_named_sources(index, document, name, function_only = FALSE)
        if (length(source) > 1L) return(NULL)
        generic <- isTRUE(lsp_settings$get("s3_dispatch")) && (!is.null(parsed$member_data$s3$functions[[name]]) ||
                name %in% parsed$member_data$s3$aliases || workspace$s3_metadata$may_dispatch(name))
        if (!is.null(candidates) && !identical(candidates(name, pkg, calls$line[[i]], FALSE, ordinary = !generic), FALSE)) {
            return(NULL)
        }
        if (length(source)) {
            s <- index$summaries$get(source[[1L]], NULL)
            if (!is.function(s$functions[[name]]) || !is.null(s$s3$index$functions[[name]]) ||
                    name %in% s$s3$index$aliases || generic) return(NULL)
            owners <- union(owners, source)
        } else {
            if (is.null(pkg) && !identical(workspace$guess_namespace(name, isf = TRUE, uri = document$uri), "base")) return(NULL)
            if (!exists(name, baseenv(), mode = "function", inherits = FALSE)) return(NULL)
            if (generic) {
                ns <- s3_namespace_snapshot(root, workspace)
                if (!isTRUE(ns$valid) || any(vapply(ns$records, function(x) identical(x$generic, name), logical(1L))) ||
                        !is.null(parsed$member_data$s3$functions[[name]]) || name %in% parsed$member_data$s3$aliases ||
                        any(vapply(peers, function(p) any(startsWith(as.character(names(p$definitions)), paste0(name, "."))), logical(1L))) ||
                        !inlay_local_dispatch_input(document, calls, i, peers)) return(NULL)
            }
        }
    }
    owners
}
