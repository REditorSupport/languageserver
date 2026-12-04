# R's S3 view retains expression objects. A plain data or positional-call assignment is fully
# represented by the native collector; other ordinary files need expressions
# and srcrefs, but the workspace does not need their full R token table.
index_tree_parse <- function(content, records) {
    targets <- records[[1L]]
    spans <- records[[2L]]
    expressions <- records[[3L]]
    if (is.null(expressions)) {
        old <- options(keep.parse.data = FALSE)
        on.exit(options(old))
        expressions <- tryCatch(parse(text = content, srcfile = srcfilecopy("<text>", content),
            keep.source = TRUE), error = function(e) NULL)
        if (!.Call("ls_source_index_agrees", expressions, targets, spans, PACKAGE = "languageserver")) return(NULL)
    }

    # Direct Tree-sitter assignments have no computed targets, registrations
    # or function declarations. Group their chronological S3 records by
    # interned target once, sharing the physical positions with the items.
    keys <- if (!is.null(records[[3L]])) unique(targets)
    groups <- if (length(keys)) match(targets, keys)
    projected <- .Call("ls_source_index_items", expressions, spans, groups, PACKAGE = "languageserver")
    binding_index <- if (length(keys)) {
        histories <- list2env(stats::setNames(projected[[2L]], keys), parent = emptyenv(), hash = TRUE, size = 29L)
        list(histories = as.list(histories, all.names = TRUE), functions = list(), imports = list(),
            registrations = list(), aliases = unique(targets[projected[[3L]]]))
    }
    binding <- which(!is.na(targets))
    # Last assignments win while the first occurrence fixes result order.
    last_assignment <- function(ids) {
        ids <- rev(ids)
        ids[match(unique(rev(targets[ids])), targets[ids])]
    }
    ids <- last_assignment(binding)
    definitions <- lapply(ids, function(i) {
        list(name = targets[[i]], type = get_expr_type(expressions[[i]][[3L]]),
            range = range(position(as.double(spans[1L, i]), spans[2L, i]),
                position(as.double(spans[3L, i]), spans[4L, i])))
    })
    if (length(ids)) names(definitions) <- targets[ids]
    # Only a final function definition keeps a formals entry. Function order
    # follows first function assignments, independently of other bindings.
    fun_ids <- if (is.null(records[[3L]])) binding[vapply(binding,
        function(i) member_head(expressions[[i]][[3L]], "function"), logical(1L))] else integer()
    functions <- list()
    if (length(fun_ids)) {
        ids <- last_assignment(fun_ids)
        ids <- ids[vapply(definitions[targets[ids]], function(d) identical(d$type, "function"), logical(1L))]
        functions <- lapply(ids, function(i) {
            fun <- null_function
            formals(fun) <- expressions[[i]][[3L]][[2L]]
            utils::removeSource(fun)
        })
        names(functions) <- targets[ids]
    }
    catalog <- if (length(keys)) projected[[4L]] else catalog_declaration_file(expressions)
    list(definitions = definitions, functions = functions, s4_declarations = list(),
        catalog_declarations = catalog,
        reference_names = if (catalog) index_reference_names(expressions, content),
        source_specs = index_source_specs(expressions), reference_tags = index_reference_tags(expressions),
        member_data = list(items = projected[[1L]], binding_index = binding_index))
}
