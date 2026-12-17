# Only an argument-free call on a named R6 generator has this shape.
package_r6_instance_generator <- function(expr) {
    if (!is.call(expr) || length(expr) != 1L) return(NULL)
    head <- expr[[1L]]
    if (member_head(head, "$") && length(head) == 3L && identical(head[[3L]], as.name("new")) &&
            is.symbol(head[[2L]])) as.character(head[[2L]])
}

# A direct top-level member read following its literal declaration already
# has an owner in this document. Adjacency excludes intervening mutation,
# source() and dynamic calls. The ordinary provider still resolves the member.
package_local_member <- function(workspace, document, cursor) {
    parsed <- document$parse_data
    if (!identical(cursor$accessor, "$") || !isTRUE(document$is_open) || document$is_rmarkdown ||
            is.null(parsed) || !identical(document$version, parsed$version) ||
            isTRUE(parsed$has_line_directive) || isTRUE(parsed$member_data$has_type_hints) ||
            isTRUE(attr(parsed$member_data$type_hints, "has_inheritance", exact = TRUE))) return(FALSE)
    row <- cursor$operator_row
    line <- document$line0(row)
    if (nchar(line, type = "bytes") > 4096L) return(FALSE)
    prefix <- trimws(substr(line, 1L, cursor$operator - 1L))
    instance <- endsWith(prefix, "$new()")
    name <- if (instance) substr(prefix, 1L, nchar(prefix) - 6L) else prefix
    if (!grepl("^[A-Za-z.][A-Za-z0-9_.]*$", name)) return(FALSE)

    items <- parsed$member_data$items
    i <- member_history_position(items, c(row, cursor$operator - 1L))
    if (!i) return(FALSE)
    if (isTRUE(parsed$parse_error)) {
        if (!identical(as.integer(parsed$partial_incomplete_lines), as.integer(row)) ||
                !document_tree_gap(document, row, TRUE)) return(FALSE)
    } else {
        if (i >= length(items)) return(FALSE)
        access <- items[[i + 1L]]$expr
        if (is.call(access) && !member_head(access, "$")) access <- access[[1L]]
        receiver <- if (instance) substitute(cls$new(), list(cls = as.name(name))) else as.name(name)
        if (!member_head(access, "$") || length(access) != 3L || !identical(access[[2L]], receiver)) return(FALSE)
    }
    prior <- items[[i]]$expr
    if (!(member_head(prior, "<-") || member_head(prior, "=")) || length(prior) != 3L ||
            !identical(prior[[2L]], as.name(name))) return(FALSE)
    rhs <- prior[[3L]]
    if (!is.call(rhs)) return(FALSE)
    if (!instance && (member_head(rhs, "list") || identical(rhs[[1L]], quote(base::list)))) {
        if (length(rhs) > 65L) return(FALSE)
        if (member_head(rhs, "list")) {
            index <- workspace$index
            if (!index$catalog_complete() || length(parsed$member_data$imports) ||
                    index$has_definition("list", document$uri)) return(FALSE)
            imported <- workspace$imported_objects$get("list", NULL)
            if (!is.null(imported) && !identical(imported, "base")) return(FALSE)
            root <- index$package_root_for_uri(document$uri)
            if (is.null(root)) return(FALSE)
            if (is.null(workspace$get_s3_package_imports(document$uri)) && length(index$package_source_uris(root)) > 256L) return(FALSE)
            # A peer attachment can mask base even before its namespace job
            # has finished. Accept only packages with known callable names.
            extra <- setdiff(s3_call_packages(workspace, document, c(row, cursor$operator)), startup_packages)
            if (length(extra) > 64L || (length(extra) && !is.function(workspace$s3_metadata$catalog))) return(FALSE)
            if (any(vapply(extra, function(pkg) {
                catalog <- workspace$s3_metadata$catalog(pkg)
                is.null(catalog) || !is.null(catalog$error) || !is.character(catalog$callables) ||
                    "list" %in% catalog$callables
            }, logical(1L)))) return(FALSE)
        }
        fields <- as.list(rhs)[-1L]
        if (!length(fields) || is.null(names(fields)) || any(!nzchar(names(fields))) || anyDuplicated(names(fields))) return(FALSE)
        return(all(vapply(fields, function(field) {
            !missing(field) && (is.atomic(field) || member_head(field, "function"))
        }, logical(1L))))
    }
    # Also support a directly constructed local instance bound on the
    # preceding line, with its class declaration just before that binding.
    generator <- if (!instance) package_r6_instance_generator(rhs)
    if (!is.null(generator)) {
        if (i < 2L) return(FALSE)
        name <- generator
        prior <- items[[i - 1L]]$expr
    }
    classes <- parsed$class_data$declarations
    if (length(classes) != 1L) return(FALSE)
    cls <- classes[[1L]]
    if (length(cls$children) > 64L || !identical(cls$name, name) || length(prior) != 3L) return(FALSE)
    value <- prior[[3L]]
    is.call(value) && length(value) <= 5L && all(lengths(as.list(value)[-1L]) <= 65L) &&
        catalog_r6_declaration(prior, cls)
}
