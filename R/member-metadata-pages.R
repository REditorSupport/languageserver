# Analysis usually reads individual definitions and private roots. Store large
# named maps in independent compressed pages; catalog-only and small packages
# retain the original representation. All stored data is inert R syntax.
member_metadata_catalog_fields <- c("package", "identity", "generation", "roots", "exports", "namespace_exports",
    "namespace_roots", "classes", "class_scope", "symbol_scope", "s4_classes", "s4_dependencies",
    "s7_dependencies", "s7_capabilities", "dataset_only", "namespace_attempted", "bounded_s7_exports",
    "error", "preparation_error", "subset_registry", "subset_registry_complete")

member_pack_records <- function(records) {
    n <- length(records)
    keys <- names(records)
    if (typeof(records) != "list" || !n || length(keys) != n || !identical(names(attributes(records)), "names") ||
            anyNA(keys) || any(!nzchar(keys)) || anyDuplicated(keys)) return(NULL)
    if (n < 64L && as.numeric(utils::object.size(records)) < 256 * 1024) return(NULL)
    pages <- lapply(seq.int(1L, n, by = 32L), function(begin) {
        part <- unname(records[seq.int(begin, min(begin + 31L, n))])
        memCompress(serialize(part, NULL, xdr = FALSE), "gzip")
    })
    list(slots = stats::setNames(as.list(seq_len(n)), keys), pages = pages)
}

member_metadata_storage <- function(snapshot, catalog, revision) {
    maps <- Filter(Negate(is.null), lapply(snapshot[intersect(c("definitions", "package_roots"), names(snapshot))], member_pack_records))
    fields <- names(snapshot)
    if (length(maps)) snapshot <- snapshot[setdiff(fields, c(member_metadata_catalog_fields, names(maps)))]
    list(catalog = catalog, fields = fields, maps = maps, revision = revision,
        compressed = memCompress(serialize(snapshot, NULL, xdr = FALSE), "gzip"))
}

member_page_values <- function(page) unserialize(memDecompress(page, "gzip"))

# The view's ordinary list slots provide names, length and native named lookup.
# Pages and the decoder belong to this generation, including if the workspace
# replaces a package while a request still holds its old view.
member_record_view <- function(table, read_page) {
    structure(table$slots, class = "member_metadata_records", pages = table$pages, read_page = read_page)
}

member_record_at <- function(x, slot) {
    if (is.null(slot)) return(NULL)
    page <- 1L + (slot - 1L) %/% 32L
    read <- attr(x, "read_page", exact = TRUE)
    read(page, attr(x, "pages", exact = TRUE)[[page]])[[1L + (slot - 1L) %% 32L]]
}

#' @export
`[[.member_metadata_records` <- function(x, i, ..., exact = TRUE) {
    if (length(i) > 1L) return(x[[i[[1L]], exact = exact]][[i[-1L], exact = exact]])
    member_record_at(x, .subset2(x, i, exact = exact))
}

#' @export
`$.member_metadata_records` <- function(x, name) x[[name, exact = FALSE]]

#' @export
`[.member_metadata_records` <- function(x, i, ...) {
    if (missing(i)) return(member_record_values(x))
    slots <- .subset(x, i)
    if (!length(slots)) return(slots)
    # Decode each selected page once even for a large, non-contiguous subset.
    result <- vector("list", length(slots))
    names(result) <- names(slots)
    present <- which(lengths(slots) != 0L)
    ids <- unlist(slots[present], use.names = FALSE)
    read <- attr(x, "read_page", exact = TRUE)
    pages <- attr(x, "pages", exact = TRUE)
    for (group in split(seq_along(ids), 1L + (ids - 1L) %/% 32L)) {
        page <- 1L + (ids[[group[[1L]]]] - 1L) %/% 32L
        result[present[group]] <- read(page, pages[[page]])[1L + (ids[group] - 1L) %% 32L]
    }
    result
}

# Mutable lexical environments and the public full-index API require actual
# values. The analysis view otherwise reads individual records on demand.
member_record_values <- function(x) {
    if (!inherits(x, "member_metadata_records")) return(x)
    read <- attr(x, "read_page", exact = TRUE)
    pages <- attr(x, "pages", exact = TRUE)
    result <- do.call(c, lapply(seq_along(pages), function(i) read(i, pages[[i]])))
    stats::setNames(result, names(x))
}

#' @export
as.list.member_metadata_records <- function(x, ...) member_record_values(x)
