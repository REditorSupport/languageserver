# Compile an anchored two-column query once. A projection of the direct
# child relation can copy the packed adjacency slices into the result
# columns. Richer queries use the shared matcher without this lowering.
syntax_query_pairs_reader <- function(text) {
    plan <- syntax_query_plan(text)
    parent <- plan$root
    child <- parent$edges[[".child"]]
    general <- function(syntax, roots) {
        result <- syntax_query_execute(plan, syntax_query_for_rows(syntax), roots = roots, budget = 1e9)
        if (identical(result$status, "complete")) result$rows
    }
    plain <- function(pattern) {
        identical(pattern$op, "r_node") && !length(pattern$raw) &&
            !length(pattern$tokens) && !isTRUE(pattern$negative) && length(pattern$bind) == 1L
    }
    if (plain(parent) && identical(names(parent$edges), ".child") && plain(child) &&
            !length(child$edges) && !nrow(plan$vm$tests) && !is.null(plan$render) &&
            nrow(plan$render) == 2L && all(plan$render[, 2L] == 8L)) {
        captures <- parent$captures[plan$vm$projection[plan$render[, 1L]]]
        ord <- match(captures, c(parent$bind, child$bind))
        if (identical(sort(ord), 1:2)) return(function(syntax, roots) {
            if (is.null(roots)) return(general(syntax, roots))
            pair <- .Call("ls_query_child_pairs", syntax$child_start, syntax$child_end, syntax$children,
                syntax$order_rank, as.integer(roots), PACKAGE = "languageserver")
            if (is.null(pair)) return(NULL)
            structure(stats::setNames(pair[ord], plan$columns), class = "data.frame",
                row.names = .set_row_names(length(pair[[1L]])))
        })
    }
    general
}

syntax_direct_parts <- syntax_query_pairs_reader(
    "select(r_node(.child=r_node()@child)@parent, parent=row(parent), child=row(child))")
