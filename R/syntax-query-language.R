# The language-object view retains R's parsed/desugared expressions. Row IDs
# select original calls for formal matching, inference and source attributes.
# Nothing in the process-local view is serialized into the workspace summary.
syntax_language_index <- function(expr) {
    out <- .Call("ls_query_language_rows", expr, PACKAGE = "languageserver")
    list(status = "complete", concrete = out[[1L]], objects = out[[2L]], tags = out[[3L]])
}

syntax_language_rows <- function(index, query) {
    syntax_query_execute(syntax_query_plan(query), index, budget = .Machine$double.xmax)$rows
}

# Lower a single capture with optional strict ancestor exclusion to a
# streaming native plan. Joins and predicates use the ordinary indexed VM.
# The source query has the same meaning with either execution plan.
syntax_language_select <- local({
    scans <- new.env(hash = TRUE, parent = emptyenv())
    function(expr, text) {
        scan <- scans[[text]]
        if (is.null(scan)) {
            p <- syntax_query_plan(text)
            root <- p$root
            edge <- root$edges
            prop <- unname(p$render[, 2L])
            simple <- identical(root$op, "r_node") && length(root$captures) == 1L &&
                identical(root$bind, root$captures) && !nrow(p$vm$tests) && length(prop) == 1L && prop %in% c(3L, 8L)
            prune <- edge[[".ancestor"]]
            if (length(edge)) {
                simple <- simple && length(edge) == 1L && isTRUE(prune$negative) &&
                    identical(prune$op, "r_node") && !length(prune$edges)
            }
            scan <- if (simple) list(steps = list(root$tokens, root$raw, prune$tokens, prune$raw,
                    length(edge) != 0L), spelling = prop == 3L) else list(plan = p)
            if (length(scans) >= 128L) rm(list = ls(scans, all.names = TRUE), envir = scans)
            scans[[text]] <- scan
        }
        if (is.null(scan$plan)) {
            return(.Call("ls_query_language_scan", expr, scan$steps, scan$spelling, PACKAGE = "languageserver"))
        }
        index <- syntax_language_index(expr)
        hits <- syntax_query_execute(scan$plan, index, budget = .Machine$double.xmax)$rows[[1L]]
        if (scan$plan$render[1L, 2L] == 3L) hits else index$objects[hits]
    }
})

# The unary plan prunes formals before traversing their defaults. Namespace
# identity is established against the original call, including a quoted
# export supplied as character data instead of a symbol.
index_source_calls <- function(expr) {
    calls <- syntax_language_select(expr, "
        select(r_node(c('call','qualified_call'), .text=c('source','sys.source'),
            .ancestor=absent(r_node('pairlist')))@site, site=row(site))")
    Filter(function(call) {
        head <- call[[1L]]
        is.symbol(head) || (identical(head[[1L]], quote(`::`)) &&
            identical(head[[2L]], quote(base)) && is.symbol(head[[3L]]))
    }, calls)
}

member_accessor_calls <- function(index) {
    rows <- syntax_language_rows(index, "
        select(r_node(c('call','qualified_call'), .text=c('registerS3method','method','method<-'),
            .ancestor=absent(r_node('pairlist')))@site, site=row(site))")
    index$objects[rows$site]
}

# Rooted projection: source indexing can select direct statements without
# materializing thousands of descendants inside their function bodies.
syntax_language_roots <- local({
    scans <- new.env(hash = TRUE, parent = emptyenv())
    function(expr, text) {
        scan <- scans[[text]]
        if (is.null(scan)) {
            p <- syntax_query_plan(text)
            root <- p$root
            child <- root$edges[[".child"]]
            valid <- identical(root$op, "r_node") && identical(root$tokens, "expression") &&
                length(root$raw) == 0L && length(root$edges) == 1L && !length(root$bind) &&
                identical(child$op, "r_node") && !length(child$edges) && !isTRUE(child$negative) &&
                length(child$bind) == 1L && !nrow(p$vm$tests) && all(p$render[, 1L] == 1L) &&
                identical(unname(p$render[, 2L]), c(6L, 3L))
            scan <- if (valid) list(steps = list(child$tokens, child$raw), columns = p$columns) else list(plan = p)
            if (length(scans) >= 128L) rm(list = ls(scans, all.names = TRUE), envir = scans)
            scans[[text]] <- scan
        }
        if (!is.null(scan$plan)) return(syntax_query_execute(scan$plan, syntax_language_index(expr))$rows)
        result <- .Call("ls_query_language_roots", expr, scan$steps, PACKAGE = "languageserver")
        structure(stats::setNames(result, scan$columns), class = "data.frame",
            row.names = .set_row_names(length(result[[1L]])))
    }
})
