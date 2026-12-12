# Store native adapter details behind a process-local handle. Both public
# adapters and the concrete provider views use the same compiler and VM.
syntax_query_handle <- function(value, type) {
    handle <- list2env(list(value = value), parent = emptyenv())
    class(handle) <- type
    lockEnvironment(handle, bindings = TRUE)
    handle
}

#' Query R source with portable patterns (experimental)
#'
#' Packages can use this experimental API to recognize source constructs and
#' locate their spelling without loading the package being analyzed. Compile a
#' portable pattern once and run it on either parser's snapshot. The pattern
#' language and its projection can change in future versions.
#'
#' @param text One portable query string. The grammar is installed in
#'   `system.file("syntax-query.md", package = "languageserver")`.
#' @param source Character vector of source lines or a single source string
#'   with LF line endings. Vector elements are joined with LF.
#' @param parser Parser used to construct the portable snapshot.
#' @param plan An opaque plan returned by `syntax_query_compile()`.
#' @param index An opaque snapshot returned by `syntax_query_index()`.
#' @param params Named list of scalar values for `param("name")` predicates.
#' @param budget Maximum native work units. Exhaustion discards partial matches.
#' @return `syntax_query_compile()` returns a reusable plan.
#'   `syntax_query_index()` returns a process-local snapshot handle.
#'   `syntax_query_run()` returns a list with `status` and a data frame of
#'   projected `rows`. A `"complete"` result can contain zero rows.
#'   `"unavailable"` and `"budget"` return zero rows and a diagnostic `reason`.
#' @details For valid R code in the supported subset accepted by both
#'   adapters, portable results use the same node kinds, roles and source
#'   coordinates. A snapshot uses the chosen parser's own acceptance rules.
#'   Querying malformed code can therefore give different statuses.
#'
#'   Rows follow matching roots in source-tree preorder and then captured
#'   nodes in preorder. Capture IDs belong to a single snapshot. Source spans
#'   start at zero and exclude the end byte in the UTF-8 source.
#'   Keep query text and source to rebuild handles in another session.
#' @examples
#' # Locate string column selectors in pl$col(...) calls.
#' rule <- syntax_query_compile("select(call(
#'     callee=member('$', receiver=identifier('pl'), name=identifier('col')),
#'     argument=argument(value=string()@column)),
#'     spelling=text(column), first=start(column), last=end(column))")
#' index <- syntax_query_index('pl$col("cost")')
#' syntax_query_run(rule, index)$rows
#' @export
syntax_query_compile <- function(text) {
    plan <- syntax_query_plan(text)
    if (identical(plan$profile, "concrete")) stop("Expected a portable syntax query")
    syntax_query_handle(plan, "languageserver_query_plan")
}

#' @rdname syntax_query_compile
#' @export
syntax_query_index <- function(source, parser = c("r", "tree-sitter")) {
    if (!is.character(source) || anyNA(source)) stop("Expected character source text without missing values")
    snapshot <- syntax_query_snapshot(source, parser = match.arg(parser))
    syntax_query_handle(snapshot, "languageserver_query_index")
}

#' @rdname syntax_query_compile
#' @export
syntax_query_run <- function(plan, index, params = list(), budget = 1e6L) {
    if (!inherits(plan, "languageserver_query_plan")) stop("Expected a plan from syntax_query_compile()")
    if (!inherits(index, "languageserver_query_index")) stop("Expected an index from syntax_query_index()")
    syntax_query_execute(plan$value, index$value, params, budget)
}
