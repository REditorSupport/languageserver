# Author patterns run once per immutable syntax generation. A match provides
# source operands; it never establishes a callee's package or receiver type.
spec_rule_query_plan <- function(rule) {
    plan <- syntax_query_compile(rule$syntax)$value
    projection <- as.character(plan$root$captures[plan$vm$projection])
    if (!identical(plan$columns[[1L]], "site") || !identical(projection, unname(plan$columns)) ||
            length(projection) > 8L || !is.null(plan$render) || !"site" %in% plan$root$bind ||
            length(plan$vm$params)) {
        stop(rule$id, ": syntax must project its root @site first, followed by at most seven named node IDs, without parameters.",
            call. = FALSE)
    }
    plan
}

spec_rule_projection <- function(rule, tree) {
    if (is.null(tree) || !identical(tree$index$status, "complete")) return(NULL)
    text <- rule$syntax
    cache <- tree$matches
    if (exists(text, cache, inherits = FALSE)) return(cache[[text]])
    if (length(cache) >= 32L) return(NULL)
    answer <- syntax_query_execute(rule$query_plan, tree$index, budget = 250000L)
    result <- NULL
    if (identical(answer$status, "complete") && nrow(answer$rows) <= 8192L &&
            nrow(answer$rows) * ncol(answer$rows) <= 32768L) {
        # Match table indices are snapshot-local. A sorted vector indexes
        # occurrences without allocating a separate hash binding per site.
        rows <- as.data.frame(lapply(answer$rows, function(id) tree$rows[id]))
        # An unmappable synthetic node cannot be used as an R source operand.
        # An event maps to at most one operand tuple. Additional witnesses for
        # the same tuple are equivalent; distinct tuples make that site unknown.
        rows <- unique(rows)
        sites <- rows$site
        usable <- Reduce(`&`, lapply(rows, function(ids) !is.na(ids) & ids > 0L))
        ambiguous <- duplicated(sites) | duplicated(sites, fromLast = TRUE)
        keep <- which(!is.na(sites) & sites > 0L & !duplicated(sites))
        keep <- keep[order(sites[keep])]
        offsets <- keep
        offsets[!usable[keep] | ambiguous[keep]] <- NA_integer_
        result <- list(rows = rows, sites = sites[keep], offsets = offsets)
    }
    cache[[text]] <- result
    result
}

spec_rule_match_index <- function(result, node) {
    # findInterval's default sorting check is linear. Only use binary probes:
    # these row IDs were sorted once when the result was built.
    lo <- 1L
    hi <- length(result$sites)
    while (lo <= hi) {
        mid <- (lo + hi) %/% 2L
        at <- result$sites[[mid]]
        if (at == node) return(result$offsets[[mid]])
        if (at < node) lo <- mid + 1L else hi <- mid - 1L
    }
    0L
}

spec_rule_syntax_matches <- function(rule, structure, node) {
    if (is.null(rule$syntax)) return(TRUE)
    result <- spec_rule_projection(rule, structure)
    if (is.null(result)) return(NA)
    spec_rule_match_index(result, node) != 0L
}

spec_rule_captures <- function(rule, structure, node) {
    result <- spec_rule_projection(rule, structure)
    i <- spec_rule_match_index(result, node)
    if (is.na(i) || !i) return(list())
    lapply(result$rows, `[[`, i)
}

spec_capture_names <- function(x) {
    if (!is.list(x)) return(character())
    if (identical(x$ref, "capture")) return(x$name)
    unlist(lapply(x, spec_capture_names), recursive = FALSE, use.names = FALSE)
}
