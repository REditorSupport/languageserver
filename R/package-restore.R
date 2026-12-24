# Visible labels come from the accepted full parse. Objects without a recorded
# source owner cannot take the package catalog's targeted on-demand route.
closed_catalog_facts <- function(parsed) {
    if (isTRUE(parsed$parse_error) || length(parsed$partial_incomplete_lines) ||
            !is.character(parsed$package_candidates) || !is.character(parsed$packages) ||
            length(parsed$package_candidates) || length(parsed$packages) || length(parsed$source_specs)) return(NULL)
    members <- parsed$member_data
    # A peer's class association or method registration can affect a request
    # even when the requested spelling is owned by a different document.
    # A method separator follows a nonempty generic name. A leading dot
    # alone makes a binding hidden, e.g. .onLoad, while .f.widget can dispatch.
    if (length(parsed$class_data$declarations) || length(parsed$s4_declarations) ||
            isTRUE(members$accessor_registrations) || length(members$initializers) ||
            length(members$s3$registrations) || length(members$s3$aliases) ||
            any(lengths(members$s3$functions) > 0L) ||
            any(grepl(".", substring(parsed$functs, 2L), fixed = TRUE))) return(NULL)
    # Full summaries already carry inherited topic records and their source
    # URIs. New method registrations and named S3 methods are different: a
    # call can dispatch to their file without naming the method itself.
    functions <- parsed$functs
    fields <- parsed$nonfuncts
    if (!is.character(functions) || !is.character(fields) ||
            anyNA(functions) || anyNA(fields) || length(intersect(functions, fields)) ||
            !setequal(c(functions, fields), names(parsed$definitions)) ||
            !setequal(functions, names(parsed$functions))) return(NULL)
    list(version = 1L, package_candidates = parsed$package_candidates, packages = parsed$packages,
        functions = functions, fields = fields)
}

# Persistent records can carry older or malformed optional facts. Admission
# requires both a matching parse context and the original full owner map.
closed_catalog_admissible <- function(summary) {
    facts <- summary$closed_catalog
    if (!is.list(facts) || !identical(facts$version, 1L) || isTRUE(summary$catalog_declarations) ||
            !identical(facts$package_candidates, character()) || !identical(facts$packages, character()) ||
            !is.character(facts$functions) || !is.character(facts$fields) ||
            !setequal(facts$functions, names(summary$functions)) ||
            !setequal(c(facts$functions, facts$fields), names(summary$definitions))) return(FALSE)
    closed_parse_catalog_valid(summary)
}
