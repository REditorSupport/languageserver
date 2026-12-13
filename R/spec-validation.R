# Validate against the installed schemas at registry-build time. Only the
# vocabulary used by our shipped schemas is interpreted. A manifest cannot
# supply a schema, execute code, or initiate network resolution.
spec_json_bytes <- function(path) {
    size <- file.info(path, extra_cols = FALSE)$size
    if (is.na(size) || size > 2^20 || !utils::file_test("-f", path)) {
        stop("Missing, non-regular or oversized JSON file: ", path, call. = FALSE)
    }
    bytes <- readBin(path, "raw", 2^20L + 1L)
    if (length(bytes) > 2^20L) stop("JSON file exceeds 1 MiB: ", path, call. = FALSE)
    bytes
}

spec_parse_bytes <- function(bytes, path) {
    text <- rawToChar(bytes)
    if (!validUTF8(text)) stop("Expected UTF-8 in ", path, call. = FALSE)
    value <- jsonlite::parse_json(text, simplifyVector = FALSE)
    value
}

spec_read_json <- function(path) spec_parse_bytes(spec_json_bytes(path), path)

# R options may express JSON arrays as character vectors. JSON files are
# validated in their original shapes; only the native R config adapter uses
# vector-to-array normalization.
spec_config_value <- function(setting) {
    if (!is.list(setting) || is.null(names(setting)) || !is.list(setting$packages)) return(setting)
    for (target in names(setting$packages)) {
        package <- setting$packages[[target]]
        if (!is.list(package)) next
        overlays <- package$overlays
        if (!is.list(overlays) || !is.null(names(overlays))) next
        for (i in seq_along(overlays)) {
            overlay <- overlays[[i]]
            if (is.list(overlay) && is.character(overlay$replace)) {
                overlay$replace <- as.list(overlay$replace)
                overlays[[i]] <- overlay
            }
        }
        if (!is.null(overlays)) setting$packages[[target]]$overlays <- overlays
    }
    setting
}

spec_check_keys <- function(value, depth = 0L) {
    if (!is.list(value)) return(invisible(NULL))
    if (depth > 48L || length(value) > 8192L) stop("JSON nesting or collection limit exceeded.", call. = FALSE)
    if (anyDuplicated(names(value))) stop("Duplicate JSON key.", call. = FALSE)
    for (item in value) if (is.list(item)) spec_check_keys(item, depth + 1L)
    invisible(NULL)
}

spec_schema_files <- local({
    schemas <- NULL
    function() {
        if (!is.null(schemas)) return(schemas)
        directory <- system.file("language-spec", package = "languageserver", mustWork = TRUE)
        profiles <- c("table", "context", "classes", "modules", "expressions")
        files <- c("manifest.schema.json", "config.schema.json", file.path("profiles", paste0(profiles, ".schema.json")))
        schemas <<- stats::setNames(lapply(file.path(directory, files), spec_read_json), basename(files))
        schemas
    }
})

spec_json_type <- function(x, type) {
    switch(type,
        object = is.list(x) && !is.null(names(x)),
        array = is.list(x) && is.null(names(x)),
        string = extension_string(x),
        boolean = is.logical(x) && length(x) == 1L && !is.na(x),
        number = is.numeric(x) && length(x) == 1L && is.finite(x),
        integer = is.numeric(x) && length(x) == 1L && is.finite(x) && floor(x) == x,
        null = is.null(x), FALSE)
}

spec_schema_valid <- function(x, schema, file) {
    if (is.logical(schema)) return(isTRUE(schema))
    ref <- schema[["$ref"]]
    if (!is.null(ref)) {
        pair <- strsplit(ref, "#", fixed = TRUE)[[1L]]
        if (nzchar(pair[[1L]])) file <- basename(pair[[1L]])
        node <- spec_schema_files()[[file]]
        for (key in strsplit(sub("^/", "", pair[[2L]]), "/", fixed = TRUE)[[1L]]) node <- node[[key]]
        if (is.null(node)) stop("Unresolved bundled schema reference: ", ref)
        if (!spec_schema_valid(x, node, file)) return(FALSE)
    }
    check <- function(y, sub) spec_schema_valid(y, sub, file)
    if (!is.null(schema$type) && !any(vapply(schema$type, function(t) spec_json_type(x, t), logical(1)))) return(FALSE)
    if ("const" %in% names(schema) && !identical(x, schema$const)) return(FALSE)
    if (!is.null(schema$enum) && !any(vapply(schema$enum, identical, logical(1), x))) return(FALSE)
    if (is.character(x)) {
        if (!is.null(schema$maxLength) && nchar(x) > schema$maxLength) return(FALSE)
        if (!is.null(schema$minLength) && nchar(x) < schema$minLength) return(FALSE)
        if (!is.null(schema$pattern) && !grepl(schema$pattern, x, perl = TRUE)) return(FALSE)
    }
    if (is.numeric(x) && !is.null(schema$minimum) && x < schema$minimum) return(FALSE)
    if (is.numeric(x) && !is.null(schema$maximum) && x > schema$maximum) return(FALSE)
    if (is.list(x) && !is.null(names(x))) {
        keys <- names(x)
        if (!all(unlist(schema$required, use.names = FALSE) %in% keys)) return(FALSE)
        if (!is.null(schema$propertyNames) && !all(vapply(keys, check, logical(1), schema$propertyNames))) return(FALSE)
        extra <- setdiff(keys, names(schema$properties))
        if (length(extra) && isFALSE(schema$additionalProperties)) return(FALSE)
        if (is.list(schema$additionalProperties) && !all(vapply(x[extra], check, logical(1), schema$additionalProperties))) return(FALSE)
        for (key in intersect(keys, names(schema$properties))) {
            if (!check(x[[key]], schema$properties[[key]])) return(FALSE)
        }
    } else if (is.list(x)) {
        n <- length(x)
        if (!is.null(schema$minItems) && n < schema$minItems) return(FALSE)
        if (!is.null(schema$maxItems) && n > schema$maxItems) return(FALSE)
        if (isTRUE(schema$uniqueItems) && anyDuplicated(x)) return(FALSE)
        if (!is.null(schema$items) && !all(vapply(x, check, logical(1), schema$items))) return(FALSE)
        if (!is.null(schema$contains) && !any(vapply(x, check, logical(1), schema$contains))) return(FALSE)
    }
    if (!is.null(schema$oneOf) && sum(vapply(schema$oneOf, function(s) check(x, s), logical(1))) != 1L) return(FALSE)
    if (!is.null(schema$allOf) && !all(vapply(schema$allOf, function(s) check(x, s), logical(1)))) return(FALSE)
    if (!is.null(schema[["if"]])) {
        branch <- if (check(x, schema[["if"]])) schema[["then"]] else schema[["else"]]
        if (!is.null(branch) && !check(x, branch)) return(FALSE)
    }
    TRUE
}

spec_validate <- function(doc, file) {
    spec_check_keys(doc)
    if (!spec_schema_valid(doc, spec_schema_files()[[file]], file)) {
        stop("Invalid ", file, " payload.", call. = FALSE)
    }
}

spec_version_range <- function(range, target = NULL) {
    if (!extension_string(range)) return(FALSE)
    terms <- strsplit(range, ",", fixed = TRUE)[[1L]]
    bounds <- regmatches(trimws(terms), regexec("^(==|<=|>=|<|>)[ ]*([0-9]+(?:[.-][0-9]+)+)$",
        trimws(terms), perl = TRUE))
    if (!length(bounds) || any(lengths(bounds) != 3L)) return(FALSE)
    lower <- upper <- NULL
    lower_open <- upper_open <- FALSE
    for (bound in bounds) {
        op <- bound[[2L]]
        version <- package_version(bound[[3L]], strict = FALSE)
        if (is.na(version)) return(FALSE)
        if (!is.null(target)) {
            known <- package_version(target, strict = FALSE)
            if (is.na(known) || !switch(op, "==" = known == version, "<" = known < version,
                "<=" = known <= version, ">" = known > version, ">=" = known >= version)) return(FALSE)
        }
        if (op %in% c("==", ">", ">=") && (is.null(lower) || version >= lower)) {
            lower_open <- op == ">" || (!is.null(lower) && lower == version && lower_open)
            lower <- version
        }
        if (op %in% c("==", "<", "<=") && (is.null(upper) || version <= upper)) {
            upper_open <- op == "<" || (!is.null(upper) && upper == version && upper_open)
            upper <- version
        }
    }
    is.null(lower) || is.null(upper) || lower < upper || (lower == upper && !lower_open && !upper_open)
}

spec_validate_manifest <- function(model) {
    spec_validate(model, "manifest.schema.json")
    if (!spec_version_range(model$package$version_range)) stop("Invalid or empty target version range.", call. = FALSE)
    ids <- vapply(model$rules, `[[`, "", "id")
    if (anyDuplicated(ids)) stop("Duplicate rule ID: ", ids[anyDuplicated(ids)], call. = FALSE)
    for (rule in model$rules) {
        profiles <- sub("@.*$", "", unlist(rule$requires, use.names = FALSE))
        if (anyDuplicated(profiles)) stop(rule$id, ": conflicting profile versions.", call. = FALSE)
        namespaces <- sub("[.].*$", "", vapply(rule$effects, `[[`, "", "op"))
        plan <- if (!is.null(rule$syntax)) spec_rule_query_plan(rule)
        captures <- spec_capture_names(c(rule$when, rule$effects))
        if (length(setdiff(captures, plan$columns))) stop(rule$id, ": undeclared syntax capture.", call. = FALSE)
        if (!all(namespaces %in% c("core", profiles))) stop(rule$id, ": undeclared operation profile.", call. = FALSE)
    }
    invisible(model)
}
