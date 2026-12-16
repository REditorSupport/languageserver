# Run from the repository root: Rscript --vanilla tools/probe-language-spec.R
# A reader for selected table effects over normalized call/operand facts. A real
# client provides those facts using its own parser, binding and dispatch analysis.
# These vectors use strings as origin IDs and keep scope declarations symbolic.
args <- commandArgs(trailingOnly = TRUE)
root <- if (length(args)) args[[1L]] else file.path("inst", "language-spec")
read_json <- function(path) jsonlite::read_json(file.path(root, path), simplifyVector = FALSE)
vectors <- read_json("cases/effect-vectors.json")
stopifnot(identical(vectors$format, "r-package-semantics/effect-vectors"),
    identical(vectors$version, "0.1"))
packages <- unique(vapply(vectors$cases, `[[`, "", "package"))
manifests <- setNames(lapply(packages, function(name) {
    read_json(file.path("examples", paste0(name, ".json")))
}), packages)

# JSON objects are unordered. Arrays (including the field sequence) are ordered.
canonical <- function(x) {
    if (!is.list(x)) return(x)
    if (!is.null(names(x))) x <- x[order(names(x))]
    lapply(x, canonical)
}
same <- function(x, y) identical(canonical(x), canonical(y))
compatible <- function(version, range) {
    installed <- numeric_version(version, strict = FALSE)
    if (!grepl("^[0-9]+([.-][0-9]+)+$", version) || is.na(installed)) return(FALSE)
    parts <- strsplit(range, ",", fixed = TRUE)[[1L]]
    all(vapply(parts, function(part) {
        pattern <- "^\\s*(>=|<=|==|>|<)\\s*([0-9]+([.-][0-9]+)+)\\s*$"
        match <- regmatches(part, regexec(pattern, part, perl = TRUE))[[1L]]
        if (!length(match)) return(FALSE)
        bound <- numeric_version(match[[3L]], strict = FALSE)
        if (is.na(bound)) return(FALSE)
        switch(match[[2L]], ">=" = installed >= bound, "<=" = installed <= bound,
            "==" = installed == bound, ">" = installed > bound, "<" = installed < bound)
    }, logical(1L)))
}

source_fact <- function(source, inputs) {
    switch(source$ref,
        receiver = inputs$receiver,
        dots = inputs$dots,
        arg = if (!is.null(source$name)) inputs$args[[source$name]],
        enclosing = inputs$enclosing[[source$role]],
        NULL)
}
schema <- function(knowledge, fields = list()) list(knowledge = knowledge, fields = fields)

column <- function(selector, input) {
    if (!is.character(selector) || length(selector) != 1L || !nzchar(selector) || is.null(input)) {
        return(schema("unknown"))
    }
    if (selector == "*") return(input)
    regex <- startsWith(selector, "^") && endsWith(selector, "$")
    if (regex) {
        if (!grepl("^\\^[A-Za-z0-9_]+\\$$", selector)) {
            return(schema("unknown"))
        }
        selector <- substr(selector, 2L, nchar(selector) - 1L)
    }
    names <- vapply(input$fields, `[[`, "", "name")
    matched <- input$fields[names == selector]
    if (length(matched) || (regex && input$knowledge == "complete")) return(schema("complete", matched))
    if (regex) return(schema("unknown"))
    if (input$knowledge == "complete") return(schema("unknown"))
    schema("complete", list(list(name = selector, origin = NULL)))
}

# The vectors supply unnamed, previously resolved expression expansions.
project_expressions <- function(dots) {
    if (!is.list(dots) || is.null(dots) || !is.null(names(dots))) return(NULL)
    fields <- list()
    complete <- TRUE
    for (arg in dots) {
        expression <- arg$expression
        if (!identical(names(arg), "expression") || !is.list(expression) ||
                !identical(sort(names(expression)), c("fields", "knowledge")) ||
                !isTRUE(expression$knowledge %in% c("complete", "partial", "unknown")) ||
                !is.list(expression$fields) || is.null(expression$fields) ||
                !is.null(names(expression$fields))) return(NULL)
        if (!identical(expression$knowledge, "complete")) complete <- FALSE
        fields <- c(fields, expression$fields)
    }
    if (anyDuplicated(vapply(fields, `[[`, "", "name"))) return(schema("unknown"))
    if (complete) return(schema("complete", fields))
    if (length(fields)) schema("partial", fields) else schema("unknown")
}

# The normalized inputs include the classes and selected S3 implementation
# established by the host. The adapter never dispatches an R method.
operator_matches <- function(rule, case) {
    site <- case$site
    pattern <- rule$match
    ops <- case$inputs$operands
    if (!identical(site$kind, "operator") || !identical(site$name, pattern$name) ||
            !same(site$dispatch, pattern$dispatch) || !length(ops) || length(ops) > 2L) return(FALSE)
    classes <- vapply(ops, function(v) identical(v$type, pattern$receiver_type), logical(1L))
    scalar <- function(v) is.null(v$type) && length(v$literal) == 1L && is.atomic(v$literal)
    any(classes) && all(vapply(ops[!classes], scalar, logical(1L)))
}

combine <- function(ops, effect) {
    parts <- lapply(ops, function(op) {
        if (!is.null(op$expression)) return(op$expression)
        if (length(op$literal) == 1L) return(schema("complete", list(list(name = effect$scalar_name, origin = NULL))))
        schema("unknown")
    })
    at <- effect$name_from
    if (!length(parts) || at > length(parts) || !all(vapply(parts,
            function(part) identical(part$knowledge, "complete"), logical(1L)))) return(schema("unknown"))
    widths <- vapply(parts, function(part) length(part$fields), integer(1L))
    if (any(widths == 0L)) return(if (all(widths <= 1L)) schema("complete") else schema("unknown"))
    broad <- unique(widths[widths > 1L])
    if (length(broad) > 1L || (length(broad) && widths[[at]] == 1L)) return(schema("unknown"))
    parts[[at]]
}

interpret <- function(rule, inputs) {
    out <- list()
    for (effect in rule$effects) {
        operand <- function(ref) source_fact(ref, inputs)
        if (effect$op == "core.type") {
            out$type <- effect$id
        } else if (effect$op == "table.scope") {
            out$scopes <- c(out$scopes, list(effect[c("at", "input", "mode")]))
        } else if (effect$op == "expressions.combine") {
            out$expression <- combine(inputs$operands, effect)
        } else if (effect$op == "table.unknown") {
            out$schema <- schema("unknown")
        } else if (effect$op == "table.preserve") {
            fact <- operand(effect$input)$schema
            out$schema <- if (is.null(fact)) schema("unknown") else fact
        } else if (effect$op == "table.project" && effect$syntax == "expressions" && effect$mode == "select") {
            if (effect$fields$ref != "dots" || is.null(operand(effect$input)$schema)) return(NULL)
            projected <- project_expressions(operand(effect$fields))
            if (is.null(projected)) return(NULL)
            out$schema <- projected
        } else if (effect$op == "table.column" && effect$syntax == "literal-star-anchored-regex") {
            out$expression <- column(operand(effect$selector)$literal, operand(effect$input)$schema)
        } else if (effect$op == "table.alias") {
            input <- operand(effect$expression)$expression
            name <- operand(effect$name)
            out$expression <- schema("unknown")
            if (!is.null(input) && input$knowledge == "complete" && length(input$fields) == 0L) {
                out$expression <- schema("complete")
            } else if (!is.null(input) && input$knowledge == "complete" && length(input$fields) == 1L &&
                    is.character(name$literal) && nzchar(name$literal)) {
                out$expression <- schema("complete", list(list(name = name$literal, origin = name$origin)))
            }
        } else {
            return(NULL)  # Unsupported effect declines the entire rule.
        }
    }
    out
}

literal_equal <- function(actual, expected) {
    if (is.numeric(actual) && is.numeric(expected)) {
        return(length(actual) == 1L && length(expected) == 1L &&
            is.finite(actual) && is.finite(expected) && actual == expected)
    }
    identical(actual, expected)
}

analyze <- function(manifest, case) {
    if (!identical(manifest$format, "r-package-semantics") || !manifest$version %in% c("0.1", "0.2") ||
            manifest$package$name != case$package || !compatible(case$target_version, manifest$package$version_range)) {
        return(NULL)
    }
    if (manifest$version == "0.1" && any(vapply(manifest$rules, function(r) {
        any(c("dots", "syntax") %in% names(r)) || "receiver_operand" %in% names(r$match)
    }, logical(1L)))) return(NULL)
    applicable <- list()
    for (rule in manifest$rules) {
        if (!all(unlist(rule$requires) %in% c("table@1", "expressions@1")) || !is.null(rule$syntax)) next
        if (identical(rule$match$receiver_operand, "either")) {
            if (!operator_matches(rule, case)) next
        } else {
            matched <- vapply(names(rule$match), function(key) same(case$site[[key]], rule$match[[key]]), logical(1L))
            if (!all(matched)) next
        }
        if (identical(rule$dots, "dynamic") && any(vapply(case$inputs$dots, function(arg) {
            isTRUE(arg$splice) || isTRUE(arg$injected_name) || isTRUE(arg$injection) || isTRUE(arg$forwarded)
        }, logical(1L)))) next
        guarded <- vapply(rule$when, function(guard) {
            ref <- guard$source
            if (!(ref$ref %in% c("receiver", "enclosing", "dots") ||
                    (ref$ref == "arg" && !is.null(ref$name)))) return(FALSE)
            fact <- source_fact(ref, case$inputs)
            switch(guard$test, type = identical(fact$type, guard$id),
                omitted = if (ref$ref == "dots") identical(fact, list()) else is.null(fact),
                literal = "literal" %in% names(fact) && literal_equal(fact$literal, guard$value),
                FALSE)
        }, logical(1L))
        if (all(guarded)) applicable[[length(applicable) + 1L]] <- rule
    }
    if (length(applicable) == 1L) interpret(applicable[[1L]], case$inputs) else NULL
}

for (case in vectors$cases) {
    actual <- analyze(manifests[[case$package]], case)
    if (!same(actual, case$expect)) {
        stop(case$id, ": got ", jsonlite::toJSON(actual, auto_unbox = TRUE), call. = FALSE)
    }
}
cat(sprintf("R reader passed %d normalized table-effect vectors.\n", length(vectors$cases)))
