# Ordered column facts are shared with deferred contexts and consumed by editor
# providers. The numeric subset proves that ordinary arithmetic produces a
# non-NULL value for a by-reference write.
spec_table_schema <- function(names = character(), origins = vector("list", length(names)),
                              complete = FALSE, numeric = character()) {
    list(names = unname(names), origins = unname(origins), complete = complete,
        numeric = unname(intersect(numeric, names)))
}

spec_table_input <- function(ctx, node) {
    value <- ctx$infer(node)
    if (!is.null(value$identity)) value$schema <- ctx$get_identity(value$identity)
    if (is.null(value$schema)) value$schema <- spec_table_schema()
    value
}

spec_table_atom <- function(ctx, node, tokens) {
    if (!length(node) || !node) return(0L)
    if (ctx$s$token[[node]] %in% tokens) return(node)
    class_literal_row(ctx$s, node, tokens)
}

spec_table_numeric <- function(ctx, node) {
    id <- spec_table_atom(ctx, node, "NUM_CONST")
    id > 0L && !ctx$s$text[[id]] %in% c("TRUE", "FALSE", "NA", "NA_character_")
}

spec_table_construct <- function(args, grammar, ctx) {
    labels <- vapply(args, `[[`, "", "name")
    named <- nzchar(labels)
    if (grammar == "named-scalars") {
        # A proven base c() of literals or a literal base range is a single
        # atomic column too. Reuse the same ownership test as navigation.
        owns <- function(call, package, row) {
            if (!is.null(call$package) && !identical(call$package, package)) return(FALSE)
            ctx$is_base(call$name, row)
        }
        atomic <- vapply(args[named], function(arg) {
            arg$node > 0L && data_column_atomic(arg$node, ctx$s, owns)
        }, logical(1L))
        named[named] <- atomic
    }
    if (anyDuplicated(labels[named])) return(spec_table_schema())
    known <- args[named]
    origins <- if (all(named)) lapply(known, function(arg) ctx$origin(arg$tag)) else vector("list", length(known))
    numbers <- labels[named][vapply(known, function(arg) spec_table_numeric(ctx, arg$node), logical(1L))]
    spec_table_schema(labels[named], origins, all(named), if (all(named)) numbers)
}

spec_table_base <- function(call, ctx) {
    # The seed is the ordinary base constructor with default name processing.
    args <- call$args
    tags <- vapply(args, `[[`, "", "name")
    controls <- c("row.names", "check.rows", "check.names", "fix.empty.names", "stringsAsFactors")
    if (!identical(call$name, "data.frame") ||
            (!identical(call$package, "base") && !ctx$is_base("data.frame", call$node))) return(list())
    if (any(tags %in% controls) || anyDuplicated(tags) ||
            any(!nzchar(tags)) || !identical(unname(make.names(tags)), unname(tags))) return(list())
    list(type = "base::data.frame", r_classes = "data.frame", schema = spec_table_construct(args, "named-scalars", ctx))
}

spec_table_key <- function(ctx, schema, node, name, strict = FALSE, lexical = FALSE) {
    at <- match(name, schema$names, nomatch = 0L)
    origin <- NULL
    binding <- "unknown"
    if (at) {
        binding <- "column"
        origin <- schema$origins[[at]]
    } else if (lexical && schema$complete && nzchar(name)) {
        origin <- ctx$lexical(name, node)
        if (!is.null(origin)) binding <- "lexical"
    }
    missing <- strict && schema$complete && nzchar(name) && !at
    ctx$mark(node, schema = schema, name = name, origin = origin, binding = binding,
        diagnostic = if (missing) "unknown-column")
    invisible(at)
}

spec_table_lookup_lexical <- function(ctx, node, name) {
    target <- ctx$lexical(name, node)
    # A definite lexical read can refer to another document or project helper.
    # Ordinary navigation resolves it when the local model has no source span.
    ctx$mark(node, name = name, origin = target, binding = "lexical", profile = !is.null(target))
}

# Resolve name uses in one evaluation context. Nested unrecognized calls and
# functions have their own evaluation rules. Never descend through them by
# assuming that the surrounding data mask still applies.
spec_table_mask <- function(ctx, node, schema, mode, depth = 0L) {
    if (!length(node) || !node || depth > 48L) return(invisible(NULL))
    if (is.null(schema)) schema <- spec_table_schema()
    if (mode == "expression") {
        ctx$infer(node, role = schema)
        return(invisible(NULL))
    }
    literal <- ctx$literal(node)
    symbol <- spec_table_atom(ctx, node, "SYMBOL")
    if (!is.null(literal)) {
        if (mode %in% c("column-string", "tidy-select")) {
            spec_table_key(ctx, schema, node, literal, strict = TRUE)
        }
        return(invisible(NULL))
    }
    if (symbol) {
        name <- ctx$name(node)
        if (is.null(name)) return(invisible(NULL))
        if (mode == "subscript-i" || mode == "column-string") {
            spec_table_lookup_lexical(ctx, node, name)
        } else if (mode == "subscript-j" && startsWith(name, "..") && nchar(name) > 2L) {
            spec_table_lookup_lexical(ctx, node, substring(name, 3L))
        } else if (!startsWith(mode, "subscript-") ||
                !name %in% c(".SD", ".N", ".I", ".GRP", ".NGRP", ".BY", ".EACHI")) {
            spec_table_key(ctx, schema, node, name, lexical = mode == "data-mask")
        }
        return(invisible(NULL))
    }
    call <- ctx$call(node)
    if (is.null(call)) return(invisible(NULL))
    ops <- call$operands
    if (call$name %in% c("$", "[[") && length(ops) == 2L && mode == "data-mask") {
        pronoun <- ctx$name(ops[[1L]])
        if (!isTRUE(pronoun %in% c(".env", ".data"))) return(invisible(NULL))
        name <- ctx$name(ops[[2L]])
        if (!is.null(name)) {
            if (identical(pronoun, ".env") || (call$name == "[[" && is.null(ctx$literal(ops[[2L]])))) {
                spec_table_lookup_lexical(ctx, ops[[2L]], name)
            } else {
                spec_table_key(ctx, schema, ops[[2L]], name, strict = TRUE)
            }
        }
        return(invisible(NULL))
    }
    if (mode == "tidy-select" && identical(call$package, "tidyselect") &&
            call$name %in% c("all_of", "any_of")) {
        for (arg in call$args) {
            if (spec_table_atom(ctx, arg$node, "SYMBOL")) spec_table_lookup_lexical(ctx, arg$node, ctx$name(arg$node))
        }
        return(invisible(NULL))
    }
    if (mode == "column-string") {
        if (call$name == "c" && ctx$is_base("c", node)) {
            for (arg in call$args) spec_table_mask(ctx, arg$node, schema, mode, depth + 1L)
        }
        return(invisible(NULL))
    }
    if (call$name == ":=" && mode == "subscript-j" && length(ops) == 2L) {
        spec_table_mask(ctx, ops[[2L]], schema, "subscript-j", depth + 1L)
    } else if (call$name %in% c("(", "+", "-", "*", "/", "^", "%%", "%/%", ":",
            ">", "<", ">=", "<=", "==", "!=", "&", "|", "&&", "||", "!") &&
            ctx$is_base(call$name, node)) {
        child_mode <- if (mode == "subscript-i") "data-mask" else mode
        for (arg in ops) spec_table_mask(ctx, arg, schema, child_mode, depth + 1L)
    }
    invisible(NULL)
}

spec_table_selector <- function(input, literal) {
    if (is.null(input) || is.null(literal) || !nzchar(literal)) return(spec_table_schema())
    if (identical(literal, "*")) return(input)
    regex <- startsWith(literal, "^") && endsWith(literal, "$")
    if (regex && !grepl("^\\^[A-Za-z0-9_]+\\$$", literal)) return(spec_table_schema())
    name <- if (regex) substr(literal, 2L, nchar(literal) - 1L) else literal
    at <- match(name, input$names, nomatch = 0L)
    if (at) return(spec_table_schema(name, input$origins[at], TRUE, input$numeric))
    if (regex) return(spec_table_schema(complete = input$complete))
    if (input$complete) {
        # A provably invalid select invalidates the whole stage even when
        # other outputs are known. Keep this separate from dynamic expansion.
        result <- spec_table_schema()
        result$invalid <- TRUE
        return(result)
    }
    spec_table_schema(name, complete = TRUE)
}

spec_table_literal_select <- function(node, input, ctx) {
    literal <- ctx$literal(node)
    if (is.null(input) && !is.null(literal)) ctx$mark(node, name = literal, binding = "unknown")
    if (!is.null(input) && !is.null(literal)) {
        pattern <- identical(literal, "*") || (startsWith(literal, "^") && endsWith(literal, "$"))
        if (!pattern) spec_table_key(ctx, input, node, literal, strict = TRUE)
    }
    spec_table_selector(input, literal)
}

# The manifest certifies operator dispatch. Expression expansion broadcasts
# scalar operands; the declared naming operand supplies names and provenance.
spec_expression_scalar <- function(ctx, node) {
    id <- ctx$structure$ids[[node]]
    if (!id) return(FALSE)
    kind <- ctx$structure$kinds[[id]]
    kind %in% c("number", "string") ||
        (kind == "constant" && ctx$structure$spellings[[id]] != "NULL")
}

spec_expression_effect <- function(effect, call, out, ctx) {
    if (!identical(effect$op, "expressions.combine")) return(NULL)
    values <- lapply(seq_along(call$operands), function(i) {
        node <- call$operands[[i]]
        value <- if (is.null(call$operand_values)) ctx$infer(node, role = ctx$role()) else call$operand_values[[i]]
        if (!is.null(value$expression)) return(value)
        if (spec_expression_scalar(ctx, node)) {
            return(list(expression = spec_table_schema(effect$scalar_name, complete = TRUE),
                recipe = list(kind = "literal", name = effect$scalar_name)))
        }
        list(expression = spec_table_schema())
    })
    out$expression <- spec_table_combined(values, effect$name_from)
    if (is.null(ctx$role()) && all(vapply(values, function(v) !is.null(v$recipe), logical(1L)))) {
        out$recipe <- list(kind = "combine", name_from = effect$name_from, args = lapply(values, `[[`, "recipe"))
    }
    out
}

spec_table_combined <- function(values, name_from) {
    unknown <- spec_table_schema()
    if (any(vapply(values, function(v) isTRUE(v$expression$invalid), logical(1L)))) {
        unknown$invalid <- TRUE
        return(unknown)
    }
    if (!length(values) || name_from > length(values) ||
            !all(vapply(values, function(v) isTRUE(v$expression$complete), logical(1L)))) return(unknown)
    widths <- vapply(values, function(v) length(v$expression$names), integer(1L))
    if (any(widths == 0L)) return(if (all(widths <= 1L)) spec_table_schema(complete = TRUE) else unknown)
    expanded <- unique(widths[widths > 1L])
    if (length(expanded) > 1L || (length(expanded) && widths[[name_from]] == 1L)) return(unknown)
    result <- values[[name_from]]$expression
    result$numeric <- character()
    result
}

# Draft 0.1 guaranteed singleton cardinality for arithmetic on legacy column
# facts. Preserve that narrow inference for an existing manifest's aliases.
# Current manifests must declare their method and effect to obtain any output.
spec_table_legacy_width <- function(values) {
    result <- spec_table_schema()
    if (any(vapply(values, function(v) isTRUE(v$expression$invalid), FALSE))) {
        result$invalid <- TRUE
        return(list(expression = result))
    }
    single <- vapply(values, function(v) identical(v$width, 1L) ||
        (isTRUE(v$expression$complete) && length(v$expression$names) == 1L), FALSE)
    list(expression = result, width = if (all(single)) 1L)
}

spec_table_legacy_operator <- function(call, receiver, ctx) {
    operands <- call$operands
    values <- if (length(call$operand_values)) call$operand_values else
        c(list(receiver), lapply(operands[-1L], ctx$infer, role = ctx$role()))
    legacy <- vapply(values, function(v) isTRUE(v$legacy_column), FALSE)
    if (!any(legacy) || !all(vapply(operands[!legacy], function(n) spec_expression_scalar(ctx, n), FALSE))) return(NULL)
    exprs <- values[legacy]
    result <- spec_table_legacy_width(exprs)
    types <- unique(vapply(exprs, function(v) v$type %s3_or% "", ""))
    if (length(types) == 1L && nzchar(types)) result$type <- types
    result$legacy_column <- TRUE
    if (is.null(ctx$role()) && all(vapply(exprs, function(v) !is.null(v$recipe), FALSE))) {
        result$recipe <- list(kind = "legacy_width", args = lapply(exprs, `[[`, "recipe"))
    }
    result
}

# Captured expressions retain selector literals and declaration locations.
# Replaying them against a receiving table never re-resolves the R bindings
# at the construction site. A bounded walk also handles shared expression DAGs.
spec_table_expand <- function(recipe, input) {
    remaining <- 512L
    walk <- function(expr, depth) {
        remaining <<- remaining - 1L
        if (remaining <= 0L || depth > 48L) return(list(expression = spec_table_schema()))
        switch(expr$kind,
            column = list(expression = spec_table_selector(input, expr$name)),
            alias = list(expression = spec_table_alias(walk(expr$arg, depth + 1L), expr$name, expr$origin)),
            legacy_width = spec_table_legacy_width(lapply(expr$args, walk, depth = depth + 1L)),
            literal = list(expression = spec_table_schema(expr$name, complete = TRUE)),
            combine = list(expression = spec_table_combined(lapply(expr$args, walk, depth = depth + 1L), expr$name_from)),
            list(expression = spec_table_schema()))
    }
    walk(recipe, 0L)
}

spec_table_alias <- function(value, name, origin) {
    expression <- value$expression
    if (isTRUE(expression$invalid)) return(expression)
    if (isTRUE(expression$complete) && !length(expression$names)) return(spec_table_schema(complete = TRUE))
    single <- identical(value$width, 1L) || (isTRUE(expression$complete) && length(expression$names) == 1L)
    if (!single || is.null(name) || !nzchar(name)) return(spec_table_schema())
    spec_table_schema(name, list(origin), TRUE)
}

spec_table_projection <- function(input, args, effect, ctx) {
    rename <- effect$mode == "rename"
    extend <- effect$mode == "extend"
    selections <- vector("list", length(args))
    from <- character(length(args))
    index <- if (effect$syntax == "selection") stats::setNames(seq_along(input$names), input$names)
    for (i in seq_along(args)) {
        arg <- args[[i]]
        literal <- ctx$literal(arg$node)
        if (effect$syntax == "selection") {
            name <- ctx$name(arg$node)
            if (is.null(name)) {
                value <- list(expression = spec_table_schema())
            } else {
                from[[i]] <- name
                j <- unname(index[name])
                # A strict absent string invalidates the projection. A bare
                # symbol can refer to an external selector with unknown width.
                if (is.na(j) && input$complete && !is.null(literal)) return(spec_table_schema())
                value <- list(expression = if (!is.na(j)) {
                    spec_table_schema(name, input$origins[j], TRUE, input$numeric)
                } else if (!is.null(literal) && !input$complete) {
                    spec_table_schema(name, complete = TRUE)
                } else spec_table_schema())
            }
        } else if (!is.null(literal)) {
            value <- list(expression = spec_table_literal_select(arg$node, input, ctx))
        } else {
            value <- ctx$infer(arg$node, role = input)
            if (!is.null(value$recipe)) value <- spec_table_expand(value$recipe, input)
            if (nzchar(arg$name) && spec_table_atom(ctx, arg$node, "NUM_CONST")) value$width <- 1L
        }
        if (isTRUE(value$expression$invalid)) return(spec_table_schema())
        if (nzchar(arg$name)) {
            out <- spec_table_alias(value, arg$name, ctx$origin(arg$tag))
        } else {
            out <- value$expression
        }
        selections[[i]] <- if (is.null(out)) spec_table_schema() else out
    }
    fields <- as.character(unlist(lapply(selections, `[[`, "names"), use.names = FALSE))
    origins <- do.call(c, lapply(selections, `[[`, "origins"))
    known <- all(vapply(selections, `[[`, logical(1L), "complete"))
    if (anyDuplicated(fields)) return(spec_table_schema())
    if (rename) {
        if (!known || any(!nzchar(from)) || anyDuplicated(from)) return(spec_table_schema())
        ids <- match(from, input$names)
        if (anyNA(ids)) return(spec_table_schema())
        output_names <- input$names
        output_names[ids] <- fields
        if (anyDuplicated(output_names)) return(spec_table_schema())
        input$origins[ids] <- origins
        return(spec_table_schema(output_names, input$origins, input$complete,
            output_names[input$names %in% input$numeric]))
    }
    if (extend) {
        # Unknown siblings might overwrite earlier declarations in the input.
        if (!known) input$origins <- vector("list", length(input$names))
        ids <- match(fields, input$names)
        replaced <- !is.na(ids)
        input$origins[ids[replaced]] <- origins[replaced]
        return(spec_table_schema(c(input$names, fields[!replaced]), c(input$origins, origins[!replaced]),
            input$complete && known, if (known) setdiff(input$numeric, fields)))
    }
    spec_table_schema(fields, if (length(origins)) origins else list(), known)
}

spec_table_write_schema <- function(schema, lhs, rhs, ctx) {
    name <- ctx$name(lhs)
    if (is.null(name) || !nzchar(name)) return(spec_table_schema())
    if (spec_table_atom(ctx, rhs, "NULL_CONST")) {
        keep <- schema$names != name
        return(spec_table_schema(schema$names[keep], schema$origins[keep], schema$complete, schema$numeric))
    }
    numeric_rhs <- function(node, depth) {
        if (depth > 32L) return(FALSE)
        if (spec_table_numeric(ctx, node)) return(TRUE)
        if (isTRUE(ctx$name(node) %in% schema$numeric)) return(TRUE)
        call <- ctx$call(node)
        !is.null(call) && call$name %in% c("(", "+", "-", "*", "/", "^", "%%", "%/%") &&
            ctx$is_base(call$name, node) && length(call$operands) > 0L &&
            all(vapply(call$operands, numeric_rhs, logical(1L), depth = depth + 1L))
    }
    number <- numeric_rhs(rhs, 0L)
    nonnull <- number || spec_table_atom(ctx, rhs, c("NUM_CONST", "STR_CONST")) > 0L
    if (!nonnull) {
        keep <- schema$names != name
        return(spec_table_schema(schema$names[keep], schema$origins[keep], FALSE, schema$numeric))
    }
    labels <- union(schema$names, name)
    origins <- schema$origins
    origins[match(name, labels)] <- list(ctx$origin(lhs))
    numbers <- setdiff(schema$numeric, name)
    if (number) numbers <- c(numbers, name)
    spec_table_schema(labels, origins, schema$complete, numbers)
}

spec_table_assign <- function(input, call, effect, ctx) {
    j <- ctx$source(effect$at, call)
    i <- ctx$source(list(ref = "arg", name = "i"), call)
    if (!j) {
        if (!i) return(input)
        return(list(type = input$type, schema = input$schema))
    }
    assign <- ctx$call(j)
    if (is.null(assign) || !identical(assign$name, ":=") || length(assign$operands) != 2L) return(list())
    changed <- function(old) {
        if (i) return(spec_table_schema())
        spec_table_write_schema(old, assign$operands[[1L]], assign$operands[[2L]], ctx)
    }
    if (!is.null(input$identity)) {
        input$schema <- changed(input$schema)
        ctx$set_identity(input$identity, input$schema)
    } else {
        for (id in input$possible_identities) {
            old <- ctx$get_identity(id)
            if (!is.null(old)) ctx$set_identity(id, spec_schema_join(old, changed(old)))
        }
        input$schema <- spec_table_schema()
    }
    input
}

spec_table_effect <- function(effect, call, out, ctx) {
    src <- function(ref) ctx$source(ref, call)
    if (effect$op == "table.construct") {
        out$schema <- spec_table_construct(src(effect$fields), effect$grammar, ctx)
    } else if (effect$op == "table.unknown") {
        out$schema <- spec_table_schema()
    } else if (effect$op == "table.column") {
        input <- if (identical(effect$input$ref, "enclosing")) ctx$role() else spec_table_input(ctx, src(effect$input))$schema
        selector <- src(effect$selector)
        out$expression <- spec_table_literal_select(selector, input, ctx)
        if (is.null(input)) out$recipe <- list(kind = "column", name = ctx$literal(selector))
    } else if (effect$op == "table.alias") {
        value <- ctx$infer(src(effect$expression), role = ctx$role())
        target <- src(effect$name)
        name <- ctx$literal(target)
        origin <- if (target) ctx$origin(target)
        if (!is.null(value$recipe)) {
            out$recipe <- list(kind = "alias", arg = value$recipe, name = name, origin = origin)
            out$expression <- spec_table_expand(out$recipe, ctx$role())$expression
        } else out$expression <- spec_table_alias(value, name, origin)
    } else {
        input <- spec_table_input(ctx, src(effect$input))
        if (effect$op == "table.scope") {
            nodes <- src(effect$at)
            if (is.list(nodes)) nodes <- vapply(nodes, `[[`, integer(1L), "node")
            for (node in nodes) spec_table_mask(ctx, node, input$schema, effect$mode)
        } else if (effect$op %in% c("table.copy", "table.preserve")) {
            out$schema <- input$schema
        } else if (effect$op == "table.project") {
            out$schema <- spec_table_projection(input$schema, src(effect$fields), effect, ctx)
        } else if (effect$op == "table.assign") {
            out <- utils::modifyList(out, spec_table_assign(input, call, effect, ctx))
        }
    }
    if (effect$op %in% c("table.column", "table.alias") && identical(call$spec_version, "0.1")) {
        out$legacy_column <- TRUE
    }
    if ((effect$op == "table.construct" && identical(effect$identity, "fresh")) || effect$op == "table.copy") {
        out$identity <- paste(ctx$origin(call$node)$uri, call$node, sep = "#")
        ctx$set_identity(out$identity, out$schema)
    }
    out
}
