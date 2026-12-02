# The server provides syntax, binding resolution and document locations.
# All Polars-specific rules live in this package.
languageserver_extension <- function() {
    list(api_version = 1L, target = "polars", roots = "pl", selectors = "col",
        infer_call = infer_frame, locate_reference = locate_column)
}

frame_schema <- function(names = character(), origins = vector("list", length(names)),
                         complete = TRUE) {
    list(names = names, origins = origins, complete = complete)
}

plain_name <- function(name) {
    nzchar(name) & name != "*" & !(startsWith(name, "^") & endsWith(name, "$"))
}

root_call <- function(call, ctx) {
    !is.null(call$receiver) && ctx$is_root(call$receiver, "pl")
}

one_argument <- function(call, formal) {
    length(call$args) == 1L && call$args[[1L]]$name %in% c("", formal)
}

constructor_schema <- function(args, ctx) {
    # Only these two exact tags are formal options after the dots.
    tags <- vapply(args, `[[`, "", "name")
    args <- args[!tags %in% c(".strict", ".schema_overrides")]
    tags <- vapply(args, `[[`, "", "name")
    named <- nzchar(tags)
    if (anyDuplicated(tags[named])) return(NULL)
    frame_schema(tags[named], lapply(args[named], function(arg) ctx$origin(arg$tag)), all(named))
}

# An expanding selector can yield zero columns even after assigning an alias.
# Identify single-output expressions without invoking the target package.
polars_expression <- function(node, ctx, depth = 0L) {
    if (depth > 8L) return(FALSE)
    call <- ctx$call(node)
    if (is.null(call)) return(FALSE)
    if (root_call(call, ctx)) {
        if (call$name == "lit" && one_argument(call, "value")) {
            value <- call$args[[1L]]$node
            return(ctx$is_scalar(value) || polars_expression(value, ctx, depth + 1L))
        }
        if (call$name != "col" || !one_argument(call, "names")) return(FALSE)
        name <- ctx$literal(call$args[[1L]]$node)
        return(!is.null(name) && plain_name(name))
    }
    if (call$name == "alias" && !is.null(call$receiver) && one_argument(call, "name")) {
        return(polars_expression(call$receiver, ctx, depth + 1L))
    }
    if (!is.null(call$receiver) || !call$name %in% c("(", "+", "-", "*", "/", "^", "%%", "%/%")) {
        return(FALSE)
    }
    scalar <- vapply(call$args, function(arg) ctx$is_scalar(arg$node), logical(1L))
    any(!scalar) && all(vapply(call$args[!scalar],
        function(arg) polars_expression(arg$node, ctx, depth + 1L), logical(1L)))
}

projection_column <- function(arg, ctx) {
    name <- ctx$literal(arg$node)
    if (nzchar(arg$name)) {
        if (arg$name == "__require_selectors") return(NULL)
        single <- if (!is.null(name)) plain_name(name) else
            ctx$is_scalar(arg$node) || polars_expression(arg$node, ctx)
        if (!single) return(NULL)
        return(list(name = arg$name, origin = ctx$origin(arg$tag), inherit = FALSE))
    }
    if (is.null(name)) {
        call <- ctx$call(arg$node)
        if (is.null(call)) return(NULL)
        if (call$name == "alias" && one_argument(call, "name") && !is.null(call$receiver) &&
                polars_expression(call$receiver, ctx)) {
            value <- call$args[[1L]]$node
            name <- ctx$literal(value)
            if (is.null(name) || !nzchar(name)) return(NULL)
            return(list(name = name, origin = ctx$origin(value), inherit = FALSE))
        }
        if (call$name != "col" || !one_argument(call, "names") || !root_call(call, ctx)) return(NULL)
        name <- ctx$literal(call$args[[1L]]$node)
    }
    if (is.null(name) || !plain_name(name)) return(NULL)
    list(name = name, origin = NULL, inherit = TRUE)
}

project <- function(input, args, ctx, keep_input) {
    outputs <- lapply(args, projection_column, ctx = ctx)
    known <- !vapply(outputs, is.null, logical(1L))
    outputs <- outputs[known]
    names <- vapply(outputs, `[[`, "", "name")
    if (anyDuplicated(names)) return(NULL)
    inherited <- vapply(outputs, `[[`, logical(1L), "inherit")
    from <- match(names, input$names)
    if (input$complete && any(inherited & is.na(from))) return(NULL)
    origins <- lapply(outputs, `[[`, "origin")
    inherited <- inherited & !is.na(from)
    origins[inherited] <- input$origins[from[inherited]]
    if (!keep_input) return(frame_schema(names, origins, all(known)))

    # A dynamic expression can overwrite an input column. Its name survives
    # with_columns(), but its declaration is no longer established.
    if (!all(known)) input$origins <- vector("list", length(input$names))
    replaced <- !is.na(from)
    input$origins[from[replaced]] <- origins[replaced]
    frame_schema(c(input$names, names[!replaced]), c(input$origins, origins[!replaced]),
        input$complete && all(known))
}

infer_frame <- function(call, ctx) {
    if (is.null(call$receiver)) return(NULL)
    if (root_call(call, ctx)) {
        if (call$name %in% c("DataFrame", "LazyFrame")) return(constructor_schema(call$args, ctx))
        if (call$name %in% c("scan_csv", "scan_parquet", "scan_ipc", "scan_ndjson")) {
            return(frame_schema(complete = FALSE))
        }
        return(NULL)
    }
    if (!call$name %in% c("filter", "lazy", "collect", "select", "with_columns")) return(NULL)
    input <- ctx$infer(call$receiver)
    if (is.null(input)) return(NULL)
    if (call$name %in% c("select", "with_columns")) {
        return(project(input, call$args, ctx, keep_input = call$name == "with_columns"))
    }
    input
}

locate_column <- function(site, ctx) {
    call <- site$call
    if (call$name != "col" || site$argument != 1L || !one_argument(call, "names") ||
            !root_call(call, ctx) || !length(site$ancestors)) return(NULL)
    operators <- c("(", "+", "-", "*", "/", "^", "%%", "%/%", "==", "!=", ">", "<", ">=", "<=", "&", "|", "!")
    for (outer in site$ancestors) {
        # Comparisons and arithmetic compose Polars expressions. Stop at the
        # first other argument boundary so nested queries keep their own frame.
        if (is.null(outer$receiver) && is.null(outer$package) && outer$name %in% operators) next
        if (is.null(outer$receiver) || !outer$name %in% c("filter", "select", "with_columns")) return(NULL)
        input <- ctx$infer(outer$receiver)
        if (is.null(input)) return(NULL)
        ordinary <- plain_name(input$names)
        if (all(ordinary)) return(input)
        return(frame_schema(input$names[ordinary], input$origins[ordinary], complete = FALSE))
    }
    NULL
}
