# Compiler and physical planner for the native syntax query language. The R reader supplies notation. Only this grammar is executed.
syntax_query_roles <- list(
    program = "body", assignment = c("target", "value"), call = c("callee", "argument"),
    argument = c("name", "value"), member = c("receiver", "name"), namespace = c("package", "name"),
    binary = c("left", "right"), unary = "value", block = "body", group = "value",
    function_def = c("parameter", "body"), parameter = c("name", "default"),
    subscript = c("receiver", "argument"), conditional = c("condition", "consequence", "alternative"),
    for_loop = c("variable", "sequence", "body"), while_loop = c("condition", "body"), repeat_loop = "body",
    loop_control = NULL, identifier = NULL, string = NULL, number = NULL, constant = NULL, placeholder = NULL
)

syntax_query_compile_text <- function(text) {
    if (!is.character(text) || length(text) != 1L || is.na(text) || nchar(text, "bytes") > 8192L) {
        stop("Expected one query of at most 8192 bytes")
    }
    expr <- str2lang(text)
    state <- new.env(parent = emptyenv())
    state$portable <- state$concrete <- FALSE
    state$operators <- 0L
    check_size <- function(depth) {
        state$operators <- state$operators + 1L
        if (depth > 32L || state$operators > 128L) stop("Query exceeds compilation limits")
    }
    check_properties <- function(names) {
        if (any(names %in% c("row", "line", "col", "end_line", "end_col"))) state$concrete <- TRUE
        if (any(names %in% c("start", "end", "width", "field"))) state$portable <- TRUE
    }
    symbol <- function(x) {
        if (!is.symbol(x)) stop("Expected a name")
        name <- as.character(x)
        if (!length(name) || !grepl("^[A-Za-z][A-Za-z0-9_]*$", name)) stop("Invalid capture name")
        name
    }
    head_of <- function(x) {
        if (!is.call(x) || !is.symbol(x[[1L]])) stop("Expected a query operator")
        as.character(x[[1L]])
    }
    arguments <- function(x) {
        args <- as.list(x)[-1L]
        if (is.null(names(args))) names(args) <- rep("", length(args))
        args
    }
    text_set <- function(x) {
        string_literal <- function(v) is.character(v) && length(v) == 1L && !is.na(v)
        if (string_literal(x)) return(x)
        if (head_of(x) != "c") stop("Expected literal text or c(literals)")
        args <- arguments(x)
        if (!length(args) || any(nzchar(names(args))) || !all(vapply(args, string_literal, logical(1)))) {
            stop("Expected a nonempty list of text literals")
        }
        unname(vapply(args, identity, character(1)))
    }
    pattern <- function(x, depth = 1L) {
        check_size(depth)
        op <- head_of(x)
        args <- arguments(x)
        if (op == "@" && length(args) == 2L) {
            p <- pattern(args[[1L]], depth + 1L)
            p$bind <- unique(c(p$bind, symbol(args[[2L]])))
            p$captures <- union(p$captures, p$bind)
            return(p)
        }
        if (op == "(" && length(args) == 1L) return(pattern(args[[1L]], depth + 1L))
        if (op == "either") {
            if (length(args) < 2L || any(nzchar(names(args)))) stop("either requires alternatives")
            branches <- lapply(args, pattern, depth = depth + 1L)
            captures <- branches[[1L]]$captures
            if (!all(vapply(branches, function(b) setequal(b$captures, captures), logical(1)))) {
                stop("All alternatives must bind the same captures")
            }
            return(list(op = op, branches = branches, bind = character(), captures = captures))
        }
        if (!op %in% c("node", "r_node", names(syntax_query_roles))) stop("Unknown node kind: ", op)
        raw <- NULL
        if (length(args) && !nzchar(names(args)[[1L]])) {
            raw <- text_set(args[[1L]])
            args <- args[-1L]
        }
        if (op == "r_node") state$concrete <- TRUE else if (op != "node") state$portable <- TRUE
        tokens <- NULL
        if (op == "r_node") {
            tokens <- raw
            raw <- NULL
            pos <- which(names(args) == ".text")
            if (length(pos) > 1L) stop("Duplicate text constraint")
            if (length(pos)) {
                raw <- text_set(args[[pos]])
                args <- args[-pos]
            }
        }
        roles <- if (op == "node") unlist(syntax_query_roles, use.names = FALSE) else syntax_query_roles[[op]]
        axes <- c(".child", ".desc", ".parent", ".ancestor", ".next", ".prev", ".next_code", ".prev_code", ".before", ".after")
        check_properties(if (any(names(args) %in% roles)) "field")
        if (any(names(args) %in% c(".next", ".prev", ".next_code", ".prev_code", ".before", ".after"))) {
            state$concrete <- TRUE
        }
        if (any(!names(args) %in% c(roles, axes))) stop("Invalid child role or axis for ", op)
        edge <- function(arg) {
            if (head_of(arg) != "absent") return(pattern(arg, depth + 1L))
            inner <- arguments(arg)
            if (length(inner) != 1L || nzchar(names(inner))) stop("absent requires one positional pattern")
            child <- pattern(inner[[1L]], depth + 1L)
            if (length(child$captures)) stop("absent requires a capture-free pattern")
            child$negative <- TRUE
            child
        }
        edges <- lapply(args, edge)
        captures <- unique(as.character(unlist(lapply(edges, "[[", "captures"), use.names = FALSE)))
        list(op = op, raw = raw, tokens = tokens, edges = edges, bind = character(), captures = captures)
    }
    predicate <- function(x, captures, depth = 1L) {
        check_size(depth)
        if (is.character(x) || is.numeric(x) || is.logical(x)) {
            if (length(x) != 1L || is.na(x)) stop("Expected a scalar predicate literal")
            return(list(op = "literal", value = x))
        }
        op <- head_of(x)
        args <- arguments(x)
        if (any(nzchar(names(args)))) stop("Predicate operands are positional")
        if (op == "(" && length(args) == 1L) return(predicate(args[[1L]], captures, depth + 1L))
        if (op == "param" && length(args) == 1L && is.character(args[[1L]]) && !is.na(args[[1L]])) {
            return(list(op = op, name = args[[1L]]))
        }
        if (op %in% c("text", "kind", "field", "ordinal", "start", "end", "width", "row", "line", "col", "end_line", "end_col") && length(args) == 1L) {
            check_properties(op)
            name <- symbol(args[[1L]])
            if (!name %in% captures) stop("Unbound predicate capture: ", name)
            return(list(op = op, name = name))
        }
        if (!op %in% c("==", "!=", "<", "<=", ">", ">=", "&", "|") || length(args) != 2L) {
            stop("Unknown predicate or wrong arity: ", op)
        }
        list(op = op, left = predicate(args[[1L]], captures, depth + 1L),
            right = predicate(args[[2L]], captures, depth + 1L))
    }
    if (head_of(expr) != "select") stop("Expected select(pattern, captures...)")
    args <- arguments(expr)
    where <- which(names(args) == "where")
    if (length(where) && !identical(where, length(args))) stop("where must occur once, last")
    condition <- if (length(where)) args[[where]]
    if (length(where)) args <- args[-where]
    if (length(args) < 2L || nzchar(names(args)[[1L]])) stop("Expected a pattern and output names")
    root <- pattern(args[[1L]])
    fields <- c("id", "start", "end", "text", "kind", "field", "ordinal", "width", "row", "line", "col", "end_line", "end_col")
    outputs <- args[-1L]
    columns <- names(outputs)
    sources <- character(length(outputs))
    properties <- integer(length(outputs))
    for (i in seq_along(outputs)) {
        expr <- outputs[[i]]
        if (is.symbol(expr)) {
            sources[[i]] <- symbol(expr)
        } else {
            property <- match(head_of(expr), fields[-1L])
            operands <- arguments(expr)
            if (is.na(property) || length(operands) != 1L || nzchar(names(operands)) ||
                    !nzchar(columns[[i]])) stop("Expected a named property of one capture")
            properties[[i]] <- property
            sources[[i]] <- symbol(operands[[1L]])
        }
        if (!nzchar(columns[[i]])) columns[[i]] <- sources[[i]]
    }
    if (anyDuplicated(columns) || !all(sources %in% root$captures) ||
            any(!grepl("^[A-Za-z][A-Za-z0-9_]*$", columns))) stop("Invalid projection")
    check_properties(fields[properties + 1L])
    captures <- unique(sources)
    render <- if (any(properties != 0L) || anyDuplicated(sources)) cbind(match(sources, captures), properties)
    filter <- if (length(where)) predicate(condition, root$captures)
    # A conjunct on the root span can narrow a kind posting. The full where
    # expression still runs on all witnesses surviving this optimization.
    bounds <- function(p) {
        if (is.null(p)) return(list())
        if (p$op == "&") return(c(bounds(p$left), bounds(p$right)))
        if (!p$op %in% c("<", "<=", ">", ">=")) return(list())
        if (!(p$left$op == "start" && p$op %in% c("<", "<=") ||
                    p$left$op == "end" && p$op %in% c(">", ">="))) return(list())
        if (!p$left$name %in% root$bind || !p$right$op %in% c("literal", "param")) return(list())
        list(p)
    }
    if (state$portable && state$concrete) stop("Use a single syntax vocabulary per query")
    profile <- if (state$concrete) "concrete" else if (state$portable) "portable" else "any"
    limits <- bounds(filter)
    list(profile = profile, root = root, columns = columns, render = render,
        vm = syntax_query_bytecode(root, captures, filter, limits))
}

# Instructions use one-based PCs and capture slots. Each negative constraint
# gets a separate existential subprogram sharing the same tree and work budget.
syntax_query_bytecode <- function(root, columns, filter, limits) {
    captures <- root$captures
    builder <- new.env(parent = emptyenv())
    builder$pool <- builder$code <- builder$tests <- builder$pending <- list()
    builder$params <- character()
    types <- new.env(parent = emptyenv())
    slot <- function(name) match(name, captures)
    constant <- function(value) {
        if (is.character(value)) value <- enc2utf8(value)
        builder$pool[[length(builder$pool) + 1L]] <- value
        length(builder$pool)
    }
    emit <- function(op, arg = 0L) {
        builder$code[[length(builder$code) + 1L]] <- as.integer(c(op, arg))
        length(builder$code)
    }
    patch <- function(pc) builder$code[[pc]][[2L]] <- length(builder$code) + 1L
    write_pattern <- function(p) {
        if (p$op == "either") {
            jumps <- integer()
            for (i in seq_along(p$branches)) {
                more <- i < length(p$branches)
                if (more) split <- emit(6L)
                write_pattern(p$branches[[i]])
                if (more) {
                    jumps <- c(jumps, emit(7L))
                    patch(split)
                }
            }
            for (pc in jumps) patch(pc)
        } else {
            if (p$op == "r_node") {
                if (length(p$tokens)) emit(11L, constant(p$tokens))
            } else if (p$op != "node") {
                emit(1L, constant(p$op))
            }
            if (!is.null(p$raw)) emit(2L, constant(p$raw))
        }
        for (name in p$bind) emit(3L, slot(name))
        for (i in seq_along(p$edges)) {
            edge <- p$edges[[i]]
            axis <- constant(names(p$edges)[[i]])
            if (isTRUE(edge$negative) || !length(edge$captures)) {
                op <- if (isTRUE(edge$negative)) 8L else 10L
                builder$pending[[length(builder$pending) + 1L]] <- list(pc = emit(op), axis = axis, edge = edge)
            } else {
                emit(4L, axis)
                write_pattern(edge)
                emit(5L)
            }
        }
    }
    write_pattern(root)
    emit(9L)
    i <- 1L
    while (i <= length(builder$pending)) {
        sub <- builder$pending[[i]]
        patch(sub$pc)
        emit(4L, sub$axis)
        write_pattern(sub$edge)
        emit(9L)
        i <- i + 1L
    }
    # Unify parameter types at compilation. An equality between two parameters
    # can leave a shared type variable for the request to instantiate.
    resolve <- function(type) {
        while (!is.null(types[[type]])) type <- types[[type]]
        type
    }
    unify <- function(a, b) {
        a <- resolve(a)
        b <- resolve(b)
        if (a == b) return()
        if (startsWith(a, "?")) types[[a]] <- b
        else if (startsWith(b, "?")) types[[b]] <- a
        else stop("Incompatible predicate types: ", a, " and ", b)
    }
    pred_ops <- c("literal", "param", "text", "kind", "field", "ordinal", "start", "end", "width",
        "==", "!=", "<", "<=", ">", ">=", "&", "|", "row", "line", "col", "end_line", "end_col")
    write_test <- function(expr) {
        op <- expr$op
        arg <- 0L
        if (op == "literal") {
            arg <- constant(expr$value)
            type <- syntax_query_scalar_type(expr$value)
        } else if (op == "param") {
            if (!nzchar(expr$name)) stop("Expected a parameter name")
            builder$params <- union(builder$params, expr$name)
            arg <- match(expr$name, builder$params)
            type <- paste0("?", expr$name)
        } else if (!is.null(expr$name)) {
            arg <- slot(expr$name)
            type <- if (op %in% c("text", "kind", "field")) "string" else "number"
        } else {
            a <- write_test(expr$left)
            b <- write_test(expr$right)
            unify(a, b)
            if (op %in% c("&", "|")) unify(a, "boolean")
            if (op %in% c("<", "<=", ">", ">=")) unify(a, "number")
            type <- "boolean"
        }
        builder$tests[[length(builder$tests) + 1L]] <- c(match(op, pred_ops), arg)
        type
    }
    if (!is.null(filter)) unify(write_test(filter), "boolean")
    signature <- if (length(builder$params)) {
        vapply(paste0("?", builder$params), resolve, character(1), USE.NAMES = FALSE)
    } else {
        character()
    }
    bound_code <- function(p) {
        op <- match(p$op, c("<", "<=", ">", ">="))
        term <- p$right
        if (term$op == "param") c(op, 2L, match(term$name, builder$params)) else c(op, 1L, constant(term$value))
    }
    seed <- list(if (root$op == "r_node") root$tokens else if (!root$op %in% c("node", "either")) root$op, if (length(root$raw)) enc2utf8(root$raw),
        if (length(limits)) do.call(rbind, lapply(limits, bound_code)))
    list(code = do.call(rbind, builder$code),
        tests = if (length(builder$tests)) do.call(rbind, builder$tests) else matrix(integer(), nrow = 0L, ncol = 2L),
        pool = builder$pool, projection = slot(columns), params = builder$params, signature = signature, seed = seed)
}

syntax_query_scalar_type <- function(value) {
    if (length(value) != 1L || !is.atomic(value) || is.object(value) || is.na(value)) {
        stop("Expected a scalar query value")
    }
    switch(typeof(value), integer = , double = "number", character = "string", logical = "boolean",
        stop("Unsupported query value"))
}

#' @rdname syntax_query_compile
#' @export
syntax_query_run <- function(plan, index, params = list(), budget = 1e6L, roots = NULL) {
    format_rows <- function(cols) structure(stats::setNames(cols, plan$columns), class = "data.frame", row.names = .set_row_names(length(cols[[1L]])))
    empty <- function() {
        cols <- rep(list(integer()), length(plan$columns))
        if (!is.null(plan$render)) cols[plan$render[, 2L] %in% 3:5] <- list(character())
        format_rows(cols)
    }
    if (index$status != "complete") return(list(status = "unavailable", rows = empty(), reason = index$reason))
    if (length(budget) != 1L || !is.numeric(budget) || !is.finite(budget) || budget < 0) stop("Invalid budget")
    if ((plan$profile == "portable" && !is.null(index$concrete)) ||
            (plan$profile == "concrete" && is.null(index$concrete))) stop("Query vocabulary and snapshot differ")
    vm <- plan$vm
    arguments <- list()
    if (length(vm$params)) {
        arguments <- params[vm$params]
        actual <- vapply(arguments, syntax_query_scalar_type, character(1), USE.NAMES = FALSE)
        signature <- vm$signature
        variables <- startsWith(signature, "?")
        signature[variables] <- actual[match(signature[variables], signature)]
        if (!identical(actual, signature)) stop("Incompatible query parameter type")
        for (i in which(actual == "string")) arguments[[i]] <- enc2utf8(arguments[[i]])
    }
    if (!is.null(index$concrete)) {
        result <- .Call("ls_query_match_rows", index$concrete, vm$code, vm$tests, vm$pool, arguments,
            vm$seed[[1L]], vm$projection, as.double(budget), plan$render, as.integer(roots),
            is.null(roots), PACKAGE = "languageserver")
    } else {
        if (!is.null(roots)) stop("Row anchors require a concrete syntax tree")
        result <- .Call("ls_query_match", index$resident, vm$code, vm$tests, vm$pool, arguments,
            vm$seed, vm$projection, as.double(budget), plan$render, PACKAGE = "languageserver")
    }
    if (is.null(result)) return(list(status = "budget", rows = empty(), reason = "Query exhausted work budget"))
    list(status = "complete", rows = format_rows(result))
}

# Queries supplied by providers are compiled once per process. Bound the cache
# so clients compiling generated expressions cannot pin arbitrary plans.
syntax_query_plans <- new.env(hash = TRUE, parent = emptyenv())
#' Compile and run declarative syntax queries
#'
#' @description Run a parser-independent structural pattern over an immutable
#'   snapshot of R source. The query is compiled as data and never evaluated as R.
#' @param text One query string. See the language specification installed in
#'   `system.file("syntax-query.md", package = "languageserver")`.
#' @param source Source text or lines, joined with LF between elements.
#' @param data Optional accepted `utils::getParseData()` result from the same
#'   source revision, for the R parser.
#' @param parser Parser supplying the immutable native index.
#' @param plan A plan returned by `syntax_query_compile()`.
#' @param index An index returned by `syntax_query_index()`.
#' @param params Named list of scalar values for `param("name")` predicates.
#' @param budget Maximum native work units. Exhaustion discards partial matches.
#' @param roots Optional row anchors for internal concrete parser-row views.
#'   Omit this argument for portable source indexes.
#' @return `syntax_query_compile()` returns a reusable plan.
#'   `syntax_query_index()` returns a process-local snapshot index.
#'   `syntax_query_run()` returns `status` and a data frame of projected
#'   `rows`. Status is `"complete"`, `"unavailable"` or `"budget"`. The last
#'   two also return a reason. Portable source ranges are half-open UTF-8 bytes.
#' @examples
#' q <- syntax_query_compile("select(assignment(target=identifier()@n), name=text(n))")
#' syntax_query_run(q, syntax_query_index("score <- 2"))$rows
#' @export
syntax_query_compile <- function(text) {
    if (!is.character(text) || length(text) != 1L || is.na(text) || !nzchar(text) ||
            nchar(text, "bytes") > 8192L) stop("Expected a query string of at most 8192 bytes")
    # R environment keys are limited to 10,000 bytes.
    plan <- syntax_query_plans[[text]]
    if (is.null(plan)) {
        plan <- syntax_query_compile_text(text)
        if (length(syntax_query_plans) >= 512L) rm(list = ls(syntax_query_plans, all.names = TRUE),
            envir = syntax_query_plans)
        syntax_query_plans[[text]] <- plan
    }
    plan
}

#' @rdname syntax_query_compile
#' @export
syntax_query_index <- function(source, data = NULL, parser = c("r", "tree-sitter")) {
    parser <- match.arg(parser)
    unavailable <- function(reason) list(status = "unavailable", reason = reason)
    if (typeof(source) == "externalptr") {
        index <- .Call("ls_query_snapshot_tree", source, PACKAGE = "languageserver")
        if (is.character(index)) return(unavailable(index))
        return(list(status = "complete", resident = index))
    } else {
        stopifnot(is.character(source), !anyNA(source))
        source <- enc2utf8(paste(source, collapse = "\n"))
        if (nchar(source, "bytes") > 262144L || grepl("\r", source, fixed = TRUE) ||
                grepl("(?m)^#line(?:\\s|$)", source, perl = TRUE)) return(unavailable("source outside portable limits"))
        if (parser == "tree-sitter") {
            tree <- tree_sitter_new(source)
            on.exit(tree_sitter_release(list(tree)))
            return(syntax_query_index(tree))
        } else {
            if (is.null(data)) {
                # Base R consults this option independently of keep.source.
                if (!isTRUE(getOption("keep.parse.data", TRUE))) {
                    previous <- options(keep.parse.data = TRUE)
                    on.exit(options(previous), add = TRUE)
                }
                sf <- srcfilecopy("<query>", strsplit(source, "\n", fixed = TRUE)[[1L]])
                expr <- tryCatch(parse(text = source, srcfile = sf, keep.source = TRUE), error = function(e) NULL)
                if (is.null(expr)) return(unavailable("R parser rejected source"))
                data <- utils::getParseData(sf)
            }
            snapshot <- .Call("ls_query_snapshot_r", source, data, PACKAGE = "languageserver")
        }
    }
    if (is.character(snapshot)) return(unavailable(snapshot))
    list(status = "complete", resident = .Call("ls_query_index", snapshot, PACKAGE = "languageserver"))
}

# Keep a bounded set of indexes in this process, separate from serializable
# document data. Matching uses the identity of the immutable source columns.
syntax_query_row_cache <- new.env(parent = emptyenv())
syntax_query_for_rows <- function(syntax) {
    if (is.null(syntax)) return(list(status = "unavailable", reason = "missing syntax"))
    if (is.data.frame(syntax)) syntax <- syntax_parse_data(syntax)
    if (is.null(syntax$parent_row)) return(list(status = "unavailable", reason = "missing adjacency"))
    index <- .Call("ls_query_cached_rows", syntax, syntax_query_row_cache, PACKAGE = "languageserver")
    list(status = "complete", concrete = index)
}

syntax_query_rows <- function(syntax, text, params = list(), roots = NULL) {
    result <- syntax_query_run(syntax_query_compile(text), syntax_query_for_rows(syntax), params,
        budget = 1e9, roots = roots)
    if (identical(result$status, "complete")) result$rows
}

# Compile a single-column row selector for frequent scalar lookups. A plain
# anchored child projection can read the accepted index's adjacency in place.
# Other patterns execute the same validated program through the general VM.
syntax_query_row_reader <- function(text) {
    plan <- syntax_query_compile(text)
    root <- plan$root
    if (length(plan$columns) != 1L || is.null(plan$render) || plan$render[1L, 2L] != 8L) {
        stop("The row reader requires one row(capture) projection")
    }
    edges <- root$edges
    if (identical(root$op, "r_node") && !length(root$bind) && !length(root$tokens) && !length(root$raw) &&
            identical(names(edges), ".child") && !nrow(plan$vm$tests)) {
        child <- edges[[1L]]
        if (identical(child$op, "r_node") && !length(child$edges) && !length(child$raw) &&
                !length(child$tokens) && !isTRUE(child$negative) && length(child$bind) == 1L) {
            return(function(index, row) {
                .Call("ls_query_children", index$child_start, index$child_end, index$children,
                    row, PACKAGE = "languageserver")
            })
        }
    }
    function(index, row) {
        result <- syntax_query_run(plan, syntax_query_for_rows(index), roots = row, budget = 1e9)
        if (result$status == "complete") result$rows[[1L]]
    }
}

syntax_children <- local({
    read <- syntax_query_row_reader("select(r_node(.child=r_node()@c), child=row(c))")
    function(index, row) {
        if (!row) return(index$roots)
        read(index, row)
    }
})
