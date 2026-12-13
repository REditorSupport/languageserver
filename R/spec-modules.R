# Read module declarations from source. Every potential path before the chosen
# candidate is a dependency, so opening or creating a higher-priority module
# invalidates clients of the old one.
spec_module_open <- function(path, workspace) {
    if (is.null(workspace$documents)) return(NULL)
    doc <- workspace$documents$get(path_to_uri(path), NULL)
    if (!is.null(doc) && isTRUE(doc$is_open)) doc
}

spec_module_dependency <- function(path, workspace) {
    doc <- spec_module_open(path, workspace)
    if (!is.null(doc)) return(list(kind = "open", version = doc$version))
    info <- file.info(path, extra_cols = FALSE)
    if (is.na(info$size) || info$isdir) return(list(kind = "missing"))
    real <- normalizePath(path, winslash = "/", mustWork = FALSE)
    # On case-insensitive file systems io.R can be reached as io.r.
    # Preserve the candidate spelling and the URI of the actual file.
    if (basename(real) != basename(path) && !nzchar(Sys.readlink(path))) return(list(kind = "missing"))
    list(kind = "disk", real = real, size = info$size, mtime = as.numeric(info$mtime),
        ctime = as.numeric(info$ctime))
}

spec_module_symbol <- function(s, node) {
    token <- class_literal_row(s, node, "SYMBOL")
    if (token) class_token_text(s$text[[token]])
}

# The query adapter has already grouped bracket arguments and named tags.
# The profile only interprets their meaning in a module import.
spec_module_path <- function(node, operator, ctx, depth = 0L) {
    if (depth > 32L) return(NULL)
    name <- spec_module_symbol(ctx$s, node)
    if (!is.null(name)) return(name)
    call <- ctx$call(node)
    if (!identical(call$name, operator) || length(call$operands) != 2L) return(NULL)
    left <- spec_module_path(call$operands[[1L]], operator, ctx, depth + 1L)
    right <- spec_module_symbol(ctx$s, call$operands[[2L]])
    if (length(left) && length(right)) c(left, right)
}

spec_module_import_spec <- function(effect, arg, ctx) {
    if (!length(arg$node) || !arg$node) return(NULL)
    node <- arg$node
    # In "./io[x]", the attachment applies to the final path segment.
    segments <- character()
    call <- ctx$call(node)
    if (identical(call$name, effect$path_operator) && length(call$operands) == 2L) {
        segments <- spec_module_path(call$operands[[1L]], effect$path_operator, ctx)
        if (!length(segments)) return(NULL)
        node <- call$operands[[2L]]
        call <- ctx$call(node)
    }
    bracket <- identical(call$name, effect$attach_operator)
    leaf <- spec_module_symbol(ctx$s, if (bracket) call$receiver else node)
    if (!length(leaf) || leaf %in% c(".", "..")) return(NULL)
    path <- c(segments, leaf)
    if (any(!nzchar(path) | grepl("[/\\\\:]", path))) return(NULL)
    attach <- character()
    if (bracket) {
        for (entry in call$args[-1L]) {
            # box::use(./io[]) is valid R syntax but establishes no namespace alias.
            if (!entry$node) return(NULL)
            target <- spec_module_symbol(ctx$s, entry$node)
            if (!length(target)) return(NULL)
            alias <- if (nzchar(entry$name)) entry$name else target
            if (alias %in% names(attach)) return(NULL)
            attach[alias] <- target
        }
    }
    alias <- if (nzchar(arg$name)) arg$name else if (!bracket) leaf
    list(path = path, alias = alias, attach = attach)
}

spec_module_export_calls <- function(rules) {
    calls <- list()
    for (r in rules) {
        if (!identical(r$match$kind, "call")) next
        key <- paste(r$package, r$match$export, sep = "::")
        supported <- is.null(r$syntax) && !length(r$when) && !length(r$match$dispatch) && length(r$effects) == 1L && identical(r$effects[[1L]]$op, "modules.exports") &&
            identical(r$effects[[1L]]$names$ref, "dots")
        calls[[key]] <- is.null(calls[[key]]) && supported
    }
    calls
}

spec_module_exports <- function(doc, effect, rules) {
    content <- doc$content
    if (sum(nchar(content, type = "bytes")) > 256L * 1024L) return(NULL)
    parsed <- doc$parse_data
    if (!is.null(parsed) && identical(parsed$version, doc$version)) {
        if (isTRUE(parsed$parse_error) || length(parsed$partial_incomplete_lines)) return(NULL)
    } else {
        expr <- tryCatch(parse(text = normalize_parse_content(content), keep.source = TRUE), error = function(e) NULL)
        if (is.null(expr)) return(NULL)
        parsed <- list(syntax_data = syntax_parse_data(utils::getParseData(expr)), extension_source = content)
    }
    s <- parsed$syntax_data
    if (length(s$token) > 32000L) return(NULL)
    tree <- spec_query_structure(doc, parsed)
    if (is.null(tree)) return(NULL)
    # Recognize only top-level local assignments of inert values and export
    # calls. An unmatched statement can change bindings, so withhold exports.
    assigns <- syntax_query_execute(syntax_query_plan(
        "select(program(body=assignment(c('<-', '=', '->'), target=identifier()@key,
            value=node()@value)@site), site, key, value_kind=kind(value))"), tree$index)
    calls <- syntax_query_execute(syntax_query_plan(
        "select(program(body=call(callee=namespace('::', package=identifier()@pkg,
            name=identifier()@fun))@site), site, pkg=text(pkg), fun=text(fun))"), tree$index)
    if (assigns$status != "complete" || calls$status != "complete") return(NULL)
    roots <- s$roots[s$token[s$roots] %in% c("expr", "expr_or_assign_or_help")]
    defs <- assigns$rows
    allowed <- defs$value_kind %in% c("function_def", "string", "number", "identifier", "constant")
    defs <- defs[allowed, , drop = FALSE]
    decl <- match(roots, tree$rows[defs$site], nomatch = 0L)
    ops <- calls$rows
    invokes <- match(roots, tree$rows[ops$site], nomatch = 0L)
    if (any(!decl & !invokes)) return(NULL)
    exports <- tagged <- character()
    has_explicit <- FALSE
    declared <- list()
    operations <- spec_module_export_calls(rules)
    for (i in seq_along(roots)) {
        row <- roots[[i]]
        if (decl[[i]]) {
            id <- spec_atom(s, tree$rows[[defs$key[[decl[[i]]]]]])
            if (!id) return(NULL)
            name <- class_token_text(s$text[[id]])
            declared[[name]] <- location(doc$uri, navigation_range(doc, s, id))
            line <- s$line1[[row]] - 1L
            while (line >= 1L) {
                comment <- trimws(content[[line]])
                if (!startsWith(comment, "#'")) break
                if (identical(trimws(substring(comment, 3L)), effect$export_tag)) {
                    tagged <- c(tagged, name)
                    break
                }
                line <- line - 1L
            }
        } else {
            k <- invokes[[i]]
            key <- paste(class_token_text(ops$pkg[[k]]), class_token_text(ops$fun[[k]]), sep = "::")
            if (!isTRUE(operations[[key]]) || "::" %in% names(declared)) return(NULL)
            call <- spec_call(tree, row)
            if (is.null(call)) return(NULL)
            has_explicit <- TRUE
            for (arg in call$args) {
                if (nzchar(arg$name) || !arg$node) return(NULL)
                name <- spec_module_symbol(s, arg$node)
                if (!length(name)) return(NULL)
                exports <- c(exports, name)
            }
        }
    }
    keys <- if (has_explicit) unique(exports) else if (length(tagged)) unique(tagged) else
        if (identical(effect$legacy, "visible-top-level")) names(declared)[!startsWith(as.character(names(declared)), ".")]
    keys <- as.character(keys)
    if (any(!keys %in% names(declared))) return(NULL)
    list(names = keys, origins = unname(declared[keys]), complete = has_explicit || length(tagged) > 0L ||
            identical(effect$legacy, "visible-top-level"))
}

# The policy identifies inert search-path settings in the target package's
# manifest. Relative search-path settings depend on the runtime working
# directory, which can differ from the server's. Decline that lookup.
spec_module_search <- function(search) {
    if (is.null(search)) return(character())
    env <- Sys.getenv(search$environment, unset = "")
    if (nzchar(env)) strsplit(env, .Platform$path.sep, fixed = TRUE)[[1L]] else getOption(search$option)
}

spec_module_search_context <- function(registry) {
    policies <- registry$module_searches
    lapply(policies, spec_module_search)
}

spec_module_lookup <- function(spec, effect, ctx, owner) {
    path <- spec$path
    if (length(path) == 1L) {
        namespaces <- ctx$workspace$namespaces
        ns <- if (!is.null(namespaces)) namespaces$get(path[[1L]], NULL)
        if (is.null(ns) || !isNamespaceLoaded(path[[1L]])) return(NULL)
        keys <- c(ns$get_symbols(TRUE), ns$get_symbols(FALSE))
        return(list(names = keys, origins = vector("list", length(keys)), complete = TRUE))
    }
    root <- ctx$workspace$root
    caller <- path_from_uri(ctx$document$uri)
    if (!length(root) || !dir.exists(root) || !length(caller) || !nzchar(caller)) return(NULL)
    root <- normalizePath(root, winslash = "/", mustWork = TRUE)
    relative <- path[[1L]] %in% unlist(effect$relative_prefixes, use.names = FALSE)
    # Parent-directory markers only have meaning at the beginning of a
    # relative name. Token concatenation never turns a computed path into one.
    normal <- which(!path %in% c(".", ".."))
    if (!length(normal) || any(path[seq.int(normal[[1L]], length(path))] %in% c(".", ".."))) return(NULL)
    dirs <- dirname(caller)
    roots <- root
    if (!relative && !is.null(effect$search)) {
        dirs <- spec_module_search(effect$search)
        if (length(dirs) && (!is.character(dirs) || anyNA(dirs) || any(!nzchar(dirs)))) return(NULL)
        dirs <- if (length(dirs)) path.expand(dirs) else character()
        if (length(dirs) > 16L || any(!fs::is_absolute_path(dirs))) return(NULL)
        package <- find.package(owner, quiet = TRUE)
        if (length(package)) dirs <- c(dirs, file.path(package, effect$search$package_subdir))
        roots <- c(dirs, root)
        dirs <- c(dirs, dirname(caller))
    } else if (!relative) return(NULL)
    for (i in seq_along(dirs)) {
        base <- dirs[[i]]
        permitted <- normalizePath(roots[[i]], winslash = "/", mustWork = FALSE)
        stem <- file.path(base, paste(path, collapse = "/"))
        paths <- vapply(effect$candidates, function(x) fs::path_norm(sub("{path}", stem, x, fixed = TRUE)), "")
        for (candidate in unname(paths)) {
            # Record missing paths too: a new module in an earlier search
            # directory changes the meaning of an unchanged importer.
            if (dir.exists(permitted) && !project_helper_in_root(candidate, permitted)) return(NULL)
            stamp <- spec_module_dependency(candidate, ctx$workspace)
            ctx$depend(candidate, stamp)
            if (identical(stamp$kind, "missing")) next
            if (!dir.exists(permitted) || !project_helper_in_root(candidate, permitted)) return(NULL)
            doc <- spec_module_open(candidate, ctx$workspace)
            if (is.null(doc)) {
                if (stamp$size > 256L * 1024L) return(NULL)
                content <- tryCatch(read_text_lines(stamp$real), error = function(e) NULL)
                if (is.null(content)) return(NULL)
                doc <- Document$new(path_to_uri(stamp$real), language = "r", version = 1L, content = content)
            }
            return(spec_module_exports(doc, effect, ctx$rules))
        }
    }
    NULL
}

spec_modules_effect <- function(effect, call, out, ctx) {
    if (effect$op == "modules.member") {
        module <- ctx$infer(ctx$source(effect$module, call))
        key <- ctx$source(effect$key, call)
        if (!key || is.null(module$module_exports) ||
                ctx$dispatch_changed(call$name, effect$s3_method, call$node)) return(list())
        schema <- module$module_exports
        name <- ctx$name(key)
        if (is.null(name)) return(list())
        index <- match(name, schema$names, nomatch = 0L)
        target <- if (index) schema$origins[[index]]
        ctx$mark(key, schema = schema, name = name, origin = target, binding = if (index) "module" else "unknown")
        return(list(origin = target))
    }
    if (effect$op == "modules.exports") return(out)
    if (effect$op != "modules.import") return(list())
    for (arg in ctx$source(effect$declarations, call)) {
        spec <- spec_module_import_spec(effect, arg, ctx)
        if (is.null(spec)) next
        schema <- spec_module_lookup(spec, effect, ctx, call$owner)
        if (is.null(schema)) next
        attach <- spec$attach
        star <- attach == effect$wildcard
        if (any(!attach[!star] %in% schema$names)) next
        if (any(star)) {
            remaining <- setdiff(schema$names, attach[!star])
            attach <- c(attach[!star], stats::setNames(remaining, remaining))
        }
        scope <- ctx$scope(call$node)
        if (length(spec$alias)) ctx$bind(spec$alias, list(type = effect$module_type, module_exports = schema),
            scope = scope, at = call$node)
        for (alias in names(attach)) {
            index <- match(attach[[alias]], schema$names)
            ctx$bind(alias, list(origin = schema$origins[[index]]), scope = scope, at = call$node, attached = TRUE)
        }
    }
    out
}
