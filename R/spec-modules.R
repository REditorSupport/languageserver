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

spec_module_path <- function(s, node, operator, depth = 0L) {
    if (depth > 32L) return(NULL)
    name <- spec_module_symbol(s, node)
    if (!is.null(name)) return(name)
    parts <- syntax_children(s, node)
    if (length(parts) != 3L || s$text[[parts[[2L]]]] != operator) return(NULL)
    left <- spec_module_path(s, parts[[1L]], operator, depth + 1L)
    right <- spec_module_symbol(s, parts[[3L]])
    if (length(left) && length(right)) c(left, right)
}

spec_module_import_spec <- function(effect, arg, s) {
    if (!length(arg$node) || !arg$node) return(NULL)
    node <- arg$node
    # Slash has lower precedence than the attachment bracket. In "./io[x]",
    # the parse tree is "./(io[x])". Split the terminal segment from its prefix.
    segments <- character()
    parts <- syntax_children(s, node)
    if (length(parts) == 3L && s$text[[parts[[2L]]]] == effect$path_operator) {
        segments <- spec_module_path(s, parts[[1L]], effect$path_operator)
        if (!length(segments)) return(NULL)
        node <- parts[[3L]]
        parts <- syntax_children(s, node)
    }
    bracket <- length(parts) >= 3L && s$text[[parts[[2L]]]] == effect$attach_operator
    leaf <- spec_module_symbol(s, if (bracket) parts[[1L]] else node)
    if (!length(leaf) || leaf %in% c(".", "..")) return(NULL)
    path <- c(segments, leaf)
    if (any(!nzchar(path) | grepl("[/\\\\:]", path))) return(NULL)
    attach <- character()
    if (bracket) {
        if (s$text[[parts[[length(parts)]]]] != "]") return(NULL)
        items <- parts[-c(1L, 2L, length(parts))]
        items <- items[s$token[items] != "COMMENT"]
        group <- cumsum(s$text[items] == ",")
        groups <- split(items[s$text[items] != ","], group[s$text[items] != ","])
        for (entry in groups) {
            target <- spec_module_symbol(s, entry[[length(entry)]])
            if (!length(target)) return(NULL)
            alias <- if (length(entry) == 1L) target else if (length(entry) == 3L &&
                    s$token[[entry[[2L]]]] == "EQ_SUB") class_token_text(s$text[[entry[[1L]]]])
            if (!length(alias) || alias %in% names(attach)) return(NULL)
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
        supported <- !length(r$when) && !length(r$match$dispatch) && length(r$effects) == 1L && identical(r$effects[[1L]]$op, "modules.exports") &&
            identical(r$effects[[1L]]$names$ref, "dots")
        calls[[key]] <- is.null(calls[[key]]) && supported
    }
    calls
}

spec_module_exports <- function(doc, effect, rules) {
    content <- doc$content
    if (sum(nchar(content, type = "bytes")) > 256L * 1024L) return(NULL)
    s <- if (identical(doc$parse_data$version, doc$version) && !isTRUE(doc$parse_data$parse_error)) doc$parse_data$syntax_data
    if (is.null(s)) {
        expr <- tryCatch(parse(text = content, keep.source = TRUE), error = function(e) NULL)
        if (is.null(expr)) return(NULL)
        s <- syntax_parse_data(utils::getParseData(expr))
    }
    if (length(s$token) > 32000L) return(NULL)
    exports <- tagged <- character()
    has_explicit <- FALSE
    declared <- list()
    operations <- spec_module_export_calls(rules)
    for (row in s$roots[s$token[s$roots] %in% c("expr", "expr_or_assign_or_help")]) {
        parts <- syntax_children(s, row)
        if (length(parts) == 3L && s$token[[parts[[2L]]]] %in% c("LEFT_ASSIGN", "EQ_ASSIGN", "RIGHT_ASSIGN")) {
            key <- if (s$token[[parts[[2L]]]] == "RIGHT_ASSIGN") parts[[3L]] else parts[[1L]]
            id <- class_literal_row(s, key, "SYMBOL")
            if (!id) return(NULL)
            rhs <- if (s$token[[parts[[2L]]]] == "RIGHT_ASSIGN") parts[[1L]] else parts[[3L]]
            if (!s$function_close[[rhs]] &&
                    !class_literal_row(s, rhs, c("STR_CONST", "NUM_CONST", "SYMBOL", "NULL_CONST"))) return(NULL)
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
            call <- syntax_call_arguments(s, row)
            key <- if (!is.null(call$package)) paste(call$package, call$name, sep = "::")
            head <- if (!is.null(call)) syntax_children(s, parts[[1L]])
            if (!length(key) || !isTRUE(operations[[key]]) || length(head) != 3L ||
                    s$token[[head[[2L]]]] != "NS_GET" || "::" %in% names(declared)) return(NULL)
            has_explicit <- TRUE
            if (any(nzchar(names(call$values)))) return(NULL)
            for (arg in call$values) {
                name <- spec_module_symbol(s, arg)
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
        spec <- spec_module_import_spec(effect, arg, ctx$s)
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
