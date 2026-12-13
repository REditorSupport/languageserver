# Source operands are never evaluated. Traverse an accepted syntax snapshot in
# execution order and retain only inferred facts and references for editor requests.
spec_runtime_registry <- function(workspace, document) {
    if (isTRUE(workspace$open_documents_only) || isFALSE(lsp_settings$get("package_semantics"))) return(NULL)
    p <- document$parse_data
    pkgs <- unique(c(p$member_data$packages, p$packages, workspace$imported_packages))
    if (!length(pkgs)) return(NULL)
    registry <- spec_registry(workspace, pkgs)
    if (!length(registry$rules) || !any(names(registry$packages) %in% pkgs)) return(NULL)
    registry
}

spec_analyze <- function(workspace, document, registry) {
    parsed <- document$parse_data
    s <- parsed$syntax_data
    count <- length(s$token)
    if (!count) return(NULL)
    tree <- spec_query_structure(document, parsed)
    if (is.null(tree)) return(NULL)
    by_node <- function() new.env(hash = TRUE, parent = emptyenv())
    cache_calls <- by_node()
    states <- by_node()
    facts <- by_node()
    marks <- by_node()
    identities <- by_node()
    invalid <- by_node()
    dependencies <- by_node()
    bindings <- by_node()
    pending <- integer()
    visited_methods <- integer()
    in_method <- FALSE
    role <- NULL
    depth <- 0L
    remaining <- 40000L
    scopes <- integer(count)
    # Compact snapshots omit function_scope. Parent precedes nested children
    # in the traversal, and parser row numbers need not have that ordering.
    scope_at <- function(node) {
        if (!length(node) || !node) return(0L)
        if (scopes[[node]]) return(scopes[[node]] - 1L)
        parent <- s$parent_row[[node]]
        value <- if (!parent || s$function_close[[parent]]) parent else scope_at(parent)
        scopes[[node]] <<- value + 1L
        value
    }
    origin <- function(node) {
        if (!length(node) || !node) return(NULL)
        a <- spec_atom(s, node)
        r <- navigation_range(document, s, if (a) a else node)
        if (a && s$token[[a]] == "STR_CONST") r <- class_literal_range(r, s$text[[a]])
        location(document$uri, r)
    }
    text_at <- function(node) {
        if (!length(node) || !node) return("")
        a <- spec_atom(s, node)
        if (a) return(s$text[[a]])
        if (s$line1[[node]] == s$line2[[node]]) {
            return(substr(document$line0(s$line1[[node]] - 1L), s$col1[[node]], s$col2[[node]]))
        }
        ""
    }
    bind <- function(name, fact, scope = 0L, at = 0L, attached = FALSE) {
        key <- paste(scope, name, sep = "/")
        old <- bindings[[key]]
        if (attached && !is.null(old) && !isTRUE(old$attached)) return(invisible(NULL))
        bindings[[key]] <- list(fact = fact, attached = attached, at = at)
        invisible(NULL)
    }
    lookup <- function(name, scope, at) {
        if (!extension_string(name) || !nzchar(name)) return(NULL)
        local_scope <- scope
        repeat {
            value <- bindings[[paste(scope, name, sep = "/")]]
            if (!is.null(value)) {
                # A closure can run after another write to its outer binding.
                # Its lexical shadow remains real even when its value is unknown.
                if (in_method && scope != local_scope && (value$at > at ||
                        length(parsed$navigation_data$by_name[[name]]) > 1L)) return(list(fact = list()))
                return(value)
            }
            if (!scope) break
            scope <- scope_at(scope)
        }
        NULL
    }
    # Known effects on object identities are shared across aliases. Unknown
    # mutations lose precise facts even if one such alias is still in scope.
    current <- function(fact) {
        if (!is.null(fact$identity)) {
            if (isTRUE(invalid[[fact$identity]])) return(list())
            schema <- identities[[fact$identity]]
            if (!is.null(schema)) fact$schema <- schema
        }
        fact
    }
    mark <- function(node, schema = NULL, name = NULL, origin = NULL, binding = NULL, diagnostic = NULL, profile = TRUE, kind = NULL) {
        if (!length(node) || !node) return(invisible(NULL))
        atom <- spec_atom(s, node)
        key <- as.character(if (atom) atom else node)
        new <- list(schema = schema, name = name, origin = origin, binding = binding,
            diagnostic = diagnostic, profile = profile, kind = kind)
        old <- marks[[key]]
        if (!is.null(old) && !identical(old, new)) {
            new$schema <- spec_schema_join(old$schema, schema)
            if (!identical(old$origin, origin)) new$origin <- NULL
            if (!identical(old$binding, binding)) new$binding <- "unknown"
            if (!identical(old$diagnostic, diagnostic)) new$diagnostic <- NULL
        }
        marks[[key]] <- new
        invisible(NULL)
    }
    is_base <- function(name, node) {
        view <- get_call(node)
        if (!is.null(view) && identical(view$name, name) && !is.null(view$package)) {
            return(identical(view$package, "base") && is.null(lookup("::", scope_at(node), node)))
        }
        is.null(lookup(name, scope_at(node), node))
    }
    get_call <- function(node) {
        if (!length(node) || !node) return(NULL)
        key <- as.character(node)
        if (!exists(key, cache_calls, inherits = FALSE)) cache_calls[[key]] <- spec_call(tree, node)
        cache_calls[[key]]
    }
    active_package <- function(package, name, node) {
        if (!is.null(lookup(name, scope_at(node), node))) return(FALSE)
        extension_attached_root(workspace, document, parsed,
            function(n, at) as.integer(!is.null(lookup(n, scope_at(at), at))), package, name, node)
    }
    dispatch_changed <- function(generic, method = NULL, at = 0L) {
        idx <- parsed$reference_index$by_name
        dynamic <- c("registerS3method", "method<-", "registerS7method")
        if (is.environment(idx) && any(vapply(dynamic, exists, logical(1L), envir = idx, inherits = FALSE))) return(TRUE)
        length(method) && !is.null(lookup(method, scope_at(at), at))
    }
    guard <- function(g, call) {
        actual <- ctx$source(g$source, call)
        if (g$test == "omitted") {
            if (g$source$ref == "dots") return(!length(actual))
            if (g$source$ref == "arg") {
                name <- g$source$name %s3_or% call$formals[g$source$position]
                return(length(name) == 1L && !name %in% names(call$matched$named))
            }
            return(FALSE)
        }
        if (!is.numeric(actual) || length(actual) != 1L || !actual) return(FALSE)
        if (g$test == "type") return(identical(infer(actual)$type, g$id))
        atom <- spec_atom(s, actual)
        if (!atom || !s$token[[atom]] %in% c("STR_CONST", "NUM_CONST", "NULL_CONST")) return(FALSE)
        literal <- tryCatch(str2lang(s$text[[atom]]), error = function(e) quote(expr = ))
        if (is.numeric(literal) && is.numeric(g$value)) return(isTRUE(literal == g$value))
        identical(literal, g$value)
    }
    ctx <- list(s = s, structure = tree, rules = registry$rules, document = document, workspace = workspace, call = get_call,
        scope = scope_at, name = function(node) spec_name(s, node), text = text_at, is_base = is_base,
        literal = function(node) {
            a <- spec_atom(s, node)
            if (a && s$token[[a]] == "STR_CONST") class_token_text(s$text[[a]])
        },
        children = function(node) if (length(node) && node) syntax_children(s, node) else integer(),
        mark = mark, origin = origin, local = function(name, scope, at) lookup(name, scope, at)$fact,
        bind = bind, defer = function(node) pending <<- c(pending, node),
        source = spec_source, role = function() role,
        depend = function(path, stamp) dependencies[[path]] <- stamp,
        dispatch_changed = dispatch_changed,
        lexical = function(name, node) lookup(name, scope_at(node), node)$fact$binding_origin,
        get_identity = function(key) identities[[key]],
        set_identity = function(key, schema) identities[[key]] <- schema)
    reference <- function(node, name) {
        value <- lookup(name, scope_at(node), node)
        if (is.null(value)) return(list())
        fact <- current(value$fact)
        target <- fact$origin %s3_or% fact$binding_origin
        if (!is.null(target)) {
            mark(node, name = name, origin = target, binding = if (isTRUE(value$attached)) "module" else "lexical",
                profile = isTRUE(value$attached))
        }
        fact
    }
    # Resolve the callee/receiver and guards before applying any rule effects.
    # A collision declines the entire event; no list-order override is implied.
    matched_rule <- function(call, object, callable) {
        kind <- call$kind
        if (kind == "call" && !is.null(callable$type)) kind <- "invoke"
        rules <- spec_candidates(registry, kind, name = call$name,
            type = if (kind == "invoke") callable$type else if (kind != "operator") object$type)
        selected <- NULL
        for (rule in rules) {
            m <- rule$match
            either <- identical(m$receiver_operand, "either")
            dispatch_operand <- call$receiver
            if (kind == "call") {
                owner <- call$package %s3_or% callable$export_package
                name <- callable$export_name %s3_or% call$name
                if (!identical(name, m$export) || !(identical(owner, rule$package) ||
                        (is.null(owner) && active_package(rule$package, name, call$node)))) next
            } else if (kind == "invoke") {
                if (!identical(callable$type, m$callee_type)) next
            } else if (length(m$root)) {
                if (!(identical(object$export_package, rule$package) && identical(object$export_name, m$root)) &&
                        !(is.null(object$export_package) && identical(ctx$name(call$receiver), m$root) &&
                            active_package(rule$package, m$root, call$node))) next
            } else if (either) {
                # S3 Ops considers both operands. A different class can select
                # a competing method even when one operand has the modeled tag.
                ops <- call$operands
                if (!length(ops) || length(ops) > 2L) next
                matches <- vapply(call$operand_values, function(fact) identical(fact$type, m$receiver_type), logical(1L))
                if (!any(matches) || any(!vapply(ops[!matches], function(n) spec_expression_scalar(ctx, n), logical(1L)))) next
                dispatch_operand <- ops[[match(TRUE, matches)]]
            } else if (!identical(m$receiver_type, object$type)) next
            candidate <- call
            candidate$owner <- rule$package
            candidate$spec_version <- rule$spec_version
            candidate$formals <- rule$formals
            candidate$matched <- spec_match_args(call, rule$formals)
            if (is.null(candidate$matched) || !spec_dots_known(rule$dots, candidate$matched$dots, ctx)) next
            if (!is.null(m$dispatch)) {
                # Only the class proved by the dispatch operand can select a
                # class-specific implementation. Unknown receivers can have
                # arbitrary S3 methods, including for a qualified generic.
                arg <- if (kind == "operator") dispatch_operand else {
                    formal <- utils::head(rule$formals, 1L)
                    if (length(formal)) candidate$matched$named[[formal]]$node
                }
                runtime <- if (kind == "operator" && !is.null(call$operand_values)) {
                    call$operand_values[[match(arg, call$operands)]]$r_classes
                } else infer(arg, role = role)$r_classes
                if (!length(runtime)) next
                choices <- paste(call$name, c(runtime, "default"), sep = ".")
                if (either && any(vapply(paste("Ops", runtime, sep = "."), function(method) {
                    dispatch_changed("Ops", method, call$node)
                }, logical(1L)))) next
                if (!m$dispatch$s3_method %in% choices || any(vapply(choices[seq_len(match(m$dispatch$s3_method, choices))],
                        function(method) dispatch_changed(call$name, method, call$node), logical(1L)))) next
            }
            if (!is.null(rule$syntax)) {
                hit <- spec_rule_syntax_matches(rule, tree, call$node)
                if (is.na(hit)) return(NULL)
                if (!hit) next
                candidate$captures <- spec_rule_captures(rule, tree, call$node)
            }
            if (!all(vapply(rule$when, guard, FALSE, call = candidate))) next
            if (!is.null(selected)) return(NULL)
            selected <- list(rule = rule, call = candidate)
        }
        selected
    }
    set_fact <- function(key, node, value) {
        # Queries can inspect output schemas. Receiver descriptors, method
        # environments and duplicate lexical reads are only needed during analysis.
        if (!is.null(value$schema) && !spec_atom(s, node)) facts[[key]] <- list(schema = value$schema)
        value
    }
    dynamic_writer <- function(call) {
        identical(call$kind, "call") && call$name %in% c("assign", "rm", "remove", "load", "source", "sys.source",
            "attach", "detach") && (is.null(call$package) || call$package == "base")
    }
    forget_bindings <- function() {
        for (key in ls(bindings, all.names = TRUE)) {
            value <- bindings[[key]]
            invalidate(value$fact)
            value$fact <- list()
            bindings[[key]] <- value
        }
        invisible(NULL)
    }
    # An opaque conditional may write through a local name or an alias. Widen
    # the reachable identities and bindings without executing either branch.
    uncertain_writes <- function(node) {
        nodes <- tree$ids[[node]]
        while (length(nodes)) {
            remaining <<- remaining - length(nodes)
            if (remaining <= 0L) stop("package semantic analysis budget exhausted")
            next_nodes <- integer()
            for (id in nodes) {
                n <- tree$rows[[id]]
                kind <- tree$kinds[[id]]
                if (kind == "function_def") next
                parts <- spec_children(tree, id)
                if (kind == "for_loop") {
                    variable <- tree$rows[parts[tree$roles[parts] == "variable"]]
                    bind(ctx$name(variable), list(), scope_at(n), n)
                }
                if (kind == "assignment") {
                    lhs <- tree$rows[parts[tree$roles[parts] == "target"]]
                    name <- ctx$name(lhs)
                    if (length(name)) bind(name, list(), scope_at(n), n)
                    else {
                        setter <- get_call(lhs)
                        target <- if (length(setter$operands)) setter$receiver else if (length(setter$args)) setter$args[[1L]]$node
                        name <- ctx$name(target)
                        if (length(name)) {
                            invalidate(lookup(name, scope_at(n), n)$fact)
                            bind(name, list(), scope_at(n), n)
                        }
                    }
                }
                call <- get_call(n)
                if (!is.null(call)) {
                    if (dynamic_writer(call)) forget_bindings()
                    for (arg in call$args) {
                        name <- ctx$name(arg$node)
                        if (length(name)) invalidate(lookup(name, scope_at(n), n)$fact)
                    }
                    if (length(call$receiver)) {
                        name <- ctx$name(call$receiver)
                        if (length(name)) invalidate(lookup(name, scope_at(n), n)$fact)
                    }
                }
                next_nodes <- c(next_nodes, parts)
            }
            nodes <- next_nodes
        }
    }
    invalidate <- function(value) {
        for (key in c(value$identity, value$possible_identities)) {
            if (isTRUE(value$mutable_descriptor) || isTRUE(value$mutable_instance)) invalid[[key]] <- TRUE
            else identities[[key]] <- spec_table_schema()
        }
    }
    evaluate <- function(node) {
        id <- tree$ids[[node]]
        if (!id) return(list())
        kind <- tree$kinds[[id]]
        parts <- spec_children(tree, id)
        atom <- if (kind %in% c("identifier", "string", "number", "constant", "placeholder")) tree$tokens[[id]] else 0L
        if (atom) {
            if (s$token[[atom]] %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL")) {
                name <- ctx$name(node)
                value <- reference(node, name)
                if (length(value) || !is.null(lookup(name, scope_at(node), node))) return(value)
                owners <- registry$exports[[name]]
                for (pkg in owners) if (active_package(pkg, name, node)) return(list(export_package = pkg, export_name = name))
                return(list())
            }
            return(list())
        }
        if (kind == "function_def") {
            pending <<- c(pending, node)
            return(list())
        }
        if (kind == "assignment") {
            lhs <- tree$rows[parts[tree$roles[parts] == "target"]]
            rhs <- tree$rows[parts[tree$roles[parts] == "value"]]
            name <- ctx$name(lhs)
            val <- infer(rhs)
            if (!is.null(name)) {
                if (tree$spellings[[id]] %in% c("<<-", "->>")) {
                    invalidate(lookup(name, scope_at(node), node)$fact)
                    bind(name, list(), scope = 0L, at = node)
                } else {
                    val$binding_origin <- origin(lhs)
                    bind(name, val, scope_at(node), node)
                }
            } else {
                # Replacement functions and subscript assignment may change shape.
                assign_call <- get_call(lhs)
                if (!is.null(assign_call)) {
                    target <- if (length(assign_call$operands)) assign_call$receiver else if (length(assign_call$args)) assign_call$args[[1L]]$node
                    old <- infer(target)
                    invalidate(old)
                    if (length(ctx$name(target))) bind(ctx$name(target), list(), scope_at(node), node)
                }
            }
            return(val)
        }
        if (kind == "conditional") {
            infer(tree$rows[[parts[[1L]]]])
            branches <- tree$rows[parts[-1L]]
            # Only combine pure reads. A conditional write cannot be committed
            # as an unconditional lexical binding or object mutation.
            vals <- lapply(branches, function(n) {
                if (spec_atom(s, n)) return(infer(n))
                uncertain_writes(n)
                list()
            })
            if (length(vals) == 2L && !is.null(vals[[1L]]$type) && identical(vals[[1L]]$type, vals[[2L]]$type)) {
                return(list(type = vals[[1L]]$type, r_classes = if (identical(vals[[1L]]$r_classes, vals[[2L]]$r_classes)) vals[[1L]]$r_classes,
                    schema = spec_schema_join(vals[[1L]]$schema, vals[[2L]]$schema),
                    possible_identities = unique(c(vals[[1L]]$identity, vals[[2L]]$identity))))
            }
            return(list())
        }
        if (kind %in% c("for_loop", "while_loop", "repeat_loop")) {
            uncertain_writes(node)
            return(list())
        }
        if (kind == "block") {
            val <- list()
            for (n in tree$rows[parts]) val <- infer(n)
            return(val)
        }
        call <- get_call(node)
        if (is.null(call)) return(list())
        op <- call$name
        if (op %in% c("::", ":::") && call$kind == "operator") {
            if (op == "::" && is_base("::", node)) return(list(export_package = ctx$name(call$operands[[1L]]),
                export_name = ctx$name(call$operands[[2L]])))
            return(list())
        }
        if (call$kind == "operator" && !is_base(op, node)) return(list())
        if (call$kind == "member" && !is_base("$", node)) return(list())
        if (!is.null(call$package) && !is_base("::", node)) return(list())
        if (identical(call$kind, "call") && op == "data.frame" &&
                (identical(call$package, "base") || is.null(call$package) && is_base(op, node))) {
            return(spec_table_base(call, ctx))
        }
        if (identical(call$kind, "operator") && op == "|>") {
            right <- get_call(call$operands[[2L]])
            if (is.null(right) || !right$kind %in% c("call","member")) return(list())
            if (any(vapply(right$args, function(a) identical(ctx$text(a$node), "_"), logical(1L)))) return(list())
            right$args <- c(spec_args(call$operands[[1L]]), right$args)
            return(apply_call(right))
        }
        apply_call(call)
    }
    apply_call <- function(call) {
        object <- if (length(call$receiver)) infer(call$receiver, role = role) else list()
        if (call$kind == "operator" && length(call$operands) <= 2L) {
            # Match and combine must share these facts. Re-inferring the left
            # subtree at each phase makes a nested expression exponential.
            candidates <- spec_candidates(registry, "operator", name = call$name)
            for (candidate in candidates) {
                if (identical(candidate$match$receiver_operand, "either")) {
                    call$operand_values <- c(list(object), lapply(call$operands[-1L], infer, role = role))
                    break
                }
            }
        }
        callable <- if (call$kind == "call" && is.null(call$package)) reference(call$callee, call$name) else list()
        if (call$kind == "call" && !is.null(callable$export_name)) {
            call$package <- callable$export_package
            call$name <- callable$export_name
        }
        selected <- matched_rule(call, object, callable)
        if (!is.null(selected)) {
            out <- list()
            for (effect in selected$rule$effects) {
                domain <- sub("\\..*", "", effect$op)
                out <- switch(domain,
                    core = {
                        out$type <- effect$id
                        if (!is.null(effect$s3_classes)) out$r_classes <- unname(unlist(effect$s3_classes, use.names = FALSE))
                        out
                    },
                    table = spec_table_effect(effect, selected$call, out, ctx),
                    expressions = spec_expression_effect(effect, selected$call, out, ctx),
                    context = spec_context_effect(effect, selected$call, out, ctx),
                    modules = spec_modules_effect(effect, selected$call, out, ctx),
                    classes = spec_classes_effect(effect, selected$call, out, ctx))
                if (is.null(out)) return(list())
            }
            return(out)
        }
        if (call$kind == "operator" && call$name == "(" && length(call$operands) == 1L) return(object)
        if (call$kind == "operator" && call$name %in% c(extension_infix, "!") &&
                (isTRUE(object$legacy_column) || (length(call$operands) == 2L && spec_expression_scalar(ctx, call$receiver)))) {
            legacy <- spec_table_legacy_operator(call, object, ctx)
            if (!is.null(legacy)) return(legacy)
        }
        if (call$kind == "member") {
            # The member access in obj$method() is also a navigable operator.
            infer(call$callee)
            invalidate(object)
        }
        # Dynamic loading and name-based writers can replace any binding in
        # scope. Conditional outcomes never preserve a stale known value.
        if (dynamic_writer(call)) {
            forget_bindings()
            return(list())
        }
        for (arg in call$args) {
            if (!arg$node) next
            val <- infer(arg$node, role = NULL)
            if (call$kind == "call") invalidate(val)
        }
        list()
    }
    infer <- function(node, role = NULL) {
        if (!length(node) || !node) return(list())
        key <- as.character(node)
        if (is.null(role) && exists(key, states, inherits = FALSE)) return(current(states[[key]]))
        if (remaining <= 0L || depth >= 160L) stop("package semantic analysis budget exhausted")
        remaining <<- remaining - 1L
        depth <<- depth + 1L
        old_role <- ctx$role()
        set_role(role)
        on.exit({set_role(old_role); depth <<- depth - 1L})
        value <- evaluate(node)
        if (is.null(role)) states[[key]] <- value
        set_fact(key, node, current(value))
    }
    set_role <- function(x) role <<- x
    ctx$infer <- infer
    roots <- tree$rows[spec_children(tree, 1L)]
    # Discard unrelated top-level scalar declarations using the existing
    # reference index. Keep every name with a read, including masking bindings.
    nav <- parsed$navigation_data
    refs <- parsed$reference_index
    if (length(roots) > 64L && length(nav$value)) {
        values <- nav$value
        simple <- which(values > 0L & nav$node %in% roots)
        start <- s$child_start[values[simple]]
        end <- s$child_end[values[simple]]
        child <- s$children[start]
        scalar <- start == end & s$token[child] %in% c("NUM_CONST", "STR_CONST", "NULL_CONST")
        id <- simple[which(scalar)]
        used <- refs$name[!refs$is_definition]
        # A name used via a special operator or by the attachment resolver
        # may be absent from the ordinary-symbol index.
        names <- s$text[nav$name[id]]
        skip <- id[!names %in% used & grepl("^[A-Za-z][A-Za-z0-9_.]*$", names) &
            !names %in% c("library", "require")]
        roots <- roots[!roots %in% nav$node[skip]]
    }
    for (root in roots) infer(root)
    in_method <- TRUE
    while (length(pending)) {
        todo <- setdiff(unique(pending), visited_methods)
        pending <- integer()
        if (!length(todo)) break
        for (fn in todo) {
            visited_methods <- c(visited_methods, fn)
            outer_ids <- identities
            outer_invalid <- invalid
            identities <- list2env(as.list(outer_ids), parent = emptyenv())
            invalid <- list2env(as.list(outer_invalid), parent = emptyenv())
            parts <- spec_children(tree, tree$ids[[fn]])
            params <- parts[tree$roles[parts] == "parameter"]
            for (param in params) {
                tag <- tree$rows[[spec_children(tree, param)[[1L]]]]
                bind(ctx$name(tag), list(binding_origin = origin(tag)), fn, tag)
            }
            body <- tree$rows[parts[tree$roles[parts] == "body"]]
            if (length(body)) infer(body)
            identities <- outer_ids
            invalid <- outer_invalid
        }
    }
    list(facts = as.list(facts), marks = as.list(marks), dependencies = as.list(dependencies))
}

spec_document_model <- function(workspace, document, registry = NULL) {
    parsed <- document$parse_data
    if (is.null(parsed$syntax_data) || !identical(document$version, parsed$version) ||
            isTRUE(parsed$has_line_directive)) return(NULL)
    if (is.null(registry)) registry <- spec_runtime_registry(workspace, document)
    if (!length(registry$rules)) return(NULL)
    identity <- list(version = document$version, parse = parsed$navigation_data$cache,
        registry = registry$revision, imports = workspace$namespace_file_mt, packages = workspace$s3_revision,
        module_search = spec_module_search_context(registry))
    cached <- document$spec_model
    if (!is.null(cached) && identical(identity, cached$identity)) {
        deps <- cached$value$dependencies
        if (!length(deps) || all(vapply(names(deps), function(path) {
            identical(deps[[path]], spec_module_dependency(path, workspace))
        }, logical(1L)))) return(cached$value)
    }
    result <- tryCatch(spec_analyze(workspace, document, registry), error = function(e) {
        logger$info("package semantics: ", conditionMessage(e))
        NULL
    })
    # A document owns at most its latest accepted immutable model.
    document$spec_model <- if (as.numeric(utils::object.size(result)) <= 4 * 1024^2) {
        list(identity = identity, value = result)
    }
    result
}

spec_site <- function(workspace, document, point, registry = NULL) {
    if (!check_r_region(document, point)) return(NULL)
    model <- spec_document_model(workspace, document, registry)
    if (is.null(model)) return(NULL)
    p <- document$parse_data
    s <- p$syntax_data
    row <- navigation_token(p, point$row + 1L, point$col + 1L,
        c("SYMBOL", "SYMBOL_FUNCTION_CALL", "STR_CONST", "SLOT"))
    if (!length(row) || !row || s$line1[[row]] != point$row + 1L) return(NULL)
    mark <- model$marks[[as.character(row)]]
    if (is.null(mark)) return(NULL)
    token <- if (s$token[[row]] == "STR_CONST") extension_reference_token(document, point, s, row)
    if (is.null(token)) {
        start <- s$col1[[row]] - 1L
        end <- s$col2[[row]]
        if (point$col < start || point$col > end || s$token[[row]] == "STR_CONST") return(NULL)
        token <- list(prefix = substr(document$line0(point$row), start + 1L, point$col), quote = NULL,
            range = navigation_range(document, s, row))
    }
    list(mark = mark, token = token)
}
