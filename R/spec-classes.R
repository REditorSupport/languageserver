# A declaration keeps its owning layer, including when inherited. Instance
# views select member kinds only after looking for the nearest override.
spec_class_instance <- function(descriptor, visibility = "public", kinds = NULL, exact = TRUE) {
    if (is.null(descriptor)) return(list())
    list(type = descriptor$instance_type, class_descriptor = descriptor, class_instance = TRUE,
        class_visibility = visibility, class_kinds = kinds, class_exact = exact)
}

spec_class_members <- function(instance, kinds) {
    visible <- unlist(instance$class_visibility, use.names = FALSE)
    allowed <- unlist(kinds, use.names = FALSE)
    if (!is.null(instance$class_kinds)) allowed <- intersect(allowed, instance$class_kinds)
    result <- list()
    complete <- TRUE
    for (visibility in visible) {
        layer <- instance$class_descriptor
        seen <- character()
        open <- FALSE
        while (!is.null(layer)) {
            current <- layer$sections[[visibility]]
            for (key in setdiff(names(current), seen)) {
                member <- current[[key]]
                seen <- c(seen, key)
                if (!member$kind %in% allowed && !identical(member$kind, "unknown")) next
                if (open || !isTRUE(instance$class_exact)) {
                    member$origin <- NULL
                    member$value <- NULL
                }
                if (!is.null(result[[key]])) {
                    member$origin <- NULL
                    member$value <- NULL
                }
                result[[key]] <- member
            }
            open <- open || isTRUE(layer$uncertain[[visibility]])
            complete <- complete && !open && layer$complete
            layer <- layer$parent
        }
    }
    list(members = result, complete = complete && isTRUE(instance$class_exact))
}

spec_class_declare <- function(effect, call, out, ctx) {
    parent_node <- ctx$source(effect$parent, call)
    parent_known <- !parent_node || identical(ctx$text(parent_node), "NULL")
    parent <- NULL
    if (!parent_known) {
        value <- ctx$infer(parent_node)
        if (identical(value$type, effect$descriptor_type)) parent <- value$class_descriptor
    }
    descriptor <- list(instance_type = effect$instance_type, parent = parent,
        name = ctx$literal(ctx$source(effect$name, call)),
        sections = list(public = list(), private = list()), uncertain = list(),
        complete = identical(effect$coverage, "all_properties") && (parent_known || !is.null(parent)))
    methods <- integer()
    for (section in effect$sections) {
        at <- ctx$source(section$from, call)
        if (!at || identical(ctx$text(at), "NULL")) next
        fields <- ctx$call(at)
        vis <- section$visibility
        if (is.null(fields) || !identical(fields$name, "list") || !ctx$is_base("list", at)) {
            descriptor$uncertain[[vis]] <- TRUE
            next
        }
        for (arg in fields$args) {
            if (!nzchar(arg$name) || !length(arg$node) || !arg$node) {
                descriptor$uncertain[[vis]] <- TRUE
                next
            }
            node <- arg$node
            body <- ctx$s$function_close[[node]] > 0L
            kind <- section$entry_kind
            if (kind == "function_or_field") {
                kind <- if (body) "method" else if (class_literal_row(ctx$s, node,
                    c("NUM_CONST", "STR_CONST", "NULL_CONST"))) "field" else "unknown"
            }
            member <- list(kind = kind, origin = ctx$origin(arg$tag))
            if (body && kind %in% c("method", "active")) methods <- c(methods, node)
            if (identical(section$value_from, "initializer") && !body) {
                member$value <- ctx$infer(node)
                member$initializer <- TRUE
            }
            if (identical(section$value_from, "declared_class")) {
                prop <- ctx$infer(node)
                if (identical(prop$type, effect$descriptor_type)) {
                    member$value <- spec_class_instance(prop$class_descriptor, exact = FALSE)
                }
            }
            if (!is.null(descriptor$sections[[vis]][[arg$name]])) member <- list(kind = "unknown")
            descriptor$sections[[vis]][[arg$name]] <- member
        }
    }
    for (node in methods) {
        for (scope in effect$method_scope) {
            layer <- if (scope$from == "declaring_parent") parent else descriptor
            view <- spec_class_instance(layer, unlist(scope$visibility, use.names = FALSE),
                unlist(scope$kinds, use.names = FALSE))
            ctx$bind(scope$symbol, view, scope = node)
        }
        ctx$defer(node)
    }
    out$type <- effect$descriptor_type
    out$class_descriptor <- descriptor
    out$identity <- paste0("descriptor:", call$node)
    out$mutable_descriptor <- TRUE
    out
}

spec_classes_effect <- function(effect, call, out, ctx) {
    if (effect$op == "classes.declare") return(spec_class_declare(effect, call, out, ctx))
    if (effect$op == "classes.instantiate") {
        desc <- ctx$infer(ctx$source(effect$descriptor, call))
        if (isTRUE(desc$class_instance)) return(list())
        instance <- spec_class_instance(desc$class_descriptor)
        if (length(instance)) {
            instance$identity <- paste0("instance:", call$node)
            instance$mutable_instance <- TRUE
        }
        return(instance)
    }
    if (effect$op != "classes.member") return(list())
    object <- ctx$infer(ctx$source(effect$object, call))
    if (!isTRUE(object$class_instance) || !identical(object$type, effect$instance_type)) return(list())
    if (identical(call$kind, "operator")) {
        layer <- object$class_descriptor
        while (!is.null(layer)) {
            if (length(layer$name) && ctx$dispatch_changed(call$name, paste0(call$name, ".", layer$name), call$node)) return(list())
            layer <- layer$parent
        }
    }
    key <- ctx$source(effect$key, call)
    if (!key) return(list())
    name <- if (effect$key_form == "string") ctx$literal(key) else ctx$name(key)
    if (is.null(name)) return(list())
    visible <- spec_class_members(object, effect$kinds)
    members <- visible$members
    schema <- list(names = as.character(names(members)), origins = unname(lapply(members, "[[", "origin")),
        complete = visible$complete)
    member <- if (nzchar(name)) members[[name]]
    ctx$mark(key, schema = schema, name = name, origin = member$origin,
        binding = if (is.null(member)) "unknown" else "member", kind = "class-member")
    if (isTRUE(member$initializer)) {
        # An initializer can come from a superclass or an incompletely modeled
        # parent; either may replace the declared field before returning self.
        layer <- object$class_descriptor
        while (!is.null(layer)) {
            if (length(layer$sections$public$initialize) || isTRUE(layer$uncertain$public)) return(list())
            layer <- layer$parent
        }
    }
    if (is.null(member$value)) list() else member$value
}
