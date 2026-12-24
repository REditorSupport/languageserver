# Captured mapping nodes retain their source environment. Only a completed
# composition can resolve them against a particular layer's data.
spec_context_effect <- function(effect, call, out, ctx) {
    source <- function(ref) ctx$source(ref, call)
    value <- function(ref) ctx$infer(source(ref))
    role <- effect$role
    if (effect$op == "context.capture") {
        entries <- list()
        for (ref in effect$inputs) {
            args <- if (ref$ref == "dots") source(ref) else list(list(name = ref$name, node = source(ref)))
            for (arg in args) {
                if (!arg$node) next
                key <- arg$name
                if (!nzchar(key)) return(list())
                key <- effect$aliases[[key]] %s3_or% key
                if (!key %in% effect$keys || !is.null(entries[[key]])) return(list())
                entries[[key]] <- arg$node
            }
        }
        out$mapping <- list(role = role, entries = entries)
    } else if (effect$op %in% c("context.defaults", "context.override")) {
        data <- source(effect$data)
        mapping <- source(effect$mapping)
        capture <- if (mapping) ctx$infer(mapping)$mapping
        if (mapping && !identical(ctx$text(mapping), "NULL") && !identical(capture$role, role)) return(list())
        absent_data <- !data || identical(ctx$text(data), "NULL")
        schema <- if (!absent_data) ctx$infer(data)$schema
        if (effect$op == "context.defaults") {
            out$plot <- list(role = role, schema = schema, entries = capture$entries)
        } else {
            at <- source(effect$inherit)
            flag <- if (!at) TRUE else switch(ctx$text(at), "TRUE" = TRUE, "FALSE" = FALSE, NA)
            out$layer <- list(role = role, schema = schema, use_parent = absent_data,
                entries = capture$entries, inherit = flag)
        }
    } else if (effect$op == "context.compose") {
        parent <- value(effect$parent)$plot
        child <- value(effect$child)$layer
        if (!identical(parent$role, role) || !identical(child$role, role)) return(list())
        # Use only the declared standard path. Source method registrations can
        # override any step, even when argument categories are unchanged.
        if (any(vapply(effect$dispatch, function(d) {
            generic <- sub("^.*::", "", d$generic)
            method <- d$s3_method
            !identical(d$owner, call$owner) || ctx$dispatch_changed(generic, method)
        }, logical(1L)))) return(list())
        input <- if (child$use_parent) parent$schema else child$schema
        entries <- if (isTRUE(child$inherit)) parent$entries else list()
        entries[names(child$entries)] <- child$entries
        for (node in entries) spec_table_mask(ctx, node, input, "data-mask")
        if (is.na(child$inherit)) {
            for (key in setdiff(names(parent$entries), names(child$entries))) {
                spec_table_mask(ctx, parent$entries[[key]], NULL, "data-mask")
            }
        }
        out$plot <- parent
    }
    out
}
