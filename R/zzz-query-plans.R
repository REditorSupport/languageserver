# Collated after the providers. Populate the namespace's serializable plan
# cache at package build time, so a new parse worker executes fixed rules
# without compiling each one on its first document. Only inspect syntax:
# provider bodies and their documents are never executed or evaluated here.
local({
    literals <- function(expr) {
        if (!is.call(expr)) return(character())
        args <- as.list(expr)
        fun <- args[[1L]]
        if (is.symbol(fun)) {
            op <- as.character(fun)
            slot <- switch(op, syntax_query_rows = 3L, syntax_query_compile = 2L,
                syntax_language_select = 3L, syntax_language_roots = 3L, syntax_language_rows = 3L, 0L)
            if (slot && length(args) >= slot && is.character(args[[slot]]) && length(args[[slot]]) == 1L) {
                return(args[[slot]])
            }
        }
        # Language calls can contain missing arguments, such as x[, 1L].
        unlist(lapply(seq_along(args), function(i) {
            if (is.call(args[[i]])) literals(args[[i]])
        }), use.names = FALSE)
    }
    namespace <- parent.env(environment())
    builtins <- c(navigation_assignment_pattern, navigation_function_pattern, symbol_assignment_patterns,
        package_r6_receiver_queries, roxygen_topic_binding_query)
    for (key in ls(namespace, all.names = TRUE)) {
        f <- namespace[[key]]
        if (is.function(f) && identical(environment(f), namespace)) builtins <- c(builtins, literals(body(f)))
    }
    for (text in unique(builtins)) syntax_query_compile(text)
})
