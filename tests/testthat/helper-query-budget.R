# Exercise the real VM budget on a small fixture. Select only the index
# under test so that independent queries still use their normal limits.
local_exhaust_queries <- function(select, env = parent.frame()) {
    run <- syntax_query_rows
    state <- new.env(parent = emptyenv())
    state$count <- 0L
    testthat::local_mocked_bindings(syntax_query_rows = function(syntax, text, params = list(), roots = NULL) {
        if (select(text, sys.function(-1L))) {
            result <- syntax_query_execute(syntax_query_plan(text), syntax_query_for_rows(syntax),
                params, roots = roots, budget = 0L)
            if (identical(result$status, "budget")) {
                state$count <- state$count + 1L
                return(NULL)
            }
        }
        run(syntax, text, params, roots)
    }, .package = "languageserver", .env = env)
    state
}
