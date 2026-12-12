test_that("exhausted class and member projections preserve parse-worker indexes", {
    lines <- c("library(R6)", "Box <- R6Class('Box', public = list(",
        "  field = 1L, set = function(x, y = 2L) self$field <- x + y))",
        "f <- function(x = 1L) list(value = x)", "obj <- list(value = 1L)",
        "obj$value <- f()", "obj[['set']](1L)", "Box$new()$set(2L)")
    # Read the same data consumed by class navigation, source origins and
    # lazy function-body recovery, along with an independent provider index.
    read <- function() {
        parsed <- parse_document("file:///class-budget.R", lines)
        s <- parsed$syntax_data
        list(classes = lapply(parsed$class_data$declarations, function(x) x[c("type", "name", "range", "children")]),
            parts = as.list(member_function_parts(s)), origins = member_origin_tree(s, s)[-1L],
            members = member_navigation_syntax(parsed)[c("name", "kind", "row")],
            semantic = parsed$semantic_data$encoded)
    }
    queries <- character()
    fail <- NULL
    owners <- list(member_function_parts, class_source_declarations, member_origin_tree, member_navigation_syntax)
    state <- local_exhaust_queries(function(text, caller) {
        if (!any(vapply(owners, identical, logical(1L), caller))) return(FALSE)
        queries <<- union(queries, text)
        identical(text, fail)
    })
    expected <- read()
    expect_length(expected$classes, 1L)
    expect_gt(length(expected$parts), 0L)
    expect_true("field" %in% expected$members$name)
    for (query in queries) {
        fail <- query
        before <- state$count
        actual <- read()
        # An anchored query with no candidates can complete on a zero budget.
        if (state$count > before) expect_identical(actual, expected)
    }
    expect_gt(state$count, 5L)
})
