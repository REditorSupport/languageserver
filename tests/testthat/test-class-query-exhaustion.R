skip_on_cran()

test_that("class query exhaustion preserves complete worker indexes and hierarchy replies", {
    # The constructors in this block exercise reconstruction from syntax.
    # Nested factories also have hierarchy records outside the declaration model.
    code <- c("{",
        'Parent <- R6::R6Class("Parent")',
        'Child <- R6::R6Class("Child", inherit = Parent, public = list("read" = function(x) x, value = 1L))',
        'Entity <- methods::setClass("Entity", contains = c("Root", "Other"), slots = c("item slot" = "numeric"))',
        'Reference <- methods::setRefClass("Reference", contains = "Root", fields = list(value = "numeric"), methods = list(run = function() value))',
        'methods::setMethod("show", "Entity", function(object) object)',
        'factory <- function() R6::R6Class("Nested", inherit = "Parent", public = list(run = function() 1L))',
        "}", "Nested")
    maps <- function(index) {
        lapply(index[c("members", "supertypes", "subtypes")], as.list, all.names = TRUE, sorted = TRUE)
    }
    read <- function() {
        f <- provider_fixture(code)
        p <- f$document$parse_data
        f$workspace$type_hierarchy_cache <- collections::dict()
        f$workspace$get_definitions_for_uri <- function(uri) p$definitions
        item <- function(name) {
            def <- list(name = name, uri = f$uri, classType = "R6")
            list(name = name, uri = f$uri, data = list(contextUri = f$uri, definition = def))
        }
        list(worker = maps(p$class_data),
            rebuilt = maps(class_parse_data(f$uri, code, NULL, p$syntax_data, p$definitions)),
            symbols = document_symbol_reply(1L, f$uri, f$workspace, f$document, list(hierarchicalDocumentSymbolSupport = TRUE))$result,
            super = type_hierarchy_supertypes_reply(2L, f$workspace, item("Nested"))$result,
            sub = type_hierarchy_subtypes_reply(3L, f$workspace, item("Parent"))$result,
            prepare = prepare_type_hierarchy_reply(4L, f$uri, f$workspace, f$document, list(row = 8L, col = 2L))$result)
    }
    queries <- character()
    fail <- NULL
    state <- local_exhaust_queries(function(text, caller) {
        record <- grepl("hit=row(x)", text, fixed = TRUE)
        if (!record && !identical(caller, class_query_sites) && !identical(caller, class_parse_data) &&
                !identical(caller, type_hierarchy_source_lookup)) return(FALSE)
        queries <<- union(queries, text)
        identical(text, fail)
    })
    complete <- read()
    member_names <- function(type, name) vapply(complete$worker$members[[class_index_key(type, name)]], `[[`, "", "name")
    expect_identical(member_names("R6", "Child"), c("read", "value"))
    expect_identical(member_names("S4", "Entity"), c("item slot", "show"))
    expect_identical(member_names("RefClass", "Reference"), c("value", "run"))
    expect_identical(vapply(complete$super, `[[`, "", "name"), "Parent")
    expect_identical(vapply(complete$prepare, `[[`, "", "name"), "Nested")
    expect_gt(length(complete$symbols), 0L)
    for (query in queries) {
        fail <- query
        before <- state$count
        expect_identical(read(), complete, info = query)
        expect_gt(state$count, before)
    }
})

test_that("a complete empty candidate query keeps class preparation on the fast path", {
    code <- "ordinary <- function(x) x"
    f <- provider_fixture(code)
    p <- f$document$parse_data
    classes <- class_parse_data(f$uri, code, stop("empty query forced XML"),
        p$syntax_data, p$definitions)
    expect_identical(classes$bytes, 0)
    expect_length(as.list(classes$members), 0L)
    expect_length(as.list(classes$supertypes), 0L)
    expect_length(as.list(classes$subtypes), 0L)
})

test_that("deep accepted syntax retains class records after projection exhaustion without XML", {
    code <- c(paste(rep("1", 300L), collapse = " + "),
        '{ Widget <- R6::R6Class("Widget", inherit = Base, public = list(run = function() 1L)) }')
    syntax <- syntax_parse_data(utils::getParseData(parse(text = code, keep.source = TRUE)))
    expect_gt(syntax$max_depth, 256L)
    uri <- "file:///deep-class.R"
    definitions <- list(Widget = list(type = "R6", name = "Widget"))
    read <- function() {
        index <- class_parse_data(uri, code, stop("deep syntax forced through XML"), syntax, definitions)
        lapply(index[c("members", "supertypes", "subtypes")], as.list, sorted = TRUE)
    }
    complete <- read()
    key <- class_index_key("R6", "Widget")
    expect_identical(complete$members[[key]][[1L]]$name, "run")
    expect_identical(complete$supertypes[[key]][[1L]]$name, "Base")
    state <- local_exhaust_queries(function(text, caller) {
        identical(caller, class_parse_data) || identical(caller, class_query_sites) || grepl("hit=row(x)", text, fixed = TRUE)
    })
    expect_identical(read(), complete)
    expect_gt(state$count, 0L)
})
