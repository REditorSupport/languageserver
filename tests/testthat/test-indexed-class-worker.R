# Compare the actual serialized maps against the XML implementation. A missing
# key and a stored empty list have different meanings to the provider fallback.
class_worker_maps <- function(index) {
    lapply(index[c("members", "supertypes", "subtypes")], as.list.environment, all.names = TRUE, sorted = TRUE)
}

class_worker_fixture <- function(lines, expect_xml = FALSE) {
    uri <- "file:///class-map.R"
    parsed <- parse_document(uri, lines, include_xml = FALSE)
    records <- new.env(parent = emptyenv())
    syntax <- syntax_parse_data(utils::getParseData(parse(text = lines, keep.source = TRUE)))
    class_source_declarations(syntax, lines, uri, class_index = records)
    xml <- syntax_xml(syntax)
    expected <- class_parse_data(uri, lines, xml, syntax, parsed$definitions)
    state <- new.env(parent = emptyenv())
    state$read <- FALSE
    xml_source <- function() {
        state$read <- TRUE
        xml
    }
    actual <- class_parse_data(uri, lines, xml_source(), syntax, parsed$definitions, records)
    expect_identical(state$read, expect_xml)
    expect_identical(class_worker_maps(actual), class_worker_maps(expected))
    expect_identical(class_worker_maps(parsed$class_data), class_worker_maps(expected))
    invisible(parsed)
}

test_that("class worker builds member and inheritance maps from current declarations", {
    lines <- c(
        "'\U0001f600'; Base <- R6::R6Class(public = list(x = 1))",
        'Alias <- R6::R6Class(r"(Escaped child)", inherit = Base, active = list("child attr" = function() 2L),',
        "    private = list(value = 1, `private method` = function(x) list(x = x)))",
        'S4Alias <- methods::setClass("S4Child", contains = c("Parent", "Other"), slots = c("slot name" = "numeric"))',
        'methods::setClass("Standalone", representation = methods::representation(x = "logical"))',
        'methods::setMethod("show", signature = c(object = "S4Child"), definition = function(object) "Other")',
        'methods::setRefClass("RefChild", contains = c("RefRoot", "RefRoot"),',
        '    fields = list("rc field" = "numeric"), methods = list(run = function() NULL))'
    )
    parsed <- class_worker_fixture(lines)
    expect_identical(names(parsed$class_data$members[["R6\rAlias"]][[1L]]), c("name", "kind", "range", "selectionRange", "detail"))
    expect_null(parsed$xml_doc)
    expect_true(parsed$xml_deferred)
})

test_that("class index rebuilds cross-declaration facts in source order", {
    code <- c('A <- R6::R6Class("Shared", inherit = P, public = list(first = TRUE))',
        'B <- R6::R6Class("Shared", inherit = P, public = list(second = TRUE))',
        'setMethod("first", "S", function(x) x)',
        'C <- setClass("S", contains = c("P", "P"), slots = c(field = "integer"))',
        'setMethod("second", c("S", "S"), function(x) x)')
    first <- class_worker_fixture(code)
    key <- class_index_key("R6", "P")
    expect_identical(vapply(first$class_data$subtypes[[key]], `[[`, "", "name"), "Shared")
    changed <- class_worker_fixture(c("# shift source ranges", code[c(2L, 4L, 5L)]))
    expect_identical(changed$class_data$subtypes[[key]][[1L]]$name, "Shared")
    expect_null(changed$class_data$members[[class_index_key("R6", "A")]])
    expect_false(identical(first$class_data$subtypes[[key]], changed$class_data$subtypes[[key]]))
})

test_that("unindexed calls retain the legacy XML interpretation", {
    cases <- list(
        c("f <- function() {", '  Local <- R6::R6Class("Inside", inherit = Parent)', "}"),
        c("R6Class <- function(...) 3", 'Masked <- R6Class("Masked", inherit = Base)'),
        c('P <- other::R6Class("Other", public = list(foo = 1))'),
        c('"Piped" |> methods::setClass(contains = "Root")'),
        c('Child <- R6::R6Class("Child", inherit = pkg::Parent)'),
        c('Child <- R6::R6Class("Child", public = list(NULL = 1))'),
        c('Child <- R6::R6Class("Child", public = other::list(field = 1))')
    )
    for (lines in cases) class_worker_fixture(lines, expect_xml = TRUE)
})

test_that("formal and reference class members skip NULL labels", {
    parsed <- class_worker_fixture(c(
        'C <- setClass("C", slots = c(NULL = "integer", yes = "character"))',
        'R <- setRefClass("R", fields = list(NULL = "numeric", yes = "numeric"),',
        "    methods = list(NULL = function() NULL, run = function() NULL))"
    ))
    members <- parsed$class_data$members
    expect_identical(vapply(members[[class_index_key("RefClass", "R")]], `[[`, "", "name"), c("yes", "run"))
    expect_identical(vapply(members[[class_index_key("S4", "C")]], `[[`, "", "name"), "yes")
})


test_that("class map names retain the legacy treatment of literal control characters", {
    raw <- paste0("'a", intToUtf8(1L), "b'")
    escaped <- "'a\\001b'"
    for (tag in c(raw, escaped)) {
        lines <- c(paste0('X <- R6::R6Class("X", public = list(', tag, " = 1))"),
            paste0('S <- methods::setClass("S", slots = c(', tag, ' = "integer"))'),
            paste0('R <- methods::setRefClass("R", fields = list(', tag, ' = "numeric"))'))
        parsed <- class_worker_fixture(lines, expect_xml = identical(tag, raw))
        expected <- if (identical(tag, raw)) "ab" else paste0("a", intToUtf8(1L), "b")
        for (entries in as.list(parsed$class_data$members)) expect_identical(entries[[1L]]$name, expected)
    }
})
