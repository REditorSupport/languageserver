test_that("exhausted hierarchy lookups retain class literals, aliases and S3 methods", {
    code <- c(
        'Alias <- factory(other::R6Class("First"))',
        'Alias <- factory(other::R6Class("Second"))',
        'methods::setClass("S4Type", contains = "NoDeclaration")',
        'methods::setMethod("show", signature(object = "FromSignature"), function(x) "OnlyInBody")',
        'local.generic <- function(x) base::UseMethod(generic = "local.generic", x)',
        "local.generic.Model <- function(x) x",
        'unused <- function(x) UseMethod(other, object = "phantom")',
        "phantom.Wrong <- function(x) x"
    )
    f <- provider_fixture(code)
    lookup <- function(name) type_hierarchy_source_lookup(f$document$parse_data$syntax_data, name, f$document, f$uri)
    cases <- list(
        "where=text(alias)" = c("Alias", "Missing"),
        ".child=r_node('STR_CONST')@lit" = c("S4Type", "NoDeclaration"),
        ".desc=r_node('STR_CONST')@lit" = c("FromSignature", "OnlyInBody"),
        "site=row(site)" = c("local.generic.Model", "phantom.Wrong"),
        ".text='UseMethod'" = c("local.generic.Model", "phantom.Wrong")
    )
    expect_identical(lookup("Alias")$range$start$line, 0)
    expect_identical(lookup("S4Type")$classType, "S4")
    expect_identical(lookup("FromSignature")$classType, "S4")
    expect_identical(lookup("local.generic.Model")$name, "Model")
    expect_null(lookup("NoDeclaration"))
    expect_null(lookup("OnlyInBody"))
    expect_null(lookup("phantom.Wrong"))

    query <- syntax_query_rows
    for (pattern in names(cases)) {
        symbols <- cases[[pattern]]
        expected <- lapply(symbols, lookup)
        exhausted <- FALSE
        actual <- testthat::with_mocked_bindings(lapply(symbols, lookup), syntax_query_rows = function(syntax, text, ...) {
            if (grepl(pattern, text, fixed = TRUE)) {
                exhausted <<- TRUE
                return(NULL)
            }
            query(syntax, text, ...)
        }, .package = "languageserver")
        expect_true(exhausted)
        expect_identical(actual, expected)
    }
})
