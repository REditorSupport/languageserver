test_that("exhausted navigation queries preserve parse-time bindings, masks and templates", {
    code <- c("worker <- function(input, item) {", "  value <- input[, item]",
        "  for (i in value) print(i)", "  value %>% stage", "  value %>% pkg::stage",
        "  value %>% .", "  glue('{item}')", "  glue::glue('{value}')",
        "  glue:::glue('{private}')", "  obj$glue('{member}')", "}")
    parse_indexes <- function() {
        p <- parse_document("file:///navigation-budget.R", code)
        refs <- p$reference_index
        refs$by_name <- as.list(refs$by_name, all.names = TRUE)
        nav <- p$navigation_data
        list(bindings = nav[c("node", "name", "value", "function", "scope", "scope_name", "scope_hover")],
            indirect = p$data_mask$indirect, references = refs,
            templates = vapply(p$glue_templates, `[[`, "", "content"))
    }
    expected <- parse_indexes()
    expect_true("item" %in% expected$indirect)
    expect_identical(expected$references$token[expected$references$name == "stage"],
        rep("SYMBOL_FUNCTION_CALL", 2L))
    expect_identical(expected$templates, c("item", "value"))

    state <- local_exhaust_queries(function(text, caller) {
        any(vapply(list(navigation_records, data_mask_index, reference_call_tokens, glue_call_sites),
            identical, logical(1L), caller))
    })
    expect_identical(parse_indexes(), expected)
    expect_gt(state$count, 0L)
})

test_that("an exhausted anchored query still completes the direct formals", {
    f <- provider_fixture(c("fn <- function(first, second = function(nested) nested) first", "fn()"))
    f$workspace$guess_namespace <- function(...) NULL
    complete <- function() arg_completion(f$uri, f$workspace, list(row = 1L, col = 3L), "", "fn")
    expected <- complete()
    expect_identical(vapply(expected, `[[`, "", "label"), c("first", "second"))
    state <- local_exhaust_queries(function(text, caller) identical(caller, navigation_formals))
    expect_identical(complete(), expected)
    expect_gt(state$count, 0L)
})
