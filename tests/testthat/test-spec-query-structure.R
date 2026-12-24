test_that("package structural captures agree across parsers and bridge to original R scopes", {
    lines <- c("  answer <- `pkg`::make(\u03b1 = NULL, , missing = )",
        "\tanswer$method('x')", "answer[[1L]]", "function(a = 1L) if (a) { -a } else (a + 1L)")
    doc <- Document$new("file:///portable.R", language = "r", version = 1L, content = lines)
    accepted <- parse_document(doc$uri, lines, include_xml = FALSE)
    accepted$version <- doc$version
    doc$update_parse_data(accepted)
    tree <- spec_query_structure(doc)
    expect_false(is.null(tree))
    expect_identical(spec_query_edges(tree$index), spec_query_edges(syntax_query_snapshot(lines, parser = "tree-sitter")))
    expect_identical(spec_query_structure(doc)$matches, tree$matches)

    first <- which(tree$kinds == "call")[[1L]]
    outer <- spec_call(tree, tree$rows[[first]])
    expect_identical(outer$package, "pkg")
    expect_identical(outer$name, "make")
    expect_identical(vapply(outer$args, `[[`, "", "name"), c("\u03b1", "", "missing"))
    expect_identical(vapply(outer$args, `[[`, integer(1L), "node")[-1L], c(0L, 0L))
    s <- accepted$syntax_data
    expect_identical(s$token[[outer$args[[1L]]$node]], "expr")
    expect_identical(s$token[[outer$args[[1L]]$tag]], "SYMBOL_SUB")
    expect_identical(tree$rows[tree$kinds == "argument"], integer(sum(tree$kinds == "argument")))
    expect_identical(s$token[[tree$rows[tree$kinds == "string"]]], "expr")

    changed <- c(lines, "next_value <- 42")
    doc$set_content(2L, changed)
    parsed <- parse_document(doc$uri, changed, include_xml = FALSE)
    parsed$version <- doc$version
    doc$update_parse_data(parsed)
    refreshed <- spec_query_structure(doc)
    expect_false(identical(tree$matches, refreshed$matches))
    expect_true("next_value" %in% refreshed$spellings)
    expect_false("next_value" %in% tree$spellings)
})

test_that("a structural query budget or unavailable projection cannot yield partial semantic facts", {
    lines <- c("q <- polars::pl$DataFrame(amount = 1L)", 'q$select("amount")')
    doc <- Document$new("file:///portable-budget.R", language = "r", version = 1L, content = lines)
    accepted <- parse_document(doc$uri, lines, include_xml = FALSE)
    accepted$version <- doc$version
    doc$update_parse_data(accepted)
    read_edges <- spec_query_edges
    for (parser in c("r", "tree-sitter")) {
        expect_null(read_edges(syntax_query_snapshot(lines, parser = parser), budget = 0))
    }
    local_mocked_bindings(spec_query_edges = function(index) read_edges(index, budget = 0))
    expect_null(spec_document_model(list(), doc, spec_registry_build(spec_example_manifests("polars"))))
    expect_null(spec_query_structure(doc))
})
