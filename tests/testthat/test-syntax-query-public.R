test_that("extension queries use portable plans and source snapshots", {
    compile <- getExportedValue("languageserver", "syntax_query_compile")
    index <- getExportedValue("languageserver", "syntax_query_index")
    run <- getExportedValue("languageserver", "syntax_query_run")
    text <- "select(call(callee=member('$', receiver=identifier('pl'), name=identifier('col')),
        argument=argument(value=string()@column)), spelling=text(column), first=start(column), last=end(column))"
    source <- c('other$col("skip")', 'pl$col("cost")', 'pl$col("cost")')
    q <- compile(text)
    for (parser in c("r", "tree-sitter")) {
        s <- index(source, parser)
        expected <- data.frame(spelling = rep('"cost"', 2L), first = c(25L, 40L), last = c(31L, 46L))
        expect_identical(run(q, s), list(status = "complete", rows = expected))
        miss <- run(q, index("pl$col(variable)", parser))
        expect_identical(miss, list(status = "complete", rows = expected[FALSE, ]))
        expect_identical(run(q, index("x(", parser))$status, "unavailable")
        expect_identical(run(q, s, budget = 0)$status, "budget")
    }

    raw <- syntax_query_plan("select(r_node()@n, at=row(n))")
    expect_error(compile("select(r_node()@n, at=row(n))"), "portable")
    expect_error(compile("select(node()@n, at=line(n))"), "portable")
    expect_error(compile("select(node(.prev=node())@n, n)"), "portable")
    expect_error(run(raw, index("x")), "plan from syntax_query_compile")
    expect_error(run(q, syntax_query_for_rows(NULL)), "index from syntax_query_index")
    expect_error(run(q, index("x"), roots = 1L), "unused argument")
    expect_error(index(list()), "character source")
})
