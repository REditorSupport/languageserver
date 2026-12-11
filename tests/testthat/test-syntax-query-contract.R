test_that("query results are independent of the caller's parse options", {
    withr::local_options(list(keep.parse.data = FALSE))
    q <- syntax_query_compile("select(assignment(target=identifier()@x), name=text(x))")
    expect_identical(syntax_query_run(q, syntax_query_index("x <- 1"))$rows$name, "x")
    expect_identical(getOption("keep.parse.data"), FALSE)
    expect_identical(syntax_query_index("f(")$status, "unavailable")
    expect_identical(getOption("keep.parse.data"), FALSE)
    expect_identical(syntax_query_index("x", data = list())$status, "unavailable")
})

test_that("coordinate and axis vocabularies are checked independently of matches", {
    expect_error(syntax_query_compile("select(string()@s, at=row(s))"), "vocabulary")
    expect_error(syntax_query_compile("select(r_node()@r, from=start(r))"), "vocabulary")
    expect_error(syntax_query_compile("select(identifier(.prev=absent(node()))@x, x)"), "vocabulary")
    concrete <- syntax_query_compile("select(node()@x, from=line(x))")
    expect_error(syntax_query_run(concrete, syntax_query_index("")), "vocabulary")
})

test_that("ordered ID projections preserve columns, aliases and distinct occurrences", {
    q <- syntax_query_compile("select(call(argument=argument(value=identifier()@x))@c, owner=c, x)")
    for (parser in c("r", "tree-sitter")) {
        index <- syntax_query_index("f(x,x)", parser = parser)
        rows <- syntax_query_run(q, index)$rows
        expect_identical(names(rows), c("owner", "x"))
        expect_identical(rows$owner, c(2L, 2L))
        expect_identical(rows$x, c(5L, 7L))
    }
})
