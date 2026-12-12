test_that("query results are independent of the caller's parse options", {
    withr::local_options(list(keep.parse.data = FALSE))
    q <- syntax_query_compile("select(assignment(target=identifier()@x), name=text(x))")
    expect_identical(syntax_query_run(q, syntax_query_index("x <- 1"))$rows$name, "x")
    expect_identical(getOption("keep.parse.data"), FALSE)
    expect_identical(syntax_query_run(q, syntax_query_index("f("))$status, "unavailable")
    expect_identical(getOption("keep.parse.data"), FALSE)
    expect_identical(syntax_query_snapshot("x", data = list())$status, "unavailable")
})

test_that("coordinate and axis vocabularies are checked independently of matches", {
    expect_error(syntax_query_compile("select(string()@s, at=row(s))"), "vocabulary")
    expect_error(syntax_query_compile("select(r_node()@r, from=start(r))"), "vocabulary")
    expect_error(syntax_query_compile("select(identifier(.prev=absent(node()))@x, x)"), "vocabulary")
    concrete <- syntax_query_plan("select(node()@x, from=line(x))")
    expect_error(syntax_query_execute(concrete, syntax_query_snapshot("")), "vocabulary")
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

test_that("projected cells and spelling bytes share the query budget", {
    source <- "example"
    columns <- paste0("a", seq_len(16L), "=text(x)", collapse = ",")
    for (profile in c("portable", "concrete")) {
        if (profile == "portable") {
            index <- syntax_query_snapshot(source)
            pattern <- "identifier()@x"
        } else {
            index <- syntax_query_for_rows(utils::getParseData(parse(text = source, keep.source = TRUE)))
            pattern <- "r_node('SYMBOL')@x"
        }
        query <- syntax_query_plan(paste0("select(", pattern, ",", columns, ")"))
        small <- syntax_query_execute(query, index, budget = 12L)
        expect_identical(small$status, "budget")
        expect_identical(dim(small$rows), c(0L, 16L))
        expect_true(all(vapply(small$rows, is.character, logical(1L))))
        full <- syntax_query_execute(query, index)
        expect_identical(full$status, "complete")
        expect_true(all(vapply(full$rows, identical, logical(1L), source)))

        # Concrete spellings borrow R strings; portable spellings are interned
        # from the snapshot. Charge long spellings for either representation.
        long <- strrep("a", 2048L)
        index <- if (profile == "portable") syntax_query_snapshot(long) else
            syntax_query_for_rows(utils::getParseData(parse(text = long, keep.source = TRUE)))
        expect_identical(syntax_query_execute(query, index, budget = 100L)$status, "budget")
    }
})

test_that("the projected payload has a ceiling even with a high work budget", {
    # Two captures over a small input yield 22,500 distinct pairs. Their
    # integer capture table fits even though the requested columns do not.
    index <- syntax_query_index(rep("x", 150L))
    columns <- paste0("a", seq_len(750L), "=x", collapse = ",")
    q <- syntax_query_compile(paste0("select(program(.desc=identifier()@x, .desc=identifier()@y), ",
            columns, ", y)"))
    result <- syntax_query_run(q, index, budget = 1e9)
    expect_identical(result$status, "budget")
    expect_identical(dim(result$rows), c(0L, 751L))

    # Repeated aliases share an interned CHARSXP but each cell still exports
    # the complete spelling. The fixture needs only one short syntax tree.
    index <- syntax_query_index(paste0('"', strrep("a", 132L * 1024L), '"'))
    columns <- paste0("a", seq_len(512L), "=text(x)", collapse = ",")
    q <- syntax_query_compile(paste0("select(string()@x, ", columns, ")"))
    expect_identical(syntax_query_run(q, index, budget = 1e9)$status, "budget")
})

test_that("parser-specific acceptance is reflected in the portable run status", {
    source <- "function(a, a) a"
    q <- syntax_query_compile("select(parameter(name=identifier()@arg), spelling=text(arg))")
    expect_identical(syntax_query_run(q, syntax_query_index(source, parser = "r"))$status, "unavailable")
    result <- syntax_query_run(q, syntax_query_index(source, parser = "tree-sitter"))
    expect_identical(result$status, "complete")
    expect_identical(result$rows$spelling, c("a", "a"))
})

test_that("portable projections agree across parsers and posting-based root selection", {
    targets <- c("shared", "`odd name`", "third.name")
    if (l10n_info()[["UTF-8"]]) targets <- c(targets, "\u03b1")
    expressions <- c("pkg::f(shared, tag = 'value')", "if (ok) obj$field else x[[2L]]",
        "function(arg = 3L, ...) { values[arg, , drop = FALSE] }", "(-shared + other) * 2L")
    # Generate the same corpus on every R platform without using the session RNG.
    source <- as.vector(outer(targets, expressions, paste, sep = " <- "))
    r <- syntax_query_index(source, parser = "r")
    tree <- syntax_query_index(source, parser = "tree-sitter")
    nodes <- syntax_query_compile("select(node()@n, id=n, type=kind(n), role=field(n),
        spelling=text(n), first=start(n), last=end(n), slot=ordinal(n))")
    result <- syntax_query_run(nodes, r)
    expect_identical(result$status, "complete")
    expect_identical(syntax_query_run(nodes, tree), result)

    props <- "id=n, spelling=text(n), first=start(n), last=end(n)"
    filter <- "where=start(n) < param('stop') & end(n) > param('begin')"
    indexed <- syntax_query_compile(paste0("select(identifier('shared')@n, ", props, ", ", filter, ")"))
    # An alternative root has no kind, spelling or range posting seed. The
    # repeated branch must deduplicate to the same results in the same order.
    scan <- syntax_query_compile(paste0("select(either(identifier('shared'), identifier('shared'))@n, ",
            props, ", ", filter, ")"))
    for (start in c(0L, 30L, 75L, 300L)) {
        params <- list(begin = start, stop = start + 80L)
        expected <- syntax_query_run(scan, r, params)
        expect_identical(expected$status, "complete")
        for (index in list(r, tree)) {
            expect_identical(syntax_query_run(indexed, index, params), expected)
            expect_identical(syntax_query_run(scan, index, params), expected)
        }
    }
    for (plan in list(scan, indexed)) {
        for (index in list(r, tree)) {
            small <- syntax_query_run(plan, index, list(begin = 0L, stop = 80L), budget = 1L)
            expect_identical(small$status, "budget")
            expect_identical(nrow(small$rows), 0L)
        }
    }
})
