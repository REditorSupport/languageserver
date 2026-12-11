test_that("portable patterns run unchanged on both parsers", {
    code <- c('α <- pkg::fun(k = "猫")', 'pkg::fun(k = "猫") -> beta', 'local(k = "wrong")')
    plan <- syntax_query_compile("select(assignment(target=identifier()@name,
        value=call(callee=namespace('::', package=identifier('pkg'), name=identifier('fun')),
                   argument=argument(name=identifier('k'), value=string()@lit))),
        name=text(name), raw=text(lit), first=start(lit), last=end(lit))")
    # Derive expected ranges directly from the UTF-8 source.
    starts <- gregexpr('"猫"', enc2utf8(paste(code, collapse = "\n")), fixed = TRUE, useBytes = TRUE)[[1L]] - 1L
    expected <- data.frame(name = c("α", "beta"), raw = rep('"猫"', 2L),
        first = as.integer(starts), last = as.integer(starts + 5L), stringsAsFactors = FALSE)
    for (parser in c("r", "tree-sitter")) {
        index <- syntax_query_index(code, parser = parser)
        expect_identical(syntax_query_run(plan, index), list(status = "complete", rows = expected))
        expect_identical(syntax_query_run(plan, index, budget = 0)$status, "budget")
        expect_identical(syntax_query_run(plan, syntax_query_index("obj$", parser = parser))$status, "unavailable")
    }
    bad <- "select(node(.child=absent(string()@name))@n, n)"
    expect_error(syntax_query_compile(bad), "capture-free")
})

test_that("concrete row anchors, traversal and positions survive worker serialization", {
    s <- syntax_parse_data(utils::getParseData(parse(text = c("x <- f(x, # gap", "  y)"), keep.source = TRUE)))
    point <- which(s$token == "SYMBOL" & s$text == "y")
    plan <- "select(r_node('SYMBOL', .ancestor=r_node('expr')@p)@n,
        pos=row(n), owner=row(p), line=line(n), last=end_col(n),
        where=text(n) == param('name'))"
    query <- function(s) syntax_query_rows(s, plan, params = list(name = "y"), roots = point)
    got <- query(s)
    expect_true(nrow(got) > 1L)
    expect_true(all(got$pos == point & got$line == 2L & got$last == 3L))
    expect_identical(query(unserialize(serialize(s, NULL))), got)
    expect_equal(nrow(syntax_query_rows(s, plan, params = list(name = "y"), roots = integer())), 0L)
    expect_identical(syntax_query_rows(s, "select(r_node('SYMBOL', .text='x')@x, n=row(x))")$n,
        which(s$text == "x" & s$token == "SYMBOL"))
})

test_that("retained native snapshots are reused and invalidated by edits", {
    tree <- tree_sitter_new("value <- 1")
    on.exit(tree_sitter_release(list(tree)))
    old <- syntax_query_index(tree)
    expect_identical(old$resident, syntax_query_index(tree)$resident)
    plan <- syntax_query_compile("select(number()@n, value=text(n))")
    expect_true(.Call("ls_tree_edit", tree, c(0L, 9L), c(0L, 10L), "22", PACKAGE = "languageserver"))
    new <- syntax_query_index(tree)
    expect_identical(syntax_query_run(plan, new)$rows$value, "22")
    expect_identical(syntax_query_run(plan, old)$rows$value, "1")
})
