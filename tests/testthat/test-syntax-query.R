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
    old <- syntax_query_snapshot(tree)
    expect_identical(old$resident, syntax_query_snapshot(tree)$resident)
    plan <- syntax_query_plan("select(number()@n, value=text(n))")
    expect_true(.Call("ls_tree_edit", tree, c(0L, 9L), c(0L, 10L), "22", PACKAGE = "languageserver"))
    new <- syntax_query_snapshot(tree)
    expect_identical(syntax_query_execute(plan, new)$rows$value, "22")
    expect_identical(syntax_query_execute(plan, old)$rows$value, "1")
})

test_that("concrete query cache bounds retained revisions and reuses the active large one", {
    cache <- new.env(parent = emptyenv())
    index <- function(s) .Call("ls_query_cached_rows", s, cache, PACKAGE = "languageserver")
    small <- syntax_parse_data(utils::getParseData(parse(text = "x", keep.source = TRUE)))
    index(small)
    large <- syntax_parse_data(utils::getParseData(parse(text = rep("v", 1200L), keep.source = TRUE)))
    # Charge spellings per occurrence, including shared strings. This exercises
    # the byte limit on a small fixture without a large parse or allocation.
    large$text[] <- strrep("v", 9000L)
    active <- index(large)
    expect_identical(index(large), active)
    expect_gt(attr(cache$native_rows, "native_row_bytes")[[1L]], 16 * 1024^2)
    expect_equal(sum(!vapply(cache$native_rows, is.null, FALSE)), 1)
    index(small)
    expect_true(all(vapply(cache$native_rows[-1L], is.null, FALSE)))
})

test_that("reused native programs keep parameters, budgets and captures request-local", {
    syntax <- syntax_parse_data(utils::getParseData(parse(text = c("x", "y", "`caf\u00e9`"), keep.source = TRUE)))
    index <- syntax_query_for_rows(syntax)
    text <- "select(r_node('SYMBOL')@s, name=text(s), id=row(s), where=text(s)==param('name'))"
    plan <- syntax_query_plan(text)
    wire <- serialize(plan, NULL)
    run <- function(name, p = plan) syntax_query_execute(p, index, list(name = name))$rows
    for (name in c("x", "y", "`caf\u00e9`", "absent")) {
        expected <- run(name)
        expect_identical(expected, syntax_query_rows(syntax, text, params = list(name = name)))
        expect_identical(expected$name, if (name == "absent") character() else name)
    }
    expect_identical(serialize(plan, NULL), wire)
    expect_identical(run("y", unserialize(wire)), run("y"))
    expect_identical(syntax_query_execute(plan, index, list(name = "x"), budget = 0L)$status, "budget")
    expect_identical(run("x")$name, "x")
    for (bad in list(NA_character_, 1L, structure("x", class = "bad"), c("x", "y"))) {
        expect_error(run(bad))
    }
    changed <- plan
    changed$vm$code[1L, 1L] <- 99L
    expect_error(run("x", changed), "Invalid query opcode")
    expect_identical(run("y")$name, "y")
})

test_that("unresolved parameter equality shares a runtime type across operands", {
    index <- syntax_query_index("x")
    plan <- syntax_query_compile("select(identifier()@x, name=text(x), where=param('a') == param('b'))")
    check <- function(...) syntax_query_run(plan, index, list(...))$rows$name
    expect_identical(check(b = 2.0, a = 2L), "x")
    expect_identical(check(a = "a", b = "b"), character())
    expect_identical(check(a = FALSE, b = FALSE), "x")
    expect_error(check(a = TRUE, b = 1L), "Incompatible")
    expect_error(check(a = "x"))
})

test_that("serialized prepared plans run in a worker with fresh process-local storage", {
    q <- syntax_query_compile("select(identifier()@n, name=text(n), where=text(n)==param('key'))")
    call <- function(q) syntax_query_run(q, syntax_query_index("x+y"), list(key = "y"))
    parent <- call(q)
    child <- callr::r(function(plan) {
        n <- asNamespace("languageserver")
        n$syntax_query_run(plan, n$syntax_query_index("x+y"), list(key = "y"))
    }, list(q), libpath = .libPaths())
    expect_identical(parent, child)
})
