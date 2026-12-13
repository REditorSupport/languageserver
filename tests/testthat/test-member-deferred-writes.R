test_that("member call locations skip an unrelated compound R6 write", {
    f <- provider_fixture(c(
        'Box <- R6::R6Class("Box", public = list(value = 1))',
        "make_old <- function() Box$new()",
        "other <- list(inspect = function(value) value)",
        "probe <- function(flag) {",
        "    x <- make_old()",
        "    if (flag) x$value <- 2",
        "    other$inspect(opaque())",
        "    other$inspect(opaque())",
        "}"
    ))
    doc <- f$document
    index <- member_navigation_syntax(doc$parse_data)
    row <- index$row[index$name == "inspect" & index$kind == "tag"]
    owner <- location(f$uri, navigation_range(doc, doc$parse_data$syntax_data, row))
    infer <- member_infer
    prove <- member_navigation_access
    count <- new.env(parent = emptyenv())
    count$factory <- count$proofs <- 0L
    testthat::local_mocked_bindings(
        member_infer = function(expr, ...) {
            if (!missing(expr) && identical(expr, quote(make_old()))) count$factory <- count$factory + 1L
            infer(expr, ...)
        },
        member_navigation_access = function(...) {
            count$proofs <- count$proofs + 1L
            prove(...)
        }
    )
    calls <- member_navigation_calls(f$workspace, owner, "inspect", f$uri)
    expect_identical(count$proofs, 2L)
    expect_identical(count$factory, 0L)
    expect_identical(vapply(calls, `[[`, character(1L), "uri"), rep(f$uri, 2L))
    expect_identical(lapply(calls, `[[`, "range"), lapply(6:7, function(line) {
        range(position(line, 10L), position(line, 17L))
    }))
})

test_that("reading a deferred compound write preserves the eager receiver semantics", {
    labels <- function(write, receiver, binding = "make_old()", alias = NULL) {
        access <- paste0("    ", receiver, "candidate")
        f <- provider_fixture(c(
            'Box <- R6::R6Class("Box", public = list(changed = list(before = 1), stable = list(survives = 2)))',
            "make_old <- function() Box$new()",
            "ordinary <- function() list(changed = list(before = 1), stable = list(survives = 2))",
            "probe <- function(flag, key) {",
            paste0("    x <- ", binding), alias, write, access, "}"
        ))
        point <- list(row = f$document$nline - 2L, col = nchar(access) - nchar("candidate"))
        items <- member_completion(f$uri, f$workspace, f$document, point, TRUE, 200L)
        vapply(items, `[[`, character(1L), "label")
    }
    single <- "    if (flag) x$changed <- 42"
    expect_identical(labels(single, "x$stable$"), "survives")
    expect_identical(labels(single, "x$changed$"), character())
    expect_identical(labels(single, "x$stable$", "ordinary()"), character())
    expect_identical(labels("    if (flag) x[[key]] <- 42", "x$stable$"), character())
    expect_identical(labels("    if (flag) x <- ordinary()", "x$stable$"), character())
    expect_identical(labels(single, "copy$stable$", alias = "    copy <- x"), "survives")
    expect_identical(labels(c(single, "    if (flag) x$stable <- 3"), "x$changed$"), character())
})

test_that("a lens leaves unrelated direct field updates and their RHSs unforced", {
    f <- provider_fixture(c(
        "make_old <- function() list(existing = 1)",
        "make_value <- function() list(updated = 2)",
        "other <- list(inspect = function(value) value)",
        "probe <- function() {",
        "    x <- make_old()",
        "    x$first <- make_value()",
        "    x$second <- make_value()",
        "    other$inspect(1)",
        "    other$inspect(2)",
        "}"
    ))
    doc <- f$document
    index <- member_navigation_syntax(doc$parse_data)
    row <- index$row[index$name == "inspect" & index$kind == "tag"]
    owner <- location(f$uri, navigation_range(doc, doc$parse_data$syntax_data, row))
    infer <- member_infer
    forced <- character()
    testthat::local_mocked_bindings(member_infer = function(expr, ...) {
        if (!missing(expr) && (identical(expr, quote(make_old())) || identical(expr, quote(make_value())))) {
            forced <<- c(forced, as.character(expr[[1L]]))
        }
        infer(expr, ...)
    })
    calls <- member_lens_calls_step(f$workspace, doc, owner, "inspect", new.env(parent = emptyenv()), Inf)
    expect_identical(lapply(calls, `[[`, "range"), lapply(7:8, function(line) {
        range(position(line, 10L), position(line, 17L))
    }))
    expect_identical(forced, character())
})

test_that("forcing direct field writes preserves overwritten, dynamic and copy-owned call sites", {
    source <- function(statements) {
        provider_fixture(c("make_old <- function() list(run = function(a) a, keep = function(b) b)",
                "probe <- function(flag, key) {", "    x <- make_old()", statements, "}"))
    }
    calls <- function(f, name, declaration) {
        doc <- f$document
        syntax <- doc$parse_data$syntax_data
        index <- member_navigation_syntax(doc$parse_data)
        row <- index$row[index$name == name & index$kind %in% c("tag", "write") &
                syntax$line1[index$row] == declaration]
        owner <- location(f$uri, navigation_range(doc, syntax, row))
        hits <- member_lens_calls_step(f$workspace, doc, owner, name, new.env(parent = emptyenv()), Inf)
        vapply(hits, function(hit) hit$range$start$line, integer(1L))
    }
    values <- new.env(parent = emptyenv())
    resolve <- member_resolve_cursor
    testthat::local_mocked_bindings(member_resolve_cursor = function(uri, workspace, document, point, cursor, ...) {
        result <- resolve(uri, workspace, document, point, cursor, ...)
        fn <- result$value$function_expr
        if (member_head(fn, "function")) values[[as.character(point$row)]] <- names(fn[[2L]])
        result
    })
    first <- "    x$run <- function(first) first"
    second <- '    x[["run"]] <- function(second) second'
    f <- source(c(first, "    x$run(1)", second, "    x$run(2)", "    x$keep(3)"))
    expect_identical(calls(f, "run", 1L), integer())
    expect_identical(calls(f, "run", 4L), 4L)
    expect_identical(calls(f, "run", 6L), 6L)
    expect_identical(calls(f, "keep", 1L), 7L)
    expect_identical(values[["4"]], "first")
    expect_identical(values[["6"]], "second")
    expect_identical(values[["7"]], "b")

    dynamic <- source(c(first, "    x[[key]] <- function(unknown) unknown", "    x$run(1)"))
    expect_identical(calls(dynamic, "run", 4L), integer())
    copied <- source(c("    copy <- x", "    copy$run <- function(other) other", "    x$run(1)", "    copy$run(2)"))
    expect_identical(calls(copied, "run", 1L), 5L)
    expect_identical(calls(copied, "run", 5L), 6L)

    captured <- source(c(
        "    wrap <- function(value) list(callback = value)",
        "    make <- function(before) before",
        "    x$run <- wrap(make)$callback",
        "    make <- function(after) after",
        "    x$run(1)"
    ))
    expect_identical(calls(captured, "run", 6L), 7L)
    expect_identical(values[["7"]], "before")
})
