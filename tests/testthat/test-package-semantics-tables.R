test_that("stored selectors bind to each receiving schema at projection time", {
    registry <- spec_registry_build(spec_example_manifests())
    query <- function(lines, anchor = utils::tail(lines, 1L), kind = "schema", offset = NULL) {
        spec_fixture(list(code = paste(lines, collapse = "\n"),
            query = list(at = anchor, kind = kind, offset = offset)), registry, tempdir())
    }
    lines <- c('df <- polars::pl$DataFrame(x = 1L)',
        'p <- (polars::pl$col("x") + 1L)$alias("profit")',
        'q <- df$select(p)', 'q$filter(polars::pl$col("") > 0)')
    result <- query(lines, '""', "completion", 1L)
    expect_identical(result$schema$names, "profit")
    expect_equal(result$schema$origins[[1L]]$range$start$line, 1L)
    expect_null(query(lines, '"x"', "definition", 1L)$site$mark$origin)

    expr <- 'p <- polars::pl$col("^fee$")$alias("cost")'
    empty <- query(c(expr, 'df <- polars::pl$DataFrame(x = 1L)', 'df$select(p)'))$schema
    expect_true(empty$complete)
    expect_length(empty$names, 0L)
    full <- query(c(expr, 'df <- polars::pl$DataFrame(fee = 1L)', 'df$select(p)'))$schema
    expect_identical(full$names, "cost")
    unknown <- query(c(expr, 'df <- polars::pl$scan_parquet("absent")', 'df$select(p)'))$schema
    expect_false(unknown$complete)
    expect_length(unknown$names, 0L)
})

test_that("strict invalid projections with known siblings cannot claim a resulting schema", {
    registry <- spec_registry_build(spec_example_manifests())
    code <- c('p <- polars::pl$DataFrame(x = 1L)', 'p$select("x", polars::pl$col("absent"))')
    result <- spec_fixture(list(code = paste(code, collapse = "\n"),
        query = list(at = code[[2L]], kind = "schema")), registry, tempdir())
    expect_length(result$schema$names, 0L)
    expect_false(result$schema$complete)
})

test_that("operator effects follow the resolved package manifest on either operand", {
    models <- spec_example_manifests("polars")
    schema <- function(model, before, query) {
        code <- c("df <- polars::pl$DataFrame(x = 1L)", before, query)
        case <- list(code = paste(code, collapse = "\n"), query = list(kind = "schema", at = query))
        spec_fixture(case, spec_registry_build(model), tempdir())$schema
    }
    query <- 'df$select((2L + polars::pl$col("x"))$alias("after"))'
    expect_identical(schema(models, character(), query)$names, "after")

    masked <- schema(models, '`+.polars_expr` <- function(e1, e2) other()', query)
    expect_false(isTRUE(masked$complete))
    rules <- models$polars$rules
    models$polars$rules <- Filter(function(r) r$id != "expr-add", rules)
    expect_false(isTRUE(schema(models, character(), query)$complete))
})

test_that("dynamic dots conservatively decline splice, name injection and forwarding", {
    registry <- spec_registry_build(spec_example_manifests("polars"))
    query <- function(call) {
        code <- c("df <- polars::pl$DataFrame(x = 1L)", call)
        fixture <- spec_fixture(list(code = paste(code, collapse = "\n"), query = list(kind = "schema", at = call)),
            registry, tempdir())
        fixture$schema
    }
    for (dots in c("!!!items", "!!item", "...", '"{name}" := "x"')) {
        result <- query(sprintf('df$select("x", %s)', dots))
        expect_false(isTRUE(result$complete), info = dots)
        expect_length(result$names, 0L)
    }
    expect_true(query('df$select(alias = "x")')$complete)
})

test_that("nested S3 operators share inferred operands across rule matching and effects", {
    registry <- spec_registry_build(spec_example_manifests("polars"))
    terms <- paste(c('polars::pl$col("x")', rep("1L", 20)), collapse = " + ")
    query <- paste0('d$select((', terms, ')$alias("net"))')
    case <- list(code = paste('d <- polars::pl$DataFrame(x = 8L)', query, sep = "\n"),
        query = list(kind = "schema", at = query))
    expect_identical(spec_fixture(case, registry, tempdir())$schema$names, "net")
})

test_that("only draft 0.1 column facts retain the legacy implicit operator width", {
    models <- spec_example_manifests("polars")
    ids <- c("construct-dataframe", "selector", "alias", "select")
    models$polars$rules <- Filter(function(r) r$id %in% ids, models$polars$rules)
    for (i in seq_along(models$polars$rules)) models$polars$rules[[i]]$dots <- NULL
    run <- function(version) {
        models$polars$version <- version
        registry <- spec_registry_build(models)
        code <- c('d <- polars::pl$DataFrame(x=1L)', 'p <- (2L * polars::pl$col("x"))$alias("net")', 'd$select(p)')
        f <- spec_fixture(list(code = paste(code, collapse = "\n"), query = list(kind = "schema", at = code[[3L]])),
            registry, tempdir())
        f$schema$names
    }
    expect_identical(run("0.1"), "net")
    expect_length(run("0.2"), 0L)
})

test_that("a known zero-argument member declines unexpected actuals", {
    expect_identical(spec_match_args(list(args = list(list(name = "", node = 1L))), NULL)$dots[[1L]]$node, 1L)
    registry <- spec_registry_build(spec_example_manifests("polars"))
    run <- function(query) {
        code <- c('df <- polars::pl$DataFrame(x = 1L)', query)
        case <- list(code = paste(code, collapse = "\n"), query = list(kind = "schema", at = query))
        spec_fixture(case, registry, tempdir())$schema
    }
    expect_identical(run("df$lazy()")$names, "x")
    expect_false(isTRUE(run("df$lazy(123L)")$complete))
})
