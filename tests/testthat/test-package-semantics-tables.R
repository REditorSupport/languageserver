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
