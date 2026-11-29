# Run as an extension author using the public API in a compatible server.
if (requireNamespace("languageserver", quietly = TRUE) &&
        "analyze_extension" %in% getNamespaceExports("languageserver")) {
    provider <- polars.languageserver::languageserver_extension()
    query <- 'out$filter(polars::pl$col("") > 0)'
    schema <- function(stages) {
        code <- c('x <- polars::pl$DataFrame(revenue = stop("never executed"), cost = 1L)',
            stages, query)
        cursor <- regexpr('""', query, fixed = TRUE)[[1L]] + 1L
        languageserver::analyze_extension(provider, code, length(code), cursor)
    }

    result <- schema(c('tmp <- x$with_columns((polars::pl$col("revenue") * 2)$alias("gross"))',
        'out <- tmp$select("gross")'))
    stopifnot(result$complete, identical(result$names, "gross"),
        result$origins[[1L]]$range$start$line == 1L)

    result <- schema(c('tmp <- polars::pl$scan_parquet(stop("never scanned"))',
        'out <- tmp$with_columns(gross = polars::pl$col("revenue"))'))
    stopifnot(identical(result$complete, FALSE), identical(result$names, "gross"))

    result <- schema('out <- x$with_columns(dynamic_expression(), gross = "revenue")')
    stopifnot(identical(result$complete, FALSE), identical(result$names, c("revenue", "cost", "gross")),
        is.null(result$origins[[1L]]), !is.null(result$origins[[3L]]))

    # Assigning names to a selector that matches zero columns can add no output.
    result <- schema(c('out <- x$select("cost", missing = polars::pl$col("^xxx$"),',
        '    polars::pl$lit(polars::pl$col("^yyy$"))$alias("also_missing"))'))
    stopifnot(identical(result$complete, FALSE), identical(result$names, "cost"))
}
