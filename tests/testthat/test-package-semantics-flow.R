test_that("uncertain writes, name-based writers and loop variables cannot preserve obsolete schemas", {
    registry <- spec_registry_build(spec_example_manifests())
    schema <- function(lines, at = utils::tail(lines, 1L)) {
        spec_fixture(list(code = paste(lines, collapse = "\n"), query = list(kind = "schema", at = at)),
            registry, tempdir())$schema
    }
    ctor <- "DT <- data.table::data.table(x = 1L, y = 2L)"
    for (stmt in c("if (flag) DT[, x := NULL]", "if (flag) opaque(DT)",
            'if (flag) base::source("unknown.R")', "while (flag) DT[, x := NULL]")) {
        after <- schema(c(ctor, stmt, "DT[]"))
        expect_false(isTRUE(after$complete), info = stmt)
        expect_false("x" %in% after$names, info = stmt)
    }
    after_loop <- schema(c("d <- data.frame(x = 1L)", "for (d in input) consume(d)", "dplyr::select(d, x)"))
    expect_false(isTRUE(after_loop$complete))

    # A known constructor can establish fresh bindings after a dynamic write.
    restored <- schema(c(ctor, "a <- DT", "opaque(a)", ctor, "DT[]"))
    expect_identical(restored$names, c("x", "y"))
    expect_true(restored$complete)
    earlier <- schema(c(ctor, "DT[]", "opaque(DT)"), at = "DT[]")
    expect_identical(earlier$names, c("x", "y"))
    expect_true(earlier$complete)
})

test_that("a native pipe and an alias use the resolved export with the pipe input", {
    registry <- spec_registry_build(spec_example_manifests())
    lines <- c("d <- data.frame(x = 1L, y = 2L)", "sel <- dplyr::select", "d |> sel(renamed = y)")
    f <- spec_fixture(list(code = paste(lines, collapse = "\n"), query = list(kind = "schema", at = lines[[3L]])),
        registry, tempdir())
    expect_true(f$schema$complete)
    expect_identical(f$schema$names, "renamed")
    expect_equal(f$schema$origins[[1L]]$range$start$line, 2L)
    f$doc$set_content(2L, sub("renamed", "changed", lines, fixed = TRUE))
    expect_null(spec_document_model(f$ws, f$doc, registry))
})
