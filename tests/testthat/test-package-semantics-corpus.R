for (package in c("dplyr", "polars", "data.table", "box", "ggplot2", "R6", "S7")) {
    test_that(paste("source semantics for", package), {
        registry <- spec_registry_build(spec_example_manifests())
        path <- system.file("language-spec", "cases", paste0(package, ".json"), package = "languageserver", mustWork = TRUE)
        for (case in jsonlite::read_json(path)$cases) {
            root <- normalizePath(withr::local_tempdir(), "/")
            fixture <- spec_fixture(case, registry, root)
            mark <- fixture$site$mark
            expected <- case$expect
            switch(case$query$kind,
                completion = {
                    names <- fixture$schema$names
                    expect_true(all(unlist(expected$include) %in% names), info = case$id)
                    expect_false(any(unlist(expected$exclude) %in% names), info = case$id)
                },
                definition = {
                    if (is.null(expected$origin)) {
                        expect_null(mark$origin, info = case$id)
                    } else {
                        uri <- if (is.null(expected$file)) fixture$uri else path_to_uri(file.path(root, expected$file))
                        text <- if (is.null(expected$file)) case$code else case$files[[expected$file]]
                        offset <- regexpr(expected$origin, text, fixed = TRUE)[[1L]] - 1L + (expected$origin_offset %s3_or% 0L)
                        lines <- split_document_lines(substr(text, 1L, offset))
                        row <- length(lines) - 1L
                        col <- code_point_to_unit(utils::tail(lines, 1L), nchar(utils::tail(lines, 1L)))
                        expect_identical(mark$origin$uri, uri, info = case$id)
                        r <- mark$origin$range
                        expect_true(length(r) > 0L && r$start$line == row && r$end$line == row &&
                            r$start$character <= col && r$end$character > col, info = case$id)
                    }
                },
                binding = expect_identical(mark$binding %s3_or% "unknown", expected$kind, info = case$id),
                diagnostic = expect_identical(identical(mark$diagnostic, expected$code), expected$present, info = case$id),
                schema = {
                    names <- as.character(fixture$schema$names)
                    expect_identical(names, as.character(unlist(expected$names)), info = case$id)
                    knowledge <- if (isTRUE(fixture$schema$complete)) "complete" else if (length(names)) "partial" else "unknown"
                    expect_identical(knowledge, expected$knowledge, info = case$id)
                })
        }
    })
}
