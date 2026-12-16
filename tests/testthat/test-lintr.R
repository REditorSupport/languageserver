skip_on_cran()

skip_if_not_installed("lintr", "3.3.0.1")

test_that("lintr works", {
    skip_on_cran()

    dir <- withr::local_tempdir()
    client <- language_client(working_dir = dir, diagnostics = TRUE)

    lintr_file <- file.path(dir, ".lintr")
    writeLines("linters: linters_with_defaults()", lintr_file)

    temp_file <- withr::local_tempfile(tmpdir = dir, fileext = ".R")
    writeLines(c("a = 1", ""), temp_file)

    client %>% did_open(temp_file)
    data <- client %>% wait_for("textDocument/publishDiagnostics", uri = path_to_uri(temp_file))

    expect_equal(client$diagnostics$size(), 1)
    expect_equal(client$diagnostics$get(data$uri), data$diagnostics)
    expect_equal(data$diagnostics[[1]]$code, "assignment_linter")
    expect_true(grepl("assignment", data$diagnostics[[1]]$message, fixed = TRUE))
    expect_true(grepl("not =", data$diagnostics[[1]]$message, fixed = TRUE))

    no_newline_file <- withr::local_tempfile(tmpdir = dir, fileext = ".R")
    cat("x <- 1", file = no_newline_file)

    client %>% did_open(no_newline_file)
    data_no_newline <- client %>% wait_for("textDocument/publishDiagnostics", uri = path_to_uri(no_newline_file))

    expect_length(data_no_newline$diagnostics, 1L)
    expect_equal(data_no_newline$diagnostics[[1]]$code, "trailing_blank_lines_linter")
    expect_equal(data_no_newline$diagnostics[[1]]$message, "Add a terminal newline.")
    expect_equal(
        data_no_newline$diagnostics[[1]]$range,
        list(
            start = list(line = 0, character = 6),
            end = list(line = 0, character = 6)
        )
    )
})

test_that("folderless clients receive diagnostics, colors, and code lenses", {
    skip_on_cran()
    root <- withr::local_tempdir()
    withr::local_dir(root)
    writeLines("linters: list(assignment_linter())", file.path(root, ".lintr"))
    path <- file.path(root, "standalone.R")
    content <- c('foo = function() "red"', "foo()", "")
    writeLines(content, path)
    client <- language_client(working_dir = NULL, diagnostics = TRUE)

    for (uri in c(path_to_uri(path), "untitled:Untitled-794")) {
        did_open(client, path, uri = uri, text = content)
        data <- wait_for(client, "textDocument/publishDiagnostics", uri = uri)
        expect_equal(data$uri, uri)
        expect_length(data$diagnostics, 1L)
        expect_equal(data$diagnostics[[1L]]$code, "assignment_linter")

        params <- list(textDocument = list(uri = uri))
        colors <- respond(client, "textDocument/documentColor", params, retry = FALSE)
        expect_length(colors, 1L)
        expect_equal(colors[[1L]]$color, list(red = 1, green = 0, blue = 0, alpha = 1))
        lenses <- respond(client, "textDocument/codeLens", params, retry = FALSE)
        expect_length(lenses, 1L)
        expect_equal(lenses[[1L]]$data$symbol, "foo")
    }
})

test_that("clients receive diagnostics for files unavailable on the server", {
    skip_on_cran()
    server_root <- withr::local_tempdir()
    root <- withr::local_tempdir()
    writeLines("linters: list()", file.path(server_root, ".lintr"))
    writeLines("linters: list(object_length_linter(5L))", file.path(root, ".lintr"))
    path <- file.path(root, "client-only", "source.R")
    uri <- path_to_uri(path)
    client <- language_client(working_dir = server_root, workspace_folders = c(server_root, root),
        diagnostics = TRUE)

    did_open(client, path, text = c("long_name <- 1", ""))
    data <- wait_for(client, "textDocument/publishDiagnostics", uri = uri)
    expect_equal(data$uri, uri)
    expect_length(data$diagnostics, 1L)
    expect_equal(data$diagnostics[[1L]]$code, "object_length_linter")
    expect_false(file.exists(path))
    expect_false(dir.exists(dirname(path)))
})

test_that("lintr config file works", {
    skip_on_cran()

    dir <- withr::local_tempdir()
    lintr_file <- file.path(dir, ".lintr")

    writeLines("linters: linters_with_defaults()", lintr_file)

    client <- language_client(working_dir = dir, diagnostics = TRUE)

    # Older open files can publish diagnostics after configuration changes.
    # Wait for the newly opened document at each configuration step below.
    temp_file <- withr::local_tempfile(tmpdir = dir, fileext = ".R")
    writeLines(c("a=1", ""), temp_file)

    client %>% did_open(temp_file)
    data <- client %>% wait_for("textDocument/publishDiagnostics", uri = path_to_uri(temp_file))

    expect_equal(client$diagnostics$size(), 1)
    expect_equal(client$diagnostics$get(data$uri), data$diagnostics)
    expect_length(data$diagnostics, 2)
    expect_setequal(vapply(data$diagnostics, "[[", character(1), "code"),
        c("assignment_linter", "infix_spaces_linter"))


    writeLines("linters: linters_with_defaults(assignment_linter=NULL)", lintr_file)

    temp_file <- withr::local_tempfile(tmpdir = dir, fileext = ".R")
    writeLines(c("a=1", ""), temp_file)

    client %>% did_open(temp_file)
    data <- client %>% wait_for("textDocument/publishDiagnostics", uri = path_to_uri(temp_file))

    expect_equal(client$diagnostics$size(), 2)
    expect_equal(client$diagnostics$get(data$uri), data$diagnostics)
    expect_length(data$diagnostics, 1)
    expect_setequal(vapply(data$diagnostics, "[[", character(1), "code"),
        c("infix_spaces_linter"))

    writeLines("linters: list()", lintr_file)

    temp_file <- withr::local_tempfile(tmpdir = dir, fileext = ".R")
    writeLines("a=1", temp_file)

    client %>% did_open(temp_file)
    data <- client %>% wait_for("textDocument/publishDiagnostics", uri = path_to_uri(temp_file))

    expect_equal(client$diagnostics$size(), 3)
    expect_equal(client$diagnostics$get(data$uri), data$diagnostics)
    expect_length(data$diagnostics, 0)
})

test_that("lintr is disabled", {
    skip_on_cran()
    dir <- withr::local_tempdir()
    client <- language_client(working_dir = dir, diagnostics = FALSE)

    temp_file <- withr::local_tempfile(tmpdir = dir, fileext = ".R")
    writeLines("a = 1", temp_file)

    client %>% did_open(temp_file)
    data <- client %>% wait_for("textDocument/publishDiagnostics", timeout = runif(1, 1, 3))
    expect_null(data)
})

test_that("Diagnostic conversion handles ranges, Unicode, and severities", {
    content <- paste0("x", intToUtf8(0x10400), "y")
    point_lint <- list(
        line_number = 1L,
        column_number = NA_integer_,
        ranges = NULL,
        type = "error",
        message = "problem",
        linter = "example_linter"
    )
    ranged_lint <- within(point_lint, {
        column_number <- 2L
        ranges <- list(c(2L, 2L))
        type <- "warning"
    })

    expect_equal(diagnostic_range(point_lint, content)$start$character, 0L)
    expect_equal(diagnostic_range(ranged_lint, content)$end$character, 3L)
    expect_equal(diagnostic_severity(point_lint), DiagnosticSeverity$Error)
    expect_equal(diagnostic_severity(ranged_lint), DiagnosticSeverity$Warning)
    expect_equal(
        diagnostic_severity(within(point_lint, type <- "style")),
        DiagnosticSeverity$Information
    )
    expect_equal(
        diagnostic_severity(within(point_lint, type <- "other")),
        DiagnosticSeverity$Information
    )

    converted <- diagnostic_from_lint(ranged_lint, content)
    expect_equal(converted$source, "lintr")
    expect_equal(converted$code, "example_linter")
    expect_match(converted$codeDescription$href, "example_linter.html", fixed = TRUE)
})

test_that("diagnose_file handles empty, prose-only, and untitled content", {
    expect_identical(diagnose_file("untitled:1", character()), list())
    expect_identical(
        diagnose_file(
            "file:///prose.Rmd", c("# Title", "Plain prose"),
            is_rmarkdown = TRUE
        ),
        list()
    )

    diagnostics <- diagnose_file("untitled:1", "value=1", cache = FALSE)
    expect_true(length(diagnostics) >= 1L)
    expect_true(all(vapply(diagnostics, function(item) {
        identical(item$source, "lintr")
    }, logical(1L))))

    globals <- new.env(parent = emptyenv())
    globals$known_global <- TRUE
    expect_type(
        diagnose_file("untitled:1", "known_global", globals = globals, cache = FALSE),
        "list"
    )
    expect_false("languageserver:globals" %in% search())
})

test_that("diagnostic callbacks reject stale results and publish current ones", {
    uri <- "file:///diagnostics-callback.R"
    document <- Document$new(uri, version = 2L, content = "value <- 1")
    documents <- collections::dict()
    documents$set(uri, document)
    workspace <- list(documents = documents)
    self <- new.env(parent = baseenv())
    self$get_workspace <- function(...) workspace
    self$deliveries <- list()
    self$deliver <- function(message) {
        self$deliveries[[length(self$deliveries) + 1L]] <- message
    }

    expect_null(diagnostics_callback(self, uri, 1L, list()))
    expect_length(self$deliveries, 0L)
    expect_null(diagnostics_callback(self, uri, 2L, NULL))

    diagnostics_callback(self, uri, 2L, list())
    expect_length(self$deliveries, 1L)
    expect_equal(
        self$deliveries[[1L]]$method,
        "textDocument/publishDiagnostics"
    )
    expect_equal(self$deliveries[[1L]]$params$version, 2L)
})

test_that("diagnostics_task reuses fresh cached results", {
    uri <- "file:///cached-diagnostics.R"
    document <- Document$new(uri, version = 3L, content = "value <- 1")
    documents <- collections::dict()
    documents$set(uri, document)
    workspace <- new.env(parent = baseenv())
    workspace$root <- tempdir()
    workspace$documents <- documents
    workspace$diagnostics_cache <- ByteLruCache$new(1024^2)
    key <- diagnostics_cache_key(uri, document$content,
        backend_request("diagnostics", uri, document, workspace)$signature)
    cached <- list(list(message = "cached"))
    workspace$diagnostics_cache$set(key, list(
        time = Sys.time(), diagnostics = cached
    ))

    self <- new.env(parent = baseenv())
    self$get_workspace <- function(...) workspace
    self$deliveries <- list()
    self$deliver <- function(message) {
        self$deliveries[[length(self$deliveries) + 1L]] <- message
    }
    old_ttl <- lsp_settings$get("diagnostics_cache_ttl")
    withr::defer(lsp_settings$set("diagnostics_cache_ttl", old_ttl))
    lsp_settings$set("diagnostics_cache_ttl", 60)

    expect_null(diagnostics_task(self, uri, document))
    expect_length(self$deliveries, 1L)
    expect_identical(self$deliveries[[1L]]$params$diagnostics, cached)

    lsp_settings$set("diagnostics_cache_ttl", NULL)
    task <- diagnostics_task(self, uri, document, delay = -1)
    expect_s3_class(task, "Task")
    expect_equal(task$delay, 0)
})

test_that("diagnose_file object_usage_linter acknowledges NAMESPACE imports and package globals", {
    pkg_dir <- withr::local_tempdir()
    dir.create(file.path(pkg_dir, "R"), recursive = TRUE)
    writeLines(c(
        "Package: uninstalledgeompkg",
        "Version: 0.1.0",
        "Depends: stats"
    ), file.path(pkg_dir, "DESCRIPTION"))
    writeLines(c(
        "import(stats)",
        "importFrom(utils, head, filter = head)",
        "importFrom(grDevices, rgb)",
        "importFrom(tools, file_path_sans_ext)",
        "importFrom(rlang, .data)"
    ), file.path(pkg_dir, "NAMESPACE"))
    writeLines(
        "linters: list(object_usage_linter())",
        file.path(pkg_dir, ".lintr")
    )

    helper_file <- file.path(pkg_dir, "R", "helper.R")
    writeLines(c(
        "pkg_helper <- function(x) file_path_sans_ext(x)",
        ".pkg_pronoun <- list(col = 1)",
        ""
    ), helper_file)

    main_file <- file.path(pkg_dir, "R", "main.R")
    main_code <- c(
        "my_fun <- function(df, col) {",
        "  val <- sd(c(1, 2, 3))",
        "  rgb_col <- rgb(1, 0, 0)",
        "  top <- head(df)",
        "  top2 <- filter(df, n = 2L)",
        "  ext <- file_path_sans_ext('a.txt')",
        "  res <- pkg_helper(.pkg_pronoun$col)",
        "  pronoun_val <- list(.data[[col]], .data$x)",
        "  list(val, rgb_col, top, top2, ext, res, pronoun_val)",
        "}",
        ""
    )
    writeLines(main_code, main_file)

    ws <- Workspace$new(pkg_dir)
    globals <- ws$get_diagnostics_globals(path_to_uri(main_file))
    diags <- diagnose_file(path_to_uri(main_file), main_code, globals = globals, cache = FALSE)
    expect_length(diags, 0L)

    bad_code <- c(
        main_code[seq_len(length(main_code) - 2L)],
        "  rnorm(1, invalid_arg = 2)",
        "  file_path_sans_ext('a.txt', invalid_ext_arg = 2)",
        "  .pkg_pronoun(1)",
        "  missing_fn(missing_var)",
        "}",
        ""
    )
    bad_diags <- diagnose_file(path_to_uri(main_file), bad_code, globals = globals, cache = FALSE)
    messages <- vapply(bad_diags, `[[`, character(1L), "message")
    expect_true(any(grepl("unused argument (invalid_arg = 2)", messages, fixed = TRUE)))
    expect_true(any(grepl("unused argument (invalid_ext_arg = 2)", messages, fixed = TRUE)))
    expect_true(any(grepl("no visible global function definition for '.pkg_pronoun'", messages, fixed = TRUE)))
    expect_true(any(grepl("no visible global function definition for 'missing_fn'", messages, fixed = TRUE)))
    expect_true(any(grepl("no visible binding for global variable 'missing_var'", messages, fixed = TRUE)))

    scripts_dir <- file.path(pkg_dir, "scripts")
    dir.create(scripts_dir, recursive = TRUE)
    script_helper <- file.path(scripts_dir, "helper.R")
    writeLines(c("script_constant <- 42", ""), script_helper)
    script_main <- file.path(scripts_dir, "main.R")
    script_code <- c(
        "source('helper.R')",
        "f <- function() script_constant",
        ""
    )
    writeLines(script_code, script_main)
    ws$index$discover()
    script_globals <- ws$get_diagnostics_globals(path_to_uri(script_main))
    script_diags <- diagnose_file(
        path_to_uri(script_main), script_code, globals = script_globals, cache = FALSE)
    expect_length(script_diags, 0L)
})

test_that("diagnose_file reports missing terminal newline for single-line and multi-line files", {
    dir <- withr::local_tempdir()
    withr::local_dir(dir)
    writeLines("linters: list(trailing_blank_lines_linter())", file.path(dir, ".lintr"))
    temp_file <- withr::local_tempfile(tmpdir = dir, fileext = ".R")
    cat("x <- 1", file = temp_file)
    uri <- path_to_uri(temp_file)

    diag_single_missing <- diagnose_file(uri, "x <- 1", cache = FALSE)
    expect_length(diag_single_missing, 1L)
    expect_equal(diag_single_missing[[1L]]$code, "trailing_blank_lines_linter")
    expect_equal(diag_single_missing[[1L]]$message, "Add a terminal newline.")

    diag_single_present <- diagnose_file(uri, c("x <- 1", ""), cache = FALSE)
    expect_length(diag_single_present, 0L)

    diag_multi_missing <- diagnose_file(uri, c("x <- 1", "y <- 2"), cache = FALSE)
    expect_length(diag_multi_missing, 1L)
    expect_equal(diag_multi_missing[[1L]]$code, "trailing_blank_lines_linter")
    expect_equal(diag_multi_missing[[1L]]$message, "Add a terminal newline.")

    diag_multi_present <- diagnose_file(uri, c("x <- 1", "y <- 2", ""), cache = FALSE)
    expect_length(diag_multi_present, 0L)

    diag_untitled_missing <- diagnose_file("untitled:1", "x <- 1", cache = FALSE)
    expect_length(diag_untitled_missing, 1L)
    expect_equal(diag_untitled_missing[[1L]]$code, "trailing_blank_lines_linter")
    expect_equal(diag_untitled_missing[[1L]]$message, "Add a terminal newline.")

    diag_untitled_present <- diagnose_file("untitled:1", c("x <- 1", ""), cache = FALSE)
    expect_length(diag_untitled_present, 0L)

    expect_length(diagnose_file("untitled:1", "x <- 1 # nolint", cache = FALSE), 0L)
    expect_length(
        diagnose_file("untitled:1", "x <- 1 # nolint: trailing_blank_lines_linter.", cache = FALSE),
        0L
    )
    expect_length(
        diagnose_file("untitled:1", c("# nolint start", "x <- 1", "# nolint end"), cache = FALSE),
        0L
    )
})

test_that("lint_without_terminal_newline respects linter configuration", {
    dir <- withr::local_tempdir()
    withr::local_dir(dir)
    temp_file <- withr::local_tempfile(tmpdir = dir, fileext = ".R")
    cat("x <- 1", file = temp_file)

    fallback_lints <- lint_without_terminal_newline(
        temp_file, "x <- 1", lintr::linters_with_defaults()
    )
    expect_length(fallback_lints, 1L)
    expect_equal(fallback_lints[[1L]]$message, "Add a terminal newline.")

    fallback_untitled <- lint_without_terminal_newline(
        "", "x <- 1", lintr::linters_with_defaults()
    )
    expect_length(fallback_untitled, 1L)
    expect_equal(fallback_untitled[[1L]]$message, "Add a terminal newline.")

    fallback_disabled <- lint_without_terminal_newline(
        temp_file, "x <- 1", list(line_length_linter = lintr::line_length_linter())
    )
    expect_identical(fallback_disabled, list())
})

test_that("diagnose_file fallback preserves encoding, nolint directives, caching, and package context", {
    dir <- withr::local_tempdir()
    withr::local_dir(dir)
    writeLines("linters: list(object_usage_linter(), trailing_blank_lines_linter())", file.path(dir, ".lintr"))
    temp_file <- withr::local_tempfile(tmpdir = dir, fileext = ".R")
    writeLines("x <- 1", temp_file)
    uri <- path_to_uri(temp_file)

    diagnose_fallback <- diagnose_file
    stub(diagnose_fallback, "lintr_supports_text_terminal_newline", function() FALSE)
    if (lintr_supports_text_terminal_newline()) {
        stub(diagnose_fallback, "lintr::lint", function(path, ..., text) {
            if (nzchar(text[[length(text)]])) text <- c(text, "")
            lintr::lint(path, ..., text = text)
        })
    }

    enc_dir <- withr::local_tempdir()
    writeLines(c(
        "encoding: \"latin1\"",
        "linters: list(line_length_linter(22L), trailing_blank_lines_linter())"
    ), file.path(enc_dir, ".lintr"))
    enc_file <- file.path(enc_dir, "encoding.R")
    enc_line <- paste0("x <- \"", strrep("\u00e9", 15L), "\"")
    writeLines(enc_line, enc_file)
    diag_encoding <- diagnose_file(path_to_uri(enc_file), enc_line, cache = FALSE)
    expect_length(diag_encoding, 1L)
    expect_equal(diag_encoding[[1L]]$code, "trailing_blank_lines_linter")
    expect_equal(diag_encoding[[1L]]$range$start$character, 22L)

    fallback_enc <- lint_without_terminal_newline(enc_file, enc_line, NULL)
    expect_length(fallback_enc, 1L)
    diag_fallback_enc <- diagnostic_from_lint(fallback_enc[[1L]], content = enc_line)
    expect_equal(diag_fallback_enc$code, "trailing_blank_lines_linter")
    expect_equal(diag_fallback_enc$range$start$character, 22L)

    diag_encoding_fallback <- diagnose_fallback(path_to_uri(enc_file), enc_line, cache = FALSE)
    expect_length(diag_encoding_fallback, 1L)
    expect_equal(diag_encoding_fallback[[1L]]$code, "trailing_blank_lines_linter")
    expect_equal(diag_encoding_fallback[[1L]]$range$start$character, 22L)

    nolint_lines <- c(
        "x <- 1 # nolint: object_usage_linter.",
        "y <- 2"
    )
    writeLines(nolint_lines, temp_file)
    withr::with_options(list(warn = 2L), {
        diag_nolint <- diagnose_fallback(uri, nolint_lines, cache = FALSE)
        expect_length(diag_nolint, 1L)
        expect_equal(diag_nolint[[1L]]$code, "trailing_blank_lines_linter")
        expect_length(diagnose_fallback(uri, "x <- 1 # nolint", cache = FALSE), 0L)
        expect_length(diagnose_fallback("untitled:1", "x <- 1 # nolint", cache = FALSE), 0L)
        expect_length(
            diagnose_fallback("untitled:1", "x <- 1 # nolint: trailing_blank_lines_linter.", cache = FALSE),
            0L
        )
        expect_length(
            diagnose_fallback("untitled:1", c("# nolint start", "x <- 1", "# nolint end"), cache = FALSE),
            0L
        )
    })

    cache_dir <- withr::local_tempdir()
    withr::with_options(list(lintr.cache_directory = cache_dir), {
        expect_length(diagnose_fallback(uri, "x <- 1", cache = TRUE), 1L)
        expect_length(diagnose_fallback(uri, "x <- 1", cache = TRUE), 1L)
        expect_length(diagnose_fallback(uri, c("x <- 1", ""), cache = TRUE), 0L)
        expect_length(list.files(cache_dir), 1L)
    })

    pkg_dir <- withr::local_tempdir()
    dir.create(file.path(pkg_dir, "R"))
    writeLines(c("Package: languageserver", "Version: 0.3.19"), file.path(pkg_dir, "DESCRIPTION"))
    writeLines(
        "linters: list(object_usage_linter(), trailing_blank_lines_linter())",
        file.path(pkg_dir, ".lintr")
    )
    pkg_file <- file.path(pkg_dir, "R", "pkg.R")
    cat("f <- function(x) read_xml(x)", file = pkg_file)
    diag_pkg <- diagnose_fallback(path_to_uri(pkg_file), "f <- function(x) read_xml(x)", cache = FALSE)
    expect_length(diag_pkg, 1L)
    expect_equal(diag_pkg[[1L]]$code, "trailing_blank_lines_linter")
})
