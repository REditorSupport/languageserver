test_that("manifest column diagnostics merge with the backend and refresh on disable", {
    skip_on_cran()
    skip_if_not_installed("lintr", "3.3.0.1")
    root <- withr::local_tempdir()
    # The installed-directory reader needs only a DESCRIPTION and data file.
    # This synthetic target has no R namespace, code or executable callbacks.
    lib <- withr::local_tempdir()
    target <- file.path(lib, "schemadiag")
    directory <- file.path(target, "r-package-semantics")
    dir.create(directory, recursive = TRUE)
    writeLines(c("Package: schemadiag", "Version: 2.1.0"), file.path(target, "DESCRIPTION"))
    models <- system.file("language-spec", "examples", package = "languageserver", mustWork = TRUE)
    manifest <- readLines(file.path(models, "polars.json"), warn = FALSE)
    writeLines(gsub("polars", "schemadiag", manifest, fixed = TRUE), file.path(directory, "manifest.json"))
    writeLines("linters: list(assignment_linter())", file.path(root, ".lintr"))

    client <- language_client(root, diagnostics = TRUE, lib_paths = lib)
    path <- file.path(root, "sales.R")
    uri <- path_to_uri(path)
    lines <- c('d = schemadiag::pl$DataFrame(amount = 1L)',
        'd$filter(schemadiag::pl$col("missing") > 0)', "")
    did_open(client, path, text = lines)
    fetch <- function() wait_for(client, "textDocument/publishDiagnostics", uri = uri)$diagnostics
    codes <- function(items) vapply(items, function(item) as.character(item$code), "")
    diagnostics <- fetch()
    expect_true("assignment_linter" %in% codes(diagnostics))
    semantic <- Filter(function(item) identical(item$code, "unknown-column"), diagnostics)
    expect_length(semantic, 1L)
    expect_identical(semantic[[1L]]$source, "languageserver")
    start <- regexpr("missing", lines[[2L]], fixed = TRUE)[[1L]] - 1L
    expect_equal(semantic[[1L]]$range, list(start = list(line = 1L, character = start),
        end = list(line = 1L, character = start + 7L)))

    notify(client, "workspace/didChangeConfiguration", list(settings = list(package_semantics = FALSE)))
    expect_identical(codes(fetch()), "assignment_linter")
    notify(client, "workspace/didChangeConfiguration", list(settings = list(package_semantics = TRUE)))
    expect_true("unknown-column" %in% codes(fetch()))

    # Installation removal must invalidate a previously warm model, even on
    # an idle document. A same-path installation restores the target.
    description <- normalizePath(file.path(target, "DESCRIPTION"))
    changed <- function(type) notify(client, "workspace/didChangeWatchedFiles",
        list(changes = list(list(uri = path_to_uri(description), type = type))))
    expect_true(file.rename(description, paste0(description, ".old")))
    changed(FileChangeType$Deleted)
    expect_identical(codes(fetch()), "assignment_linter")
    expect_true(file.rename(paste0(description, ".old"), description))
    changed(FileChangeType$Created)
    expect_true("unknown-column" %in% codes(fetch()))

    corrected <- sub("missing", "amount", lines, fixed = TRUE)
    notify(client, "textDocument/didChange", list(textDocument = list(uri = uri, version = 2L),
        contentChanges = list(list(text = paste(corrected, collapse = "\n")))))
    expect_identical(codes(fetch()), "assignment_linter")
})
