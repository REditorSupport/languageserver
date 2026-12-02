test_that("a configured extension serves quoted completions and definitions over LSP", {
    skip_on_cran()
    root <- withr::local_tempdir()
    library <- withr::local_tempdir()
    companion <- system.file("examples", "polars.languageserver", package = "languageserver", mustWork = TRUE)
    callr::rcmd("INSTALL", c("--no-multiarch", "--no-test-load", paste0("--library=", library), companion),
        stdout = "|", stderr = "|", system_profile = FALSE, user_profile = FALSE)
    client <- language_client(root, lib_paths = library)
    # This test isolates the opt-in executable callback from bundled declarative models.
    notify(client, "workspace/didChangeConfiguration", list(settings = list(package_semantics = FALSE)))
    path <- file.path(root, "sales.R")
    uri <- path_to_uri(path)
    # The file stays unsaved. Constructor values may have arbitrary effects if evaluated.
    marker <- file.path(root, "evaluated")
    lines <- c(
        sprintf('sales <- polars::pl$DataFrame(revenue = file.create(%s), region = "HK", `sales "net"` = 3L)',
            encodeString(marker, quote = '"')),
        'q <- sales$select(polars::pl$col("revenue")$alias("net"))',
        'q$filter(polars::pl$col("neTail") > 0)',
        'q$filter(polars::pl$col("net") > 0)',
        '"\U0001f642"; sales$filter(polars::pl$col("sal") > 0)',
        'polars::pl$col("")',
        'q$filter(polars::pl$col() > 0)',
        'q$filter(polars::pl$col("revenue") > 0)',
        'base::source("helper")'
    )
    writeLines("# helper", file.path(root, "helper.R"))
    did_open(client, path, text = lines)
    request <- function(method, row, marker, offset, trigger = NULL) {
        line <- lines[[row]]
        col <- regexpr(marker, line, fixed = TRUE)[[1L]] - 1L + offset
        expect_gte(col, 0L)
        params <- list(textDocument = list(uri = uri),
            position = position(row - 1L, code_point_to_unit(line, col)))
        if (method == "completion") {
            params$context <- if (is.null(trigger)) list(triggerKind = 1L) else
                list(triggerKind = 2L, triggerCharacter = trigger)
        }
        respond(client, paste0("textDocument/", method), params, retry = FALSE)
    }
    labels <- function(response) unname(vapply(response$items, `[[`, "", "label"))
    configure <- function(extensions) notify(client, "workspace/didChangeConfiguration",
        list(settings = list(extensions = extensions, diagnostics = FALSE, parse_delay = 0.5)))
    expect_length(labels(request("completion", 3L, '"neTail"', 3L)), 0L)
    configure("polars.languageserver")
    shortened <- request("completion", 3L, '"neTail"', 3L)
    expect_identical(labels(shortened), "net")
    start <- regexpr('"neTail"', lines[[3L]], fixed = TRUE)[[1L]]
    expect_equivalent(shortened$items[[1L]]$textEdit, list(
        range = range(position(2L, start), position(2L, start + 6L)), newText = "net"))

    alias <- request("definition", 4L, '"net"', 2L)
    start <- regexpr('"net"', lines[[2L]], fixed = TRUE)[[1L]]
    expect_equivalent(alias, list(uri = uri, range = range(position(1L, start), position(1L, start + 3L))))
    escaped <- request("completion", 5L, '"sal"', 4L)
    expect_identical(labels(escaped), 'sales "net"')
    # The preceding supplementary character occupies two UTF-16 code units.
    start <- regexpr('"sal"', lines[[5L]], fixed = TRUE)[[1L]] + 1L
    expect_equivalent(escaped$items[[1L]]$textEdit, list(
        range = range(position(4L, start), position(4L, start + 3L)), newText = 'sales \\"net\\"'))
    expect_length(labels(request("completion", 6L, '""', 1L)), 0L)
    expect_null(request("definition", 8L, '"revenue"', 2L))
    expect_true("helper.R" %in% labels(request("completion", 9L, '"helper"', 3L)))

    # Issue the opening-quote notification before the debounced parse finishes.
    lines[[2L]] <- 'q <- sales$select(polars::pl$col("region"))'
    lines[[7L]] <- 'q$filter(polars::pl$col("") > 0)'
    notify(client, "textDocument/didChange", list(textDocument = list(uri = uri, version = 2L),
            contentChanges = list(list(text = paste(lines, collapse = "\n")))))
    expect_identical(labels(request("completion", 7L, '""', 1L, trigger = '"')), "region")
    # Replace the source() example; the script it would load could rebind q.
    lines[[9L]] <- 'q$filter(polars::pl$col("reg'
    notify(client, "textDocument/didChange", list(textDocument = list(uri = uri, version = 3L),
            contentChanges = list(list(text = paste(lines, collapse = "\n")))))
    expect_identical(labels(request("completion", 9L, '"reg', 4L)), "region")
    configure(list())
    expect_length(labels(request("completion", 7L, '""', 1L, trigger = '"')), 0L)
    expect_false(file.exists(marker))
})
