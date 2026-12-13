package_name_items <- function(items, package) {
    Filter(function(item) {
        isTRUE(item$kind == CompletionItemKind$Module) && item$label %in% c(package, paste0(package, "::"))
    }, items)
}

test_that("Accepting a namespace package completion lets VS Code request its exported symbols", {
    skip_on_cran()
    client <- language_client(client_info = list(name = "Visual Studio Code"),
        capabilities = list(textDocument = list(completion = list(completionItem = list(insertReplaceSupport = TRUE)))))
    file <- withr::local_tempfile(fileext = ".R")
    uri <- path_to_uri(file)
    source <- "staextra"
    did_open(client, file, text = source)

    result <- respond_completion(client, file, c(0L, 3L),
        retry_when = function(result) !length(package_name_items(result$items, "stats")))
    items <- package_name_items(result$items, "stats")
    expect_length(items, 1L)
    item <- items[[1L]]
    expect_identical(item$label, "stats::")
    expect_identical(item$command$command, "editor.action.triggerSuggest")
    edit <- item$textEdit
    expect_identical(edit$newText, "stats::")
    edit_range <- if (is.null(edit$range)) edit$insert else edit$range
    expected_range <- list(start = list(line = 0L, character = 0L), end = list(line = 0L, character = nchar(source)))
    expect_equal(edit_range, expected_range)

    change <- list(textDocument = list(uri = uri, version = 2L),
        contentChanges = list(list(range = edit_range, text = edit$newText)))
    notify(client, "textDocument/didChange", change)
    result <- respond_completion(client, file, c(0L, nchar(edit$newText)),
        retry_when = function(result) !any(vapply(result$items, function(item) item$label == "AIC", logical(1L))))
    item <- Filter(function(item) identical(item$label, "AIC"), result$items)[[1L]]
    expect_identical(item$data$package, "stats")
})

test_that("Package completions respect load arguments and namespace operators already in the buffer", {
    skip_on_cran()
    client <- language_client(client_info = list(name = "Visual Studio Code"))
    file <- withr::local_tempfile(fileext = ".R")
    uri <- path_to_uri(file)
    source <- c(
        "library(sta|)",
        "require(package = sta|, quietly = TRUE)",
        "base::loadNamespace(sta|)",
        "requireNamespace(",
        "    quietly = TRUE,",
        "    package = sta|",
        ")",
        'library("st|a", character.only = TRUE)',
        "base::requireNamespace(package = 'st|a', quietly = TRUE)",
        'library("|")',
        "identity(sta|)",
        "library(lib.loc = sta|, package = utils)",
        "library(help = sta|)",
        "pacman::p_load(utils, sta|)",
        "pacman::p_load(install = sta|)",
        "base::`library`(sta|)",
        "(other::",
        "library(sta|))",
        "sta|::median",
        "sta|ts :::median",
        "identity(sta|",
        "    ::median)",
        "library(sta|"
    )
    cols <- regexpr("|", source, fixed = TRUE) - 1L
    lines <- sub("|", "", source, fixed = TRUE)
    did_open(client, file, text = lines)
    expected <- c(
        stats = "library(stats)",
        stats = "require(package = stats, quietly = TRUE)",
        stats = "base::loadNamespace(stats)",
        stats = "    package = stats",
        stats = 'library("stats", character.only = TRUE)',
        stats = "base::requireNamespace(package = 'stats', quietly = TRUE)",
        base = 'library("base")',
        "stats::" = "identity(stats::)",
        "stats::" = "library(lib.loc = stats::, package = utils)",
        stats = "library(help = stats)",
        stats = "pacman::p_load(utils, stats)",
        "stats::" = "pacman::p_load(install = stats::)",
        stats = "base::`library`(stats)",
        "stats::" = "library(stats::))",
        stats = "stats::median",
        stats = "stats :::median",
        stats = "identity(stats",
        stats = "library(stats"
    )
    rows <- which(cols >= 0L)
    for (i in seq_along(rows)) {
        row <- rows[[i]]
        label <- names(expected)[[i]]
        package <- sub("::$", "", label)
        quote_trigger <- identical(source[[row]], 'library("|")')
        context <- if (quote_trigger) list(triggerKind = 2L, triggerCharacter = '"') else list(triggerKind = 1L)
        params <- list(textDocument = list(uri = uri), position = position(row - 1L, cols[[row]]), context = context)
        result <- respond(client, "textDocument/completion", params, retry = FALSE)
        items <- package_name_items(result$items, package)
        expect_equal(length(items), 1L, info = source[[row]])
        if (length(items) != 1L) next
        item <- items[[1L]]
        expect_identical(item$label, label, info = source[[row]])
        command <- if (endsWith(label, "::")) "editor.action.triggerSuggest" else NULL
        expect_identical(item$command$command, command, info = source[[row]])
        edit <- item$textEdit
        expect_false(is.null(edit), info = source[[row]])
        if (is.null(edit)) next
        edited <- paste0(substr(lines[[row]], 1L, edit$range$start$character), edit$newText,
            substring(lines[[row]], edit$range$end$character + 1L))
        expect_identical(edited, expected[[i]], info = source[[row]])
    }
})

test_that("Package completion preserves a multiline operator during a pending parse", {
    fixture <- provider_fixture(c("(", "  staextra", ")"))
    document <- fixture$document
    document$did_open()
    fixture$workspace$namespaces <- collections::dict()
    fixture$workspace$package_context <- list(installed = "stats")
    point <- list(row = 1L, col = 5L)
    capabilities <- list(triggerNamespaceCompletion = TRUE)

    leading_lines <- list("::" = "", ":::" = c("  # comment", ""))
    for (operator in names(leading_lines)) {
        lines <- c("(", "  staextra", leading_lines[[operator]], paste0("  ", operator, "median"), ")")
        document$set_content(document$version + 1L, lines)
        expect_false(identical(document$version, document$parse_data$version))
        result <- basic_name_completion_reply(1L, fixture$workspace, document, point, capabilities)$result
        expect_true(result$isIncomplete)
        items <- package_name_items(result$items, "stats")
        expect_length(items, 1L)
        item <- items[[1L]]
        expect_identical(item$label, "stats")
        expect_null(item$command)
        expect_identical(item$textEdit, text_edit(range(position(1L, 2L), position(1L, 10L)), "stats"))
    }
})

test_that("Package completion replaces the suffix inside an unterminated quoted name", {
    source <- c('library("sta|extra)', "requireNamespace('sta|.extra, quietly = TRUE)")
    expected <- c('library("stats)', "requireNamespace('stats, quietly = TRUE)")
    workspace <- list(package_context = list(installed = "stats"))

    for (i in seq_along(source)) {
        line <- sub("|", "", source[[i]], fixed = TRUE)
        col <- regexpr("|", source[[i]], fixed = TRUE)[[1L]] - 1L
        document <- Document$new("file:///packages.R", "r", 1L, line)
        result <- completion_quoted_packages(document, list(row = 0L, col = col), workspace)
        items <- package_name_items(result$items, "stats")
        expect_length(items, 1L)
        edit <- items[[1L]]$textEdit
        edited <- paste0(substr(line, 1L, edit$range$start$character), edit$newText,
            substring(line, edit$range$end$character + 1L))
        expect_identical(edited, expected[[i]], info = source[[i]])
    }
})
