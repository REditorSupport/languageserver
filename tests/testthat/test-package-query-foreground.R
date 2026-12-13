test_that("extension cursor queries use the current chunk's UTF-8 coordinates and budget", {
    lines <- c("prose", "```{r}", "#| label: example", '"\U0001f642"', 'x$filter(pkg::api$field("\u03b2"))', "```")
    doc <- Document$new("file:///cursor.qmd", language = "quarto", version = 1L, content = lines)
    doc$did_open()
    on.exit(doc$did_close())
    providers <- extension_index(list(list(selectors = "field", functions = "f")))
    cursor <- function() list(row = 4L, col = regexpr('"', doc$line0(4L), fixed = TRUE)[[1L]])
    query <- function(budget = 8192L) extension_cursor_structure(doc, cursor(), budget)
    result <- query()
    expect_identical(result$status, "complete")
    expect_setequal(result$rows$name, c("filter", "field"))
    expect_true(extension_cursor_claims(result, providers = providers))
    exhausted <- query(0L)
    expect_identical(exhausted$status, "budget")
    expect_false(extension_cursor_claims(exhausted, providers = providers))

    # An earlier edit changes all subsequent byte offsets by three bytes.
    # A later edit changes the actual enclosing calls for the same location.
    doc$apply_content_changes(2L, list(list(
        range = range(doc$to_lsp_position(3L, 1L), doc$to_lsp_position(3L, 2L)), text = "x")))
    expect_identical(query()$rows, result$rows)
    doc$set_content(3L, replace(doc$content, 5L, 'paste("field")'))
    location <- query()
    expect_identical(location$status, "complete")
    expect_identical(location$rows$name, "paste")
    expect_false(extension_cursor_claims(location, providers = providers))
    doc$set_content(4L, replace(doc$content, 5L, 'pkg::api$field("'))
    damaged <- query()
    expect_identical(damaged$status, "unavailable")
    expect_null(extension_cursor_claims(damaged, providers = providers))
    expect_null(extension_cursor_structure(doc, list(row = 0L, col = 2L)))
})

test_that("repaired models are reused only for the same current document and caret", {
    doc <- Document$new("file:///repaired.R", version = 1L, content = c(
        "d <- polars::pl$DataFrame(cost = 1L)", 'd$filter(polars::pl$col("c'))
    doc$did_open()
    on.exit(doc$did_close())
    ws <- list(root = tempdir(), namespaces = collections::dict(), documents = collections::dict())
    registry <- spec_registry_build(spec_example_manifests("polars"))
    accept <- function() {
        parsed <- parse_document(doc$uri, doc$content, include_xml = FALSE)
        parsed$version <- doc$version
        doc$update_parse_data(parsed)
    }
    recover <- function() {
        spec_recover_site(ws, doc, list(row = 1L, col = nchar(doc$line0(1L))), registry)$mark$schema$names
    }
    accept()
    expect_identical(recover(), "cost")
    virtual <- doc$spec_repaired$virtual
    expect_identical(recover(), "cost")
    expect_identical(doc$spec_repaired$virtual, virtual)
    # Same-version full replacement can arise during a save; version alone
    # would serve origins and column names from the old source.
    doc$set_content(doc$version, c("d <- polars::pl$DataFrame(cents = 2L)", doc$line0(1L)))
    expect_null(doc$spec_repaired)
    accept()
    expect_identical(recover(), "cents")
    expect_false(identical(doc$spec_repaired$virtual, virtual))
})

test_that("stdio uses bound syntax captures for package effects and refreshes same-version saves", {
    skip_on_cran()
    root <- normalizePath(withr::local_tempdir(), "/")
    lib <- normalizePath(withr::local_tempdir(), "/")
    pkg <- file.path(lib, "recordsyntax")
    dir.create(file.path(pkg, "r-package-semantics"), recursive = TRUE)
    writeLines(c("Package: recordsyntax", "Title: Capture-only fixture", "Version: 1.0"),
        file.path(pkg, "DESCRIPTION"))
    capture <- function(name) list(ref = "capture", name = name)
    rules <- list(
        list(id = "record", requires = list("table@1"), match = list(kind = "call", export = "record"),
            formals = list("..."), effects = list(
                list(op = "table.construct", fields = list(ref = "dots"), grammar = "named-series", identity = "value"))),
        list(id = "get", requires = list("table@1", "syntax@1"), match = list(kind = "call", export = "get"),
            syntax = paste("select(call(argument=argument(name=identifier('from'), value=node()@data),",
                "argument=argument(name=identifier('key'), value=string()@key),",
                "argument=argument(name=identifier('mode'), value=string()@mode))@site, site, data, key, mode)"),
            formals = list("from", "key", "mode"), when = list(
                list(test = "literal", source = capture("mode"), value = "column")),
            effects = list(list(op = "table.column", input = capture("data"), selector = capture("key"),
                    syntax = "literal-star-anchored-regex"))))
    model <- list(format = "r-package-semantics", version = "0.2",
        package = list(name = "recordsyntax", version_range = "== 1.0"), rules = rules)
    writeLines(jsonlite::toJSON(model, auto_unbox = TRUE), file.path(pkg, "r-package-semantics", "manifest.json"))

    client <- language_client(root, lib_paths = lib)
    notify(client, "workspace/didChangeConfiguration", list(settings = list(
        package_semantics = TRUE, member_completion = FALSE, s3_dispatch = FALSE, diagnostics = FALSE)))
    path <- file.path(root, "capture.R")
    uri <- path_to_uri(path)
    code <- c("d <- recordsyntax::record(price = 42L)", "lookup <- recordsyntax::get",
        'lookup(mode = "column", key = "price", from = d)')
    at <- function(method, needle, shift) {
        col <- regexpr(needle, code[[3L]], fixed = TRUE)[[1L]] - 1L + shift
        request <- list(textDocument = list(uri = uri), position = position(2L, col))
        if (method == "completion") request$context <- list(triggerKind = 1L)
        respond(client, paste0("textDocument/", method), request, retry = FALSE)
    }
    save <- function() {
        notify(client, "textDocument/didSave", list(textDocument = list(uri = uri), text = paste(code, collapse = "\n")))
    }
    labels <- function(x) unname(vapply(x$items, `[[`, "", "label"))
    did_open(client, path, text = code)
    expect_identical(labels(at("completion", '"price"', 3L)), "price")
    answer <- at("definition", '"price"', 3L)
    origin <- regexpr("price =", code[[1L]], fixed = TRUE)[[1L]] - 1L
    expect_equivalent(answer, list(uri = uri, range = range(position(0L, origin), position(0L, origin + 5L))))

    code[[1L]] <- "d <- recordsyntax::record(price_run = 42L)"
    code[[3L]] <- 'lookup(mode = "column", key = "", from = d)'
    notify(client, "textDocument/didChange", list(textDocument = list(uri = uri, version = 2L),
        contentChanges = list(list(text = paste(code, collapse = "\n")))))
    cursor <- regexpr('""', code[[3L]], fixed = TRUE)[[1L]]
    req <- list(textDocument = list(uri = uri), position = position(2L, cursor),
        context = list(triggerKind = 2L, triggerCharacter = '"'))
    expect_identical(labels(respond(client, "textDocument/completion", req, retry = FALSE)), "price_run")

    code[[3L]] <- 'lookup(mode = "label", key = "price", from = d)'
    save()
    expect_length(labels(at("completion", '"price"', 3L)), 0L)
    code <- c("d <- recordsyntax::record(prior = 12L)", "lookup <- recordsyntax::get",
        'lookup(key = "pr", from = d, mode = "column")')
    save()
    expect_identical(labels(at("completion", '"pr"', 3L)), "prior")
    code[[2L]] <- "lookup <- function(...) NULL"
    save()
    expect_length(labels(at("completion", '"pr"', 3L)), 0L)
})
