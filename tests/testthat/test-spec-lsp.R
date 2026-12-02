test_that("custom and official declarative package models serve live editor requests", {
    skip_on_cran()
    root <- normalizePath(withr::local_tempdir(), "/")
    lib <- normalizePath(withr::local_tempdir(), "/")
    write_model <- function(model, path) {
        dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
        writeLines(jsonlite::toJSON(model, auto_unbox = TRUE, null = "null"), path)
    }
    # Only installed package data is available. Neither target nor sidecar
    # supplies executable R functions or an extension registration callback.
    model <- spec_read_json(spec_catalog_path("polars"))
    model$package <- list(name = "specfixture", version_range = "== 1.0")
    for (i in seq_along(model$rules)) {
        rule <- model$rules[[i]]
        if (identical(rule$match$name, "DataFrame")) rule$match$name <- "make"
        model$rules[[i]] <- rule
    }
    fake <- file.path(lib, "specfixture")
    dir.create(fake)
    writeLines(c("Package: specfixture", "Version: 1.0", "Title: Inert test fixture"), file.path(fake, "DESCRIPTION"))
    write_model(model, file.path(fake, "r-package-semantics", "manifest.json"))

    id <- which(vapply(model$rules, function(r) identical(r$id, "selector"), logical(1L)))
    overlay <- model
    overlay$rules <- model$rules[id]
    overlay$rules[[1L]]$id <- "additional-selector"
    overlay$rules[[1L]]$match$name <- "field"
    write_model(overlay, file.path(root, "models", "extra.json"))
    replacement <- model
    replacement$rules[[id]]$match$name <- "pick"
    write_model(replacement, file.path(root, "models", "alternate.json"))

    client <- language_client(root, lib_paths = lib)
    path <- file.path(root, "model.R")
    uri <- path_to_uri(path)
    lines <- c(
        'df <- specfixture::pl$make(revenue = stop("never"), cost = 2L)',
        'q <- df$select(specfixture::pl$col("revenue")$alias("net"))',
        'q$filter(specfixture::pl$col("net") > 0)',
        'q$filter(specfixture::pl$field("ne") > 0)',
        'x <- "U0001f642"; df$filter(specfixture::pl$field("reSuffix") > 0)',
        'df$filter(specfixture::pl$pick("re") > 0)'
    )
    did_open(client, path, text = lines)
    request <- function(row, token, offset, method = "completion", quote = NULL) {
        start <- regexpr(token, lines[[row]], fixed = TRUE)[[1L]] - 1L
        stopifnot(start >= 0)
        params <- list(textDocument = list(uri = uri), position = position(row - 1L,
                code_point_to_unit(lines[[row]], start + offset)))
        if (method == "completion") params$context <- if (is.null(quote)) list(triggerKind = 1L) else
            list(triggerKind = 2L, triggerCharacter = quote)
        respond(client, paste0("textDocument/", method), params, retry = FALSE)
    }
    labels <- function(result) unname(vapply(result$items, `[[`, "", "label"))
    configure <- function(entry) notify(client, "workspace/didChangeConfiguration", list(settings = list(
        package_semantics = list(packages = list(specfixture = entry)), parse_delay = 0.5,
        member_completion = FALSE, s3_dispatch = FALSE, diagnostics = FALSE)))
    configure(list(base = "auto"))
    expect_identical(labels(request(3L, '"net"', 2L)), "net")
    alias <- request(3L, '"net"', 2L, "definition")
    start <- regexpr('"net"', lines[[2L]], fixed = TRUE)[[1L]]
    expect_equivalent(alias, list(uri = uri, range = range(position(1L, start), position(1L, start + 3L))))
    expect_length(labels(request(4L, '"ne"', 3L)), 0L)

    configure(list(base = "auto", overlays = list(list(path = "models/extra.json"))))
    expect_identical(labels(request(4L, '"ne"', 3L)), "net")
    unicode <- request(5L, '"reSuffix"', 3L)
    expect_identical(labels(unicode), "revenue")
    start <- code_point_to_unit(lines[[5L]], regexpr('"reSuffix"', lines[[5L]], fixed = TRUE)[[1L]])
    expect_equivalent(unicode$items[[1L]]$textEdit$range,
        range(position(4L, start), position(4L, start + nchar("reSuffix"))))
    configure(list(base = list(path = "models/alternate.json")))
    expect_identical(labels(request(6L, '"re"', 3L)), "revenue")
    expect_length(labels(request(3L, '"net"', 1L)), 0L)

    lines[[2L]] <- 'q <- df$select("cost")'
    lines[[3L]] <- 'q$filter(specfixture::pl$pick("") > 0)'
    notify(client, "textDocument/didChange", list(textDocument = list(uri = uri, version = 2L),
            contentChanges = list(list(text = paste(lines, collapse = "\n")))))
    expect_identical(labels(request(3L, '""', 1L, quote = '"')), "cost")
    lines <- c(lines, 'q$filter(specfixture::pl$pick("co')
    notify(client, "textDocument/didChange", list(textDocument = list(uri = uri, version = 3L),
            contentChanges = list(list(text = paste(lines, collapse = "\n")))))
    expect_identical(labels(request(7L, '"co', 3L)), "cost")

    # The same incomplete opening quote in a later executable R chunk. Only
    # the R regions participate; prose and chunk boundaries keep their rows.
    qmd <- file.path(root, "example.qmd")
    qmd_uri <- path_to_uri(qmd)
    lines <- c(rep("Text outside the chunk.", 180L), "```{r}",
        "q <- specfixture::pl$make(cost = 1L)", 'q$filter(specfixture::pl$pick("', "```")
    did_open(client, qmd, text = lines)
    args <- list(textDocument = list(uri = qmd_uri), position = position(182L, nchar(lines[[183L]])),
        context = list(triggerKind = 2L, triggerCharacter = '"'))
    expect_identical(labels(respond(client, "textDocument/completion", args, retry = FALSE)), "cost")
})

test_that("catalog models serve package-specific names through one stdio server", {
    skip_on_cran()
    root <- normalizePath(withr::local_tempdir(), "/")
    lib <- normalizePath(withr::local_tempdir(), "/")
    # The server itself depends on R6. Substitute only packages which the
    # transport process does not import to start.
    versions <- c("dplyr" = "1.2.1", "data.table" = "1.18.6.1", "polars" = "2.1.0",
        "ggplot2" = "4.0.4", "S7" = "1.0.0", "box" = "1.2.2")
    for (pkg in names(versions)) {
        dir <- file.path(lib, pkg)
        dir.create(dir)
        writeLines(c(paste("Package:", pkg), paste("Version:", versions[[pkg]])), file.path(dir, "DESCRIPTION"))
    }
    writeLines(c("read_orders <- function() 42L", "box::export(read_orders)"), file.path(root, "io.r"))
    lines <- c(
        "sales <- base::data.frame(revenue = 10L)",
        "net <- dplyr::rename(sales, net = revenue)",
        "dplyr::select(net, net)",
        "df <- polars::pl$DataFrame(revenue = 1L)",
        'df$filter(polars::pl$col("rev") > 0L)',
        "dt <- data.table::data.table(cost = 1L)",
        "dt[, gross := cost + 1L]",
        'dt[, .SD, .SDcols = "gross"]',
        "p <- ggplot2::ggplot(sales)",
        "p + ggplot2::geom_point(mapping = ggplot2::aes(x = revenue, y = revenue))",
        "box::use(io = ./io)",
        "io$read_orders()",
        'C <- S7::new_class("C", properties = list(title = S7::class_character))',
        'record <- C(title = "a")',
        'S7::prop(record, "title")',
        'Widget <- R6::R6Class("Widget", public = list(read = function() 8L))',
        'obj <- Widget$new()',
        'obj$read()'
    )
    client <- language_client(root, lib_paths = lib)
    notify(client, "workspace/didChangeConfiguration", list(settings = list(
        package_semantics = TRUE, member_completion = FALSE, s3_dispatch = FALSE, diagnostics = FALSE)))
    path <- file.path(root, "profiles.R")
    uri <- path_to_uri(path)
    did_open(client, path, text = lines)
    query <- function(method, row, whole, shift) {
        col <- regexpr(whole, lines[[row]], fixed = TRUE)[[1L]] - 1L + shift
        args <- list(textDocument = list(uri = uri), position = position(row - 1L, col))
        if (identical(method, "completion")) args$context <- list(triggerKind = 1L)
        respond(client, paste0("textDocument/", method), args, retry = FALSE)
    }
    expect_at <- function(row, name, shift, declaration, column, target = uri) {
        answer <- query("definition", row, name, shift)
        expect_identical(answer$uri, target)
        expect_equivalent(answer$range$start, position(declaration - 1L, column))
    }
    col_of <- function(row, text) regexpr(text, lines[[row]], fixed = TRUE)[[1L]] - 1L
    expect_at(3L, ", net", 4L, 2L, col_of(2L, "net ="))
    expect_identical(vapply(query("completion", 5L, '"rev"', 4L)$items, `[[`, "", "label"), "revenue")
    expect_at(8L, '"gross"', 3L, 7L, col_of(7L, "gross"))
    expect_at(10L, "x = revenue", 6L, 1L, col_of(1L, "revenue"))
    expect_at(12L, "read_orders", 4L, 1L, 0L, path_to_uri(file.path(root, "io.r")))
    expect_at(15L, '"title"', 3L, 13L, col_of(13L, "title"))
    if (as.character(utils::packageVersion("R6")) == "2.6.1") {
        expect_at(18L, "read", 2L, 16L, col_of(16L, "read"))
    }

    # Opening (and then changing) the module takes precedence over its disk
    # declaration. No edit to the importer should be needed for navigation.
    module_path <- file.path(root, "io.r")
    did_open(client, module_path, text = c("# unsaved version", "read_orders <- function() 2L", "box::export(read_orders)"))
    expect_at(12L, "read_orders", 4L, 2L, 0L, path_to_uri(module_path))
})

test_that("module selection tracks higher-priority files, overrides and incomplete exports", {
    registry <- spec_registry_build(spec_example_manifests("box"))
    root <- normalizePath(withr::local_tempdir(), "/")
    case <- list(code = "box::use(io = ./io)\nio$inc()",
        files = list("io/__init__.r" = "inc <- function() 1L\nbox::export(inc)"),
        query = list(kind = "definition", at = "io$inc", offset = 4L))
    x <- spec_fixture(case, registry, root)
    expect_identical(x$site$mark$origin$uri, path_to_uri(file.path(root, "io/__init__.r")))
    site <- function() spec_site(x$ws, x$doc, x$pos, registry)
    winner <- file.path(root, "io.r")
    writeLines(c("", "inc = function() 7L", "box::export(inc)"), winner)
    expect_identical(site()$mark$origin$uri, path_to_uri(winner))
    expect_equal(site()$mark$origin$range$start$line, 1L)
    mod <- Document$new(path_to_uri(winner), language = "r", version = 1L, content = c(
        "inc <- function() 3L", "if (flag) box::export(inc)"))
    mod$did_open()
    x$ws$documents$set(mod$uri, mod)
    expect_null(site()$mark$origin)
    mod$set_content(2L, c("inc <- function() 3L", "`::` <- other", "box::export(inc)"))
    expect_null(site()$mark$origin)
    mod$set_content(3L, c("inc <- function() 3L", "box::use(./io)", "box::export(inc)"))
    expect_null(site()$mark$origin)
    mod$set_content(4L, c("# moved", "# declaration", "inc = function() 3L", "box::export(inc)"))
    expect_equal(site()$mark$origin$range$start$line, 2L)
    case$code <- "box::use(io = ./io)\n`$.box$mod` <- function(x, name) 7L\nio$inc()"
    x <- spec_fixture(case, registry, root)
    expect_null(x$site$mark$origin)
})

test_that("module search roots are ordered, scoped and part of the importer cache", {
    registry <- spec_registry_build(spec_example_manifests("box"))
    root <- normalizePath(withr::local_tempdir(), "/")
    first <- normalizePath(withr::local_tempdir(), "/")
    second <- normalizePath(withr::local_tempdir(), "/")
    for (path in c(root, first, second)) {
        dir.create(file.path(path, "lib"))
        writeLines("gain <- 7L", file.path(path, "lib", "account.r"))
    }
    withr::local_envvar(R_BOX_PATH = NA_character_)
    withr::local_options(list(box.path = c(first, second)))
    case <- list(code = "box::use(acc = lib/account)\nacc$gain", query = list(
        kind = "definition", at = "acc$gain", offset = 5L))
    x <- spec_fixture(case, registry, root)
    where <- function() spec_site(x$ws, x$doc, x$pos, registry)$mark$origin$uri
    uri <- function(base) path_to_uri(file.path(base, "lib", "account.r"))
    expect_identical(where(), uri(first))
    options(box.path = c(second, first))
    expect_identical(where(), uri(second))
    Sys.setenv(R_BOX_PATH = paste(c(first, second), collapse = .Platform$path.sep))
    expect_identical(where(), uri(first))
    case$code <- sub("lib/account", "./lib/account", case$code, fixed = TRUE)
    x <- spec_fixture(case, registry, root)
    expect_identical(where(), uri(root))
    if (.Platform$OS.type != "windows") {
        external <- file.path(second, "external.r")
        writeLines("hidden <- 42L", external)
        stopifnot(file.symlink(external, file.path(root, "alias.r")))
        case$code <- "box::use(io = ./alias)\nio$hidden"
        case$query <- list(kind = "definition", at = "io$hidden", offset = 6L)
        x <- spec_fixture(case, registry, root)
        expect_null(where())
    }
})
