skip_on_cran()

test_that("closed worker facts preserve global labels and retain unproven effects", {
    uri <- "file:///opaque.R"
    parse <- function(lines) parse_document(uri, lines, include_xml = FALSE, keep_package_candidates = TRUE)
    good <- parse(c("if (FALSE) invisible(NULL)", "ready <- function(arg = NA) arg", "size <- length(1L)"))
    facts <- closed_catalog_facts(good)
    expect_identical(facts$functions, "ready")
    expect_identical(facts$fields, "size")
    expect_identical(facts$packages, character())
    hidden <- parse(c(".onLoad <- function(lib, pkg) invisible(NULL)", ".helper <- function() 1L"))
    expect_identical(sort(closed_catalog_facts(hidden)$functions), c(".helper", ".onLoad"))
    for (code in list("library(stats)", "source('state.R')", 'methods::setClass("A")',
            ".print.widget <- function(x, ...) x", "registerS3method('print', 'widget', .helper)",
            "print.myclass <- function(x, ...) x", 'route <- function(x) UseMethod("route")',
            "broken <- (")) expect_null(closed_catalog_facts(parse(code)), info = code)
    good$nonfuncts <- c(good$nonfuncts, "unrecorded")
    expect_null(closed_catalog_facts(good))
})

test_that("restored opaque labels, globals and owners work before semantic materialization", {
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines(c("Package: closedTest", "Version: 1.0"), file.path(root, "DESCRIPTION"))
    writeLines("exportPattern('^public')", file.path(root, "NAMESPACE"))
    path <- file.path(root, "R", "opaque.R")
    code <- c("if (FALSE) invisible(NULL)", "publicHelper <- function(arg = TRUE) arg", "publicField <- length(1L)")
    writeLines(code, path)
    uri <- path_to_uri(index_normalize_path(path))
    policy_settings(index_mode = "auto")
    workspace <- policy_workspace(root)
    index <- workspace$index
    index$attach_worker(policy_manager())
    parsed <- parse_document(uri, code, include_xml = FALSE, keep_package_candidates = TRUE)
    summary <- index$update_content(uri, code, cacheable = TRUE, parse_data = parsed)
    summary$closed_catalog <- closed_catalog_facts(parsed)
    summary$cacheable <- TRUE
    summary$full_cache_key <- digest::digest(closed_parse_context(uri, summary$content_hash, NULL), algo = "xxhash64")
    # A restored full record may supply precise symbol kinds for an opaque file.
    expect_false(isTRUE(summary$catalog_declarations))
    index$set_summary(summary, restored = TRUE)
    expect_true(index$summaries$get(uri)$closed_catalog_admitted)
    expect_false(package_load_document(workspace, uri))
    expect_false(workspace$documents$has(uri))
    labels <- index$package_completion_labels(uri)
    expect_true("publicHelper" %in% labels$functions)
    expect_true("publicField" %in% labels$fields)
    completed <- workspace_completion(workspace, "public", snippet_support = FALSE, uri = uri, catalog = labels)
    items <- stats::setNames(completed, vapply(completed, `[[`, "", "label"))
    expect_identical(items$publicHelper$kind, CompletionItemKind$Function)
    expect_identical(items$publicField$kind, CompletionItemKind$Field)
    expect_false(workspace$documents$has(uri))
    expect_identical(package_named_sources(index, Document$new(uri, content = code), "notDefined", FALSE), character())
    globals <- workspace$get_diagnostics_globals(uri)
    expect_identical(as.list(formals(globals$publicHelper)), alist(arg = TRUE))
    expect_true(exists("publicField", envir = globals, inherits = FALSE))

    # A changed parse option invalidates a previously admitted summary and
    # removes its contributed labels before the replacement worker finishes.
    old <- options(width = getOption("width") + 1L)
    on.exit(options(old), add = TRUE)
    expect_false(index$revalidate_closed_catalog(uri))
    expect_true(package_load_document(workspace, uri))
    expect_false("publicField" %in% index$package_completion_labels(uri)$fields)
    options(old)
    expect_true(index$revalidate_closed_catalog(uri))
    expect_true("publicField" %in% index$package_completion_labels(uri)$fields)
    namespace <- file.path(root, "NAMESPACE")
    writeLines(c("exportPattern('^public')", "importFrom(stats, median)"), namespace)
    expect_false(index$revalidate_closed_catalog(uri))
    expect_true(package_load_document(workspace, uri))
    expect_false("publicHelper" %in% index$package_completion_labels(uri)$functions)

    # Old on-disk session flags never bypass the current S3/namespace/hook context.
    summary$closed_catalog_admitted <- TRUE
    summary$full_cache_key <- "stale"
    index$set_summary(summary, restored = TRUE)
    expect_false(isTRUE(index$summaries$get(uri)$closed_catalog_admitted))
    expect_true(package_load_document(workspace, uri))
    expect_false("publicHelper" %in% index$package_completion_labels(uri)$functions)
    expect_false(index$revalidate_closed_catalog(uri))
})

test_that("a warm package promotes the demanded opaque signature owner through the editor handler", {
    policy_settings(index_mode = "auto", index_persistent_cache = TRUE, diagnostics = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines(c("Package: warmOwner", "Version: 1.0"), file.path(root, "DESCRIPTION"))
    writeLines("exportPattern('^public')", file.path(root, "NAMESPACE"))
    paths <- file.path(root, "R", c("owner.R", "spare.R", "caller.R", "method.R"))
    names(paths) <- c("owner", "spare", "caller", "method")
    uris <- vapply(paths, function(path) path_to_uri(index_normalize_path(path)), "")
    writeLines(c("if (FALSE) invisible(NULL)", "publicHelper <- function(expected = TRUE) expected"), paths[["owner"]])
    spare <- paths[["spare"]]
    spare_code <- c("if (FALSE) invisible(NULL)", "publicSpare <- length(1L)")
    writeLines(spare_code, spare)
    stamp <- as.POSIXct("2024-01-01", tz = "UTC")
    Sys.setFileTime(spare, stamp)
    writeLines("publicHelper()", paths[["caller"]])
    writeLines(c("if (FALSE) invisible(NULL)", "print.warm <- function(x, ...) x"), paths[["method"]])
    cache <- file.path(withr::local_tempdir(), "index.rds")
    reopen <- function() {
        workspace <- policy_workspace(root)
        workspace$index <- WorkspaceIndex$new(root, cache_path = cache)
        server <- PolicyServer$new(workspace)
        server$register_handlers()
        server$load_workspace(workspace)
        policy_drain(server)
        list(server = server, workspace = workspace)
    }
    cold <- reopen()
    expect_true(cold$workspace$documents$has(uris[["owner"]]))
    cold$workspace$index$save_cache()
    expect_true(file.exists(cache))

    # Unchanged full-derived facts are available immediately after migrating
    # the previous cache format, before any semantic document is promoted.
    legacy <- readRDS(cache)
    legacy$version <- 30L
    saveRDS(legacy, cache)
    migrated <- WorkspaceIndex$new(root, cache_path = cache)
    migrated$attach_worker(policy_manager())
    expect_true(uris[["owner"]] %in% migrated$load_cache())
    expect_true(migrated$summaries$get(uris[["owner"]])$closed_catalog_admitted)
    expect_true("publicHelper" %in% migrated$package_completion_labels(uris[["owner"]])$functions)
    expect_true(migrated$cache_dirty)
    migrated$save_cache()
    expect_identical(readRDS(cache)$version, index_cache_version)

    warm <- reopen()
    w <- warm$workspace
    expect_true(w$index$complete())
    expect_true(w$documents$has(uris[["method"]]))
    expect_false(w$documents$has(uris[["owner"]]))
    expect_false(w$documents$has(uris[["spare"]]))
    caller <- policy_open(warm$server, paths[["caller"]])
    policy_drain(warm$server)
    request <- list(id = 101L, method = "textDocument/signatureHelp",
        params = list(textDocument = list(uri = caller$uri), position = position(0L, 13L)))
    warm$server$handle_request(request)
    policy_drain(warm$server, reply_count = 1L)
    reply <- tail(warm$server$replies, 1L)[[1L]]
    expect_null(reply$error)
    expect_match(reply$result$signatures[[1L]]$label, "publicHelper(expected = TRUE)", fixed = TRUE)
    expect_true(w$documents$has(uris[["owner"]]))
    expect_false(w$documents$has(uris[["spare"]]))
    expect_equal(w$get_definitions_for_uri(uris[["owner"]])$publicHelper$range$start, position(1L, 0L))

    # An in-place edit can retain both size and mtime across editor sessions.
    # The old catalog must not advertise the previous name on workspace reopen.
    before <- file.info(spare)[c("size", "mtime")]
    writeLines(sub("publicSpare", "publicFresh", spare_code, fixed = TRUE), spare)
    Sys.setFileTime(spare, stamp)
    expect_identical(file.info(spare)[c("size", "mtime")], before)
    edited <- reopen()$workspace
    expect_length(edited$index$definitions_for_query("publicSpare", exact = TRUE), 0L)
    expect_length(edited$index$definitions_for_query("publicFresh", exact = TRUE), 1L)
    expect_false(edited$documents$has(uris[["owner"]]))

    # Explicit full mode loads every package source even with a valid old cache.
    lsp_settings$set("index_mode", "full")
    eager <- reopen()
    expect_true(eager$workspace$documents$has(uris[["spare"]]))
    expect_true(eager$workspace$documents$has(uris[["owner"]]))
})
