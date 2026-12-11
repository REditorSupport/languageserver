test_that("closed disk parses reuse native query-derived records across fresh reads", {
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("Package: parsefixture", file.path(root, "DESCRIPTION"))
    writeLines("exportPattern('^[a-z]')", file.path(root, "NAMESPACE"))
    path <- file.path(root, "R", "f.R")
    uri <- path_to_uri(path)
    workspace <- WorkspaceIndex$new(root, cache_path = file.path(root, "state", "index.rds"))
    cache <- closed_parse_cache_path(workspace, uri, FALSE, FALSE)
    expect_true(is.character(cache))
    expect_null(closed_parse_cache_path(workspace, uri, TRUE, FALSE))
    expect_null(closed_parse_cache_path(workspace, uri, FALSE, TRUE))
    expect_null(closed_parse_cache_path(workspace, path_to_uri(file.path(root, "other.R")), FALSE, FALSE))
    code <- c("example <- function(x) x + 2", 'color <- "red"')
    writeLines(code, path)
    work <- function(lines = code, exclusions = NULL) {
        parse_closed_document(uri, lines, FALSE, get_content_hash(lines), FALSE, exclusions, NULL, TRUE, cache)
    }
    # Count actual worker parses, not elapsed time or filesystem timestamps.
    calls <- new.env(parent = emptyenv())
    calls$n <- 0L
    original <- parse_document
    local_mocked_bindings(parse_document = function(...) {
        calls$n <- calls$n + 1L
        original(...)
    })
    first <- work()
    expect_true(file.exists(cache))
    expect_null(first$closed_cache_hit)
    first$syntax_data$text[] <- "changed in caller"
    second <- work()
    expect_identical(calls$n, 1L)
    expect_true(second$closed_cache_hit)
    expect_type(first$full_cache_key, "character")
    expect_identical(first$full_cache_key, second$full_cache_key)
    expect_true("example" %in% second$syntax_data$text)
    expect_named(second$definitions, c("example", "color"))
    expect_null(second$package_candidates)
    expect_null(second$xml_doc)
    work(exclusions = list(masked = "helper"))
    expect_identical(calls$n, 2L)
    updated <- sub("example", "another", code, fixed = TRUE)
    expect_true("another" %in% names(work(updated)$definitions))
    expect_identical(calls$n, 3L)
    writeLines("importFrom(stats,lm)", file.path(root, "NAMESPACE"))
    work(updated)
    expect_identical(calls$n, 4L)
    writeBin(as.raw(1:5), cache)
    expect_identical(work(updated)$syntax_data, work(updated)$syntax_data)
    expect_identical(calls$n, 5L)
    bad <- work("foo(")
    expect_true(bad$parse_error)
    work(updated)
    expect_identical(calls$n, 6L)
    withr::local_options(list(languageserver.parser_hooks = list(myhook = identity)))
    expect_null(closed_parse_cache_path(workspace, uri, FALSE, FALSE))
    work(updated)
    expect_identical(calls$n, 7L)
})

test_that("closed parse pruning retains the replacement and the newest budgeted records", {
    root <- withr::local_tempdir()
    paths <- file.path(root, paste0(c("a", "b", "c"), ".rds"))
    for (p in paths) writeBin(raw(16), p)
    Sys.setFileTime(paths[[1L]], Sys.time() - 120)
    # The replacement must survive even if it is older than another entry
    # and the caller spells its directory differently from list.files().
    Sys.setFileTime(paths[[3L]], Sys.time() - 60)
    closed_parse_prune(paste0(root, "//c.rds"), 16L, 32L)
    expect_identical(file.exists(paths), c(FALSE, TRUE, TRUE))
})

test_that("a catalog record certifies only its producing parse context", {
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    path <- file.path(root, "R", "model.R")
    uri <- path_to_uri(path)
    hash <- get_content_hash("model <- function() 1")
    writeLines("Package: catalogkey", file.path(root, "DESCRIPTION"))
    writeLines('export("model")', file.path(root, "NAMESPACE"))
    summary <- list(uri = uri, cacheable = TRUE, content_hash = hash,
        closed_catalog = list(package_candidates = character(), packages = character()))
    key <- function() digest::digest(closed_parse_context(uri, hash, NULL), algo = "xxhash64")
    summary$full_cache_key <- key()
    expect_true(closed_parse_catalog_valid(summary))
    changed <- summary
    changed$content_hash <- get_content_hash("model <- function() 2")
    expect_false(closed_parse_catalog_valid(changed))
    changed <- summary
    changed$cacheable <- FALSE
    expect_false(closed_parse_catalog_valid(changed))
    changed <- summary
    changed$closed_catalog$package_candidates <- "base"
    expect_false(closed_parse_catalog_valid(changed))
    writeLines("importFrom(stats, lm)", file.path(root, "NAMESPACE"))
    expect_false(closed_parse_catalog_valid(summary))
    summary$full_cache_key <- key()
    withr::local_options(list(languageserver.parser_hooks = list(custom = identity)))
    expect_false(closed_parse_catalog_valid(summary))
})
