local_index_settings <- function(...) {
    values <- list(...)
    old <- lapply(names(values), lsp_settings$get)
    names(old) <- names(values)
    withr::defer({
        for (name in names(old)) lsp_settings$set(name, old[[name]])
    }, envir = parent.frame())
    for (name in names(values)) lsp_settings$set(name, values[[name]])
}

test_that("index globs include R files and prune excluded directories", {
    expect_true(index_glob_match("script.R", "**/*.R"))
    expect_true(index_glob_match("analysis/script.r", "**/*.R"))
    expect_false(index_glob_match("analysis/script.Rmd", "**/*.R"))
    expect_true(index_glob_match("renv/", "**/renv/**"))
    expect_true(index_glob_match("nested/.git/", "**/.git/**"))
})

test_that("index glob compilation is reused and follows settings changes", {
    local_index_settings(index_include = "**/*.R", index_exclude = character())
    root <- withr::local_tempdir()
    index <- WorkspaceIndex$new(root)
    expect_true(index$should_index(file.path(root, "first.R")))
    testthat::local_mocked_bindings(
        index_glob_regex = function(...) stop("unexpected glob compilation"),
        .package = "languageserver"
    )
    expect_true(index$should_index(file.path(root, "second.R")))
    expect_false(index$should_index(file.path(root, "second.qmd")))
})

test_that("cached index globs invalidate when patterns change", {
    local_index_settings(index_include = "**/*.R", index_exclude = character())
    root <- withr::local_tempdir()
    index <- WorkspaceIndex$new(root)
    expect_true(index$should_index(file.path(root, "first.R")))
    lsp_settings$set("index_include", "**/*.qmd")
    expect_false(index$should_index(file.path(root, "first.R")))
    expect_true(index$should_index(file.path(root, "first.qmd")))
})

test_that("shallow summaries extract definitions and static source calls", {
    local_index_settings(index_persistent_cache = FALSE)
    root <- withr::local_tempdir()
    dir.create(file.path(root, "R"))
    writeLines("first <- function(x) x", file.path(root, "R", "first.R"))
    writeLines("second <- 2", file.path(root, "R", "second.R"))
    writeLines("third <- 3", file.path(root, "R", "third.R"))
    writeLines("fourth <- 4", file.path(root, "R", "fourth.R"))
    path <- file.path(root, "main.R")
    content <- c(
        "source(file.path(\"R\", \"first.R\"))",
        "base::source(\"R/second.R\")",
        "sys.source(file = here::here(\"R\", \"third.R\"), envir = environment())",
        "source(dynamic_path)",
        "value <- 1",
        "work <- function(x) x"
    )
    writeLines(content, path)

    summary <- index_shallow_summary(path, content, root)
    expect_setequal(names(summary$definitions), c("value", "work"))
    expect_equal(summary$definitions$work$type, "function")
    expect_setequal(
        basename(vapply(summary$sources, path_from_uri, character(1L))),
        c("first.R", "second.R", "third.R")
    )
    expect_false(any(grepl("dynamic", summary$sources, fixed = TRUE)))
})

test_that("member, S3 and shallow indexes distinguish right assignment from a quoted call", {
    root <- withr::local_tempdir()
    path <- file.path(root, "operators.R")
    content <- c(
        "`->` <- function(...) NULL",
        "list(keep = TRUE) -> target",
        "`->`()",
        "`->`(target)",
        "`->`(function(fake) NULL, target)"
    )
    writeLines(content, path)
    parsed <- parse_document(path_to_uri(path), content)
    expect_false(parsed$parse_error)
    expect_length(parsed$member_data$bindings$target, 1L)
    history <- parsed$member_data$s3$histories$target
    bindings <- Filter(function(item) identical(item$kind, "binding"), history)
    expect_identical(vapply(bindings, `[[`, integer(1L), "item"), 2L)
    shallow <- index_shallow_summary(path, content, root)
    expect_identical(shallow$definitions$target, parsed$definitions$target)
    expect_identical(shallow$definitions$target$type, "list")
    expect_equal(shallow$definitions$target$range$start$line, 1L)
})

test_that("formal caller screening inspects computed heads, defaults and quoted tags", {
    code <- c("f <- function(x = obj$make(in_default = 1)) {",
        "  obj$choose(in_head = 1)(in_call = 2)",
        '  pkg::work("a\\u006cl" = 3)',
        "  direct(other = 4)", "}")
    expect_setequal(index_reference_tags(parse(text = code, keep.source = FALSE)),
        c("in_default", "in_head", "in_call", "all"))
    expect_identical(index_reference_tags(expression(direct(other = 4))), character())
    expect_false(index_reference_tags(expression(f <- function(x = glue_data(df, "{x}")) x)))
    expect_false(index_reference_tags(expression(stringr::str_glue("{x}"))))
})

test_that("shallow collectors preserve declaration order and last replacement", {
    root <- withr::local_tempdir()
    path <- file.path(root, "collectors.R")
    symbols <- paste0("value", seq_len(300L))
    content <- c(
        "first <- function(x) x",
        paste0(symbols, " <- 1"),
        "first <- function(y = 2) y",
        "second <- function(z) z",
        "first <- 3",
        "value1 <- 2",
        "4 -> right"
    )
    summary <- index_shallow_summary(path, content, root)
    expect_identical(names(summary$definitions), c("first", symbols, "second", "right"))
    expect_identical(names(summary$functions), "second")
    expect_identical(summary$definitions$first$type, "double")
    expect_equal(summary$definitions$value1$range$start$line, 304L)
    expect_equal(summary$definitions$right$range$start$line, 305L)
})

test_that("full and shallow parses retain chained and quoted assignment targets", {
    root <- withr::local_tempdir()
    path <- file.path(root, "aliases.R")
    content <- c(
        "{", "\touter = '%op%' <- inner <- function(x = 'a\tb') x", "}",
        "inner <- 3", "list(a = TRUE) -> right -> 'quoted right'",
        "kept <- object$field <- 1", "object$field <- hidden <- 2",
        "quoted <- quote(never <- 1)", "ignored <<- global <- 1"
    )
    writeLines(content, path)
    parsed <- parse_document(path_to_uri(path), content)
    expected <- c("outer", "%op%", "inner", "quoted right", "right", "kept", "quoted")
    expect_false(parsed$parse_error)
    expect_identical(names(parsed$definitions), expected)
    expect_identical(parsed$definitions$outer$type, "function")
    expect_identical(parsed$definitions[["%op%"]]$type, "function")
    expect_identical(parsed$signatures[["%op%"]], get_signature("%op%", quote(function(x = "a\tb") x)))
    expect_identical(parsed$definitions$inner$type, "double")
    expect_identical(parsed$definitions$right$type, "list")
    documents <- collections::dict()
    documents$set(path, list(uri = path_to_uri(path), parse_data = parsed))
    globals <- GlobalEnv$new(documents)
    expect_null(globals$get_signature("inner"))
    expect_false("inner" %in% globals$get_symbols(want_functs = TRUE))
    expect_true("inner" %in% globals$get_symbols(want_functs = FALSE))
    expect_equal(parsed$definitions$outer$range$start, position(1L, 1L))
    expect_identical(parsed$definitions[["%op%"]]$range, parsed$definitions$outer$range)
    expect_null(assignment_chain(quote(`<-`(, NULL))))
    expect_null(assignment_chain(quote(`=`(missing, ))))
    for (lines in list(content, c(content, "pkg::"))) {
        shallow <- index_shallow_summary(path, lines, root)
        expect_identical(shallow$definitions, parsed$definitions)
        expect_identical(names(shallow$functions), c("outer", "%op%"))
        expect_identical(formals(shallow$functions$outer), pairlist(x = "a\tb"))
    }
})

test_that("shallow indexing follows standalone brace statements with their source ranges", {
    root <- withr::local_tempdir()
    path <- file.path(root, "blocks.R")
    content <- c(
        "value <- 0", "{", "\t{ work <- function(x = 'a\tb') x; 2 -> value }",
        "  local({ hidden <- 1 })", "  if (flag) { conditional <- 2 }",
        "  outer <- function() { nested <- 3 }", "}", "later <- TRUE"
    )
    writeLines(content, path)
    parsed <- parse_document(path_to_uri(path), content)
    for (lines in list(content, c(content, "pkg::"))) {
        shallow <- index_shallow_summary(path, lines, root)
        expect_identical(names(shallow$definitions), c("value", "work", "outer", "later"))
        expect_identical(shallow$definitions, parsed$definitions[names(shallow$definitions)])
        expect_identical(formals(shallow$functions$work), pairlist(x = "a\tb"))
    }
})

test_that("statement flattening preserves empty values and opaque call arguments", {
    expressions <- parse(text = "{ { one; NULL }; {}; quote({ two; three }) }", keep.source = FALSE)
    expect_identical(top_level_statements(expressions), expression(one, NULL, {}, quote({two; three})))
})

test_that("source discovery tolerates missing call arguments", {
    local_index_settings(index_persistent_cache = FALSE)
    root <- withr::local_tempdir()
    helper <- file.path(root, "helper.R")
    writeLines("helper <- TRUE", helper)
    path <- file.path(root, "main.R")
    content <- c(
        "ordinary_call(, value)",
        "source(file = )",
        "source(\"helper.R\", )"
    )
    writeLines(content, path)

    summary <- index_shallow_summary(path, content, root)

    expect_equal(summary$sources, list(path_to_uri(helper)))
})

test_that("source closure is transitive and cycle safe", {
    local_index_settings(index_persistent_cache = FALSE)
    root <- withr::local_tempdir()
    writeLines(c("source(\"a.R\")", "main <- TRUE"),
        file.path(root, "main.R"))
    writeLines(c("source(\"b.R\")", "a <- TRUE"), file.path(root, "a.R"))
    writeLines(c("source(\"a.R\")", "b <- TRUE"), file.path(root, "b.R"))

    index <- WorkspaceIndex$new(root)
    index$discover()
    while (length(index$pending)) index$process_batch()

    closure <- index$source_closure(path_to_uri(file.path(root, "main.R")))
    expect_length(closure, 3L)
    expect_setequal(
        basename(vapply(closure, path_from_uri, character(1L))),
        c("main.R", "a.R", "b.R")
    )
    dependents <- index$dependent_closure(
        path_to_uri(file.path(root, "b.R")))
    expect_setequal(
        basename(vapply(dependents, path_from_uri, character(1L))),
        c("main.R", "a.R", "b.R")
    )
})

test_that("source edges survive incomplete edits and resolve created targets", {
    local_index_settings(index_persistent_cache = FALSE)
    root <- withr::local_tempdir()
    main <- file.path(root, "main.R")
    helper <- file.path(root, "helper.R")
    future <- file.path(root, "future.R")
    writeLines(c("source(\"helper.R\")", "source(\"future.R\")"), main)
    writeLines("helper <- TRUE", helper)

    index <- WorkspaceIndex$new(root)
    index$discover()
    while (length(index$pending)) index$process_batch()
    main_uri <- path_to_uri(main)
    helper_uri <- index_canonical_uri(path_to_uri(helper))
    expect_true(helper_uri %in% index$source_closure(main_uri))

    index$update_content(main_uri, c("source(\"helper.R\")", "broken("))
    expect_true(helper_uri %in% index$source_closure(main_uri))

    # Restore the valid buffer, then create a previously unresolved target.
    index$update_content(main_uri,
        c("source(\"helper.R\")", "source(\"future.R\")"))
    writeLines("future <- TRUE", future)
    future_uri <- index_canonical_uri(path_to_uri(future))
    expect_true(index_canonical_uri(main_uri) %in% index$dependents(
        future_uri, include_candidates = TRUE))
    index$update_path(main)
    expect_true(future_uri %in% index$source_closure(main_uri))
})

test_that("workspace symbols reflect current source in incomplete open and closed files", {
    local_index_settings(index_persistent_cache = FALSE)
    root <- withr::local_tempdir()
    path <- file.path(root, "partial.R")
    uri <- path_to_uri(path)
    writeLines("old_name <- function(x) x", path)
    index <- WorkspaceIndex$new(root)
    index$update_path(path)

    content <- c("", "new_name <- function(x) x", "stats::", "after <- 1")
    writeLines(content, path)
    closed <- index$update_path(path)
    expect_true(closed$parse_error)
    expect_setequal(names(closed$definitions), c("new_name", "after"))
    expect_equal(closed$definitions$new_name$range$start$line, 1L)
    expect_length(index$definitions_for_query("old_name"), 0L)

    content <- c("open_name <- function(y) y", "+")
    open <- index$update_content(uri, content, cacheable = FALSE,
        parse_data = parse_document(uri, content))
    expect_setequal(names(open$definitions), "open_name")
    expect_setequal(names(open$functions), "open_name")
    expect_length(index$definitions_for_query("new_name"), 0L)
    expect_length(index$definitions_for_query("open_name"), 1L)
})

test_that("discovery enforces exclusions, file sizes, and file limits", {
    local_index_settings(
        index_persistent_cache = FALSE,
        index_max_files = 2L,
        index_max_file_size_mb = 0.0001
    )
    root <- withr::local_tempdir()
    dir.create(file.path(root, "renv"))
    writeLines("ignored <- 1", file.path(root, "renv", "ignored.R"))
    writeLines(strrep("x", 500L), file.path(root, "large.R"))
    writeLines("a <- 1", file.path(root, "a.R"))
    writeLines("b <- 1", file.path(root, "b.R"))
    writeLines("c <- 1", file.path(root, "c.R"))

    index <- WorkspaceIndex$new(root)
    index$discover()
    paths <- vapply(index$files$values(), `[[`, character(1L), "path")
    expect_length(paths, 2L)
    expect_false(any(grepl("renv", paths, fixed = TRUE)))
    expect_false(any(endsWith(paths, "large.R")))
    expect_true(index$truncated)
})

test_that("nested package roots are detected independently", {
    root <- withr::local_tempdir()
    for (package in c("one", "two")) {
        package_root <- file.path(root, package)
        dir.create(file.path(package_root, "R"), recursive = TRUE)
        writeLines(c(
            paste0("Package: ", package),
            "Version: 0.0.1"
        ), file.path(package_root, "DESCRIPTION"))
        writeLines("value <- 1", file.path(package_root, "R", "code.R"))
    }
    one <- index_package_root(file.path(root, "one", "R", "code.R"), root)
    two <- index_package_root(file.path(root, "two", "R", "code.R"), root)
    expect_equal(basename(one), "one")
    expect_equal(basename(two), "two")
    expect_false(identical(one, two))
})

test_that("semantic workspace scope isolates scripts but includes sources", {
    local_index_settings(index_persistent_cache = FALSE)
    root <- withr::local_tempdir()
    paths <- file.path(root, c("main.R", "helper.R", "unrelated.R"))
    contents <- list(
        c("source(\"helper.R\")", "main_fun <- function() helper_fun()"),
        "helper_fun <- function() TRUE",
        "unrelated_fun <- function() TRUE"
    )
    Map(writeLines, contents, paths)

    workspace <- Workspace$new(root)
    workspace$index$discover()
    while (length(workspace$index$pending)) workspace$index$process_batch()
    for (i in seq_along(paths)) {
        uri <- path_to_uri(paths[[i]])
        doc <- Document$new(uri, content = contents[[i]])
        parsed <- parse_document(uri, contents[[i]])
        doc$parse_data <- as.list(parsed)
        workspace$documents$set(uri, doc)
    }

    main_uri <- path_to_uri(paths[[1L]])
    unrelated_uri <- path_to_uri(paths[[3L]])
    main_symbols <- workspace$get_namespace(
        WORKSPACE, uri = main_uri)$get_symbols(TRUE)
    unrelated_symbols <- workspace$get_namespace(
        WORKSPACE, uri = unrelated_uri)$get_symbols(TRUE)

    expect_setequal(main_symbols, c("main_fun", "helper_fun"))
    expect_equal(unrelated_symbols, "unrelated_fun")
    expect_false("unrelated_fun" %in% main_symbols)

    workspace_symbols <- workspace$get_definitions_for_query("fun")
    expect_setequal(
        vapply(workspace_symbols, `[[`, character(1L), "name"),
        c("main_fun", "helper_fun", "unrelated_fun")
    )
})

test_that("plain projects load source closures without merging unrelated scripts", {
    skip_on_cran()
    local_index_settings(index_persistent_cache = FALSE)
    root <- withr::local_tempdir()
    main <- file.path(root, "main.R")
    writeLines(c(
        "source(\"helper.R\")",
        "helper_fun()",
        "unrelated_fun()"
    ), main)
    writeLines("helper_fun <- function(value = 1) value",
        file.path(root, "helper.R"))
    writeLines("unrelated_fun <- function(hidden = TRUE) hidden",
        file.path(root, "unrelated.R"))

    client <- language_client(root)
    client %>% did_open(main)

    # Signature help waits for both the entry document and its sourced helper.
    # Instrumented workers can take longer to start alongside parallel tests.
    timeout <- if (identical(Sys.getenv("R_COVR"), "true")) 60 else 10
    sourced <- client %>% respond_signature(main, c(1, 11),
        timeout = timeout,
        retry_when = function(result) length(result$signatures) == 0L)
    expect_length(sourced$signatures, 1L)
    expect_match(sourced$signatures[[1L]]$label, "helper_fun\\(value")

    isolated <- client %>% respond_signature(main, c(2, 14),
        retry_when = function(result) length(result$signatures) > 0L)
    expect_length(isolated$signatures, 0L)

    symbols <- client %>% respond_workspace_symbol("unrelated_fun",
        retry_when = function(result) length(result) == 0L)
    expect_length(symbols, 1L)
})

test_that("references and code lenses include source dependents", {
    skip_on_cran()
    local_index_settings(index_persistent_cache = FALSE)
    root <- withr::local_tempdir()
    definition <- file.path(root, "src_test1.R")
    caller <- file.path(root, "src_test2.R")
    unrelated <- file.path(root, "unrelated.R")
    writeLines(c(
        "test1 <- 1",
        "test2 <- 2",
        "fun1 <- function(x) {",
        "  x + 1",
        "}"
    ), definition)
    writeLines(c(
        "source(\"./src_test1.R\")",
        "",
        "fun1(x)",
        "fun1(1)"
    ), caller)
    writeLines("fun1(x)", unrelated)

    client <- language_client(root, capabilities = list(
        textDocument = list(codeLens = list(
            resolveSupport = list(properties = list("command"))
        ))
    ))
    client %>% did_open(caller)
    client %>% did_open(unrelated)

    from_call <- client %>% respond_references(
        caller, c(2, 1), retry_when = function(result) length(result) < 3L)
    expect_equal(sum(vapply(from_call, function(value) {
        identical(value$uri, path_to_uri(caller))
    }, logical(1L))), 2L)
    expect_true(any(vapply(from_call, function(value) {
        identical(value$uri, path_to_uri(definition))
    }, logical(1L))))

    client %>% did_open(definition)
    from_definition <- client %>% respond_references(
        definition, c(2, 1),
        retry_when = function(result) length(result) < 3L)
    expect_equal(sum(vapply(from_definition, function(value) {
        identical(value$uri, path_to_uri(caller))
    }, logical(1L))), 2L)
    expect_true(any(vapply(from_definition, function(value) {
        identical(value$uri, path_to_uri(definition))
    }, logical(1L))))

    lenses <- respond(
        client,
        "textDocument/codeLens",
        list(textDocument = list(uri = path_to_uri(definition)))
    )
    expect_length(lenses, 1L)
    resolved <- respond(client, "codeLens/resolve", lenses[[1L]])
    expect_equal(resolved$command$title, "2 calls")
    expect_equal(resolved$command$command, "editor.action.peekLocations")
    expect_length(resolved$command$arguments[[3L]], 2L)
    caller_path <- vscode_command_uri(path_to_uri(caller))$path
    expect_true(all(vapply(
        resolved$command$arguments[[3L]],
        function(value) identical(value$uri$path, caller_path),
        logical(1L)
    )))

    items <- client %>% respond_prepare_call_hierarchy(definition, c(2, 1))
    incoming <- client %>% respond_call_hierarchy_incoming_calls(items[[1L]])
    expect_length(incoming, 1L)
    expect_equal(incoming[[1L]]$from$name, basename(caller))
    expect_equal(incoming[[1L]]$from$kind, SymbolKind$File)
    expect_equal(incoming[[1L]]$from$uri, path_to_uri(caller))
    expect_equal(incoming[[1L]]$fromRanges, list(
        list(
            start = list(line = 2L, character = 0L),
            end = list(line = 2L, character = 4L)
        ),
        list(
            start = list(line = 3L, character = 0L),
            end = list(line = 3L, character = 4L)
        )
    ))
})

test_that("an incomplete closed file preserves literal tabs and physical declaration positions", {
    root <- withr::local_tempdir()
    path <- file.path(root, "script.R")
    text <- c('source("a\tb.R")', '\tf <- function(value = "x\ty") value')
    valid <- index_shallow_summary(path, text, root)
    partial <- index_shallow_summary(path, c(text, "pkg::"), root)
    expect_true(partial$parse_error)
    expect_identical(partial$source_candidates, valid$source_candidates)
    expect_identical(formals(partial$functions$f)$value, "x\ty")
    expect_equal(valid$definitions$f$range$start, position(1L, 1L))
    expect_equal(partial$definitions$f$range$start, position(1L, 1L))
})

test_that("closed-file definitions use physical positions after line directives and Unicode tabs", {
    root <- withr::local_tempdir()
    path <- file.path(root, "script.R")
    prefix <- paste0('"', intToUtf8(0x1f600), '";\t')
    text <- c('#line 90 "generated.R"', paste0(prefix, 'f <- function(s = "a\tb") s'))
    for (edit in c("", "pkg::", "pkg::median")) {
        summary <- index_shallow_summary(path, c(text, edit), root)
        expect_identical(formals(summary$functions$f)$s, "a\tb")
        expect_equal(summary$definitions$f$range$start, position(1L, 6L))
        expect_equal(summary$definitions$f$range$end,
            position(1L, nchar(text[[2L]]) + 1L))
    }
})

test_that("duplicate source edges and fallback candidates share one consistent certificate", {
    root <- withr::local_tempdir()
    sources <- file.path(root, "R")
    dir.create(sources)
    path <- file.path(sources, "entry.R")
    preferred <- file.path(root, "helper.R")
    fallback <- file.path(sources, "helper.R")
    writeLines("x <- 1", fallback)
    code <- c("source('helper.R')", "source('helper.R')", "source('R/helper.R')")
    writeLines(code, path)
    summary <- index_shallow_summary(path, code, root)
    expected <- vapply(c(preferred, fallback, file.path(sources, "R", "helper.R")), path_to_uri, "", USE.NAMES = FALSE)
    expect_identical(summary$sources, list(path_to_uri(fallback)))
    expect_identical(summary$source_candidates, expected)
    expect_identical(unname(summary$source_candidate_exists), c(FALSE, TRUE, FALSE))
    expect_true(index_source_candidates_current(summary))
    writeLines("x <- 2", preferred)
    expect_false(index_source_candidates_current(summary))
    rebuilt <- index_shallow_summary(path, code, root)
    expect_identical(rebuilt$sources, as.list(expected[1:2]))
})
