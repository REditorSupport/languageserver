skip_on_cran()

test_that("reference index distinguishes lexical and package scopes", {
    fixture <- provider_fixture(c(
        "value <- 1",
        "fun <- function(value) value + 1",
        "value + pkg::value()"
    ))
    index <- fixture$document$parse_data$reference_index

    value_keys <- index$definition_key[index$name == "value"]
    expect_true("global:value" %in% value_keys)
    expect_true(any(startsWith(value_keys, "local:")))
    expect_true("package:pkg:value" %in% value_keys)
})

test_that("grouping file statements preserves the bindings used by references and rename", {
    lines <- c(
        "value <- 1; local({ value <- 2; value })",
        "local({ value <- 3; value })",
        "{ value <- value + 1 }",
        "f <- function(value) { { value }; value }",
        "value"
    )
    for (wrapped in c(FALSE, TRUE)) {
        content <- lines
        if (wrapped) {
            content[[1L]] <- paste("{ {", content[[1L]])
            content[[5L]] <- paste(content[[5L]], "} }")
        }
        f <- provider_fixture(content)
        parsed <- f$document$parse_data
        index <- parsed$reference_index
        global <- reference_indices(index, "value", "global:value")
        expect_equal(index$line[global], c(0L, 2L, 2L, 4L))
        others <- setdiff(reference_indices(index, "value"), global)
        expect_equal(unname(lengths(split(others, index$definition_key[others]))), c(2L, 2L, 3L))
        point <- list(row = 4L, col = 2L)
        hits <- references_reply(1L, f$uri, f$workspace, f$document, point)$result
        edits <- rename_reply(1L, f$uri, f$workspace, f$document, point, "renamed")$result$changes[[f$uri]]
        highlights <- document_highlight_reply(1L, f$uri, f$workspace, f$document, point)$result
        for (items in list(hits, edits, highlights)) {
            expect_equal(sort(map_int(items, c("range", "start", "line"))), c(0L, 2L, 2L, 4L))
        }
    }
})

test_that("a top-level loop variable remains visible across nested braces", {
    f <- provider_fixture(c("{ { for (counter in 1:2) counter } }", "counter"))
    point <- list(row = 0L, col = 28L)
    hits <- references_reply(1L, f$uri, f$workspace, f$document, point)$result
    expect_equal(map_int(hits, c("range", "start", "line")), c(0L, 0L, 1L))
})

test_that("same-line formals and local calls cannot adopt a braced global binding", {
    content <- "{ value <- 1; local({value <- 2; value}); function(value) value; value }"
    index <- parse_document("file:///blocks.R", content)$reference_index
    keys <- index$definition_key[reference_indices(index, "value")]
    expect_equal(keys[c(1L, 6L)], rep("global:value", 2L))
    expect_identical(keys[[2L]], keys[[3L]])
    expect_identical(keys[[4L]], keys[[5L]])
    expect_length(unique(keys), 3L)
})

test_that("scope completion keeps local calls inside their top-level statement", {
    content <- c("{", "  { local({ private_value <- 1; private_value }) }",
        "  private_value", "}", "private_value")
    f <- provider_fixture(content)
    parsed <- f$document$parse_data
    standalone <- completion_parse_data(utils::getParseData(parse(text = content, keep.source = TRUE)))
    expect_identical(standalone, parsed$completion_data)
    for (records in list(standalone, NULL)) {
        parsed$completion_data <- records
        for (line in c(1L, 2L, 4L)) {
            point <- list(row = line, col = nchar(content[[line + 1L]]) - if (line == 1L) 5L else 1L)
            choices <- scope_completion(f$uri, f$workspace, "private_", point)
            expect_identical("private_value" %in% map_chr(choices, "label"), line == 1L)
        }
    }
})

test_that("reference indexing uses syntax for spaced member and namespace operators", {
    fixture <- provider_fixture(c(
        "value <- function() NULL",
        "obj <- list(value = value)",
        "obj $ value",
        "obj $",
        "  value()",
        "pkg :: value()",
        "(pkg :::",
        "  value())",
        "value()"
    ))
    index <- fixture$document$parse_data$reference_index
    values <- reference_indices(index, "value")
    expect_false(any(index$line[values] %in% c(2L, 4L)))
    qualified <- values[index$line[values] %in% c(5L, 7L)]
    expect_length(qualified, 2L)
    expect_true(all(index$qualified_call[qualified]))
    expect_equal(index$call_package[qualified], rep("pkg", 2L))
    expect_equal(index$definition_key[qualified], rep("package:pkg:value", 2L))
    expect_equal(index$line[reference_indices(index, "value", "global:value")], c(0L, 1L, 8L))

    highlights <- document_highlight_reply(1L, fixture$uri, fixture$workspace,
        fixture$document, list(row = 8L, col = 2L))$result
    expect_equal(vapply(highlights, function(item) item$range$start$line, integer(1L)), c(0L, 1L, 8L))
})

test_that("references honor includeDeclaration while rename includes definitions", {
    cases <- list(
        list(content = c("value <- 1", "value"), point = list(row = 1L, col = 2L), use_line = 1L),
        list(content = c("eq_val = 1", "eq_val"), point = list(row = 1L, col = 2L), use_line = 1L),
        list(content = c("1 -> right_val", "right_val"), point = list(row = 1L, col = 2L), use_line = 1L),
        list(content = c("f <- function(formal_val) {", "  formal_val", "}"), point = list(row = 1L, col = 4L), use_line = 1L),
        list(content = c("for (loop_val in 1:2) {", "  loop_val", "}"), point = list(row = 1L, col = 4L), use_line = 1L)
    )
    for (case in cases) {
        fixture <- provider_fixture(case$content)
        for (indexed in c(TRUE, FALSE)) {
            if (!indexed) fixture$document$parse_data$reference_index <- NULL
            reply <- references_reply(1L, fixture$uri, fixture$workspace, fixture$document,
                case$point, include_declaration = FALSE)
            expect_length(reply$result, 1L)
            expect_equal(reply$result[[1L]]$range$start$line, case$use_line)
            renamed <- rename_reply(1L, fixture$uri, fixture$workspace, fixture$document, case$point, "renamed")
            expect_length(renamed$result$changes[[fixture$uri]], 2L)
        }
    }
})

test_that("references and rename preparation reject file path strings", {
    root <- withr::local_tempdir()
    writeLines("value <- 1", file.path(root, "target.R"))
    fixture <- provider_fixture('"target.R"')
    fixture$workspace$root <- root
    point <- list(row = 0L, col = 3L)
    expect_length(references_reply(1L, fixture$uri, fixture$workspace,
            fixture$document, point)$result, 0L)
    reply <- prepare_rename_reply(1L, fixture$uri, fixture$workspace, fixture$document, point)
    expect_equal(reply$error$code, -32800L)
})

test_that("Find References works for functions in files", {
    skip_on_cran()
    root <- withr::local_tempdir()
    client <- language_client(root)

    defn_file <- withr::local_tempfile(fileext = ".R")
    defn2_file <- withr::local_tempfile(fileext = ".R")
    query_file <- withr::local_tempfile(fileext = ".R")
    writeLines(c("my_fn <- function(x) {", "  x + 1", "}"), defn_file)
    writeLines(c("my_fn"), query_file)

    client %>% did_open(defn_file)
    client %>% did_open(query_file)

    # query at the beginning of token
    result <- client %>% respond_references(
        query_file, c(0, 0), retry_when = function(result) length(result) < 2)
    expect_length(result, 2)

    result1 <- result %>% keep(~ .$uri == path_to_uri(defn_file))
    expect_length(result1, 1)
    expect_equal(result1[[1]]$range$start, list(line = 0, character = 0))
    expect_equal(result1[[1]]$range$end, list(line = 0, character = 5))

    result2 <- result %>% keep(~ .$uri == path_to_uri(query_file))
    expect_length(result2, 1)
    expect_equal(result2[[1]]$range$start, list(line = 0, character = 0))
    expect_equal(result2[[1]]$range$end, list(line = 0, character = 5))

    # query in the middle of token
    result <- client %>% respond_references(query_file, c(0, 3))
    expect_length(result, 2)

    result1 <- result %>% keep(~ .$uri == path_to_uri(defn_file))
    expect_length(result1, 1)
    expect_equal(result1[[1]]$range$start, list(line = 0, character = 0))
    expect_equal(result1[[1]]$range$end, list(line = 0, character = 5))

    result2 <- result %>% keep(~ .$uri == path_to_uri(query_file))
    expect_length(result2, 1)
    expect_equal(result2[[1]]$range$start, list(line = 0, character = 0))
    expect_equal(result2[[1]]$range$end, list(line = 0, character = 5))

    # query at the end of token
    result <- client %>% respond_references(query_file, c(0, 5))
    expect_length(result, 2)

    result1 <- result %>% keep(~ .$uri == path_to_uri(defn_file))
    expect_length(result1, 1)
    expect_equal(result1[[1]]$range$start, list(line = 0, character = 0))
    expect_equal(result1[[1]]$range$end, list(line = 0, character = 5))

    result2 <- result %>% keep(~ .$uri == path_to_uri(query_file))
    expect_length(result2, 1)
    expect_equal(result2[[1]]$range$start, list(line = 0, character = 0))
    expect_equal(result2[[1]]$range$end, list(line = 0, character = 5))

    # remove definition
    writeLines("", defn_file)
    client %>% did_open(defn_file)

    result <- client %>% respond_references(query_file, c(0, 0),
        retry_when = function(result) {
            length(result) > 0
        })

    expect_length(result, 0)

    # move function into different file
    writeLines(c("my_fn <- function(x) {", "  x + 1", "}"), defn2_file)
    client %>% did_open(defn2_file)

    result <- client %>% respond_references(query_file, c(0, 0))
    expect_length(result, 2)

    result1 <- result %>% keep(~ .$uri == path_to_uri(defn2_file))
    expect_length(result1, 1)
    expect_equal(result1[[1]]$range$start, list(line = 0, character = 0))
    expect_equal(result1[[1]]$range$end, list(line = 0, character = 5))

    result2 <- result %>% keep(~ .$uri == path_to_uri(query_file))
    expect_length(result2, 1)
    expect_equal(result2[[1]]$range$start, list(line = 0, character = 0))
    expect_equal(result2[[1]]$range$end, list(line = 0, character = 5))
})

test_that("Find References works in single file", {
    skip_on_cran()
    root <- withr::local_tempdir()
    client <- language_client(root)

    single_file <- withr::local_tempfile(fileext = ".R")
    writeLines(
        c("my_fn <- function(x) {x + 1}", "my_fn", ".nonexistent"),
        single_file)

    client %>% did_open(single_file)

    # first query a known function to make sure the file is processed
    result <- client %>% respond_references(
        single_file, c(1, 0), , retry_when = function(result) length(result) < 2)
    expect_length(result, 2)

    expect_equal(result[[1]]$range$start, list(line = 0, character = 0))
    expect_equal(result[[1]]$range$end, list(line = 0, character = 5))

    expect_equal(result[[2]]$range$start, list(line = 1, character = 0))
    expect_equal(result[[2]]$range$end, list(line = 1, character = 5))

    # then query the missing function. The file is processed, don't need to retry
    result <- client %>% respond_references(single_file, c(2, 0), retry = FALSE)

    expect_length(result, 0)
})

test_that("Find References works in scope with different assignment operators", {
    skip_on_cran()
    root <- withr::local_tempdir()
    client <- language_client(root)

    single_file <- withr::local_tempfile(fileext = ".R")
    writeLines(c(
        "my_fn <- function(var1) {",
        "  var2 <- 1",
        "  var3 = 2",
        "  3 -> var4",
        "  for (var5 in 1:10) {",
        "    var1 + var2 + var3 + var4 + var5",
        "  }",
        "}",
        "my_fn(1)"
    ), single_file)

    client %>% did_open(single_file)

    # first query a known function to make sure the file is processed
    result <- client %>% respond_references(
        single_file, c(8, 0), retry_when = function(result) length(result) < 2)
    expect_length(result, 2)

    expect_equal(result[[1]]$range$start, list(line = 0, character = 0))
    expect_equal(result[[1]]$range$end, list(line = 0, character = 5))

    expect_equal(result[[2]]$range$start, list(line = 8, character = 0))
    expect_equal(result[[2]]$range$end, list(line = 8, character = 5))

    result <- client %>% respond_references(single_file, c(5, 5))
    expect_length(result, 2)

    expect_equal(result[[1]]$range$start, list(line = 0, character = 18))
    expect_equal(result[[1]]$range$end, list(line = 0, character = 22))

    expect_equal(result[[2]]$range$start, list(line = 5, character = 4))
    expect_equal(result[[2]]$range$end, list(line = 5, character = 8))

    result <- client %>% respond_references(single_file, c(5, 12))
    expect_length(result, 2)

    expect_equal(result[[1]]$range$start, list(line = 1, character = 2))
    expect_equal(result[[1]]$range$end, list(line = 1, character = 6))

    expect_equal(result[[2]]$range$start, list(line = 5, character = 11))
    expect_equal(result[[2]]$range$end, list(line = 5, character = 15))

    result <- client %>% respond_references(single_file, c(5, 20))
    expect_length(result, 2)

    expect_equal(result[[1]]$range$start, list(line = 2, character = 2))
    expect_equal(result[[1]]$range$end, list(line = 2, character = 6))

    expect_equal(result[[2]]$range$start, list(line = 5, character = 18))
    expect_equal(result[[2]]$range$end, list(line = 5, character = 22))


    result <- client %>% respond_references(single_file, c(5, 26))
    expect_length(result, 2)

    expect_equal(result[[1]]$range$start, list(line = 3, character = 7))
    expect_equal(result[[1]]$range$end, list(line = 3, character = 11))

    expect_equal(result[[2]]$range$start, list(line = 5, character = 25))
    expect_equal(result[[2]]$range$end, list(line = 5, character = 29))


    result <- client %>% respond_references(single_file, c(5, 34))
    expect_length(result, 2)

    expect_equal(result[[1]]$range$start, list(line = 4, character = 7))
    expect_equal(result[[1]]$range$end, list(line = 4, character = 11))

    expect_equal(result[[2]]$range$start, list(line = 5, character = 32))
    expect_equal(result[[2]]$range$end, list(line = 5, character = 36))
})

test_that("Find References in Rmarkdown works", {
    skip_on_cran()
    root <- withr::local_tempdir()
    client <- language_client(root)

    single_file <- withr::local_tempfile(fileext = ".Rmd")
    writeLines(
        c(
            "```{r}",
            "my_fn <- function(x) {x + 1}",
            "```",
            "",
            "```{r}",
            "my_fn",
            ".nonexistent",
            "```"
        ),
        single_file
    )

    client %>% did_open(single_file)

    # first query a known function to make sure the file is processed
    result <- client %>% respond_references(single_file, c(5, 0))
    expect_length(result, 2)

    expect_equal(result[[1]]$range$start, list(line = 1, character = 0))
    expect_equal(result[[1]]$range$end, list(line = 1, character = 5))

    expect_equal(result[[2]]$range$start, list(line = 5, character = 0))
    expect_equal(result[[2]]$range$end, list(line = 5, character = 5))

    # then query the missing function. The file is processed, don't need to retry
    result <- client %>% respond_references(single_file, c(6, 0), retry = FALSE)
    expect_length(result, 0)
})

test_that("Reference index excludes members and resolves qualified calls", {
    uri <- "file:///reference-index.R"
    content <- c(
        "outer <- function(argument) {",
        "  local <- argument",
        "  object$member",
        "  base::mean(local)",
        "}"
    )
    parsed <- parse_document(uri, content)
    index <- parsed$reference_index

    expect_false("member" %in% index$name)
    mean_index <- which(index$name == "mean")
    expect_length(mean_index, 1L)
    expect_true(index$qualified_call[[mean_index]])
    expect_equal(index$call_package[[mean_index]], "base")
    expect_equal(index$definition_key[[mean_index]], "package:base:mean")

    local_index <- which(index$name == "local")
    expect_true(length(local_index) >= 2L)
    expect_true(all(startsWith(index$definition_key[local_index], "local:")))

    expect_null(reference_key_at(NULL, list(row = 0L, col = 0L), "x"))
    expect_null(reference_key_at(index, list(row = 99L, col = 0L), "x"))
})

test_that("References fall back to XML when no occurrence index exists", {
    content <- c(
        "target <- function() 1",
        "caller <- function() { target(); target() }"
    )
    uri <- "file:///legacy-references.R"
    document <- Document$new(uri, version = 1L, content = content)
    parse_data <- parse_document(uri, content)
    parse_data$xml_doc <- xml2::read_xml(parse_data$xml_data)
    parse_data$reference_index <- NULL
    document$update_parse_data(parse_data)

    documents <- collections::dict()
    documents$set(uri, document)
    workspace <- new.env(parent = baseenv())
    workspace$documents <- documents
    workspace$get_parse_data <- function(...) parse_data
    workspace$get_definition <- function(...) NULL

    reply <- references_reply(
        1L, uri, workspace, document, list(row = 0L, col = 1L)
    )

    expect_length(reply$result, 3L)
    expect_true(all(vapply(reply$result, function(item) item$uri == uri,
                logical(1L))))
    expect_equal(
        map_int(reply$result, c("range", "start", "line")),
        c(0L, 1L, 1L)
    )
    expect_equal(
        map_int(reply$result, c("range", "start", "character")),
        c(0L, 23L, 33L)
    )
})

test_that("ordinary global rename probes absent workspace names once and skips roxygen in peers", {
    f <- provider_fixture(c("old <- 1", "f <- function(formal) formal", "old"))
    for (i in 1:5) {
        uri <- paste0("file:///lexical-peer-", i, ".R")
        lines <- c("old", "unrelated <- function(a,b,c,d) a+b+c+d")
        doc <- Document$new(uri, version = 1L, content = lines)
        parsed <- parse_document(uri, lines)
        parsed$version <- 1L
        doc$update_parse_data(parsed)
        f$workspace$documents$set(uri, doc)
    }
    calls <- new.env(parent = emptyenv())
    calls$open <- calls$disk <- calls$destination <- 0L
    f$workspace$s4_declaration_uris <- function(name) {
        calls$open <- calls$open + 1L
        character()
    }
    f$workspace$index <- list(
        enabled = TRUE,
        s4_declaration_uris = function(name) {
            calls$disk <- calls$disk + 1L
            character()
        },
        has_definition = function(name, uri = NULL) {
            expect_null(uri)
            calls$destination <- calls$destination + 1L
            FALSE
        })
    testthat::local_mocked_bindings(rename_roxygen_edits = function(...) stop("ordinary binding has no roxygen formal"),
        s4_reference_lexical_indices = function(...) stop("no registered generic in any file"), .package = "languageserver")
    result <- rename_reply(1L, f$uri, f$workspace, f$document, list(row = 0L, col = 1L), "fresh")
    expect_null(result$error)
    expect_equal(sum(lengths(result$result$changes)), 7L)
    expect_equal(c(calls$open, calls$disk, calls$destination), rep(1L, 3L))
})

test_that("an accepted single-buffer parse updates only its warm S4 name entries", {
    w <- Workspace$new(NULL)
    docs <- w$documents
    d <- Document$new("file:///changed.R", version = 1L, content = 'methods::setGeneric("draw")')
    peer <- Document$new("file:///stable.R", version = 1L, content = 'methods::setGeneric("draw")')
    for (doc in list(d, peer)) {
        docs$set(doc$uri, doc)
        parsed <- parse_document(doc$uri, doc$content)
        parsed$version <- doc$version
        w$update_parse_data(doc$uri, parsed)
    }
    expect_setequal(w$s4_declaration_uris("draw"), c(d$uri, peer$uri))
    # A targeted edit and its accepted parse must not enumerate the workspace.
    w$documents <- list(size = docs$size, get = docs$get, keys = docs$keys,
        values = function() stop("unexpected workspace walk"))
    d$set_content(2L, 'methods::setGeneric("paint")')
    w$invalidate_s3_context(d$uri)
    expect_identical(w$s4_declaration_uris("draw"), peer$uri)
    expect_length(w$s4_declaration_uris("paint"), 0L)
    parsed <- parse_document(d$uri, d$content)
    parsed$version <- 2L
    w$update_parse_data(d$uri, parsed)
    expect_identical(w$s4_declaration_uris("paint"), d$uri)
    expect_identical(w$s4_declaration_uris("draw"), peer$uri)
    w$documents <- docs
    docs$remove(peer$uri)
    expect_length(w$s4_declaration_uris("draw"), 0L)
    expect_identical(w$s4_declaration_uris("paint"), d$uri)
})

test_that("unrelated literal requests avoid building a member catalog", {
    f <- provider_fixture(c('"ordinary"', 'source("script.R")', 'label <- "run"', 'api <- list("run" = 1)',
            'api[["run"]]', 'methods::slot(obj, "run")', 'S7::prop(obj, "run")', 'api$"run"'))
    parsed <- f$document$parse_data
    for (i in 4:8) {
        point <- list(row = i - 1L, col = as.integer(regexpr("run", f$document$content[[i]], fixed = TRUE)))
        row <- member_navigation_token(parsed, point)
        expect_true(reference_member_literal_candidate(parsed$syntax_data, row))
        expect_true(reference_literal_needs_workspace(f$document, point))
    }
    testthat::local_mocked_bindings(member_navigation_syntax = function(...) stop("should not build member catalog"))
    for (i in 1:3) {
        point <- list(row = i - 1L, col = as.integer(regexpr('"', f$document$content[[i]], fixed = TRUE)) + 1L)
        expect_false(reference_literal_needs_workspace(f$document, point))
        expect_null(member_navigation_at(f$workspace, f$document, point))
    }
})
