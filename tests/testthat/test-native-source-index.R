test_that("bounded native disk scans preserve complete R shallow summaries", {
    root <- withr::local_tempdir()
    cases <- list(
        literals = c("# preface", "  alpha <- 2L", ".Beta = 03", "alpha = 2147483647L # last"),
        mixed = c("library(stats)", "first <- 7", "second = function(x = 2) {",
            "  x + 1", "}", "source(file.path('R', 'helper.R'))", "first <- function(x) x"),
        replaced = c("old <- function() NULL", "old <- 0L"),
        roots = c("library(stats)", "require(utils)"),
        data_calls = c("value <- sum(c(1, 2L, n))", "alias <- value", "nested = base_fun(inner())"),
        labels = c("lookup <- factory()$choose(inner = 1L)", "run <- function(x) stats::median(x)")
    )
    paths <- file.path(root, paste0(names(cases), ".R"))
    for (i in seq_along(cases)) writeLines(cases[[i]], paths[[i]])
    req <- lapply(paths, function(path) list(path = path))
    files <- lapply(req, index_worker_read, Inf)
    for (i in seq_along(cases)) {
        records <- index_worker_records(files[i], 1L)[[1L]]
        expect_false(is.null(records))
        expect_identical(!is.null(records[[3L]]), names(cases)[[i]] %in% c("literals", "data_calls"))
        parsed <- index_tree_parse(cases[[i]], records)
        expect_false(is.null(parsed))
        actual <- index_shallow_summary(paths[[i]], cases[[i]], root, files[[i]]$info, parse_data = parsed)
        expected <- index_shallow_summary(paths[[i]], cases[[i]], root, files[[i]]$info)
        expect_equal(actual, expected)
        expect_identical(actual$definitions, expected$definitions)
        expect_identical(names(actual$functions), names(expected$functions))
    }

    answers <- index_worker_batch("native-source-index", root, list(), req,
        bootstrap = TRUE, time_budget_ms = Inf)
    expect_identical(answers$processed, length(req))
    expect_false(any(answers$retry))
    expect_equal(answers$summaries[[2L]], index_shallow_summary(paths[[2L]], cases[[2L]], root))
    index_worker_release("native-source-index")
})

test_that("independent native parser lanes agree and can release their scratch storage", {
    n <- 300L
    a <- paste(sprintf("a%d <- %dL", seq_len(n), seq_len(n)), collapse = "\n")
    b <- paste(sprintf("b%d = %d", seq_len(n), seq_len(n)), collapse = "\n")
    scan <- function(lines, lanes) .Call("ls_source_index_batch", lines, lanes, PACKAGE = "languageserver")
    expected <- scan(c(a, b), 1L)
    expect_true(all(lengths(expected) == 3L))
    expect_identical(scan(c(a, b), 2L), expected)
    expect_identical(scan(c(b, a), 2L), rev(expected))
    expect_equal(expected[[1L]][[3L]][[n]], quote(a300 <- 300L))
    expect_equal(expected[[2L]][[3L]][[n]], parse(text = "b300 = 300", keep.source = FALSE)[[1L]])

    crowded <- paste(rep("x=1", 9000L), collapse = "\n")
    outcome <- scan(c(crowded, a), 2L)
    expect_null(outcome[[1L]])
    expect_identical(outcome[[2L]], expected[[1L]])
})

test_that("actual arena exhaustion releases each lane and preserves ordinary trees", {
    # One valid top-level function, below the input size and statement limits.
    # Its many body nodes consume the production arena while parsing the tree.
    large <- paste0("f <- function() {\n", strrep("1\n", 60000L), "}")
    # Keep the recovery pair above the two-lane scheduling threshold too.
    small <- paste0("f <- function() {\n1\n}\n#", strrep(" ", 4096L))
    direct <- "ordinary <- sum(1, 2)"
    scan <- function(text, lanes) .Call("ls_source_index_batch", text, lanes, PACKAGE = "languageserver")
    expected <- scan(c(small, direct), 1L)
    expect_identical(expected[[1L]][[1L]], "f")
    expect_length(expected[[2L]][[3L]], 1L)
    expect_length(parse(text = large, keep.source = FALSE), 1L)
    retained <- tree_sitter_new("old::name")
    withr::defer(tree_sitter_release(list(retained)))
    cursor <- function(tree) .Call("ls_tree_cursor", tree, c(0L, 7L), PACKAGE = "languageserver")
    old <- cursor(retained)
    expect_false(is.null(old))
    for (lanes in c(1L, 2L)) {
        for (i in 1:2) {
            pair <- c(small, direct)
            pair[[i]] <- large
            res <- scan(pair, lanes)
            expect_identical(attr(res, "arena_exhausted", exact = TRUE), seq_along(pair) == i)
            expect_null(res[[i]])
            expect_identical(res[[3L - i]], expected[[3L - i]])
            expect_identical(scan(c(small, direct), lanes), expected)
        }
        failed <- scan(c(large, large), lanes)
        expect_identical(attr(failed, "arena_exhausted", exact = TRUE), c(TRUE, TRUE))
        expect_true(all(vapply(failed, is.null, logical(1L))))
        expect_identical(scan(c(small, direct), lanes), expected)
        expect_identical(cursor(retained), old)
    }
    tree <- tree_sitter_new("pkg::name")
    expect_false(is.null(cursor(tree)))
    tree_sitter_release(list(tree))
})

test_that("Tree-sitter binding histories retain order, positions and the opaque-effect fallback", {
    root <- withr::local_tempdir()
    path <- file.path(root, "bindings.R")
    targets <- paste0("binding", seq_len(80L))
    terms <- paste(rep("1L", 32L), collapse = ",")
    wide <- paste0("wide <- outer(", paste(rep(paste0("inner(", terms, ")"), 32L), collapse = ","), ")")
    lines <- c(paste0("#", strrep(" header", 5000L)), paste(targets, "<- original"),
        paste(rev(targets), "= 1L"), paste(targets, "<- make(2L)"))
    for (content in list(lines, c(lines, wide))) {
        writeLines(content, path)
        file <- index_worker_read(list(path = path), Inf)
        records <- index_worker_records(list(file), 1L)[[1L]]
        expect_false(is.null(records[[3L]]))
        parsed <- index_tree_parse(content, records)
        actual <- index_shallow_summary(path, content, root, file$info, parse_data = parsed)
        expected <- index_shallow_summary(path, content, root, file$info)
        expect_identical(actual$s3$index, expected$s3$index)
        expect_identical(actual$s3$items, expected$s3$items)
        expect_equal(vapply(actual$s3$index$histories$binding1, `[[`, integer(1L), "item"), c(1L, 160L, 161L))
        expect_identical(actual$s3$index$aliases, targets)
        if (length(content) > length(lines)) {
            expect_identical(actual$s3$items[[length(content) - 1L]]$expr, quote(.__s3_opaque_effect__))
            expect_null(actual$s3$index$histories$wide)
        }
    }
})

test_that("native index declines projections, unsupported bindings and recovered syntax", {
    root <- withr::local_tempdir()
    cases <- list(c("#' @param x The input", "work <- function(x) x"), "obj <- R6::R6Class('a')",
        "a <- b <- 2", "right -> a", "obj$name <- 2", paste0("a", intToUtf8(0x3b1), " <- 1"),
        "a\t<- 1", c('#line 200 "virtual.R"', "a <- 1"), "a <- function(x, x) x",
        "x <- 03Ly = 04", "a <- 1L;;b <- 2L", ";a <- 1L", "a <- 1 b <- 2")
    for (src in cases) {
        path <- file.path(root, "source.R")
        writeLines(src, path)
        file <- index_worker_read(list(path = path), Inf)
        records <- index_worker_records(list(file), 1L)[[1L]]
        if (!is.null(records)) expect_null(index_tree_parse(src, records))
        ans <- index_worker_batch("native-fallback", root, list(), list(list(path = path)), bootstrap = TRUE)
        expect_equal(ans$summaries[[1L]], index_shallow_summary(path, src, root))
    }
    index_worker_release("native-fallback")
})
