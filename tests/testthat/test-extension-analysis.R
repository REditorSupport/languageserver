extension_fixture_provider <- function() {
    list(api_version = 1L, target = "records", roots = "api", selectors = "field",
        infer_call = function(call, ctx) {
            if (!identical(call$name, "new") || !ctx$is_root(call$receiver, "api")) return(NULL)
            list(names = vapply(call$args, `[[`, "", "name"),
                origins = lapply(call$args, function(x) ctx$origin(x$tag)), complete = TRUE)
        },
        locate_reference = function(site, ctx) {
            for (outer in site$ancestors) {
                if (outer$name == "use") return(ctx$infer(outer$receiver))
                if (!outer$name %in% c("(", ">")) return(NULL)
            }
            NULL
        })
}

test_that("an extension matches resolved roots, preceding assignments and lexical scopes", {
    provider <- extension_fixture_provider()
    use <- 'df$use(api$field(""))'
    query <- function(lines, query = use) {
        lines <- c(lines, query)
        analyze_extension(provider, lines, length(lines), regexpr('""', query, fixed = TRUE)[[1L]] + 1L)$names
    }
    make <- "df <- api$new(one = 1L)"
    expect_identical(query(c("library(records)", make)), "one")
    expect_null(query(make))
    expect_null(query(c("library(records)", make, "api <- identity")))
    expect_null(query(c("library(records)", make), 'f <- function(api) df$use(api$field(""))'))
    expect_null(query(c("library(records)", make, "if (condition) df <- other")))
    expect_null(query(c("library(records)", make, "df <- opaque()")))
    expect_identical(query(c("a <- records::api", "df <- a$new(v = stop('never evaluated'))"),
        'df$use(a$field(""))'), "v")
    expect_identical(query(c("library(records)", make, "df <- api$new(two = 2L)")), "two")
    expect_null(query(c("library(records)", make), 'df$use(sink(api$field("")))'))
    expect_null(query(c("library(records)", make), 'df$use((get("sink"))(api$field("")))'))
    expect_null(query(c("library(records)", make), 'df$use(other[api$field("")])'))
    expect_null(query(c("library(records)", make, "`>` <- other"), 'df$use(api$field("") > 0)'))
    expect_null(query(c("library <- identity", "library(records)", make)))
    qualified <- 'df$use(records::api$field(""))'
    make <- "df <- records::api$new(one = 1L)"
    for (write in c('base::assign("df", other)', "rm(df)", "df$names <- unknown", 'source("other.R")')) {
        expect_null(query(c(make, write), qualified), info = write)
        expect_identical(query(c(make, write, make), qualified), "one")
    }
    scope <- function(lines) {
        code <- c(lines, qualified, "}")
        analyze_extension(provider, code, length(code) - 1L, regexpr('""', qualified, fixed = TRUE)[[1L]] + 1L)$names
    }
    expect_identical(scope(c("f <- function() {", make)), "one")
    expect_null(scope(c("f <- function() {", make, "df$columns <- new_names")))
    expect_null(scope(c(make, "f <- function() {")))
})

test_that("extension facts are memoized across features and invalidated by text and provider changes", {
    seen <- new.env(parent = emptyenv())
    seen$queries <- 0L
    counted <- function(label) {
        p <- extension_fixture_provider()
        p$locate_reference <- function(site, ctx) {
            seen$queries <- seen$queries + 1L
            list(names = label, origins = list(NULL), complete = FALSE)
        }
        p
    }
    providers <- extension_index(list(counted("first")))
    uri <- "file:///cache-test.R"
    line <- 'records::api$field("word")'
    start <- regexpr('"', line, fixed = TRUE)[[1L]]
    document <- Document$new(uri, language = "r", version = 1L, content = line)
    accept <- function() {
        parsed <- parse_document(uri, document$content, include_xml = FALSE)
        parsed$version <- document$version
        document$update_parse_data(parsed)
    }
    query <- function(i) extension_analyze_site(NULL, document, list(row = 0L, col = start + i), providers)
    accept()
    expect_identical(query(0L)$schema$names, "first")
    expect_identical(query(2L)$token$prefix, "wo")
    expect_identical(seen$queries, 1L)
    providers <- extension_index(list(counted("second")))
    expect_identical(query(2L)$schema$names, "second")
    expect_identical(seen$queries, 2L)
    document$set_content(2L, sub("word", "new", line, fixed = TRUE))
    expect_null(query(1L))
    accept()
    expect_identical(query(1L)$token$prefix, "n")
    expect_identical(seen$queries, 3L)

    bad <- counted("bad")
    bad$locate_reference <- function(...) stop("extension failure")
    malformed <- counted("malformed")
    malformed$locate_reference <- function(...) list(names = c("dup", "dup"), origins = list(), complete = TRUE)
    inverted <- counted("bad range")
    inverted$locate_reference <- function(...) {
        list(names = "broken", origins = list(list(uri = uri,
            range = range(position(2L, 0L), position(0L, 0L)))), complete = TRUE)
    }
    providers <- extension_index(list(bad, malformed, inverted, counted("fallback")))
    expect_identical(query(0L)$schema$names, "fallback")
    extra <- counted("clean")
    extra$locate_reference <- function(...) list(names = "clean", origins = list(NULL), complete = TRUE,
        state = function() stop("private"))
    providers <- extension_index(list(extra))
    expect_identical(names(query(0L)$schema), c("names", "origins", "complete"))
})

test_that("extension inference bounds long alias chains and handles a recursive callback", {
    provider <- extension_fixture_provider()
    lines <- c("v0 <- records::api$new(a = 1)", sprintf("v%d <- v%d", seq_len(150L), 0:149),
        'v150$use(records::api$field(""))')
    column <- regexpr('""', utils::tail(lines, 1L), fixed = TRUE)[[1L]] + 1L
    expect_null(analyze_extension(provider, lines, length(lines), column))
    calls <- 0L
    provider$infer_call <- function(call, ctx) {
        calls <<- calls + 1L
        ctx$infer(call$node)
    }
    lines <- c("v150 <- records::api$new(a = 1)", utils::tail(lines, 1L))
    expect_null(analyze_extension(provider, lines, 2L, column))
    expect_identical(calls, 1L)
})

test_that("bounded recovery accepts ordinary unfinished strings and rejects unrelated quotes", {
    provider <- extension_fixture_provider()
    source <- c("df <- records::api$new(a = 1)", 'df$use(records::api$field("a')
    run <- function(lines) analyze_extension(provider, lines, length(lines), nchar(utils::tail(lines, 1L)) + 1L)
    expect_identical(run(source)$names, "a")
    expect_null(run(c(source[[1L]], 'df$use(records::api$other("a')))
    expect_null(run(c(rep("#", 128L), source)))
})
