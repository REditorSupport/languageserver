# R_LIBS=/path/to/installed/revision Rscript --vanilla inst/benchmarks/workspace-query-latency.R [files] [samples]
# Run the same script in separate processes for each installed revision.
# The alternate stdio benchmark, workspace-loading.py --reference-postings,
# additionally includes worker scheduling/transport and verifies every reference.
args <- commandArgs(trailingOnly = TRUE)
files <- if (length(args)) as.integer(args[[1L]]) else 24L
samples <- if (length(args) >= 2L) as.integer(args[[2L]]) else 5L
stopifnot(length(args) <= 2L, files >= 3L, samples > 0L)
ns <- asNamespace("languageserver")
clock <- function() proc.time()[["elapsed"]]

# Each timed request includes its minimal correctness check. The startup
# namespace load, fixture creation and GC between batches are outside.
measure <- function(run, batch) {
    run(1L)
    replicate(samples, {
        gc()
        start <- clock()
        for (i in seq_len(batch)) run(i)
        1000 * (clock() - start) / batch
    })
}

workspace_run <- function(fixture) {
    root <- tempfile(paste0("query-", fixture, "-"))
    dir.create(folder <- file.path(root, "R"), recursive = TRUE)
    writeLines("Package: queryfixture", file.path(root, "DESCRIPTION"))
    writeLines('exportPattern("^[[:alpha:]]+")', file.path(root, "NAMESPACE"))
    paths <- file.path(folder, sprintf("q%03d.R", seq_len(files)))
    uris <- vapply(paths, ns$path_to_uri, "", USE.NAMES = FALSE)
    contents <- lapply(seq_len(files), function(i) {
        edge <- if (i > 1L) sprintf('source("q%03d.R")', i - 1L)
        count <- if (fixture == "busy") 16L else 1L
        definitions <- sprintf("q%03d_fn%03d <- function(row) row$nested$value", i, seq_len(count))
        members <- if (fixture == "busy") c(
            sprintf('Class%03d <- R6::R6Class("Class%03d", public = list(score = 1L, compute = function(x) x * 2))', i, i),
            sprintf("result%03d <- list(nested = list(value = q%03d_fn001(1)))", i, i),
            sprintf("result%03d$nested$value", i)
        )
        c(edge, definitions, members)
    })
    for (i in seq_along(paths)) writeLines(contents[[i]], paths[[i]], useBytes = TRUE)
    state <- new.env(parent = emptyenv())
    inventory <- function(i) {
        state$workspace <- ns$Workspace$new(root)
        for (path in paths) state$workspace$index$update_path(path)
        stopifnot(state$workspace$index$summaries$size() == files,
            identical(unname(as.character(state$workspace$index$source_edges$get(uris[[files]]))), uris[[files - 1L]]))
    }
    symbol <- function(i) {
        file <- i %% files + 1L
        name <- sprintf("q%03d_fn001", file)
        reply <- ns$workspace_symbol_reply(1L, list(state$workspace), name)$result
        stopifnot(length(reply) == 1L, identical(reply[[1L]]$name, name),
            identical(reply[[1L]]$location$uri, uris[[file]]))
    }
    edit <- function(i) {
        parent <- if (i %% 2L) 1L else 2L
        source <- c(sprintf('source("q%03d.R")', parent), "updated <- list(value=TRUE)")
        updated <- state$workspace$index$update_content(uris[[files]], source)
        stopifnot(identical(as.character(updated$sources), uris[[parent]]),
            identical(unname(as.character(state$workspace$index$source_edges$get(uris[[files]]))), uris[[parent]]),
            identical(names(updated$definitions), "updated"))
    }

    text <- c(if (fixture == "busy") contents[[3L]],
        "cloud <- list(nested = list(score = 1L), name = 'foo')", "cloud$nested$score")
    path <- file.path(root, "opened.R")
    writeLines(text, path)
    uri <- ns$path_to_uri(path)
    point <- list(row = length(text) - 1L, col = as.integer(nchar("cloud$nested$s")))
    definition <- function(i) {
        document <- state$workspace$documents$get(uri)
        location <- ns$definition_reply(i, uri, state$workspace, document, point, root)$result
        stopifnot(identical(location$uri, uri), location$range$start$line == length(text) - 2L,
            location$range$end$line == length(text) - 2L, location$range$start$character == 28L,
            location$range$end$character == 33L)
    }
    parse_and_define <- function(i) {
        document <- ns$Document$new(uri, version = i, content = text)
        parsed <- ns$parse_document(uri, text, include_xml = FALSE)
        parsed$version <- i
        document$update_parse_data(parsed)
        state$workspace$documents$set(uri, document)
        definition(i)
    }

    times <- list(
        index_workspace = measure(inventory, 2L),
        lookup_workspace_symbol = measure(symbol, 128L),
        replace_source_edge = measure(edit, 16L),
        parse_and_find_member_definition = measure(parse_and_define, 5L),
        warm_member_definition = measure(definition, 64L)
    )
    data.frame(fixture = fixture, files = files, operation = names(times),
        samples = samples, median_ms = unname(vapply(times, stats::median, numeric(1L))),
        min_ms = unname(vapply(times, min, numeric(1L))), max_ms = unname(vapply(times, max, numeric(1L))))
}

cat(R.version.string, "on", R.version$platform, "\n")
print(do.call(rbind, lapply(c("sparse", "busy"), workspace_run)), row.names = FALSE)
