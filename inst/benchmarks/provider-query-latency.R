# Rscript --vanilla inst/benchmarks/provider-query-latency.R BASE_LIB NEW_LIB FIXED_SOURCE.R
# Two fresh processes load the installed revisions. Use the same fixed source
# for each comparison. typing.py --selection-edits measures transport separately.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 3L) {
    script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
    report <- lapply(args[1:2], function(lib) {
        result <- tempfile(fileext = ".rds")
        on.exit(unlink(result))
        paths <- normalizePath(c(script, lib, args[3L]), mustWork = TRUE)
        status <- system2(file.path(R.home("bin"), "Rscript"),
            c("--vanilla", shQuote(paths[1L]), "--measure", shQuote(paths[2:3]), shQuote(result)))
        if (status != 0L) stop("Provider benchmark failed for ", lib)
        readRDS(result)
    })
    baseline <- report[[1L]]
    candidate <- report[[2L]]
    if (!identical(baseline$checks, candidate$checks)) {
        different <- names(Filter(Negate(isTRUE), Map(identical, baseline$checks, candidate$checks)))
        stop("Provider outputs differ for ", paste(different, collapse = ", "))
    }
    cat(R.version.string, "on", R.version$platform, "\n")
    cat("Matched", length(baseline$checks), "ordered results for", args[3L], "\n")
    summary <- data.frame(workload = names(baseline$timing),
        baseline_ms = round(baseline$timing, 3), candidate_ms = round(candidate$timing, 3))
    print(summary, row.names = FALSE)
    quit()
}
if (length(args) != 4L || args[[1L]] != "--measure") {
    stop("Usage: provider-query-latency.R BASE_LIB NEW_LIB FIXED_SOURCE.R")
}
.libPaths(c(normalizePath(args[[2L]], mustWork = TRUE), .libPaths()))
ns <- asNamespace("languageserver")
lines <- readLines(args[[3L]], warn = FALSE, encoding = "UTF-8")
lines <- c(lines, "verify <- function(x) {", '    scale(x, center = TRUE); "red"; x', "}")
uri <- "file:///provider-query-benchmark.R"
doc <- ns$Document$new(uri, language = "r", version = 1L, content = lines)
doc$did_open()
parse_source <- function() ns$parse_document(uri, lines, include_xml = FALSE)
parsed <- parse_source()
stopifnot(!parsed$parse_error)
parsed$version <- 1L
doc$update_parse_data(parsed)
workspace <- list(get_parse_data = function(...) parsed,
    get_definitions_for_uri = function(...) parsed$definitions,
    documents = list(get = function(...) doc), get_formals = function(...) NULL)
raw <- utils::getParseData(parse(text = lines, keep.source = TRUE))
syntax <- ns$syntax_parse_data(raw)
area <- ns$range(ns$position(max(0L, length(lines) - 15L), 0L), ns$position(length(lines) - 1L, 1L))
points <- rep(list(list(row = length(lines) - 2L, col = 10L)), 24L)
points[[7L]] <- list(row = length(lines) - 3L, col = 8L)
select <- function(at) ns$selection_range_reply(1L, uri, workspace, doc, at)$result
color <- function() ns$document_color_reply(1L, uri, workspace, doc)$result
jobs <- list(
    parse_source = parse_source,
    viewport_index = function() ns$range_provider_parse_data(raw, lines, syntax),
    outline_index = function() ns$outline_parse_data(syntax),
    assignment_index = function() ns$symbol_assignment_rows(raw, syntax),
    selection_repeated_24 = function() select(points),
    selection_single = function() select(points[1L]),
    inline_value = function() ns$inline_value_reply(1L, uri, workspace, doc, area)$result,
    color_first = function() {
        parsed$colors_cache <- NULL
        color()
    },
    color_warm = color,
    folding_warm = function() ns$document_folding_range_reply(1L, uri, workspace, doc)$result
)
batch <- c(1L, 16L, 32L, 16L, 32L, 64L, 64L, 16L, 64L, 64L)
elapsed <- function(f, n) {
    gc()
    start <- proc.time()[["elapsed"]]
    for (i in seq_len(n)) f()
    (proc.time()[["elapsed"]] - start) * 1000 / n
}
timing <- vapply(seq_along(jobs), function(i) {
    f <- jobs[[i]]
    f()
    stats::median(replicate(7L, elapsed(f, batch[[i]])))
}, numeric(1L))
names(timing) <- names(jobs)
digest_result <- function(x) digest::digest(x, algo = "xxhash64")
checks <- lapply(jobs[-1L], function(f) digest_result(f()))
# Each batch uses 24 distinct identifiers when the available source permits.
# The percentiles describe source-site variation, excluding process start.
sites <- which(syntax$token %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_FORMALS"))
if (length(sites) < 24L) stop("Supply source containing at least 24 identifiers")
nview <- min(36L, length(sites) %/% 24L)
indices <- as.integer(seq(1L, length(sites), length.out = 24L * nview))
viewports <- split(sites[indices], rep(seq_len(nview), each = 24L))
site_ms <- numeric(nview)
for (i in seq_along(viewports)) {
    at <- lapply(viewports[[i]], function(row) list(row = syntax$line1[[row]] - 1L, col = syntax$col1[[row]] - 1L))
    f <- function() select(at)
    checks[[paste0("selection_viewport_", i)]] <- digest_result(f())
    site_ms[[i]] <- elapsed(f, 16L)
}
timing <- c(timing, varying_24_p50 = stats::median(site_ms),
    varying_24_p95 = unname(stats::quantile(site_ms, 0.95)))
saveRDS(list(timing = timing, checks = checks), args[[4L]])
