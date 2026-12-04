# R_LIBS=/path/to/lib Rscript --vanilla inst/benchmarks/pending-selection.R R/completion.R 21
# Measures in-process provider time, using a valid accepted parse as the range oracle.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% 1:2)
source <- readLines(args[[1L]], warn = FALSE, encoding = "UTF-8")
samples <- if (length(args) > 1L) as.integer(args[[2L]]) else 21L
stopifnot(samples > 0L)
ns <- asNamespace("languageserver")
uri <- "file:///selection-benchmark.R"
make_doc <- function(text) {
    doc <- ns$Document$new(uri, language = "r", version = 1L, content = text)
    doc$did_open()
    doc
}
query <- function(doc, parsed, point) {
    ns$selection_range_reply(1L, uri, list(get_parse_data = function(...) parsed), doc, list(point))$result
}
clock <- function() as.numeric(Sys.time())
times <- new.env(parent = emptyenv())
times$rows <- list()
record <- function(case, ms, result, expected) {
    force(ms)
    if (length(result) && !identical(result, expected)) stop("Wrong selection in ", case)
    times$rows[[length(times$rows) + 1L]] <- data.frame(case, elapsed_ms = ms, answered = length(result))
}
row <- length(source) + 1L
line <- "    input + 10000L"
text <- c(source, "bench <- function(input) {", line, "}")
point <- list(row = row, col = 6L)
parsed <- ns$parse_document(uri, text, include_xml = FALSE)
parsed$version <- 1L
doc <- make_doc(text)
accepted <- make_doc(text)
expected <- query(accepted, parsed, point)
stopifnot(length(expected) == 1L, expected[[1L]]$range$start$character == 4L,
    expected[[1L]]$range$end$character == 9L, !is.null(expected[[1L]]$parent$parent))
for (i in seq_len(samples)) {
    first <- make_doc(text)
    start <- clock()
    result <- query(first, NULL, point)
    record("first open", 1000 * (clock() - start), result, expected)
    first$did_close()

    start <- clock()
    result <- query(accepted, parsed, point)
    record("accepted", 1000 * (clock() - start), result, expected)

    # A same-width edit changes the current source, preserving the complete
    # expected selection chain. Only the very first pending edit has a cold tree.
    replacement <- sprintf("%05d", 10000L + i)
    edit <- list(range = ns$range(ns$position(row, 12L), ns$position(row, 17L)), text = replacement)
    doc$apply_content_changes(i + 1L, list(edit))
    start <- clock()
    result <- query(doc, parsed, point)
    record(if (i == 1L) "first pending" else "incremental", 1000 * (clock() - start), result, expected)

    start <- clock()
    result <- query(doc, parsed, point)
    record("warm pending", 1000 * (clock() - start), result, expected)
}
raw <- do.call(rbind, times$rows)
print(aggregate(cbind(elapsed_ms, answered) ~ case, raw, median), row.names = FALSE)
if (nzchar(Sys.getenv("SELECTION_BENCH_CSV"))) write.csv(raw, Sys.getenv("SELECTION_BENCH_CSV"), row.names = FALSE)
