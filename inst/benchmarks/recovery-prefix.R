# Compare installed revisions against identical source files.
# R_LIBS=/path/to/lib Rscript --vanilla inst/benchmarks/recovery-prefix.R /path/to/common/R times.csv facts.rds [samples]
args <- commandArgs(TRUE)
stopifnot(length(args) %in% 3:4)
source_dir <- normalizePath(args[[1L]])
samples <- if (length(args) == 4L) as.integer(args[[4L]]) else 5L
stopifnot(samples > 0L)
ns <- asNamespace("languageserver")
scope <- new.env(parent = ns)
state <- new.env(parent = emptyenv())
scope$parse <- function(...) {
    state$windows <- state$windows + 1L
    base::parse(...)
}
index <- ns$member_document_index
environment(index) <- scope
wrapper <- new.env(parent = ns)
wrapper$member_document_index <- index
worker <- ns$parse_document
environment(worker) <- wrapper
cases <- list(accessor = "result <- box$", nested = "f(pkg::x$", opening = "result <- sum(",
    broken_body = c("another <- function() {", "    local <- sum("), valid = "result <- sum(1)")
facts <- function(x) {
    list(definitions = lapply(x$definitions, function(def) def[c("name", "type", "range")]),
        tokens = x$semantic_data$encoded, references = x$reference_index[c("name", "line", "col")])
}
rows <- results <- list()
for (file in c("completion.R", "index.R", "navigation.R")) {
    content <- ns$read_text_lines(file.path(source_dir, file))
    uri <- paste0("file:///bench-", file)
    for (kind in names(cases)) {
        text <- c(content, "", cases[[kind]])
        key <- paste(file, kind, sep = "/")
        for (i in seq_len(samples + 1L)) {
            gc()
            state$windows <- 0L
            start <- as.numeric(Sys.time())
            parsed <- worker(uri, text, include_xml = FALSE)
            ms <- 1000 * (as.numeric(Sys.time()) - start)
            stopifnot(identical(parsed$parse_error, kind != "valid"))
            current <- facts(parsed)
            if (i == 1L) {
                results[[key]] <- current
            } else {
                stopifnot(identical(current, results[[key]]))
                rows[[length(rows) + 1L]] <- data.frame(file, kind, trial = i - 1L, ms, windows = state$windows)
            }
        }
    }
}
if (file.exists(args[[3L]])) stopifnot(identical(results, readRDS(args[[3L]]))) else saveRDS(results, args[[3L]])
times <- do.call(rbind, rows)
write.csv(times, args[[2L]], row.names = FALSE)
print(aggregate(cbind(ms, windows) ~ file + kind, times, median), row.names = FALSE)
