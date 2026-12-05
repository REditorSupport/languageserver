# R_LIBS=/path/to/revision/library Rscript --vanilla native-source-index.R [trials] [repeated bindings per file]
ns <- asNamespace("languageserver")
args <- commandArgs(TRUE)
trials <- if (length(args)) as.integer(args[[1L]]) else 5L
bindings <- if (length(args) > 1L) as.integer(args[[2L]]) else 1000L
stopifnot(trials >= 1L, bindings >= 1L)
root <- tempfile("native-source-index-")
dir.create(root)

cases <- list(repeated_literals = rep("x <- 1L", bindings),
    distinct_literals = sprintf("x%d <- %dL", seq_len(300L), seq_len(300L)),
    calls = rep("x <- sum(c(1, 2, 3))", 100L),
    function_body = c("library(stats)", "work <- function(x) {",
        paste0("  x <- x + ", seq_len(200L), "L"), "  x", "}"),
    roxygen = c("#' @param x A value.", "f <- function(x) x"))
for (name in names(cases)) {
    path <- file.path(root, paste0(seq_len(12L), ".R"))
    for (p in path) writeLines(cases[[name]], p)
    req <- lapply(path, function(p) list(path = p))
    expected <- lapply(path, function(p) ns$index_shallow_summary(p, cases[[name]], root))
    times <- replicate(trials + 1L, {
        gc()
        timing <- system.time(answer <- ns$index_worker_batch(name, root, list(), req,
            bootstrap = TRUE, time_budget_ms = Inf), gcFirst = FALSE)
        stopifnot(answer$processed == length(req), !any(answer$retry),
            all(vapply(seq_along(expected), function(i) {
                a <- answer$summaries[[i]]
                b <- expected[[i]]
                identical(a$definitions, b$definitions) && identical(a$sources, b$sources) &&
                    identical(a$reference_tags, b$reference_tags) && identical(a$s3$index, b$s3$index)
            }, logical(1L))))
        c(elapsed_ms = timing[["elapsed"]] * 1000,
            cpu_ms = (timing[["user.self"]] + timing[["sys.self"]]) * 1000)
    })
    cat(name, "median elapsed / CPU ms:", apply(times[, -1L, drop = FALSE], 1L, median), "\n")
    ns$index_worker_release(name)
}
unlink(root, recursive = TRUE)
