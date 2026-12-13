# Run record with the preceding installation, then compare with the candidate
# under the same R version and locale. Each run starts a new process:
# R_LIBS=... Rscript --vanilla inst/benchmarks/position-differential.R record /tmp/positions.rds
# R_LIBS=... Rscript --vanilla inst/benchmarks/position-differential.R compare /tmp/positions.rds
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L, args[[1L]] %in% c("record", "compare"))
ns <- asNamespace("languageserver")
set.seed(13403)
alphabet <- c(32:126, 0x7fL, 0xe9L, 0x301L, 0x4e01L, 0x200dL, 0xfe0fL, 0x10400L, 0x1f600L, 0x10ffffL)
sizes <- c(0:3, 127:129, 255:257, 511:513, 4095:4097, 8193)
cases <- lapply(sizes, function(n) intToUtf8(sample(alphabet, n, replace = TRUE)))
cases <- c(cases, list(iconv(strrep("a\u00e9", 3000L), "UTF-8", "latin1")))
for (bad in list(c(0xc0, 0x80), c(0xed, 0xa0, 0x80), 0xff, c(0xf0, 0x9f))) {
    for (mark in c("UTF-8", "bytes", "unknown")) {
        line <- rawToChar(c(charToRaw(strrep("a", 4100L)), as.raw(bad), charToRaw("tail")))
        Encoding(line) <- mark
        cases <- c(cases, list(line))
    }
}
observed <- function(expr) tryCatch(suppressWarnings(expr), error = function(e) list(error = TRUE))
cache <- if (args[[1L]] == "compare") .Call("ls_position_cache", PACKAGE = "languageserver")
convert <- function(fun, x, cols) {
    if (is.null(cache)) observed(fun(x, cols)) else observed(fun(x, cols, cache))
}
results <- lapply(cases, function(line) {
    n <- nchar(line, type = "bytes")
    cols <- as.integer(c(NA, -10L, 0:2, 127:129, 255:257, n, n + 10L, sample.int(n + 10L, 128L, replace = TRUE)))
    lapply(list(cols, rev(cols), sort(cols, na.last = TRUE)), function(query) {
        bytes <- lapply(query, function(col) {
            p <- list(row = 1L, col = col)
            if (is.null(cache)) observed(ns$tree_byte_point(p, line)) else observed(ns$tree_byte_point(p, line, cache))
        })
        list(units = convert(ns$code_point_to_unit, line, query),
            points = convert(ns$code_point_from_unit, line, query), bytes = bytes)
    })
})
if (args[[1L]] == "record") {
    saveRDS(results, args[[2L]])
} else {
    stopifnot(identical(results, readRDS(args[[2L]])))
    cat(length(cases), "line/encoding fixtures matched the reference installation\n")
}
