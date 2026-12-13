# Run with R_LIBS pointing at the installed languageserver revision.
ns <- asNamespace("languageserver")
probe <- function(lines) {
    doc <- ns$Document$new("file:///foreground.R", version = 1L, content = lines)
    doc$did_open()
    point <- list(row = 0L, col = 10L)
    start <- proc.time()[["elapsed"]]
    result <- ns$document_tree_access(doc, point)
    first <- proc.time()[["elapsed"]] - start
    start <- proc.time()[["elapsed"]]
    for (i in seq_len(100L)) ns$document_tree_access(doc, point)
    repeated <- (proc.time()[["elapsed"]] - start) / 100
    doc$did_close()
    c(first_ms = 1000 * first, repeat_ms = 1000 * repeated, answered = !is.null(result))
}

assignment <- "v <- f(x, 1)"
fixtures <- list(
    ordinary = c("stats::med", rep(assignment, 1000L)),
    dense = c("stats::med", rep(assignment, 50000L)),
    incomplete = c("stats::med", rep(assignment, 50000L), "draw("),
    nested_calls = c("stats::med", paste0(strrep("f(", 8000L), "x", strrep(")", 7999L))),
    long_string = c("stats::med", paste0("x <- '", strrep("a", 900000L), "'")),
    many_lines = c("stats::med", rep("", 600000L)),
    large = c("stats::med", rep(assignment, 120000L))
)
for (name in names(fixtures)) {
    values <- replicate(5L, probe(fixtures[[name]]))
    summary <- sprintf("%-12s %8d bytes  first median %6.1f ms  max %6.1f ms  repeat median %.3f ms  answered %d/5\n",
        name, sum(nchar(fixtures[[name]], type = "bytes")) + length(fixtures[[name]]) - 1,
        median(values["first_ms", ]), max(values["first_ms", ]),
        median(values["repeat_ms", ]), sum(values["answered", ]))
    cat(summary)
}
