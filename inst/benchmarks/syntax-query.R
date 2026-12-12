# From the repository root after installing the revision under test.
ns <- asNamespace("languageserver")
lines <- readLines("R/completion.R", encoding = "UTF-8")
raw <- utils::getParseData(parse(text = lines, keep.source = TRUE))
syntax <- ns$syntax_parse_data(raw)
plan <- ns$syntax_query_plan("select(string()@s, from=start(s), to=end(s))")
raw_plan <- ns$syntax_query_plan("select(r_node('STR_CONST')@s, id=row(s))")
measure <- function(run, batches = 9L, n = 50L) {
    median(replicate(batches, {
        start <- proc.time()[["elapsed"]]
        for (i in seq_len(n)) run()
        1000 * (proc.time()[["elapsed"]] - start) / n
    }))
}
tree <- ns$tree_sitter_new(lines)
index <- ns$syntax_query_snapshot(tree)
from_r <- ns$syntax_query_snapshot(lines, raw)
concrete <- ns$syntax_query_for_rows(syntax)
stopifnot(identical(ns$syntax_query_execute(plan, index), ns$syntax_query_execute(plan, from_r)),
    identical(sort(ns$syntax_query_execute(raw_plan, concrete)$rows$id), which(raw$token == "STR_CONST")))
cat("File:", length(lines), "lines,", nrow(raw), "parser rows\n")
print(c(portable_query_ms = measure(function() ns$syntax_query_execute(plan, index)),
        concrete_query_ms = measure(function() ns$syntax_query_execute(raw_plan, concrete)),
        accepted_r_to_native_index_ms = measure(function() ns$syntax_query_snapshot(lines, raw), n = 5L)))
ns$tree_sitter_release(list(tree))
