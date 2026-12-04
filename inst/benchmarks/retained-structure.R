# R_LIBS=/path/to/installed/revision Rscript --vanilla inst/benchmarks/retained-structure.R
# Measures the structural query after the document's native tree is available.
ns <- asNamespace("languageserver")
number <- 375L
repetitions <- 20L
uri <- "file:///structural.R"
fixture <- function(last) {
    unlist(lapply(seq_len(number), function(i) {
        c(sprintf("fun%04d <- function(x) {", i), "    value <- x * 2L", last, "}")
    }), use.names = FALSE)
}
measure <- function(op) {
    median(replicate(5L, {
        start <- proc.time()[["elapsed"]]
        for (i in seq_len(repetitions)) op(i)
        1000 * (proc.time()[["elapsed"]] - start) / repetitions
    }))
}
for (body in c("    value + 1L", "    sum(value, 1L)")) {
    text <- fixture(body)
    doc <- ns$Document$new(uri, version = 1L, content = text)
    doc$did_open()
    workspace <- list(get_parse_data = function(...) NULL)
    tree <- ns$document_tree_session(doc, 0L)$tree
    get_facts <- function(i) .Call("ls_tree_structure", tree, PACKAGE = "languageserver")
    stopifnot(length(get_facts(1L)[[2L]]) == number)
    force_folds <- function(i) {
        doc$structural_snapshot <- NULL
        ns$document_folding_range_reply(1L, uri, workspace, doc)$result
    }
    expected <- force_folds(1L)
    stopifnot(length(expected) == number)
    row <- 4L * 160L
    edit <- ns$range(ns$position(row, 0L), ns$position(row, 7L))
    change <- function(i) {
        doc$apply_content_changes(doc$version + 1L,
            list(list(range = edit, text = if (i %% 2L) "renamed" else "fun0161")))
        ns$document_folding_range_reply(1L, uri, workspace, doc)$result
    }
    stopifnot(identical(change(1L), expected), identical(change(2L), expected))
    cat(sprintf("%s: native facts %.3f ms; folding %.3f ms; rename + folding %.3f ms\n", trimws(body),
        measure(get_facts), measure(force_folds), measure(change)))
    doc$did_close()
}

# A retained native tree can also supply bounded structural output beyond
# the ordinary foreground compatibility-check size. The first query is made
# before the tree exists, the second after an actual cursor lookup.
text <- c(rep("", 2400L), fixture("    value + 1L"))
doc <- ns$Document$new(uri, version = 1L, content = text)
doc$did_open()
workspace <- list(get_parse_data = function(...) NULL)
fold <- function() ns$document_folding_range_reply(1L, uri, workspace, doc)
stopifnot(is.null(fold()))
session <- ns$document_tree_session(doc, 2400L)
invisible(.Call("ls_tree_selection", session$tree, c(2400L, 1L), PACKAGE = "languageserver"))
start <- proc.time()[["elapsed"]]
answer <- fold()
cat(sprintf("%d lines after selection: %s (%.1f ms)\n", length(text),
    if (is.null(answer)) "pending" else sprintf("%d folds", length(answer$result)),
    1000 * (proc.time()[["elapsed"]] - start)))
doc$did_close()
