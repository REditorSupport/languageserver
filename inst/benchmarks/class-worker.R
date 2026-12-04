# R_LIBS=/path/to/installed/revision Rscript --vanilla inst/benchmarks/class-worker.R /path/to/common/source results.csv facts.rds [trials]
# Run in fresh processes for each revision; reuse the same facts.rds to compare
# class maps, declarations, semantic tokens, definitions and references.
args <- commandArgs(TRUE)
stopifnot(length(args) %in% 3:4)
src <- normalizePath(args[[1L]])
trials <- if (length(args) == 4L) as.integer(args[[4L]]) else 7L
stopifnot(!is.na(trials), trials > 0L)
ns <- asNamespace("languageserver")
scope <- new.env(parent = ns)
worker <- ns$parse_document
environment(worker) <- scope
state <- new.env(parent = emptyenv())
scope$class_parse_data <- function(...) {
    start <- as.numeric(Sys.time())
    on.exit(state$class_ms <- 1000 * (as.numeric(Sys.time()) - start))
    ns$class_parse_data(...)
}
scope$syntax_xml <- function(...) {
    state$xml <- state$xml + 1L
    ns$syntax_xml(...)
}
read <- function(name) ns$read_text_lines(file.path(src, "R", name))
cases <- list(document = read("document.R"), protocol = read("protocol.R"),
    ordinary = read("completion.R"),
    mixed = c('Base <- R6::R6Class("Base", public = list(field = 1L))',
        'Widget <- R6::R6Class("Child", inherit = Base, private = list(run = function(x) x))',
        'Formal <- methods::setClass("F", slots = c(x = "integer"), contains = "Parent")',
        'methods::setMethod("show", "F", function(object) object@x)',
        'Reference <- methods::setRefClass("RC", fields = c(x = "numeric"))'),
    fallback = c("f <- function() {", '  Local <- R6::R6Class("Local", inherit = Base)', "}"))
cases$protocol_edit <- c(cases$protocol, "extra <- 1L")
cases$protocol_shift <- c("# change before classes", cases$protocol)
cases$protocol_member <- sub("to_json = function", "output_json = function", cases$protocol, fixed = TRUE)
facts <- function(x) {
    list(maps = lapply(x$class_data[c("members", "subtypes", "supertypes")], as.list.environment,
            all.names = TRUE, sorted = TRUE),
        declarations = x$class_data$declarations,
        definitions = lapply(x$definitions, function(def) def[c("name", "type", "range")]),
        semantic = x$semantic_data$encoded, references = x$reference_index[c("name", "line", "col")])
}
run <- function(text) worker("file:///class-benchmark.R", text, include_xml = FALSE)
state$xml <- 0L
expected <- lapply(cases, function(text) facts(run(text)))
if (file.exists(args[[3L]])) stopifnot(identical(expected, readRDS(args[[3L]]))) else saveRDS(expected, args[[3L]])
rows <- list()
for (pass in seq_len(trials)) {
    for (name in if (pass %% 2L) names(cases) else rev(names(cases))) {
        gc()
        state$xml <- 0L
        start <- as.numeric(Sys.time())
        parsed <- run(cases[[name]])
        elapsed <- 1000 * (as.numeric(Sys.time()) - start)
        stopifnot(!parsed$parse_error, identical(facts(parsed), expected[[name]]))
        rows[[length(rows) + 1L]] <- data.frame(pass, file = name, total_ms = elapsed,
            class_ms = state$class_ms, xml = state$xml)
    }
}
result <- do.call(rbind, rows)
write.csv(result, args[[2L]], row.names = FALSE)
print(aggregate(cbind(total_ms, class_ms, xml) ~ file, result, median), row.names = FALSE)
