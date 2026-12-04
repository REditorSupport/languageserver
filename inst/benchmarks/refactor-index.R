# Run in separate R processes against each installed revision.
# R_LIBS=/path/to/library Rscript --vanilla inst/benchmarks/refactor-index.R output.rds [reference.rds]
args <- commandArgs(TRUE)
stopifnot(length(args) %in% 1:2)
ns <- asNamespace("languageserver")
uri <- "file:///indexed-refactor.R"
padding <- unlist(lapply(seq_len(1000L), function(i) {
    c(sprintf("fn_%d <- function(x) {", i), "  y <- x + 1", "  y * 3", "}")
}), use.names = FALSE)
body <- c("compute <- function(\u03b1) {", "  extracted_value <- 5L",
    "  `\U0001f600name` <- \u03b1 + 1L", "  `\U0001f600name`", "}")
content <- c(padding, body)
doc <- ns$Document$new(uri, version = 1L, content = content)
p <- ns$parse_document(uri, content, include_xml = FALSE)
p$version <- doc$version
doc$update_parse_data(p)
workspace <- list(get_parse_data = function(...) p, document_uris_for_context = function(...) uri)
region <- function(row, from, to = from, end_row = row) {
    list(start = list(row = length(padding) + row, col = from),
        end = list(row = length(padding) + end_row, col = to))
}
expression <- region(2L, nchar(body[[3L]]) - nchar("\u03b1 + 1L"), nchar(body[[3L]]))
statements <- region(2L, 2L, nchar(body[[4L]]), 3L)
inline <- region(3L, 4L)
rejected <- region(2L, nchar(body[[3L]]) - 2L, nchar(body[[3L]]))
extract <- function(r) ns$refactor_code_actions(uri, workspace, doc, r, "refactor.extract")
probes <- list(expression = function() extract(expression), statements = function() extract(statements),
    inline = function() ns$refactor_code_actions(uri, workspace, doc, inline, "refactor.inline"),
    atomic = function() extract(rejected))
syntax <- p$syntax_data
xml <- ns$syntax_xml(syntax)
samples <- list()
responses <- list()
for (snapshot in c("indexed", "xml_only")) {
    p$syntax_data <- if (snapshot == "indexed") syntax
    p$xml_data <- if (snapshot == "xml_only") xml
    for (name in names(probes)) {
        key <- paste(snapshot, name, sep = ".")
        for (sample in seq_len(7L)) {
            p$xml_doc <- NULL
            p$refactor_syntax <- NULL
            gc()
            for (stage in c("first", "repeat")) {
                start <- as.numeric(Sys.time())
                actions <- probes[[name]]()
                elapsed <- 1000 * (as.numeric(Sys.time()) - start)
                if (is.null(responses[[key]])) responses[[key]] <- actions
                stopifnot(identical(actions, responses[[key]]))
                samples[[length(samples) + 1L]] <- data.frame(snapshot, name, stage, sample, elapsed)
            }
        }
    }
}
stopifnot(length(responses$indexed.expression) == 2L, length(responses$indexed.statements) == 1L,
    length(responses$indexed.inline) == 1L, !length(responses$indexed.atomic),
    identical(responses$indexed.inline, responses$xml_only.inline))
if (length(args) == 2L) stopifnot(identical(responses, readRDS(args[[2L]])$responses))
times <- do.call(rbind, samples)
saveRDS(list(responses = responses, times = times), args[[1L]])
print(aggregate(elapsed ~ snapshot + name + stage, times, median), row.names = FALSE)
