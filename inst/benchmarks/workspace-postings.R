# Run with R_LIBS pointing to each installed revision being compared.
args <- commandArgs(trailingOnly = TRUE)
n <- if (length(args)) as.integer(args[[1L]]) else 1000L
extra <- if (length(args) > 1L) as.integer(args[[2L]]) else 0L
stopifnot(n >= 128L, extra >= 0L, extra <= 1800L)
ns <- asNamespace("languageserver")
invisible(ns$lsp_settings$set("index_persistent_cache", FALSE))
root <- tempfile()
dir.create(root)
dir.create(file.path(root, "R"))
writeLines("Package: postingsfixture", file.path(root, "DESCRIPTION"))
index <- ns$WorkspaceIndex$new(root)
root <- index$root
uris <- paste0(ns$path_to_uri(root), "/R/file", seq_len(n), ".R")
common <- sprintf("common%02d", seq_len(20L))
record <- function(i) {
    name <- if (i == 1L) "needle" else sprintf("helper%05d", i)
    terms <- c(name, common, sprintf("rare%05d", i), if (i %% 97L == 61L) "needle")
    if (extra) terms <- c(terms, sprintf("x%05d_%03d", i, seq_len(extra)))
    proof <- if (i %% 67L != 2L) list(names = terms, lexical_only = i %% 31L == 0L)
    def <- list(name = name, type = "function", range = ns$range(ns$position(0L, 0L), ns$position(1L, 1L)))
    list(uri = uris[[i]], path = file.path(root, "R", paste0("file", i, ".R")), package_root = root,
        catalog_declarations = TRUE, reference_names = proof, definitions = stats::setNames(list(def), name),
        functions = list(), sources = character(), source_candidates = character(), content_hash = as.character(i))
}
now <- function() as.numeric(Sys.time()) * 1000
start <- now()
for (i in seq_len(n)) {
    s <- record(i)
    index$files$set(s$uri, s[c("uri", "path", "package_root")])
    index$set_summary(s)
}
setup <- now() - start
workspace <- list(index = index, documents = collections::dict())
doc <- list(uri = uris[[1L]])
query <- function(name) ns$package_lexical_source_candidates(workspace, doc, root, name)
expected <- uris[seq_len(n) == 1L | seq_len(n) %% 97L == 61L | seq_len(n) %% 67L == 2L]
invisible(gc())
start <- now()
result <- query("needle")
cold <- now() - start
stopifnot(setequal(result, expected))
warm <- replicate(9L, {
    start <- now()
    result <- query("needle")
    elapsed <- now() - start
    stopifnot(setequal(result, expected))
    elapsed
})
changed <- record(50L)
changed$reference_names$names <- c("needle", changed$reference_names$names)
changed$content_hash <- "changed"
start <- now()
index$set_summary(changed)
updated <- query("needle")
update <- now() - start
stopifnot(setequal(updated, c(expected, uris[[50L]])))
cat(sprintf("%d files, %d additional names/file: publish %.2f, first %.2f, repeat %.3f, edit + lookup %.3f ms\n",
        n, extra, setup, cold, stats::median(warm), update))

# Measure marginal retained R heap, including the URI directories and masks.
# Keep the shallow summaries and returned results alive throughout: their
# shared name vectors must not be charged to the indexes a second time.
invisible(index$definitions_for_query("needle", exact = TRUE))
private <- index$.__enclos_env__$private
if (!is.null(private$reference_blocks)) {
    mask_bytes <- function(entry) {
        sum(vapply(entry$blocks, function(block) {
            if (is.null(block)) 0 else length(block[[2L]])
        }, numeric(1L)))
    }
    masks <- mask_bytes(private$exact_postings) +
        sum(vapply(private$reference_blocks$values(), mask_bytes, numeric(1L)))
    heap_bytes <- function() sum(gc(full = TRUE)[, "used"] * c(7 * .Machine$sizeof.pointer, 8))
    invisible(heap_bytes())
    with_postings <- heap_bytes()
    private$reference_blocks <- private$exact_postings <- NULL
    without_postings <- heap_bytes()
    cat(sprintf("Both postings indexes: %.2f MiB retained R heap, including %.2f MiB of raw masks\n",
            (with_postings - without_postings) / 1024^2, masks / 1024^2))
}
