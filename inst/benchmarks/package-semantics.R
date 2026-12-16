# From the repository root, select the installed candidate with R_LIBS and run:
# Rscript --vanilla inst/benchmarks/package-semantics.R disabled
# Rscript --vanilla inst/benchmarks/package-semantics.R default
# The default-mode Polars workload needs an installation matching its manifest.
mode <- match.arg(commandArgs(trailingOnly = TRUE)[[1L]], c("disabled", "default"))
server <- asNamespace("languageserver")
enabled <- identical(mode, "default")
invisible(server$lsp_settings$set("package_semantics", enabled))
invisible(server$lsp_settings$set("index_persistent_cache", FALSE))
workspace <- server$Workspace$new(NULL)

fixture <- function(name, lines, marker) {
    uri <- server$path_to_uri(file.path(tempdir(), name))
    document <- server$Document$new(uri, language = "r", version = 1L, content = lines)
    parsed <- server$parse_document(uri, lines, include_xml = FALSE)
    parsed$version <- 1L
    document$update_parse_data(parsed)
    workspace$documents$set(uri, document)
    tail <- utils::tail(lines, 1L)
    start <- regexpr(marker, tail, fixed = TRUE)[[1L]]
    stopifnot(start > 0L)
    point <- list(row = length(lines) - 1L, col = start - 1L + nchar(marker))
    complete <- function() server$completion_reply(1L, uri, workspace, document, point, list())$result$items
    list(doc = document, complete = complete)
}
labels <- function(results) unname(vapply(results, `[[`, "", "label"))
measure <- function(label, run, iterations) {
    invisible(run())
    samples <- numeric(7L)
    for (i in seq_along(samples)) {
        start <- proc.time()[["elapsed"]]
        for (j in seq_len(iterations)) invisible(run())
        samples[[i]] <- (proc.time()[["elapsed"]] - start) * 1000 / iterations
    }
    cat(sprintf("%-8s %-35s median %8.3f ms    p90 %8.3f ms\n", mode, label, median(samples),
        unname(quantile(samples, 0.90))))
}

locals <- sprintf("local_%04d <- %dL", seq_len(500L), seq_len(500L))
ordinary <- fixture("ordinary.R", c(locals, "local_049"), "local_049")
string <- fixture("unrelated.R", c(locals, 'paste0("abc")'), '"ab')
query_lines <- c("sales <- polars::pl$DataFrame(revenue = 1L, cost = 2L)",
    'q <- sales$select(polars::pl$col("revenue")$alias("net"))', 'q$filter(polars::pl$col("ne") > 0)')
query <- fixture("query.R", query_lines, '"ne')
stopifnot("local_0490" %in% labels(ordinary$complete()), length(string$complete()) == 0L)
if (enabled) {
    start <- proc.time()[["elapsed"]]
    registry <- server$spec_registry(workspace, "polars")
    cat(sprintf("Installed Polars registry: %.1f ms\n", (proc.time()[["elapsed"]] - start) * 1000))
    stopifnot("polars" %in% names(registry$packages), identical(labels(query$complete()), "net"))
} else stopifnot(!length(query$complete()))
measure("ordinary identifier; 501 lines", ordinary$complete, 20L)
measure("unrelated string; 501 lines", string$complete, 40L)
measure("Polars projection; warm completion", query$complete, 40L)
if (enabled) {
    cold <- function(case) {
        case$doc$spec_model <- NULL
        case$doc$spec_structure <- NULL
        case$complete()
    }
    long <- fixture("long.R", c(locals, query_lines), '"ne')
    wide <- fixture("wide.R", c(
        sprintf("q <- polars::pl$DataFrame(%s)", paste(sprintf("field%03d = 1L", seq_len(100L)), collapse = ", ")),
        paste0("q <- q", paste(rep("$filter(TRUE)", 8L), collapse = "")),
        'q$filter(polars::pl$col("field09") > 0)'), '"field09')
    stopifnot(identical(labels(long$complete()), "net"), length(labels(wide$complete())) == 10L)
    stopifnot(!is.null(server$spec_document_model(workspace, query$doc)), !is.null(query$doc$spec_model))
    measure("Polars projection; cold model", function() cold(query), 4L)
    measure("Polars projection; 500 prior locals", function() cold(long), 2L)
    measure("100 columns, 8 filters; cold model", function() cold(wide), 2L)
    measure("100 columns, 8 filters; warm model", wide$complete, 40L)
    # Stress selector indexing independently of discovery and manifest I/O.
    # All 256 extra rules were introduced by distinct, unrelated selector names.
    model <- server$spec_example_manifests("polars")
    one <- model$polars$rules[[1L]]
    model$polars$rules <- c(model$polars$rules, lapply(seq_len(256L), function(i) {
        rule <- one
        rule$id <- rule$match$name <- paste0("extra", i)
        rule
    }))
    many <- server$spec_registry_build(model)
    one_lookup <- function() server$spec_candidates(registry, "member", "filter", "polars::polars_data_frame")
    many_lookup <- function() server$spec_candidates(many, "member", "filter", "polars::polars_data_frame")
    stopifnot(length(one_lookup()) == 1L, identical(one_lookup(), many_lookup()))
    measure("candidate lookup; catalog", one_lookup, 10000L)
    measure("candidate lookup; 256 extra rules", many_lookup, 10000L)
}
