# R_LIBS selects the installed host and companion. Run once per mode in a fresh R.
# Rscript --vanilla inst/benchmarks/analysis-extensions.R baseline|disabled|enabled
args <- commandArgs(trailingOnly = TRUE)
mode <- match.arg(args[[1L]], c("baseline", "disabled", "enabled"))
ns <- asNamespace("languageserver")
if (mode == "enabled") {
    start <- proc.time()[["elapsed"]]
    ns$lsp_settings$set("extensions", "polars.languageserver")
    cat(sprintf("Activation %.1f ms\n", (proc.time()[["elapsed"]] - start) * 1000))
    stopifnot(length(ns$lsp_settings$extension_providers) == 1L)
}
ws <- ns$Workspace$new(NULL)
make_case <- function(file, lines, marker) {
    uri <- ns$path_to_uri(file.path(tempdir(), file))
    doc <- ns$Document$new(uri, language = "r", version = 1L, content = lines)
    ws$documents$set(uri, doc)
    parsed <- ns$parse_document(uri, lines, include_xml = FALSE)
    parsed$version <- 1L
    doc$update_parse_data(parsed)
    last <- utils::tail(lines, 1L)
    offset <- regexpr(marker, last, fixed = TRUE)[1L]
    stopifnot(offset > 0L)
    params <- list(textDocument = list(uri = uri),
        position = ns$position(length(lines) - 1L, offset - 1L + nchar(marker)),
        context = list(triggerKind = 1L))
    result <- NULL
    server <- list(get_workspace = function(uri) ws,
        deliver = function(reply) result <<- reply$result,
        ClientCapabilities = list(textDocument = list(completion = list())))
    list(run = function() {
        result <<- NULL
        ns$text_document_completion(server, 1L, params)
        stopifnot(!is.null(result))
        result
    }, document = doc)
}
measure <- function(label, run, iterations) {
    invisible(run())
    times <- numeric(9L)
    for (i in seq_along(times)) {
        start <- proc.time()[["elapsed"]]
        for (j in seq_len(iterations)) invisible(run())
        times[[i]] <- (proc.time()[["elapsed"]] - start) * 1000 / iterations
    }
    cat(sprintf("%-9s %-30s median %7.3f ms   p90 %7.3f ms\n",
        mode, label, median(times), unname(quantile(times, 0.90))))
}
filler <- sprintf("local_%04d <- %dL", 1:500, 1:500)
ordinary <- make_case("ordinary.R", c(filler, "local_049"), "local_049")
unrelated <- make_case("string.R", c(filler, 'paste0("abc")'), '"ab')
query <- make_case("query.R", c(filler,
    "sales <- polars::pl$DataFrame(revenue = 1L, cost = 2L)",
    'q <- sales$select(polars::pl$col("revenue")$alias("net"))',
    'q$filter(polars::pl$col("ne") > 0)'), '"ne')
labels <- function(case) unname(vapply(case$run()$items, `[[`, "", "label"))
stopifnot(length(labels(ordinary)) > 0L, length(labels(unrelated)) == 0L,
    identical(labels(query), if (mode == "enabled") "net" else character()))
measure("parse ordinary R document", function() {
    ns$parse_document(ordinary$document$uri, ordinary$document$content, include_xml = FALSE)
}, 1L)
measure("ordinary R identifier", ordinary$run, 20L)
measure("unrelated string", unrelated$run, 100L)
measure("column selector, warm", query$run, 100L)
if (mode == "enabled") {
    measure("column selector, cold facts", function() {
        query$document$analysis_caches <- NULL
        query$run()
    }, 20L)
    fields <- sprintf("field%03d = 1L", seq_len(100L))
    wide <- make_case("wide.R", c(filler,
        sprintf("q <- polars::pl$DataFrame(%s)", paste(fields, collapse = ", ")),
        paste0("q <- q", paste(rep('$filter(TRUE)', 8L), collapse = "")),
        'q$filter(polars::pl$col("field09") > 0)'), '"field09')
    stopifnot(length(labels(wide)) == 10L)
    measure("100 columns, 8 filters, warm", wide$run, 50L)
    measure("100 columns, 8 filters, cold", function() {
        wide$document$analysis_caches <- NULL
        wide$run()
    }, 2L)
    # Scale dispatch independently of package installation. Any spurious call
    # to a synthetic provider is a semantic failure, even if timings are good.
    real <- ns$lsp_settings$extension_providers
    callback_count <- 0L
    unexpected <- function(...) {
        callback_count <<- callback_count + 1L
        NULL
    }
    others <- lapply(seq_len(128L), function(i) {
        list(target = paste0("other", i), roots = "model", selectors = paste0("lookup", i),
            infer_call = unexpected, locate_reference = unexpected)
    })
    settings <- ns$lsp_settings
    settings$extension_providers <- ns$extension_index(c(others, real))
    stopifnot(identical(labels(query), "net"))
    measure("selector, 129 providers", query$run, 100L)
    stopifnot(callback_count == 0L)
}
