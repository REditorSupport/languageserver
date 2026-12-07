# Run from the repository root after installing this checkout.
rd_nodes <- function(node, tag) {
    if (identical(attr(node, "Rd_tag"), tag)) return(list(node))
    if (!is.list(node)) return(list())
    unlist(lapply(node, rd_nodes, tag = tag), recursive = FALSE)
}

rd_text <- function(node) paste0(unlist(node, use.names = FALSE), collapse = "")

check_names <- function(label, documented, expected) {
    missing <- setdiff(expected, documented)
    extra <- setdiff(documented, expected)
    problems <- c(
        if (length(missing)) paste("missing", toString(missing)),
        if (length(extra)) paste("unexpected", toString(extra))
    )
    if (length(problems)) stop(label, ": ", paste(problems, collapse = "; "), call. = FALSE)
}

# The registrar only needs a receiver for the two handler lists. Calling it
# directly avoids initializing a language server, opening streams or starting workers.
handlers <- new.env(parent = emptyenv())
register <- getFromNamespace("LanguageServer", "languageserver")$public_methods$register_handlers
environment(register) <- list2env(list(self = handlers), parent = environment(register))
register()
requests <- names(handlers$request_handlers)
notifications <- names(handlers$notification_handlers)
stopifnot(length(requests) > 0L, length(notifications) > 0L)

# Outgoing messages have no entry in the incoming handler registries. The
# guide describes which ones the editor can receive, including push diagnostics.
outgoing <- c(
    "textDocument/publishDiagnostics", "workspace/textDocumentContent/refresh",
    "window/showDocument", "window/workDoneProgress/create", "$/progress",
    "client/registerCapability", "client/unregisterCapability", "window/showMessage",
    "workspace/semanticTokens/refresh"
)
# Embedded hosts negotiate pull diagnostics independently of the native registry.
dispatch <- languageserver::run_embedded()
embedded_message <- function(method, params, id = NULL) {
    packet <- list(jsonrpc = "2.0", method = method, params = params)
    packet$id <- id
    replies <- dispatch(jsonlite::toJSON(packet, auto_unbox = TRUE))
    if (length(replies)) jsonlite::fromJSON(replies[[1L]], simplifyVector = FALSE)
}
init <- embedded_message("initialize", list(capabilities = list(
    workspace = list(diagnostics = list(refreshSupport = TRUE)))), 1L)
embedded_message("initialized", list())
pull_method <- "textDocument/diagnostic"
diagnostic <- embedded_message(pull_method, list(textDocument = list(uri = "untitled:example.R")), 2L)
refresh <- embedded_message("workspace/didChangeConfiguration", list(settings = list(diagnostics = FALSE)))
stopifnot(is.list(init$result$capabilities$diagnosticProvider),
    identical(diagnostic$result$kind, "full"), identical(refresh$method, "workspace/diagnostic/refresh"))
invisible(embedded_message("shutdown", list(), 3L))
embedded_message("exit", list())

methods <- c(requests, notifications, outgoing, pull_method, refresh$method)
features <- tools::parse_Rd("man/languageserver-capabilities.Rd")
# Roxygen renders inline method names starting with `$/` as verbatim text.
inline <- c(rd_nodes(features, "\\code"), rd_nodes(features, "\\verb"))
code <- vapply(inline, rd_text, character(1L))
documented <- code[code %in% methods | grepl("^([[:alpha:]]+|\\$)(/[[:alnum:]]+)+$", code)]
check_names("LSP methods in the capabilities topic", documented, methods)

# Each editor request has a provider guide. Session startup and shutdown are
# covered in the capabilities topic, and diagnostics use different methods
# in workspace and embedded hosts.
articles <- list.files("vignettes/articles", "^provider-.*[.]Rmd$", full.names = TRUE)
lines <- unlist(lapply(articles, readLines), use.names = FALSE)
providers <- c(setdiff(requests, c("initialize", "shutdown")), "textDocument/publishDiagnostics", pull_method)
has_guide <- vapply(providers, function(method) {
    any(grepl(paste0("`", method, "`"), lines, fixed = TRUE))
}, logical(1))
check_names("Provider methods in the editor guides", providers[has_guide], providers)

settings <- tools::parse_Rd("man/languageserver-settings.Rd")
groups <- rd_nodes(settings, "\\describe")
items <- unlist(lapply(groups, rd_nodes, tag = "\\item"), recursive = FALSE)
keys <- vapply(items, function(item) rd_text(item[[1L]]), character(1L))
if (anyDuplicated(keys)) stop("Duplicate setting: ", keys[anyDuplicated(keys)], call. = FALSE)
defaults <- getFromNamespace("Settings", "languageserver")$private_fields$settings
stopifnot(length(defaults) > 0L)
check_names("Settings in the settings topic", keys, names(defaults))

# Each entry starts with its default as a literal R expression. Compare the
# parsed expressions so spacing and line wrapping do not matter, without
# evaluating R code from the manual.
for (i in seq_along(items)) {
    key <- keys[[i]]
    values <- rd_nodes(items[[i]][[2L]], "\\code")
    if (!length(values)) stop("Missing default for ", key, call. = FALSE)
    actual <- rd_text(values[[1L]])
    expected <- paste(deparse(defaults[[key]], width.cutoff = 500L), collapse = "\n")
    if (!identical(str2lang(actual), str2lang(expected))) {
        stop(key, " has documented default ", actual, " but the R default is ", expected, call. = FALSE)
    }
}
cat("Checked", length(requests), "native requests,", length(notifications), "notifications,",
    length(outgoing), "outgoing messages, embedded pull diagnostics and refresh,",
    length(providers), "provider methods in the editor guides, and", length(defaults), "setting defaults.\n")
