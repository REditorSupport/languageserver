# Load executable analyzers only from explicitly configured, installed packages.
# Settings changes rebuild the ordered dispatch table outside the request path.
extension_string <- function(x) {
    is.character(x) && length(x) == 1L && !is.na(x)
}

extension_package_names <- function(value) {
    if (!length(value)) return(character())
    if (is.list(value) && is.null(names(value)) &&
            all(vapply(value, extension_string, logical(1)))) {
        value <- unlist(value, use.names = FALSE)
    }
    if (!is.character(value) || !is.null(names(value)) || anyNA(value) ||
            any(!grepl("^[A-Za-z][A-Za-z0-9.]*$", value))) {
        logger$error("Invalid extensions setting. Supply an array of installed R package names.")
        return(character())
    }
    unique(value)
}

extension_descriptor <- function(x, package) {
    fields <- c("api_version", "target", "infer_call", "locate_reference")
    if (!is.list(x) || anyDuplicated(names(x)) || !all(fields %in% names(x))) {
        stop("Expected a named extension descriptor with the required API fields.")
    }
    if (!is.numeric(x$api_version) || !identical(as.double(x$api_version), 1)) {
        stop("Unsupported extension API version. Expected 1.")
    }
    if (!extension_string(x$target) || !grepl("^[A-Za-z][A-Za-z0-9.]*$", x$target)) {
        stop("The extension must declare a target R package.")
    }
    for (key in c("roots", "selectors", "functions")) {
        words <- x[[key]]
        if (!is.null(words) && (!is.character(words) || anyNA(words) || any(!nzchar(words)))) {
            stop("Expected names in '", key, "'.")
        }
    }
    roots <- x[["roots"]]
    selectors <- x[["selectors"]]
    functions <- x[["functions"]]
    if ((!length(selectors) && !length(functions)) || (length(selectors) && !length(roots))) {
        stop("Register functions or register selectors with their package roots.")
    }
    if (!is.function(x$infer_call) || !is.function(x$locate_reference)) {
        stop("Expected infer_call and locate_reference functions.")
    }
    list(package = package, target = x$target, roots = unique(roots),
        selectors = unique(selectors), functions = unique(functions), infer_call = x$infer_call,
        locate_reference = x$locate_reference)
}

extension_index <- function(providers) {
    if (!length(providers)) return(NULL)
    index <- function(field) {
        groups <- lapply(providers, `[[`, field)
        ids <- split(rep(seq_along(providers), lengths(groups)), as.character(unlist(groups, use.names = FALSE)))
        list2env(ids, hash = TRUE, parent = emptyenv())
    }
    attr(providers, "by_selector") <- index("selectors")
    attr(providers, "by_function") <- index("functions")
    providers
}

load_analysis_extensions <- function(packages) {
    providers <- list()
    for (package in packages) {
        provider <- tryCatch({
            path <- if (isNamespaceLoaded(package)) {
                getNamespaceInfo(getNamespace(package), "path")
            } else find.package(package, quiet = TRUE)
            if (!length(path)) stop("Package is not installed in the server library paths.")
            manifest <- read.dcf(file.path(path, "DESCRIPTION"), fields = "Config/languageserver/Extension")
            if (!identical(manifest[[1L]], "1")) stop("Expected Config/languageserver/Extension: 1 in DESCRIPTION.")
            factory <- getExportedValue(package, "languageserver_extension")
            extension_descriptor(factory(), package)
        }, error = function(e) {
            logger$error("Skipping language extension ", package, ": ", conditionMessage(e))
            NULL
        })
        if (!is.null(provider)) providers[[package]] <- provider
    }
    extension_index(providers)
}

#' Inspect the facts returned by an analysis extension
#'
#' Run a version 1 extension on an in-memory R document. This is a test helper
#' for package authors. The extension sees the same syntax and lexical bindings
#' as an editor request. Use qualified package roots to make a fixture independent
#' of packages attached in a project.
#'
#' @param extension Descriptor returned by the extension's
#'   \code{languageserver_extension()} function.
#' @param code Character vector of source lines.
#' @param line,column One-based line and column of the cursor. Columns count
#'   Unicode code points. The cursor precedes the character at this position.
#' @return The inferred schema, a list with \code{names}, \code{origins} and
#'   \code{complete}, or \code{NULL} when the extension declines the site.
#'   Source locations use zero-based LSP coordinates.
#' @export
analyze_extension <- function(extension, code, line, column) {
    provider <- extension_descriptor(extension, "<test>")
    index <- function(x, limit) {
        is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 1 && x <= limit && x == floor(x)
    }
    if (is.character(code) && length(code) == 1L && !is.na(code)) code <- split_document_lines(code)
    if (!is.character(code) || anyNA(code) || !index(line, length(code)) ||
            !index(column, nchar(code[[line]]) + 1L)) {
        stop("Supply source lines and a one-based cursor position inside the document.")
    }
    uri <- "file:///extension-test.R"
    document <- Document$new(uri, language = "r", version = 1L, content = code)
    parsed <- parse_document(uri, code, include_xml = FALSE)
    parsed$version <- document$version
    document$update_parse_data(parsed)
    workspace <- list(imported_objects = collections::dict(), namespaces = collections::dict(),
        loaded_packages = character(), startup_packages = character(), imported_packages = character())
    result <- extension_analyze_site(workspace, document, list(row = as.integer(line - 1L),
            col = as.integer(column - 1L)), extension_index(list(provider)))
    result$schema
}
