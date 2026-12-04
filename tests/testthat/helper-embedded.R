embedded_client <- function(folders = NULL, diagnostic_refresh = FALSE, package_context = NULL, client = list()) {
    receive <- run_embedded(package_context)
    send <- function(method, params = list(), id = NULL) {
        packet <- list(jsonrpc = "2.0", method = method, params = params)
        if (!is.null(id)) packet$id <- id
        result <- receive(as.character(jsonlite::toJSON(packet, auto_unbox = TRUE, null = "null")))
        if (length(result)) jsonlite::fromJSON(result[[1L]], simplifyVector = FALSE)
    }
    base_capabilities <- list(workspace = list(diagnostics = list(refreshSupport = diagnostic_refresh)),
        textDocument = list(documentSymbol = list(hierarchicalDocumentSymbolSupport = TRUE)))
    init <- send("initialize", list(workspaceFolders = folders,
        capabilities = utils::modifyList(base_capabilities, client)), 1L)
    list(send = send, capabilities = init$result$capabilities,
        open = function(uri, text, version = 1L, language = "r") {
            send("textDocument/didOpen", list(textDocument = list(
                uri = uri, text = text, languageId = language, version = version)))
        },
        ask = function(method, uri, line = 0L, col = 0L, ...) {
            send(paste0("textDocument/", method), c(list(textDocument = list(uri = uri),
                position = list(line = line, character = col)), list(...)), "rq")
        },
        change = function(uri, version, changes) {
            send("textDocument/didChange", list(textDocument = list(uri = uri, version = version),
                contentChanges = changes))
        },
        close = function(uri) send("textDocument/didClose", list(textDocument = list(uri = uri))))
}
