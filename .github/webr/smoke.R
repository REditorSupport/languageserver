# Run against the unpacked archive in a new worker, never the build namespace.
.libPaths(c("/library", .libPaths()))
stopifnot(identical(utils::packageDescription("languageserver", fields = "RemoteSha"), revision))

dispatch <- languageserver::run_embedded()
request <- function(packet) {
    replies <- dispatch(packet)
    stopifnot(length(replies) == 1L)
    response <- jsonlite::fromJSON(replies[[1L]], simplifyVector = FALSE)
    stopifnot(is.null(response$error))
    response$result
}
init <- request('{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}')
stopifnot(isTRUE(init$capabilities$definitionProvider))

open_document <- function(uri, text) {
    document <- list(uri = uri, languageId = "r", text = text, version = 1L)
    packet <- list(jsonrpc = "2.0", method = "textDocument/didOpen", params = list(textDocument = document))
    dispatch(as.character(jsonlite::toJSON(packet, auto_unbox = TRUE)))
}
open_document("untitled:helpers", "double_it <- function(x) x * 2")
open_document("untitled:caller", "double_it(2)")
definition <- request('{"jsonrpc":"2.0","id":2,"method":"textDocument/definition",
    "params":{"textDocument":{"uri":"untitled:caller"},"position":{"line":0,"character":3}}}')
stopifnot(identical(definition$uri, "untitled:helpers"), identical(definition$range$start$line, 0L))
