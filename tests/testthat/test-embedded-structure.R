test_that("embedded structural requests leave dirty peers available for later analysis", {
    original <- parse_document
    parsed <- character()
    local_mocked_bindings(parse_document = function(uri, ...) {
        parsed <<- c(parsed, uri)
        original(uri, ...)
    })
    client <- embedded_client()
    expect_true(client$capabilities$selectionRangeProvider)
    expect_true(client$capabilities$semanticTokensProvider$range)
    uri <- "untitled:current"
    peer <- "untitled:peer"
    client$open(peer, "helper <- function() 1")
    client$open(uri, "f <- function(x) {\n  x + 1L\n}\nhelper()")
    doc <- list(textDocument = list(uri = uri))
    points <- list(positions = list(list(line = 1L, character = 6L)))
    selection <- client$send("textDocument/selectionRange", c(doc, points), "selection")
    expect_equal(selection$result[[1L]]$range$start, list(line = 1L, character = 6L))
    expect_length(parsed, 0L)
    area <- list(range = list(start = list(line = 1L, character = 0L), end = list(line = 2L, character = 0L)))
    tokens <- client$send("textDocument/semanticTokens/range", c(doc, area), "tokens")
    expect_equal(unlist(tokens$result$data, use.names = FALSE),
        c(1L, 2L, 1L, 7L, 0L, 0L, 2L, 1L, 21L, 0L, 0L, 2L, 2L, 19L, 0L))
    expect_length(parsed, 0L)
    expect_identical(client$send("textDocument/documentSymbol", doc, "outline")$result[[1L]]$name, "f")
    expect_true(length(client$send("textDocument/foldingRange", doc, "fold")$result) > 0L)
    expect_false(peer %in% parsed)
    expect_identical(client$ask("definition", uri, 3L, 2L)$result$uri, peer)
    expect_true(peer %in% parsed)
})
