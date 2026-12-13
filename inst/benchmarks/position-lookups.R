# R_LIBS=/path/to/library Rscript --vanilla inst/benchmarks/position-lookups.R
# Time complete unframed JSON-RPC responses from the embedded server after
# the syntax tree is warm. Each cursor selects a different ordinary argument.
measure <- function(prefix, cursors) {
    server <- languageserver::run_embedded()
    uri <- "untitled:long-line"
    packet <- function(method, params, id = NULL) {
        x <- list(jsonrpc = "2.0", method = method, params = params)
        if (!is.null(id)) x$id <- id
        as.character(jsonlite::toJSON(x, auto_unbox = TRUE))
    }
    args <- sprintf("value_%02d", seq_len(cursors))
    before <- paste0('"', prefix, '"; f(')
    line <- paste0(before, paste(args, collapse = ", "), ")")
    scalars <- utf8ToInt(before)
    start <- length(scalars) + sum(scalars > 0xffff) + (seq_along(args) - 1L) * (nchar(args) + 2L)
    positions <- lapply(start, function(col) list(line = 0L, character = col + 2L))
    invisible(server(packet("initialize", list(capabilities = list()), 1L)))
    invisible(server(packet("textDocument/didOpen", list(textDocument = list(
        uri = uri, text = line, version = 1L, languageId = "r")))))
    request <- packet("textDocument/selectionRange", list(textDocument = list(uri = uri), positions = positions), 2L)
    expected <- server(request)
    ranges <- jsonlite::fromJSON(expected, simplifyVector = FALSE)$result
    stopifnot(length(ranges) == cursors)
    for (i in seq_along(ranges)) {
        token <- ranges[[i]]$range
        stopifnot(token$start$line == 0L, token$end$line == 0L,
            token$start$character == start[[i]], token$end$character == start[[i]] + nchar(args[[i]]),
            !is.null(ranges[[i]]$parent))
    }
    times <- replicate(5L, {
        t <- Sys.time()
        for (j in seq_len(20L)) got <- server(request)
        ms <- 1000 * as.double(difftime(Sys.time(), t, units = "secs")) / 20
        stopifnot(identical(got, expected))
        ms
    })
    data.frame(bytes = nchar(line, type = "bytes"), cursors = cursors, median_ms = median(times),
        response_hash = digest::digest(expected, algo = "xxhash64"))
}

texts <- list(short = "abc", ascii = strrep("abcdefgh", 32768L),
    unicode = strrep(paste0("ab", intToUtf8(0x1f680), "\u03b1"), 32768L))
for (text in texts) for (count in c(1L, 32L)) print(measure(text, count), row.names = FALSE)
