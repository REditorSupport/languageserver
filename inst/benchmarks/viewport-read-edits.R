# R_LIBS=/path/to/library Rscript --vanilla inst/benchmarks/viewport-read-edits.R out.rds [rounds] [reference.rds]
# Time one changed-version provider per edit. Compare its response with the same
# request after a code-lens barrier, which requires the current semantic worker.
# Optional fourth argument exercises decimal, comment or a non-final-number
# control. Pass "" as the third argument when recording the first reference.
args <- commandArgs(TRUE)
stopifnot(length(args) >= 1L, length(args) <= 4L)
rounds <- if (length(args) >= 2L) as.integer(args[[2L]]) else 3L
stopifnot(rounds > 0L)
mode <- if (length(args) >= 4L) match.arg(args[[4L]], c("accessor", "decimal", "comment", "control")) else "accessor"
ns <- asNamespace("languageserver")

replay <- function() {
    root <- tempfile("viewport-read-")
    dir.create(root)
    root <- normalizePath(root, winslash = "/")
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    writeLines("other <- 1", file.path(root, "other.R"))
    path <- file.path(root, "bench.R")
    uri <- ns$path_to_uri(path)
    padding <- unlist(lapply(seq_len(400L), function(i) {
        c(sprintf("fn_%d <- function(x, y) {", i), "  tmp <- x + y", "  tmp * 2", "}")
    }), use.names = FALSE)
    annotation <- length(padding)
    lines <- c(padding, "#' @param alpha A value", "probe <- function(alpha) {",
        "  box <- list(field = alpha)", '  "\U0001f600"; shade <- "#112233"',
        '  "\U0001f600"; source("other.R")', "  box$field", "  fn_1(10, 20)", "  alpha", "}")
    row <- annotation + 5L
    prefix <- switch(mode, accessor = "  box$", decimal = "  mean(alpha, trim = ",
        comment = "  result <- alpha + 4 ", control = "  result <- ")
    last_name <- switch(mode, accessor = "field", decimal = "0.1", comment = "# note", control = "4")
    suffix <- switch(mode, decimal = ")", control = " + alpha", "")
    lines[[row + 1L]] <- paste0(prefix, last_name, suffix)
    writeLines(lines, path, useBytes = TRUE)

    old <- setwd(root)
    on.exit(setwd(old), add = TRUE, after = FALSE)
    # processx returns unwritten bytes when a large didOpen fills its pipe.
    # Complete that frame before sending another notification or request.
    Client <- R6::R6Class(inherit = ns$LanguageClient, public = list(
        write_text = function(text) {
            pending <- charToRaw(enc2utf8(text))
            deadline <- as.numeric(Sys.time()) + 90
            while (length(pending)) {
                pending <- self$process$write_input(pending)
                if (length(pending)) {
                    if (as.numeric(Sys.time()) >= deadline) stop("Timed out writing an LSP frame")
                    Sys.sleep(0.001)
                }
            }
        }
    ))
    client <- Client$new(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e",
            "options(languageserver.index_mode='off', languageserver.diagnostics=FALSE); languageserver::run()"))
    on.exit(if (client$process$is_alive()) client$process$kill_tree(), add = TRUE, after = FALSE)
    client$catch_callback_error <- FALSE
    wait <- function(ready) {
        deadline <- as.numeric(Sys.time()) + 90
        while (!ready()) {
            remaining <- deadline - as.numeric(Sys.time())
            if (remaining <= 0) stop("Timed out waiting for the language server")
            raw <- client$fetch(blocking = TRUE, timeout = remaining)
            if (!is.null(raw)) client$handle_raw(raw)
        }
    }
    notify <- function(method, params = NULL) client$deliver(ns$Notification$new(method, params))
    request <- function(method, params = NULL) {
        reply <- NULL
        client$deliver(client$request(method, params), callback = function(self, result, error = NULL) {
            reply <<- list(result = result, error = error)
        })
        wait(function() !is.null(reply))
        if (!is.null(reply$error)) stop(method, " failed: ", reply$error$message)
        reply$result
    }
    client$start(working_dir = root, capabilities = list(textDocument = list(
        documentSymbol = list(hierarchicalDocumentSymbolSupport = TRUE))))
    wait(function() !is.null(client$ServerCapabilities))
    notify("initialized")
    version <- 1L
    notify("textDocument/didOpen", list(textDocument = list(uri = uri, version = version,
                languageId = "r", text = paste(lines, collapse = "\n"))))
    doc <- list(textDocument = list(uri = uri))
    position <- function(line, character) list(line = line, character = character)
    viewport <- list(start = position(annotation, 0L), end = position(length(lines), 0L))
    barrier <- function() stopifnot(length(request("textDocument/codeLens", doc)) > 0L)
    barrier()
    names <- c("semanticTokens/range", "semanticTokens/full", "semanticTokens/full/delta", "inlineValue",
        "documentLink", "documentColor", "linkedEditingRange", "documentSymbol", "foldingRange")
    if (mode != "accessor") names <- names[seq_len(3L)]
    methods <- paste0("textDocument/", names)
    responses <- list()
    samples <- list()
    start <- nchar(prefix)
    for (round in seq_len(rounds)) {
        for (i in if (round %% 2L) seq_along(names) else rev(seq_along(names))) {
            name <- names[[i]]
            method <- methods[[i]]
            params <- doc
            if (name %in% c("semanticTokens/range", "inlineValue")) params$range <- viewport
            if (name == "inlineValue") params$context <- list(frameId = 1L, stoppedLocation = viewport)
            if (name == "linkedEditingRange") params$position <- position(annotation, 11L)
            if (name == "semanticTokens/full/delta") {
                previous <- request("textDocument/semanticTokens/full", doc)
                params$previousResultId <- previous$resultId
            }

            version <- version + 1L
            field <- switch(mode, accessor = paste0(if (version %% 2L) "x" else "field_longer_", version),
                decimal = if (version %% 2L) paste0("0.", version) else paste0("0.000", version),
                comment = if (version %% 2L) paste0("# short", version) else paste0("# ordinary comment ", version),
                control = as.character(100L + version))
            edit <- list(range = list(start = position(row, start), end = position(row, start + nchar(last_name))),
                text = field)
            t <- as.numeric(Sys.time())
            notify("textDocument/didChange", list(textDocument = list(uri = uri, version = version),
                    contentChanges = list(edit)))
            answer <- request(method, params)
            elapsed <- (as.numeric(Sys.time()) - t) * 1000
            barrier()
            t <- as.numeric(Sys.time())
            accepted <- request(method, params)
            first_accepted <- (as.numeric(Sys.time()) - t) * 1000
            t <- as.numeric(Sys.time())
            repeated <- request(method, params)
            warm <- (as.numeric(Sys.time()) - t) * 1000
            if (!identical(answer, accepted) || !identical(accepted, repeated)) {
                stop("Current-version response mismatch: ", method)
            }
            stopifnot(length(answer) > 0L)
            if (name == "semanticTokens/full/delta") {
                stopifnot(!is.null(answer$edits))
                data <- unlist(previous$data, use.names = FALSE)
                for (change in rev(answer$edits)) {
                    first <- change$start
                    end <- first + change$deleteCount
                    data <- c(utils::head(data, first), unlist(change$data, use.names = FALSE),
                        utils::tail(data, length(data) - end))
                }
                full <- request("textDocument/semanticTokens/full", doc)
                stopifnot(identical(answer$resultId, full$resultId), identical(data, unlist(full$data, use.names = FALSE)))
            }
            if (name %in% c("semanticTokens/range", "semanticTokens/full")) {
                data <- matrix(unlist(answer$data, use.names = FALSE), ncol = 5L, byrow = TRUE)
                source_lines <- cumsum(data[, 1L])
                stopifnot(any(source_lines == row & data[, 3L] == nchar(field)))
            }
            if (name == "inlineValue") stopifnot(any(vapply(answer, function(x) {
                identical(x$variableName, "box") && x$range$start$line == row
            }, logical(1L))))
            if (name == "documentColor" || name == "documentLink") {
                target <- if (name == "documentColor") "#112233" else "other.R"
                r <- if (name == "documentColor") annotation + 3L else annotation + 4L
                before <- strsplit(lines[[r + 1L]], target, fixed = TRUE)[[1L]][[1L]]
                utf16 <- iconv(before, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1L]]
                # Count 16-bit code units, including the emoji surrogate pair.
                col <- length(utf16) %/% 2L
                stopifnot(any(vapply(answer, function(x) {
                    x$range$start$line == r && x$range$start$character == col
                }, logical(1L))))
            }
            if (name == "linkedEditingRange") stopifnot(length(answer$ranges) == 2L)
            if (name == "documentSymbol") stopifnot("probe" %in% vapply(answer, `[[`, "", "name"))
            if (name == "foldingRange") stopifnot(any(vapply(answer, function(x) {
                x$startLine == annotation + 1L
            }, logical(1L))))
            # Only workspace paths vary across fresh launches. Compare the full
            # payload (including semantic result ids) across installed revisions.
            json <- jsonlite::toJSON(answer, auto_unbox = TRUE, null = "null", digits = NA)
            normalized <- gsub(root, "<workspace>", json, fixed = TRUE)
            responses[[paste(round, name, sep = "/")]] <- digest::digest(normalized, algo = "sha256", serialize = FALSE)
            samples[[length(samples) + 1L]] <- data.frame(round, name, edit_ms = elapsed,
                accepted_ms = first_accepted, repeat_ms = warm)
            last_name <- field
        }
    }
    request("shutdown")
    notify("exit")
    client$process$wait(10000L)
    stopifnot(identical(client$process$get_exit_status(), 0L))
    list(responses = responses, samples = do.call(rbind, samples))
}
result <- replay()
if (length(args) >= 3L && nzchar(args[[3L]])) stopifnot(identical(result$responses, readRDS(args[[3L]])$responses))
saveRDS(result, args[[1L]])
print(aggregate(cbind(edit_ms, accepted_ms, repeat_ms) ~ name, result$samples, median), row.names = FALSE)
