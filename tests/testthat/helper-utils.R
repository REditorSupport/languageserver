suppressPackageStartupMessages({
    library(magrittr)
    library(mockery)
    library(purrr)
    library(fs)
})

# a hack to make withr::defer_parent to work, see https://github.com/r-lib/withr/issues/123
defer <- withr::defer

expect_equivalent <- function(x, y) {
    expect_equal(x, y, ignore_attr = TRUE)
}

symbol_range <- function(symbol) {
    if (!is.null(symbol$location)) {
        return(symbol$location$range)
    }
    symbol$range
}

flatten_document_symbols <- function(symbols) {
    unlist(lapply(symbols, function(symbol) {
        c(list(symbol), flatten_document_symbols(symbol$children))
    }), recursive = FALSE, use.names = FALSE)
}

language_client_script <- function(lib_paths, log_path) {
    run <- "languageserver::run()"
    if (nzchar(log_path)) {
        run <- sprintf("languageserver::run(debug = %s)", deparse1(normalizePath(log_path, "/", mustWork = FALSE)))
    }
    script <- c("options(languageserver.formatting_style = NULL)", run)
    if (!is.null(lib_paths)) {
        # Apply explicit test paths after inherited startup profiles, which
        # can otherwise restore the check worker's original library paths.
        # Keep the entire -e argument on one line on Windows.
        script <- c(sprintf(".libPaths(c(%s, .libPaths()))", deparse1(lib_paths)), script)
    }
    paste(script, collapse = "; ")
}

language_client <- function(working_dir = withr::local_tempdir(.local_envir = parent.frame()), workspace_folders = NULL, diagnostics = FALSE, capabilities = NULL, lib_paths = NULL, client_info = NULL) {
    script <- language_client_script(lib_paths, Sys.getenv("R_LANGSVR_LOG"))
    client <- LanguageClient$new(
        file.path(R.home("bin"), "R"), c("--no-echo", "-e", script))

    client$notification_handlers <- list(
        `textDocument/publishDiagnostics` = function(self, params) {
            uri <- params$uri
            diagnostics <- params$diagnostics
            self$diagnostics$set(uri, diagnostics)
        }
    )

    client$start(working_dir = working_dir, workspace_folders = workspace_folders,
        capabilities = capabilities, client_info = client_info)
    client$catch_callback_error <- FALSE
    # initialize request
    data <- tryCatch(client$fetch(blocking = TRUE), error = function(e) {
        stderr <- paste(client$process$read_error_lines(), collapse = "\n")
        stop(paste(c(conditionMessage(e), stderr[nzchar(stderr)]), collapse = "\n"), call. = FALSE)
    })
    client$handle_raw(data)
    client %>% notify("initialized")
    client %>% notify(
        "workspace/didChangeConfiguration", list(settings = list(diagnostics = diagnostics)))
    withr::defer_parent({
        if (client$process$is_alive()) {
            client %>% respond("shutdown", NULL, retry = FALSE)
            client %>% notify("exit")
            if (identical(Sys.getenv("R_COVR"), "true")) {
                client$process$wait()
            } else {
                client$process$wait(1000)
                if (client$process$is_alive()) client$process$kill()
            }
        }
    })
    client
}


notify <- function(client, method, params = NULL) {
    client$deliver(Notification$new(method, params))
    invisible(client)
}


did_open <- function(client, path, uri = path_to_uri(path), text = NULL, languageId = NULL) {
    if (is.null(text)) {
        text <- read_text_lines(path)
    }
    text <- paste0(text, collapse = "\n")

    if (is.null(languageId)) {
        languageId <- if (is_rmarkdown(uri)) "rmd" else "r"
    }

    notify(
        client,
        "textDocument/didOpen",
        list(
            textDocument = list(
                uri = uri,
                languageId = languageId,
                version = 1,
                text = text
            )
        )
    )
    Sys.sleep(0.5)
    invisible(client)
}


did_save <- function(client, path, uri = path_to_uri(path), text = NULL) {
    includeText <- tryCatch(
        client$ServerCapabilities$textDocumentSync$save$includeText,
        error = function(e) FALSE
    )
    if (includeText) {
        if (is.null(text)) {
            text <- read_text_lines(path)
        }
        text <- paste0(text, collapse = "\n")
        params <- list(textDocument = list(uri = uri), text = text)
    } else {
        params <- list(textDocument = list(uri = uri))
    }
    notify(
        client,
        "textDocument/didSave",
        params)
    Sys.sleep(0.5)
    invisible(client)
}


respond <- function(client, method, params, timeout, allow_error = FALSE,
    retry = TRUE, retry_when = function(result) length(result) == 0) {
    # Shutdown has a null response, but must complete before sending exit.
    if (method == "shutdown") retry <- FALSE
    if (missing(timeout)) {
        # A first request can wait for cold metadata workers. Shared CI
        # runners vary in speed by 30% or more between runs, so these limits
        # leave room; a healthy server answers long before they expire.
        if (Sys.getenv("R_COVR", "") == "true") {
            timeout <- 120
        } else {
            timeout <- 30
        }
    }
    deadline <- Sys.time() + timeout
    id <- NULL
    clear_callback <- function() {
        if (!is.null(id) && client$request_callbacks$has(id)) client$request_callbacks$remove(id)
    }
    on.exit({
        clear_callback()
    }, add = TRUE)

    repeat {
        storage <- new.env(parent = .GlobalEnv)
        cb <- function(self, result, error = NULL) {
            storage$done <- TRUE
            if (is.null(error)) {
                storage$result <- result
            } else if (allow_error) {
                storage$result <- error
            } else {
                storage$error <- error
                fail(paste0("LSP request ", method, " failed: ", error$message))
            }
        }

        request <- client$request(method, params)
        id <- request_id_key(request$id)
        client$deliver(request, callback = cb)
        while (!isTRUE(storage$done)) {
            remaining <- as.numeric(difftime(deadline, Sys.time(), units = "secs"))
            if (remaining < 0) {
                fail("timeout when obtaining response")
                return(NULL)
            }
            data <- client$fetch(blocking = TRUE, timeout = remaining)
            if (!is.null(data)) client$handle_raw(data)
        }
        clear_callback()
        result <- storage$result
        if (!is.null(storage$error)) return(NULL)
        if (!retry || !retry_when(result)) return(result)

        remaining <- as.numeric(difftime(deadline, Sys.time(), units = "secs"))
        if (remaining <= 0) {
            fail("timeout when obtaining desired response")
            return(NULL)
        }
        # Retry backoff consumes the same budget as polling. An iterative
        # retry also keeps cold metadata waits from accumulating R frames.
        Sys.sleep(min(0.2, remaining))
        if (Sys.time() >= deadline) {
            fail("timeout when obtaining desired response")
            return(NULL)
        }
    }
}


respond_completion <- function(client, path, pos, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/completion",
        list(
            textDocument = list(uri = uri),
            position = list(line = pos[1], character = pos[2])
        ),
        ...
    )
}

respond_completion_item_resolve <- function(client, params, ...) {
    respond(
        client,
        "completionItem/resolve",
        params,
        ...
    )
}

respond_signature <- function(client, path, pos, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/signatureHelp",
        list(
            textDocument = list(uri = uri),
            position = list(line = pos[1], character = pos[2])
        ),
        ...
    )
}

respond_hover <- function(client, path, pos, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/hover",
        list(
            textDocument = list(uri = uri),
            position = list(line = pos[1], character = pos[2])
        ),
        ...
    )
}

respond_definition <- function(client, path, pos, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/definition",
        list(
            textDocument = list(uri = uri),
            position = list(line = pos[1], character = pos[2])
        ),
        ...
    )
}

respond_references <- function(client, path, pos, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/references",
        list(
            textDocument = list(uri = uri),
            position = list(line = pos[1], character = pos[2])
        ),
        ...
    )
}

respond_rename <- function(client, path, pos, newName, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/rename",
        list(
            textDocument = list(uri = uri),
            position = list(line = pos[1], character = pos[2]),
            newName = newName
        ),
        ...
    )
}

respond_prepare_rename <- function(client, path, pos, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/prepareRename",
        list(
            textDocument = list(uri = uri),
            position = list(line = pos[1], character = pos[2])
        ),
        ...
    )
}


respond_formatting <- function(client, path, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/formatting",
        list(
            textDocument = list(uri = uri),
            options = list(tabSize = 4, insertSpaces = TRUE)
        ),
        ...
    )
}

respond_range_formatting <- function(client, path, start_pos, end_pos, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/rangeFormatting",
        list(
            textDocument = list(uri = uri),
            range = range(
                start = position(start_pos[1], start_pos[2]),
                end = position(end_pos[1], end_pos[2])
            ),
            options = list(tabSize = 4, insertSpaces = TRUE)
        ),
        ...
    )
}

respond_folding_range <- function(client, path, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/foldingRange",
        list(
            textDocument = list(uri = uri)),
        ...
    )
}

respond_selection_range <- function(client, path, positions, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/selectionRange",
        list(
            textDocument = list(uri = uri),
            positions = positions),
        ...
    )
}

respond_on_type_formatting <- function(client, path, pos, ch, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/onTypeFormatting",
        list(
            textDocument = list(uri = uri),
            position = position(pos[1], pos[2]),
            ch = ch,
            options = list(tabSize = 4, insertSpaces = TRUE)
        ),
        ...
    )
}


respond_document_highlight <- function(client, path, pos, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/documentHighlight",
        list(
            textDocument = list(uri = uri),
            position = list(line = pos[1], character = pos[2])
        ),
        ...
    )
}

respond_document_symbol <- function(client, path, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/documentSymbol",
        list(
            textDocument = list(uri = uri)
        ),
        ...
    )
}

respond_workspace_symbol <- function(client, query, ...) {
    respond(
        client,
        "workspace/symbol",
        list(
            query = query
        ),
        ...
    )
}

respond_document_link <- function(client, path, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/documentLink",
        list(
            textDocument = list(uri = uri)
        ),
        ...
    )
}

respond_document_link_resolve <- function(client, params, ...) {
    respond(
        client,
        "documentLink/resolve",
        params,
        ...
    )
}

respond_document_color <- function(client, path, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/documentColor",
        list(
            textDocument = list(uri = uri)
        ),
        ...
    )
}

respond_document_folding_range <- function(client, path, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/foldingRange",
        list(
            textDocument = list(uri = uri)
        ),
        ...
    )
}

respond_prepare_call_hierarchy <- function(client, path, pos, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/prepareCallHierarchy",
        list(
            textDocument = list(uri = uri),
            position = list(line = pos[1], character = pos[2])
        ),
        ...
    )
}

respond_call_hierarchy_incoming_calls <- function(client, item, ...) {
    respond(
        client,
        "callHierarchy/incomingCalls",
        list(
            item = item
        ),
        ...
    )
}

respond_call_hierarchy_outgoing_calls <- function(client, item, ...) {
    respond(
        client,
        "callHierarchy/outgoingCalls",
        list(
            item = item
        ),
        ...
    )
}

respond_code_action <- function(client, path, start_pos, end_pos, ..., uri = path_to_uri(path)) {
    diagnostics <- client$diagnostics$get(uri)
    range <- range(
        start = position(start_pos[1], start_pos[2]),
        end = position(end_pos[1], end_pos[2])
    )
    respond(
        client,
        "textDocument/codeAction",
        list(
            textDocument = list(uri = uri),
            range = range,
            context = list(
                diagnostics = Filter(function(item) {
                    range_overlap(item$range, range)
                }, diagnostics)
            )
        ),
        ...
    )
}

respond_semantic_tokens_full <- function(client, path, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/semanticTokens/full",
        list(
            textDocument = list(uri = uri)
        ),
        ...
    )
}

respond_semantic_tokens_delta <- function(client, path, previous_result_id,
    ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/semanticTokens/full/delta",
        list(
            textDocument = list(uri = uri),
            previousResultId = previous_result_id
        ),
        ...
    )
}

respond_semantic_tokens_range <- function(client, path, start_pos, end_pos, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/semanticTokens/range",
        list(
            textDocument = list(uri = uri),
            range = range(
                start = position(start_pos[1], start_pos[2]),
                end = position(end_pos[1], end_pos[2])
            )
        ),
        ...
    )
}

wait_for <- function(client, method, timeout = 30, uri = NULL) {
    if (missing(timeout) && identical(Sys.getenv("R_COVR"), "true")) {
        # Diagnostics now wait for parsing. Coverage adds overhead to both
        # workers, especially when several test processes start them together.
        timeout <- 60
    }
    storage <- new.env(parent = .GlobalEnv)
    start_time <- Sys.time()
    remaining <- timeout

    original_handler <- client$notification_handlers[[method]]
    on.exit({
        client$notification_handlers[[method]] <- original_handler
    })
    client$notification_handlers[[method]] <- function(self, params) {
        if (is.null(uri) || identical(params$uri, uri)) storage$params <- params
        original_handler(self, params)
    }

    while (remaining > 0) {
        data <- client$fetch(blocking = TRUE, timeout = remaining)
        if (!is.null(data)) {
            client$handle_raw(data)
            if (hasName(storage, "params")) {
                return(storage$params)
            }
        }
        remaining <- (start_time + timeout) - Sys.time()
    }
    NULL
}
respond_prepare_type_hierarchy <- function(client, path, pos, ..., uri = path_to_uri(path)) {
    respond(
        client,
        "textDocument/prepareTypeHierarchy",
        list(
            textDocument = list(uri = uri),
            position = list(line = pos[1], character = pos[2])
        ),
        ...
    )
}

respond_type_hierarchy_supertypes <- function(client, item, ...) {
    respond(
        client,
        "typeHierarchy/supertypes",
        list(item = item),
        ...
    )
}

respond_type_hierarchy_subtypes <- function(client, item, ...) {
    respond(
        client,
        "typeHierarchy/subtypes",
        list(item = item),
        ...
    )
}
