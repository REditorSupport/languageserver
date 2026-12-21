#!/usr/bin/env Rscript
# Run with an installed languageserver and Arrow. These examples remain editor
# text throughout. No Arrow constructor is run and no input file is needed.
example <- c(
    "f <- arrow::ReadableFile$create(path)" = "create(path)",
    "reader <- arrow::RecordBatchFileReader$create(f)" = "create(file)",
    "f$ReadAt(0, 1)" = "ReadAt(position, nbytes = NULL)",
    "reader$get_batch(0)" = "get_batch(i)",
    "reader$read_table()" = "read_table()",
    "reader$schema" = NA_character_,
    "reader$num_record_batches" = NA_character_
)

now <- function() proc.time()[["elapsed"]]

replay <- function(root, phase) {
    ns <- asNamespace("languageserver")
    log <- file.path(root, paste0(phase, ".log"))
    Sys.setenv(LANGSVR_ARROW_LOG = log)
    started <- now()
    script <- "options(languageserver.diagnostics = FALSE); languageserver::run(debug = Sys.getenv('LANGSVR_ARROW_LOG'))"
    client <- ns$LanguageClient$new(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", script))
    on.exit(if (client$process$is_alive()) client$process$kill_tree())
    client$catch_callback_error <- FALSE
    wait <- function(done) {
        while (!done()) {
            remaining <- started + 120 - now()
            if (remaining <= 0) stop("Timed out during ", phase, " replay")
            data <- client$fetch(blocking = TRUE, timeout = remaining)
            if (!is.null(data)) client$handle_raw(data)
        }
    }
    request <- function(method, params = NULL) {
        reply <- NULL
        client$deliver(client$request(method, params), callback = function(self, result, error = NULL) {
            reply <<- list(result = result, error = error)
        })
        wait(function() !is.null(reply))
        if (!is.null(reply$error)) stop(method, " failed: ", reply$error$message)
        reply$result
    }
    client$start(working_dir = root)
    wait(function() !is.null(client$ServerCapabilities))
    client$deliver(ns$Notification$new("initialized"))
    times <- new.env(parent = emptyenv())
    times$rows <- list()
    open_document <- function(name, lines) {
        uri <- ns$path_to_uri(file.path(root, name))
        item <- list(uri = uri, languageId = "r", version = 1L, text = paste(lines, collapse = "\n"))
        client$deliver(ns$Notification$new("textDocument/didOpen", list(textDocument = item)))
        function(method, i, column) {
            params <- list(textDocument = list(uri = uri), position = list(line = i - 1L, character = column))
            start <- now()
            result <- request(paste0("textDocument/", method), params)
            row <- data.frame(phase, line = lines[[i]], method, ms = 1000 * (now() - start))
            times$rows[[length(times$rows) + 1L]] <- row
            result
        }
    }
    code <- names(example)
    probe <- open_document("example.R", code)
    for (i in seq_along(example)) {
        line <- code[[i]]
        dollar <- regexpr("$", line, fixed = TRUE)[[1L]]
        label <- sub("[(].*$", "", substring(line, dollar + 1L))
        signature <- example[[i]]
        field <- is.na(signature)
        completion <- probe("completion", i, dollar)
        if (i == 1L) first_ms <- 1000 * (now() - started)
        matches <- Filter(function(x) identical(x$label, label), completion$items)
        if (length(matches) != 1L || matches[[1L]]$kind != (if (field) 5L else 2L)) {
            stop("Expected one ", if (field) "Field" else "Method", " completion for ", line)
        }
        hover <- probe("hover", i, dollar + 1L)
        expected <- if (field) "Active binding" else signature
        if (!any(grepl(expected, unlist(hover$contents), fixed = TRUE))) stop("Wrong Hover for ", line)
        if (!field) {
            help <- probe("signatureHelp", i, regexpr("(", line, fixed = TRUE)[[1L]])
            if (!identical(vapply(help$signatures, `[[`, "", "label"), signature)) stop("Wrong Signature Help for ", line)
        }
    }
    # Check before opening a second document so a later disk hit cannot
    # mask a rebuild on the first request.
    outcome <- if (phase == "cold") "preparations" else "disk_hits"
    if (!any(grepl(paste0('"', outcome, '": "arrow"'), readLines(log), fixed = TRUE))) {
        stop("Expected Arrow in member worker ", outcome)
    }
    # Share the catalog with a second document. Only the alias should carry
    # the native factory result, even with the generator name in local scope.
    code <- c("open_file <- arrow::ReadableFile$create", "f <- open_file(path)",
        "ReadableFile <- list(create = function(x) list(other = 1L))",
        "local_file <- ReadableFile$create(path)", "bad <- arrow::ReadableFile$create()",
        "f$ReadAt", "local_file$other", "bad$ReadAt")
    probe <- open_document("alias.R", code)
    labels <- function(line) {
        response <- probe("completion", match(line, code), regexpr("$", line, fixed = TRUE)[[1L]])
        vapply(Filter(function(item) identical(item$data$type, "member"), response$items), `[[`, "", "label")
    }
    stopifnot("ReadAt" %in% labels("f$ReadAt"), identical(labels("local_file$other"), "other"),
        !"ReadAt" %in% labels("bad$ReadAt"))
    request("shutdown")
    client$deliver(ns$Notification$new("exit"))
    client$process$wait(10000L)
    stopifnot(identical(client$process$get_exit_status(), 0L))
    cat(phase, "launch to first completion (ms):", first_ms, "\n")
    do.call(rbind, times$rows)
}

run <- function() {
    cat("R", as.character(getRversion()), "Arrow", as.character(utils::packageVersion("arrow")), "\n")
    root <- tempfile("arrow-members-")
    dir.create(root)
    on.exit(unlink(root, recursive = TRUE))
    cache <- file.path(root, "cache")
    Sys.setenv(R_LANGSVR_PACKAGE_CACHE_DIR = cache, R_USER_CACHE_DIR = cache, XDG_CACHE_HOME = cache)
    cold <- replay(root, "cold")
    files <- list.files(cache, "^arrow-members-.*[.]rds$", recursive = TRUE, full.names = TRUE)
    stopifnot(length(files) == 1L)
    bytes <- as.numeric(utils::object.size(unserialize(readRDS(files)$payload)))
    cat("Frozen member snapshot (MiB):", bytes / 1024^2, "\n")
    stopifnot(bytes <= asNamespace("languageserver")$member_snapshot_max_bytes)
    warm <- replay(root, "warm")
    print(rbind(cold, warm), row.names = FALSE)
}

run()
