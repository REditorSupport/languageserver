# Server-side observation for workspace-reopen.py. Production indexing and
# stdio dispatch run normally; this observer records completion timestamps.
state <- Sys.getenv("LANGSVR_REOPEN_STATE")
if (nzchar(Sys.getenv("LANGSVR_BENCH_STATE"))) {
    jsonlite::write_json(list(server_pid = Sys.getpid()), file.path(state, "limits.json"), auto_unbox = TRUE)
}
metadata_idle <- identical(Sys.getenv("LANGSVR_REOPEN_METADATA"), "true")
mark <- function(name, value) writeLines(as.character(value), file.path(state, name))
options(languageserver.diagnostics = FALSE, languageserver.index_mode = "auto",
    languageserver.index_persistent_cache = TRUE)
ns <- asNamespace("languageserver")
# With editor traffic, the first workspace-symbol request follows every
# didOpen and the optional inlay request on the same ordered input stream.
# A hint can wait for an open parse and enqueue more work on a later tick.
# Record the last transition to source idle, independently of metadata idle.
observed <- R6::R6Class(inherit = ns$LanguageServer, private = list(
    workload_started = !identical(Sys.getenv("LANGSVR_REOPEN_EDITOR"), "true"),
    inlay_id = NULL,
    source_idle_at = NULL
), public = list(
    handle_request = function(request) {
        if (identical(request$method, "textDocument/inlayHint")) private$inlay_id <- request$id
        if (identical(request$method, "workspace/symbol")) private$workload_started <- TRUE
        super$handle_request(request)
    },
    deliver = function(message, callback = NULL) {
        if (!is.null(private$inlay_id) && inherits(message, "Response") && identical(message$id, private$inlay_id)) {
            private$inlay_id <- NULL
        }
        super$deliver(message, callback)
    },
    process_events = function() {
        super$process_events()
        if (file.exists(file.path(state, "done"))) return(invisible(NULL))
        for (workspace in self$workspaces$values()) {
            index <- workspace$index
            if (!isTRUE(index$enabled) || !index$full_started || !index$files$size()) next
            now <- function() format(as.numeric(Sys.time()), digits = 16)
            if (index$catalog_complete() && !file.exists(file.path(state, "catalog"))) mark("catalog", now())
            if (!private$workload_started) next
            if (!index$complete() || index$cache_dirty || index$worker_running) {
                private$source_idle_at <- NULL
                next
            }
            if (is.null(private$source_idle_at)) private$source_idle_at <- now()
            if (!is.null(private$inlay_id)) next
            if (metadata_idle && (self$parse_task_manager$has_work() ||
                        self$resolve_task_manager$has_work() || self$member_task_manager$has_work())) next
            mark("source-done", private$source_idle_at)
            jsonlite::write_json(list(files = index$files$size(), summaries = index$summaries$size(),
                    restored = index$restored_count, semantic_documents = workspace$documents$size()),
                file.path(state, "counts.json"), auto_unbox = TRUE)
            mark("done", now())
        }
        invisible(NULL)
    }
))
run <- ns$run
environment(run) <- list2env(list(LanguageServer = observed), parent = environment(run))
run()
