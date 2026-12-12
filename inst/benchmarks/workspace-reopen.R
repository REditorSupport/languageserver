# Server-side observation for workspace-reopen.py. Production indexing and
# stdio dispatch run normally; this observer records completion timestamps.
state <- Sys.getenv("LANGSVR_REOPEN_STATE")
metadata_idle <- identical(Sys.getenv("LANGSVR_REOPEN_METADATA"), "true")
mark <- function(name, value) writeLines(as.character(value), file.path(state, name))
options(languageserver.diagnostics = FALSE, languageserver.index_mode = "auto",
    languageserver.index_persistent_cache = TRUE)
ns <- asNamespace("languageserver")
observed <- R6::R6Class(inherit = ns$LanguageServer, public = list(
    process_events = function() {
        super$process_events()
        if (file.exists(file.path(state, "done"))) return(invisible(NULL))
        for (workspace in self$workspaces$values()) {
            index <- workspace$index
            if (!isTRUE(index$enabled) || !index$full_started || !index$files$size()) next
            now <- function() format(as.numeric(Sys.time()), digits = 16)
            if (index$catalog_complete() && !file.exists(file.path(state, "catalog"))) mark("catalog", now())
            if (index$complete() && !index$cache_dirty && !index$worker_running) {
                if (!file.exists(file.path(state, "source-done"))) mark("source-done", now())
                if (metadata_idle && (self$parse_task_manager$has_work() ||
                            self$resolve_task_manager$has_work() || self$member_task_manager$has_work())) next
                jsonlite::write_json(list(files = index$files$size(), summaries = index$summaries$size(),
                        restored = index$restored_count, semantic_documents = workspace$documents$size()),
                    file.path(state, "counts.json"), auto_unbox = TRUE)
                mark("done", now())
            }
        }
        invisible(NULL)
    }
))
run <- ns$run
environment(run) <- list2env(list(LanguageServer = observed), parent = environment(run))
run()
