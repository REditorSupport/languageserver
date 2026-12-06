# Observer for workspace-loading.py --metadata-resources. The sampler is a
# sibling process, so its resident memory is excluded from the server family.
state <- Sys.getenv("LANGSVR_BENCH_STATE")
args <- commandArgs(trailingOnly = TRUE)
if (length(args)) {
    launcher <- ps::ps_handle(as.integer(args[[1L]]))
    server <- NULL
    memory <- function(handle) {
        tryCatch(unname(ps::ps_memory_info(handle)[["rss"]]) / 1024^2, error = function(e) NA_real_)
    }
    while (isTRUE(tryCatch(ps::ps_is_running(launcher), error = function(e) FALSE))) {
        if (is.null(server) && file.exists(file.path(state, "limits.json"))) {
            # A Windows Rscript launcher may host the R session in a child.
            server <- tryCatch(ps::ps_handle(jsonlite::read_json(file.path(state, "limits.json"))$server_pid),
                error = function(e) NULL)
        }
        children <- tryCatch(ps::ps_children(launcher, recursive = TRUE), error = function(e) list())
        rss <- c(memory(launcher), vapply(children, memory, numeric(1)))
        main <- if (is.null(server)) rss[[1L]] else memory(server)
        if (!is.na(main)) {
            cat(sprintf("%.6f,%.3f,%.3f,%d\n", as.numeric(Sys.time()), main,
                    sum(rss, na.rm = TRUE), sum(!is.na(rss))),
                file = file.path(state, "rss.csv"), append = TRUE)
        }
        Sys.sleep(0.2)
    }
} else {
    worker_fractions <- c(parse = .5, diagnostics = .25, resolve = .5, member = .25,
        formatting = 1, index = 1)
    files <- as.integer(Sys.getenv("LANGSVR_BENCH_FILES"))
    cores <- as.integer(Sys.getenv("LANGSVR_BENCH_CORES"))
    available <- as.numeric(Sys.getenv("LANGSVR_BENCH_AVAILABLE_MIB", "")) * 1024^2
    options(languageserver.index_mode = Sys.getenv("LANGSVR_BENCH_INDEX_MODE", "auto"))
    observed <- R6::R6Class(inherit = languageserver:::LanguageServer,
        private = list(next_sample = 0, schedulers = NULL),
        public = list(
            initialize = function(host, port) {
                super$initialize(host, port)
                private$schedulers <- lapply(names(worker_fractions), function(name) {
                    manager <- self[[paste0(name, "_task_manager")]]
                    if (inherits(manager, "SharedTaskManager")) manager <- manager$.__enclos_env__$private$scheduler
                    manager$.__enclos_env__$private
                })
                names(private$schedulers) <- names(worker_fractions)
                caps <- vapply(names(worker_fractions), function(name) {
                    scheduler <- private$schedulers[[name]]
                    scheduler$max_running_tasks <- min(scheduler$max_running_tasks,
                        max(1, round(cores * worker_fractions[[name]])))
                    scheduler$max_running_tasks
                }, numeric(1))
                budget <- NULL
                if (exists("metadata_budget", envir = private, inherits = FALSE)) {
                    budget <- pmin(private$metadata_budget, languageserver:::metadata_worker_budget(cores, available))
                    private$metadata_budget <- budget
                }
                jsonlite::write_json(list(shared_metadata_budget = as.list(budget),
                        R = R.version.string, server_pid = Sys.getpid(), host_cores = parallel::detectCores(),
                        scheduler_cores = cores, worker_ceilings = as.list(caps),
                        vector_heap_mib = if (exists("mem.maxVSize", baseenv(), inherits = FALSE)) mem.maxVSize()),
                    file.path(state, "limits.json"), auto_unbox = TRUE)
            },
            process_events = function() {
                super$process_events()
                now <- proc.time()[["elapsed"]]
                if (now < private$next_sample) return(invisible(NULL))
                private$next_sample <- now + 0.1
                ready <- any(vapply(self$workspaces$values(), function(workspace) {
                    index <- workspace$index
                    isTRUE(index$enabled) && index$files$size() >= files && index$complete()
                }, logical(1)))
                busy <- any(vapply(private$schedulers, function(s) {
                    s$running_tasks$size() + s$pending_tasks$size() > 0L
                }, logical(1)))
                cat(sprintf("%.6f,%d,%d,%d,%d\n", as.numeric(Sys.time()), as.integer(ready), as.integer(busy),
                        private$schedulers$resolve$running_tasks$size(), private$schedulers$member$running_tasks$size()),
                    file = file.path(state, "active.csv"), append = TRUE)
                invisible(NULL)
            }
        ))
    # Use the installed entry point, substituting only this observed server class.
    run <- languageserver::run
    environment(run) <- list2env(list(LanguageServer = observed), parent = environment(run))
    run()
}
