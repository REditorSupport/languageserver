#' @import callr
Task <- R6::R6Class("Task",
    private = list(
        process = NULL,
        session = NULL,
        target = NULL,
        args = NULL,
        profiles = TRUE,
        callback = NULL,
        error = NULL,
        cancelled = FALSE,
        completed = FALSE,
        track_descendants = FALSE,
        descendants = NULL,
        descendant_check_time = -Inf,
        invoke_handler = function(handler, value, type) {
            if (private$cancelled || is.null(handler)) return(invisible(NULL))
            tryCatch(
                handler(value),
                error = function(e) {
                    tryCatch(
                        logger$info("task ", type, " callback error: ", e),
                        error = function(e) NULL
                    )
                }
            )
            invisible(NULL)
        }
    ),
    public = list(
        time = NULL,
        delay = NULL,
        started_at = NULL,
        execution_started_at = NULL,
        context = NULL,
        sharing = NULL,
        background_parse = FALSE,
        protected_parse = FALSE,
        initialize = function(target, args, callback = NULL, error = NULL, delay = 0,
            profiles = TRUE, track_descendants = FALSE) {
            private$target <- target
            private$args <- args
            private$profiles <- profiles
            private$track_descendants <- isTRUE(track_descendants)
            private$descendants <- list()
            private$callback <- callback
            private$error <- error
            self$time <- Sys.time()
            self$started_at <- proc.time()[[3L]]
            if (!is.numeric(delay) || length(delay) != 1L ||
                    is.na(delay) || delay < 0) {
                delay <- 0
            }
            self$delay <- as.numeric(delay)
        },
        #' @param session (`callr::r_session | NULL`) Pooled R session to run the task in.
        #'   With `NULL`, start a separate background R process.
        start = function(session = NULL) {
            self$execution_started_at <- proc.time()[[3L]]
            if (is.null(session)) {
                private$process <- callr::r_bg(
                    private$target,
                    private$args,
                    system_profile = private$profiles, user_profile = private$profiles
                )
            } else {
                private$session <- session
                private$session$call(
                    private$target,
                    private$args
                )
            }
        },
        timings = function(now = proc.time()[[3L]]) {
            total <- max(0, now - self$started_at)
            queued <- if (is.null(self$execution_started_at)) total
            else min(total, max(0, self$execution_started_at - self$started_at))
            c(total = total, queued = queued, running = total - queued)
        },
        check = function() {
            if (private$completed) return(TRUE)
            # callr can retain a buffered logical state after its native worker
            # has exited. Clean observed children before reading that buffer.
            if (private$track_descendants && !is.null(private$session) &&
                    is.function(private$session$is_alive) && !isTRUE(private$session$is_alive())) {
                task_kill_descendants(private$session, private$descendants)
                private$completed <- TRUE
                private$invoke_handler(private$error, simpleError("Session finished unexpectedly while task was running"), "error")
                return(TRUE)
            }
            if (private$track_descendants && proc.time()[[3L]] - private$descendant_check_time >= 0.05) {
                process <- if (!is.null(private$session)) private$session else private$process
                private$descendants <- task_process_descendants(process, private$descendants)
                private$descendant_check_time <- proc.time()[[3L]]
            }
            if (!is.null(private$session)) {
                res <- private$session$read()
                if (!is.null(res)) {
                    if (isTRUE(res$code == 200) && is.null(res$error)) {
                        private$completed <- TRUE
                        private$invoke_handler(
                            private$callback, res$result, "completion")
                        return(TRUE)
                    } else if (!is.null(res$code)) {
                        if (private$track_descendants) task_kill_observed_children(private$descendants)
                        if (identical(private$session$get_state(), "finished")) {
                            task_kill_descendants(private$session, private$descendants)
                        }
                        private$completed <- TRUE
                        err <- res$error
                        if (is.null(err)) err <- simpleError(paste("Session error with code", res$code))
                        private$invoke_handler(private$error, err, "error")
                        return(TRUE)
                    }
                }
                state <- private$session$get_state()
                if (identical(state, "finished")) {
                    task_kill_descendants(private$session, private$descendants)
                    private$completed <- TRUE
                    err <- simpleError("Session finished unexpectedly while task was running")
                    private$invoke_handler(private$error, err, "error")
                    return(TRUE)
                }
                return(FALSE)
            }

            if (is.null(private$process)) {
                FALSE
            } else if (private$process$is_alive()) {
                FALSE
            } else {
                # r_bg$get_result() will throw
                result <- tryCatch(private$process$get_result(), error = function(e) e)
                if (inherits(result, "error")) task_kill_descendants(private$process, private$descendants)
                private$completed <- TRUE

                if (inherits(result, "error")) {
                    private$invoke_handler(private$error, result, "error")
                } else {
                    private$invoke_handler(private$callback, result, "completion")
                }
                TRUE
            }
        },
        fail = function(error) {
            private$invoke_handler(private$error, error, "error")
            invisible(NULL)
        },
        discard = function() {
            private$cancelled <- TRUE
            invisible(NULL)
        },
        # A closed-file parse operates on immutable input and installs its
        # result only in the callback. Keep its original generation guards
        # when an editor request needs the sole worker.
        retry_background_parse = function() {
            if (!self$background_parse) return(NULL)
            task <- Task$new(private$target, private$args, private$callback, private$error,
                profiles = private$profiles, track_descendants = private$track_descendants)
            task$background_parse <- TRUE
            task
        },
        kill = function() {
            private$cancelled <- TRUE
            # A completion callback may queue another task on this session.
            # Finishing the old task must neither kill that worker nor read
            # the successor's response when the old task is reaped.
            if (private$completed) return(invisible(NULL))
            retired_session <- NULL
            if (!is.null(private$session)) {
                if (!identical(Sys.getenv("R_COVR"), "true")) {
                    # An interrupt can arrive after this call has completed and
                    # interrupt the next task on the persistent session. Retire
                    # the worker instead so cancellation cannot leak across tasks.
                    retired_session <- private$session
                    task_kill_descendants(private$session, private$descendants)
                    tryCatch(
                        private$session$kill(
                            grace = 0, close_connections = FALSE),
                        error = function(e) NULL
                    )
                }
            } else if (!is.null(private$process) && private$process$is_alive()) {
                if (identical(Sys.getenv("R_COVR"), "true")) {
                    private$process$wait()
                } else {
                    task_kill_descendants(private$process, private$descendants)
                    private$process$kill()
                }
            }
            invisible(retired_session)
        }
    )
)

# Parse workers normally prefer the editor, then closed sources requested by a
# client, then speculative indexing. An oldest eligible disk parse gets one
# guaranteed turn after this many admissions bypass it. The same bound applies
# to installing its result after other callbacks. The disk cap always reserves
# an editor slot when there are multiple workers. With one worker the two
# classes must take turns. A displaced attempt retains its age and runs to
# completion on retry unless its document generation is explicitly superseded.
parse_fairness_burst <- 8L

# A prepared session may never receive a task. Consume its nonblocking
# startup reply during idle pruning too, so its idle timer can start.
task_session_state <- function(session) {
    tryCatch({
        state <- session$get_state()
        if (state == "starting") {
            result <- session$read()
            if (isTRUE(result$code == 201L)) state <- session$get_state()
        }
        state
    }, error = function(e) e)
}

TaskManager <- R6::R6Class("TaskManager",
    private = list(
        pending_tasks = NULL,
        running_tasks = NULL,
        name = NULL,
        use_session = NULL,
        sessions = NULL,
        process_recent_first = NULL,
        max_running_tasks = NULL,
        reserve_editor = FALSE,
        disk_bypasses = 0L,
        callback_bypasses = 0L,
        pending_editors = NULL,
        source_waiters = NULL,
        editor_deadline = NULL,
        callback_budget_ms = NULL,
        background_limit = Inf,
        session_idle_timeout = NULL,
        min_idle_sessions = NULL,
        cancelled_tasks = NULL,
        cancellation_grace = 0,
        superseded_tasks = NULL,
        promoted_tasks = NULL,
        pending_schedule = NULL,
        session_init = NULL,
        stopping = FALSE,
        demanded_sources = function() {
            waiters <- private$source_waiters
            if (is.null(waiters) || !waiters$size()) return(character())
            for (id in waiters$keys()) {
                by_request <- waiters$get(id)
                for (request in by_request$keys()) {
                    needed <- tryCatch(isTRUE(by_request$get(request)()), error = function(e) FALSE)
                    if (!needed) by_request$remove(request)
                }
                if (!by_request$size()) {
                    waiters$remove(id)
                    private$pending_schedule <- NULL
                }
            }
            waiters$keys()
        },
        preemptible_parses = function(demanded) {
            ids <- private$running_tasks$keys()
            disk <- ids[vapply(ids, function(id) isTRUE(private$running_tasks$get(id)$background_parse), logical(1L))]
            if (!length(disk)) return(character())
            editor <- private$max_running_tasks == 1L &&
                any(vapply(private$pending_editors$keys(), private$promoted_tasks$has, logical(1L)))
            if (!editor) {
                if (length(ids) < private$max_running_tasks && length(disk) < max(1L, private$max_running_tasks - 1L))
                    return(character())
                pending <- setdiff(demanded, ids)
                if (!any(vapply(pending, private$pending_tasks$has, logical(1L)))) return(character())
                disk <- setdiff(disk, demanded)
            }
            Filter(function(id) {
                !private$pending_tasks$has(id) && !private$superseded_tasks$has(id) && !isTRUE(private$running_tasks$get(id)$protected_parse)
            }, disk)
        },
        schedule = function() {
            # Queue mutations and the next debounce deadline invalidate this
            # snapshot. Worker polling alone must not rescan every pending URI.
            now <- proc.time()[[3L]]
            demanded <- private$demanded_sources()
            cached <- private$pending_schedule
            if (!is.null(cached) && now < cached$deadline) return(cached)

            disk_slots <- Inf
            if (private$reserve_editor) {
                busy <- sum(vapply(private$running_tasks$values(), function(task) isTRUE(task$background_parse), logical(1L)))
                disk_slots <- max(0L, max(1L, private$max_running_tasks - 1L) - busy)
            }
            # Adding another disk file invalidates the cached schedule. When
            # disk capacity is full, only editor IDs can change the decision.
            ids <- if (disk_slots == 0L) private$pending_editors$keys() else private$pending_tasks$keys()
            deadlines <- vapply(ids, function(id) {
                if (private$running_tasks$has(id)) return(Inf)
                task <- private$pending_tasks$get(id)
                task$started_at + task$delay
            }, numeric(1L))
            ready <- ids[deadlines <= now]
            oldest <- NULL
            fair <- FALSE
            if (isTRUE(private$process_recent_first)) ready <- rev(ready)
            if (length(ready) && private$promoted_tasks$size()) {
                promoted <- intersect(rev(private$promoted_tasks$keys()), ready)
                ready <- c(promoted, setdiff(ready, promoted))
            }
            if (private$reserve_editor && disk_slots > 0 && length(ready)) {
                closed <- vapply(ready, function(id) isTRUE(private$pending_tasks$get(id)$background_parse), logical(1L))
                disk <- ready[closed]
                if (length(disk)) {
                    ordered <- which(ids %in% disk)
                    oldest <- ids[[ordered[[which.min(deadlines[ordered])]]]]
                }
                if (length(demanded)) disk <- c(intersect(disk, demanded), setdiff(disk, demanded))
                fair <- !is.null(oldest) && private$disk_bypasses >= parse_fairness_burst &&
                    private$background_limit > private$running_tasks$size()
                if (fair) disk <- c(oldest, setdiff(disk, oldest))
                ready <- c(ready[!closed], utils::head(disk, disk_slots))
                if (fair) ready <- c(oldest, setdiff(ready, oldest))
            }
            private$pending_schedule <- list(
                ids = ready, oldest = oldest, fair = fair,
                deadline = min(c(Inf, deadlines[deadlines > now]))
            )
            private$pending_schedule
        },
        log_error = function(...) {
            tryCatch(logger$error(...), error = function(e) NULL)
            invisible(NULL)
        },
        remove_session = function(session) {
            keep <- !vapply(
                private$sessions, identical, logical(1L), y = session)
            private$sessions <- private$sessions[keep]
        },
        retire_session = function(session) {
            private$remove_session(session)
            if (!identical(Sys.getenv("R_COVR"), "true")) {
                task_kill_descendants(session)
                tryCatch(
                    session$kill(grace = 0),
                    error = function(e) private$log_error(
                        private$name, " failed to retire task session: ", e)
                )
            }
        },
        create_session = function() {
            session <- callr::r_session$new(
                options = callr::r_session_options(
                    system_profile = TRUE,
                    user_profile = TRUE,
                    load_hook = private$session_init
                ),
                # Starting R can take hundreds of milliseconds. Never wait
                # for it on the language-server event loop.
                wait = FALSE
            )
            private$sessions <- append(private$sessions, session)
            session
        },
        ensure_min_sessions = function() {
            if (!isTRUE(private$use_session) || private$stopping) return(NULL)
            while (length(private$sessions) < private$min_idle_sessions &&
                    length(private$sessions) < private$max_running_tasks) {
                private$create_session()
            }
        },
        ensure_demand_sessions = function(demand) {
            if (!isTRUE(private$use_session) || private$stopping) return(NULL)
            target <- min(
                private$max_running_tasks,
                private$running_tasks$size() + max(as.integer(demand), 0L)
            )
            while (length(private$sessions) < target) {
                created <- tryCatch(
                    {
                        private$create_session()
                        TRUE
                    },
                    error = function(e) {
                        private$log_error(
                            private$name, " failed to create task session: ", e)
                        FALSE
                    }
                )
                if (!created) break
            }
            invisible(NULL)
        },
        available_sessions = function() {
            if (!isTRUE(private$use_session)) {
                return(list())
            }

            available <- list()
            for (s in private$sessions) {
                state <- task_session_state(s)
                if (inherits(state, "error")) {
                    private$log_error(
                        private$name, " failed to poll task session: ", state)
                    private$retire_session(s)
                    next
                }
                if (state == "idle") {
                    available[[length(available) + 1L]] <- s
                }
            }
            available
        },
        prune_sessions = function() {
            for (i in rev(seq_along(private$sessions))) {
                session <- private$sessions[[i]]
                state <- task_session_state(session)
                if (inherits(state, "error")) {
                    private$log_error(
                        private$name, " failed to inspect task session: ", state)
                    private$retire_session(session)
                    next
                }
                if (state == "finished") {
                    task_kill_descendants(session)
                    private$sessions[[i]] <- NULL
                } else if (state == "idle") {
                    idle_start <- attr(session, "idle_start")
                    if (is.null(idle_start)) {
                        attr(session, "idle_start") <- proc.time()[[3L]]
                    } else if (length(private$sessions) > private$min_idle_sessions &&
                            proc.time()[[3L]] - idle_start > private$session_idle_timeout) {
                        close_error <- tryCatch(
                            {
                                if (identical(Sys.getenv("R_COVR"), "true")) {
                                    session$close(grace = 10000)
                                } else {
                                    session$close()
                                }
                                NULL
                            },
                            error = function(e) e
                        )
                        private$sessions[[i]] <- NULL
                        if (!is.null(close_error)) {
                            private$log_error(
                                private$name,
                                " failed to close idle task session: ",
                                close_error
                            )
                            private$retire_session(session)
                        }
                    }
                } else {
                    attr(session, "idle_start") <- NULL
                }
            }
            private$ensure_min_sessions()
        }
    ),
    public = list(
        initialize = function(name, use_session = FALSE,
            process_recent_first = FALSE, cpu_load = 0.5,
            max_running_tasks = 8, session_idle_timeout = 300,
            min_idle_sessions = 1, cancellation_grace = 0, session_init = NULL, reserve_editor = FALSE,
            callback_budget_ms = Inf, worker_cores = suppressWarnings(parallel::detectCores())) {
            private$pending_tasks <- collections::ordered_dict()
            private$running_tasks <- collections::ordered_dict()
            private$name <- name
            private$use_session <- use_session
            private$process_recent_first <- process_recent_first
            private$cancelled_tasks <- list()
            private$superseded_tasks <- collections::dict()
            private$promoted_tasks <- collections::ordered_dict()
            private$session_init <- session_init
            private$reserve_editor <- isTRUE(reserve_editor)
            private$callback_budget_ms <- callback_budget_ms
            if (private$reserve_editor) private$pending_editors <- collections::ordered_dict()
            if (private$reserve_editor) private$source_waiters <- collections::dict()
            private$cancellation_grace <- if (is.numeric(cancellation_grace) &&
                    length(cancellation_grace) == 1L &&
                    is.finite(cancellation_grace) && cancellation_grace > 0) {
                cancellation_grace
            } else {
                0
            }
            private$stopping <- FALSE
            
            private$session_idle_timeout <- session_idle_timeout
            cpus <- worker_cores
            if (length(cpus) != 1L || is.na(cpus) || cpus < 1L) {
                cpus <- 1L
            }
            max_running_tasks <- min(cpus, max_running_tasks)
            private$max_running_tasks <- max(min(max_running_tasks, round(cpus * cpu_load)), 1)
            if (use_session) {
                private$sessions <- list()
                private$min_idle_sessions <- max(
                    min(as.integer(min_idle_sessions), private$max_running_tasks),
                    0L
                )
                private$ensure_min_sessions()
            }
        },
        # Start asynchronously without reserving an idle worker permanently.
        prepare_session = function() {
            if (!length(private$sessions)) private$ensure_demand_sessions(1L)
            invisible(NULL)
        },
        #' @returns (`Task | NULL`) The pending or running task for `id`, or `NULL` if absent.
        get_task = function(id) {
            task <- private$pending_tasks$get(id, NULL)
            if (is.null(task)) private$running_tasks$get(id, NULL) else task
        },
        #' @param task (`Task | NULL`) Replacement work for `id`. Passing `NULL` cancels existing work.
        add_task = function(id, task) {
            if (private$stopping) {
                return(NULL)
            }
            # Replacing an ordered-dict value does not update insertion order.
            # Remove it first so process_recent_first reflects actual recency.
            # NULL means the replacement was satisfied synchronously (a cache
            # hit or an empty request), so obsolete work must still be cancelled.
            self$cancel(id)
            if (!is.null(task)) {
                private$pending_tasks$set(id, task)
                if (private$reserve_editor && !isTRUE(task$background_parse)) private$pending_editors$set(id, TRUE)
            }
        },
        has = function(id) private$pending_tasks$has(id) || private$running_tasks$has(id),
        # A client can demand a closed owner which is queued or already
        # running. Its waiter becomes current once request admission finishes.
        demand_source = function(id, request_key, still_needed) {
            if (private$stopping) return(invisible(NULL))
            if (!private$reserve_editor || !isTRUE(self$get_task(id)$background_parse)) return(self$promote(id))
            by_request <- private$source_waiters$get(id, NULL)
            if (is.null(by_request)) {
                by_request <- collections::dict()
                private$source_waiters$set(id, by_request)
                private$pending_schedule <- NULL
            }
            by_request$set(request_key, still_needed)
            task <- private$pending_tasks$get(id, NULL)
            if (!is.null(task)) {
                task$delay <- 0
                if (is.null(private$editor_deadline) && private$running_tasks$size())
                    private$editor_deadline <- proc.time()[[3L]] + private$cancellation_grace
            }
            invisible(NULL)
        },
        promote = function(id) {
            if (private$pending_tasks$has(id)) {
                task <- private$pending_tasks$get(id)
                task$delay <- 0
                if (!private$promoted_tasks$has(id)) {
                    private$promoted_tasks$set(id, TRUE)
                }
                if (private$reserve_editor && private$max_running_tasks == 1L && !isTRUE(task$background_parse) &&
                        is.null(private$editor_deadline) && private$running_tasks$size()) {
                    private$editor_deadline <- proc.time()[[3L]] + private$cancellation_grace
                }
                private$pending_schedule <- NULL
            }
            invisible(NULL)
        },
        cancel = function(id) {
            private$pending_schedule <- NULL
            if (private$reserve_editor) private$pending_editors$pop(id, NULL)
            if (private$reserve_editor) private$source_waiters$pop(id, NULL)
            private$promoted_tasks$pop(id, NULL)
            if (private$pending_tasks$has(id)) {
                private$pending_tasks$remove(id)
            }
            if (private$running_tasks$has(id)) {
                if (private$cancellation_grace > 0) {
                    # A nearly finished parse can release its warm worker.
                    # Discard its callbacks immediately and bound the wait so
                    # a slow obsolete parse cannot hold up a newer buffer.
                    private$running_tasks$get(id)$discard()
                    if (!private$superseded_tasks$has(id)) {
                        private$superseded_tasks$set(id,
                            proc.time()[[3L]] + private$cancellation_grace)
                    }
                    return(invisible(NULL))
                }
                old_task <- private$running_tasks$pop(id)
                retired_session <- old_task$kill()
                if (!is.null(retired_session)) {
                    # A killed session can still report a buffered result and
                    # transition back to "idle". Remove it before that stale
                    # state makes it eligible for another task.
                    private$remove_session(retired_session)
                }
                private$cancelled_tasks <- append(
                    private$cancelled_tasks, old_task)
            }
            invisible(NULL)
        },
        run_tasks = function(background_limit = Inf) {
            if (private$stopping) return(invisible(NULL))
            if (private$reserve_editor && !identical(background_limit, private$background_limit)) private$pending_schedule <- NULL
            private$background_limit <- background_limit
            running <- private$running_tasks$size()
            n <- max(private$max_running_tasks - running, 0)
            if (n == 0L) return(invisible(NULL))

            schedule <- private$schedule()
            pending_ids <- schedule$ids
            if (!length(pending_ids)) return(invisible(NULL))

            if (background_limit < private$max_running_tasks) {
                # schedule() puts promoted requests first. Let a provider
                # waiting on metadata use any free slot in the normal pool.
                promoted <- if (private$promoted_tasks$size()) {
                    length(intersect(pending_ids, private$promoted_tasks$keys()))
                } else {
                    0L
                }
                n <- min(n, max(background_limit - running, promoted))
                if (n <= 0L) return(invisible(NULL))
            }
            if (length(pending_ids) > n) {
                pending_ids <- pending_ids[seq_len(n)]
            }

            if (isTRUE(private$use_session)) {
                # Provision to actual queued demand. This allows a burst of
                # independent tasks to start workers in parallel without
                # growing the pool for a single pending task.
                private$ensure_demand_sessions(length(pending_ids))
                sessions <- private$available_sessions()
                pending_ids <- utils::head(pending_ids, length(sessions))
            }

            selected_tasks <- lapply(pending_ids, private$pending_tasks$get)
            for (i in seq_along(pending_ids)) {
                if (private$stopping) break
                id <- pending_ids[[i]]
                if (!identical(private$pending_tasks$get(id, NULL), selected_tasks[[i]])) next
                session <- if (isTRUE(private$use_session)) sessions[[i]] else NULL
                # A fast task can finish between polls. Reset the idle clock
                # at dispatch even when prune_sessions never observes "busy".
                if (!is.null(session)) attr(session, "idle_start") <- NULL

                task <- private$pending_tasks$pop(id)
                if (private$reserve_editor) {
                    private$pending_editors$pop(id, NULL)
                    if (!is.null(schedule$oldest)) {
                        if (identical(id, schedule$oldest)) {
                            if (schedule$fair) task$protected_parse <- TRUE
                            private$disk_bypasses <- 0L
                            schedule$oldest <- NULL
                        } else {
                            private$disk_bypasses <- min(parse_fairness_burst, private$disk_bypasses + 1L)
                        }
                    }
                }
                private$promoted_tasks$pop(id, NULL)
                private$pending_schedule <- NULL
                private$running_tasks$set(id, task)
                start_error <- tryCatch(
                    {
                        task$start(session)
                        NULL
                    },
                    error = function(e) e
                )
                if (!is.null(start_error)) {
                    private$running_tasks$remove(id)
                    if (private$reserve_editor) private$source_waiters$pop(id, NULL)
                    if (!is.null(session)) {
                        private$retire_session(session)
                    }
                    task$fail(start_error)
                    # Error callbacks can stop the manager, replace queued
                    # tasks, or dispatch new work. Recompute the batch next time.
                    break
                }
            }
        },
        check_tasks = function(time_budget_ms = private$callback_budget_ms) {
            running_tasks <- private$running_tasks
            keys <- private$running_tasks$keys()
            demanded <- private$demanded_sources()
            victims <- if (length(demanded) || !is.null(private$editor_deadline)) private$preemptible_parses(demanded)
            if (!length(victims)) private$editor_deadline <- NULL
            else if (is.null(private$editor_deadline)) private$editor_deadline <- proc.time()[[3L]] + private$cancellation_grace
            oldest <- NULL
            if (private$reserve_editor && length(keys) > 1L) {
                closed <- vapply(keys, function(id) isTRUE(running_tasks$get(id)$background_parse), logical(1L))
                disk <- keys[closed]
                if (length(disk)) oldest <- disk[[1L]]
                if (length(demanded)) disk <- c(intersect(disk, demanded), setdiff(disk, demanded))
                keys <- c(keys[!closed], disk)
                if (!is.null(oldest) && private$callback_bypasses >= parse_fairness_burst) keys <- c(oldest, setdiff(keys, oldest))
            }
            deadline <- proc.time()[[3L]] + time_budget_ms / 1000
            for (key in keys) {
                task <- running_tasks$get(key, NULL)
                if (is.null(task)) next
                check_result <- tryCatch(task$check(), error = function(e) e)
                if (isFALSE(check_result) && !is.null(private$editor_deadline) && key %in% victims &&
                        proc.time()[[3L]] >= private$editor_deadline &&
                        identical(running_tasks$get(key, NULL), task) &&
                        key %in% private$preemptible_parses(private$demanded_sources())) {
                    private$editor_deadline <- NULL
                    retry <- task$retry_background_parse()
                    retry$started_at <- task$started_at
                    retry$protected_parse <- TRUE
                    private$pending_tasks$set(key, retry)
                    private$superseded_tasks$set(key, -Inf)
                    private$pending_schedule <- NULL
                }
                if (isFALSE(check_result) &&
                        private$superseded_tasks$has(key) &&
                        proc.time()[[3L]] >= private$superseded_tasks$get(key)) {
                    retired_session <- task$kill()
                    if (!is.null(retired_session)) {
                        private$remove_session(retired_session)
                    }
                    private$cancelled_tasks <- append(private$cancelled_tasks, task)
                    check_result <- TRUE
                }
                if (inherits(check_result, "error")) {
                    private$log_error(
                        private$name, " failed to check task ", key, ": ",
                        check_result
                    )
                    task$fail(check_result)
                    retired_session <- tryCatch(
                        task$kill(),
                        error = function(e) {
                            private$log_error(
                                private$name, " failed to stop task ", key,
                                ": ", e)
                            NULL
                        }
                    )
                    if (!is.null(retired_session)) {
                        private$remove_session(retired_session)
                    }
                    check_result <- TRUE
                }
                if (isTRUE(check_result)) {
                    if (private$reserve_editor) {
                        if (is.null(oldest) || identical(key, oldest)) private$callback_bypasses <- 0L
                        else private$callback_bypasses <- min(parse_fairness_burst, private$callback_bypasses + 1L)
                    }
                    timing <- task$timings()
                    logger$info(private$name, "task timing:", timing[["total"]],
                        " queued:", timing[["queued"]], " running:", timing[["running"]], " ", key)
                    # The callback may have cancelled this entry or started a
                    # different task with the same id. Only remove our own entry.
                    if (identical(running_tasks$get(key, NULL), task)) {
                        running_tasks$remove(key)
                        if (private$reserve_editor && !private$pending_tasks$has(key)) private$source_waiters$pop(key, NULL)
                        if (!is.null(private$editor_deadline) &&
                                !length(private$preemptible_parses(private$demanded_sources()))) private$editor_deadline <- NULL
                        private$pending_schedule <- NULL
                        if (private$superseded_tasks$has(key)) {
                            private$superseded_tasks$remove(key)
                        }
                    }
                    # Installing a completed snapshot runs its callback on
                    # the server thread. Yield between expensive results.
                    if (proc.time()[[3L]] >= deadline) break
                }
            }
            if (length(private$cancelled_tasks)) {
                complete <- vapply(
                    private$cancelled_tasks,
                    function(task) {
                        tryCatch(
                            task$check(),
                            error = function(e) {
                                private$log_error(
                                    private$name,
                                    " failed to reap cancelled task: ", e)
                                tryCatch(task$kill(), error = function(e) NULL)
                                TRUE
                            }
                        )
                    },
                    logical(1L)
                )
                private$cancelled_tasks <- private$cancelled_tasks[!complete]
            }
            if (isTRUE(private$use_session)) {
                private$prune_sessions()
            }
        },
        wait_timeout = function(max_timeout = 0.01) {
            if (private$stopping ||
                    private$running_tasks$size() >= private$max_running_tasks) return(max_timeout)
            schedule <- private$schedule()
            if (private$running_tasks$size() >= private$background_limit &&
                    (!private$promoted_tasks$size() || !length(intersect(schedule$ids, private$promoted_tasks$keys())))) {
                return(max_timeout)
            }
            if (length(schedule$ids)) {
                available <- !isTRUE(private$use_session) || any(vapply(private$sessions, function(session) {
                    identical(tryCatch(session$get_state(), error = function(e) NULL), "idle")
                }, logical(1L)))
                if (available) return(0)
            }
            # Running/starting workers are polled at the existing ceiling;
            # input readiness may wake the server earlier without busy waits.
            min(max_timeout, max(schedule$deadline - proc.time()[[3L]], 0))
        },
        has_work = function() {
            private$pending_tasks$size() > 0L ||
                private$running_tasks$size() > 0L
        },
        running_count = function() private$running_tasks$size(),
        work_counts = function() {
            # A superseded task can still occupy a worker during its cancellation grace.
            c(queued = private$pending_tasks$size(),
                running = private$running_tasks$size() - private$superseded_tasks$size())
        },
        stop = function() {
            if (private$stopping) return(invisible(NULL))
            private$stopping <- TRUE
            private$pending_tasks$clear()
            private$promoted_tasks$clear()
            if (private$reserve_editor) private$pending_editors$clear()
            if (private$reserve_editor) private$source_waiters$clear()
            private$editor_deadline <- NULL
            private$pending_schedule <- NULL
            for (id in private$running_tasks$keys()) {
                task <- private$running_tasks$get(id)
                tryCatch(
                    task$kill(),
                    error = function(e) private$log_error(
                        private$name, " failed to stop task ", id, ": ", e)
                )
            }
            private$running_tasks$clear()
            private$superseded_tasks$clear()
            for (task in private$cancelled_tasks) {
                tryCatch(
                    task$kill(),
                    error = function(e) private$log_error(
                        private$name, " failed to stop cancelled task: ", e)
                )
            }
            private$cancelled_tasks <- list()
            if (private$use_session) {
                sessions <- private$sessions
                private$sessions <- list()
                for (session in sessions) {
                    tryCatch(
                        {
                            if (identical(Sys.getenv("R_COVR"), "true")) {
                                while (session$get_state() %in% c("starting", "busy")) {
                                    session$poll_process(1000)
                                    tryCatch(session$read(), error = function(e) NULL)
                                }
                                session$close(grace = 10000)
                            } else {
                                session$close()
                            }
                        },
                        error = function(e) {
                            private$log_error(
                                private$name,
                                " failed to close task session: ", e)
                            private$retire_session(session)
                        }
                    )
                }
            }
            invisible(NULL)
        }
    )
)

package_call <- function(target) {
    target_name <- as.character(substitute(target))
    eval(bquote(
        function(...) get(.(target_name), envir = asNamespace("languageserver"))(...)
    ), envir = baseenv())
}

#' Prepare a background task for the scheduler
#' @param target (`function`) Function to call in the worker process with `args`.
#' @returns (`Task`) The task to queue or start.
#' @noRd
create_task <- function(target, args, callback = NULL, error = NULL, delay = 0,
    profiles = TRUE, track_descendants = FALSE) {
    Task$new(
        target = target,
        args = args,
        callback = callback,
        error = error,
        delay = delay,
        profiles = profiles, track_descendants = track_descendants
    )
}

# Kill descendants while the worker still exists, so process ancestry is intact.
task_process_descendants <- function(process, previous = list()) {
    if (is.function(process$get_pid) && ps::ps_is_supported()) {
        children <- tryCatch(ps::ps_children(ps::ps_handle(process$get_pid()), recursive = TRUE),
            error = function(e) list())
        handles <- c(previous, children)
        if (length(handles)) {
            identities <- vapply(handles, function(handle) paste(ps::ps_pid(handle), ps::ps_create_time(handle)), character(1L))
            return(handles[!duplicated(identities)])
        }
    }
    previous
}

task_kill_descendants <- function(process, previous = list()) {
    # Environment-marker lookup alone can miss a descendant between fork and
    # exec. Also walk live PID ancestry before retiring the worker.
    children <- task_process_descendants(process, previous)
    task_kill_observed_children(children)
    if (is.function(process$kill_tree)) tryCatch(
        process$kill_tree(grace = 0, close_connections = FALSE), error = function(e) NULL)
    invisible(NULL)
}

task_kill_observed_children <- function(children) {
    for (child in rev(children)) tryCatch(ps::ps_kill(child), error = function(e) NULL)
    invisible(NULL)
}
