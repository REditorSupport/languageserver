# Share isolated workers across equivalent requests while retaining document
# subscriptions. The scheduler still starts a fresh process for each unique job.
SharedTaskManager <- R6::R6Class("SharedTaskManager",
    private = list(
        scheduler = NULL,
        entries = NULL,
        # Refreshes waiting for their predecessor to finish before scheduling.
        successors = NULL,
        # Running workers made obsolete by a refresh of an equivalent request.
        refreshed_peers = list(),
        aliases = NULL,
        cache = NULL,
        cache_ttl = NULL,
        serialize_cache = FALSE,
        serial = 0L,
        stopping = FALSE,
        valid = function(alias) {
            identical(private$aliases$get(alias$id, NULL), alias) &&
                isTRUE(tryCatch(alias$task$sharing$valid(), error = function(e) FALSE))
        },
        current = function(task) {
            validator <- task$sharing$current
            !is.function(validator) || isTRUE(tryCatch(validator(), error = function(e) FALSE))
        },
        completed_key = function(sharing) {
            if (is.null(sharing$cache_key)) sharing$key else sharing$cache_key
        },
        invalidate_completed = function(key, cache_key) {
            private$cache$remove(cache_key)
            # A save also invalidates equivalent results from workers already
            # running with different explicit namespace requests.
            for (other in private$entries$values()) {
                if (!identical(other$key, key) && !is.null(other$worker$execution_started_at) &&
                        identical(private$completed_key(other$worker$sharing), cache_key)) {
                    other$refresh_requested <- TRUE
                    private$refreshed_peers[[other$id]] <- other
                }
            }
            invisible(NULL)
        },
        log_error = function(e) {
            tryCatch(logger$info("shared task callback error: ", e), error = function(e) NULL)
            invisible(NULL)
        },
        remove_alias = function(alias) {
            if (identical(private$aliases$get(alias$id, NULL), alias)) {
                private$aliases$remove(alias$id)
            }
            if (identical(alias$entry$subscribers$get(alias$id, NULL), alias)) {
                alias$entry$subscribers$remove(alias$id)
            }
            invisible(NULL)
        },
        #' @param task (`Task`) Worker whose result will be shared among subscribers for `key`.
        new_entry = function(key, task, predecessor = NULL) {
            entry <- new.env(parent = emptyenv())
            entry$key <- key
            private$serial <- private$serial + 1L
            entry$id <- paste0("\001shared-", private$serial)
            entry$worker <- task
            entry$subscribers <- collections::ordered_dict()
            entry$finished <- FALSE
            entry$scheduled <- FALSE
            entry$refresh_requested <- FALSE
            entry$predecessor <- predecessor
            entry$delay <- task$delay
            entry
        },
        enqueue = function(entry) {
            sharing <- entry$worker$sharing
            sharing$complete <- function(value) private$finish(entry, value)
            sharing$fail <- function(error) private$finish(entry, error, failed = TRUE)
            entry$worker$delay <- min(entry$worker$delay, entry$delay)
            entry$scheduled <- TRUE
            private$scheduler$add_task(entry$id, entry$worker)
            invisible(NULL)
        },
        launch_successor = function(entry) {
            successor <- private$successors$pop(entry$id, NULL)
            if (is.null(successor)) return(invisible(NULL))
            successor$predecessor <- NULL
            if (private$stopping || !successor$subscribers$size()) return(invisible(NULL))
            aliases <- successor$subscribers$values()
            live <- Filter(private$valid, aliases)
            refreshed <- Filter(function(alias) isTRUE(alias$task$sharing$refresh), live)
            candidates <- if (length(refreshed)) refreshed else live
            if (length(candidates)) successor$worker <- utils::tail(candidates, 1L)[[1L]]$task
            # The latest live refresh captures the worker inputs. An install or
            # library change while it waited requires regenerated descriptors.
            if (!length(candidates) || !private$current(successor$worker)) {
                successor$finished <- TRUE
                for (alias in aliases) private$deliver(alias, NULL, context_current = FALSE)
                return(invisible(NULL))
            }
            private$entries$set(successor$key, successor)
            private$enqueue(successor)
            invisible(NULL)
        },
        retire = function(entry) {
            entry$finished <- TRUE
            private$refreshed_peers[[entry$id]] <- NULL
            if (identical(private$entries$get(entry$key, NULL), entry)) {
                private$entries$remove(entry$key)
            }
            if (isTRUE(entry$scheduled)) private$scheduler$cancel(entry$id)
            predecessor <- entry$predecessor
            if (!is.null(predecessor) && identical(private$successors$get(predecessor$id, NULL), entry)) {
                private$successors$remove(predecessor$id)
                if (!predecessor$subscribers$size() && !isTRUE(predecessor$finished)) {
                    private$retire(predecessor)
                }
            }
            invisible(NULL)
        },
        deliver = function(alias, value, failed = FALSE, context_current = TRUE, cached = FALSE, retry = FALSE) {
            # Member callbacks inspect their active task context. Keep the alias
            # visible throughout delivery, including synchronous cache hits.
            obsolete <- FALSE
            on.exit({
                owned <- identical(private$aliases$get(alias$id, NULL), alias)
                private$remove_alias(alias)
                invalidated <- alias$task$sharing$invalidated
                if (retry && context_current && is.function(alias$task$sharing$retry)) {
                    invalidated <- alias$task$sharing$retry
                }
                if (obsolete && owned && !private$stopping && is.function(invalidated)) {
                    tryCatch(invalidated(), error = private$log_error)
                }
                settled <- alias$task$sharing$settled
                if (is.function(settled)) tryCatch(settled(), error = private$log_error)
            }, add = TRUE)
            if (retry || !context_current || !private$valid(alias)) {
                obsolete <- TRUE
                return(invisible(NULL))
            }
            handler <- if (failed) alias$task$sharing$error else alias$task$sharing$callback
            if (is.function(handler)) tryCatch({
                if (cached && is.function(alias$task$sharing$cached)) value <- alias$task$sharing$cached(value)
                handler(value)
            }, error = private$log_error)
            invisible(NULL)
        },
        finish = function(entry, value, failed = FALSE) {
            if (isTRUE(entry$finished)) return(invisible(NULL))
            entry$finished <- TRUE
            private$refreshed_peers[[entry$id]] <- NULL
            if (identical(private$entries$get(entry$key, NULL), entry)) {
                private$entries$remove(entry$key)
            }
            aliases <- entry$subscribers$values()
            # Package installation validation is common to every subscriber.
            # Avoid repeating its filesystem work for a virtual-document burst.
            context_current <- private$current(entry$worker)
            valid <- if (context_current) Filter(private$valid, aliases) else list()
            fresh <- !failed && !isTRUE(entry$refresh_requested) && length(valid) > 0L && !private$stopping
            if (fresh && length(private$refreshed_peers)) {
                cache_key <- private$completed_key(entry$worker$sharing)
                # A partial result can supersede earlier catalogs even if the
                # next document needs a new worker. Failed attachments can
                # make explicit namespace requests differ; retry those exactly.
                can_replace <- entry$worker$sharing$can_replace
                equivalent <- !is.function(can_replace) || isTRUE(tryCatch(can_replace(value), error = function(e) FALSE))
                replacement <- if (equivalent) list(value = value) else list(retry = TRUE)
                for (peer in private$refreshed_peers) {
                    if (identical(private$completed_key(peer$worker$sharing), cache_key)) {
                        peer$replacement <- replacement
                    }
                }
            }
            cacheable <- fresh && all(vapply(valid, function(alias) {
                isTRUE(tryCatch(alias$task$sharing$cacheable(value), error = function(e) FALSE))
            }, logical(1L)))
            if (cacheable && !private$stopping) {
                # Reentrant requests from callbacks can use this result or queue
                # an explicitly refreshed successor without joining finished work.
                # Package snapshots contain many small syntax objects. Their
                # serialized size permits several import contexts in the same
                # byte budget. Subscribers of the worker share its live value.
                tryCatch({
                    stored <- if (private$serialize_cache) serialize(value, NULL, xdr = FALSE) else value
                    private$cache$set(private$completed_key(entry$worker$sharing),
                        list(value = stored, time = proc.time()[[3L]]))
                }, error = private$log_error)
            }
            private$launch_successor(entry)
            replaced <- !is.null(entry$replacement)
            if (replaced) value <- entry$replacement$value
            for (alias in aliases) private$deliver(alias, value, failed && !replaced, context_current,
                cached = replaced, retry = isTRUE(entry$replacement$retry))
            invisible(NULL)
        },
        synchronize = function() {
            for (alias in private$aliases$values()) {
                alias$task$execution_started_at <- alias$entry$worker$execution_started_at
            }
            invisible(NULL)
        },
        subscribe = function(id, task, entry) {
            alias <- new.env(parent = emptyenv())
            alias$id <- id
            alias$task <- task
            alias$entry <- entry
            previous <- private$aliases$get(id, NULL)
            if (!is.null(previous) && (identical(previous$entry, entry) ||
                        identical(previous$entry, entry$predecessor))) {
                # Replacing the only subscriber must not kill equivalent work.
                # A forced subscriber also keeps its predecessor alive until
                # the coalesced successor can use the latest refresh inputs.
                private$remove_alias(previous)
            } else {
                self$cancel(id)
            }
            private$aliases$set(id, alias)
            entry$subscribers$set(id, alias)
            entry$delay <- min(entry$delay, task$delay)
            task$execution_started_at <- entry$worker$execution_started_at
            alias
        }
    ),
    public = list(
        initialize = function(name, ..., max_cache_bytes = 32 * 1024^2,
            max_cache_entries = 32L, cache_ttl = 60, serialize_cache = FALSE) {
            private$scheduler <- TaskManager$new(name, ...)
            private$entries <- collections::dict()
            private$successors <- collections::dict()
            private$aliases <- collections::dict()
            private$cache <- ByteLruCache$new(max_cache_bytes, max_cache_entries)
            private$cache_ttl <- max(as.numeric(cache_ttl), 0)
            private$serialize_cache <- isTRUE(serialize_cache)
        },
        #' @param task (`Task | NULL`) Work requested by this subscriber. Passing
        #'   `NULL` cancels its previous request for `id`.
        add_task = function(id, task) {
            if (private$stopping) return(invisible(NULL))
            sharing <- if (is.null(task)) NULL else task$sharing
            if (!is.environment(sharing) || !is.character(sharing$key) ||
                    length(sharing$key) != 1L || is.na(sharing$key) || !nzchar(sharing$key)) {
                self$cancel(id)
                private$scheduler$add_task(id, task)
                return(invisible(NULL))
            }
            key <- sharing$key
            cache_key <- private$completed_key(sharing)
            if (isTRUE(sharing$refresh)) private$invalidate_completed(key, cache_key)
            cached <- private$cache$get(cache_key)
            if (!is.null(cached) && proc.time()[[3L]] - cached$time > private$cache_ttl) {
                private$cache$remove(cache_key)
                cached <- NULL
            }
            if (!is.null(cached)) {
                entry <- private$new_entry(key, task)
                entry$finished <- TRUE
                alias <- private$subscribe(id, task, entry)
                private$deliver(alias, if (private$serialize_cache) unserialize(cached$value) else cached$value,
                    context_current = private$current(task), cached = TRUE)
                return(invisible(NULL))
            }
            entry <- private$entries$get(key, NULL)
            if (!is.null(entry)) {
                if (!is.null(entry$worker$execution_started_at) &&
                        (isTRUE(sharing$refresh) || isTRUE(entry$refresh_requested))) {
                    entry$refresh_requested <- TRUE
                    successor <- private$successors$get(entry$id, NULL)
                    if (is.null(successor)) {
                        successor <- private$new_entry(key, task, predecessor = entry)
                        private$successors$set(entry$id, successor)
                    }
                    entry <- successor
                }
                private$subscribe(id, task, entry)
                if (task$delay < entry$worker$delay) {
                    entry$delay <- 0
                    entry$worker$delay <- 0
                    if (isTRUE(entry$scheduled)) private$scheduler$promote(entry$id)
                }
                return(invisible(NULL))
            }
            entry <- private$new_entry(key, task)
            private$subscribe(id, task, entry)
            private$entries$set(key, entry)
            private$enqueue(entry)
            invisible(NULL)
        },
        #' @returns (`Task | NULL`) The subscriber's task, or `NULL` if it has no pending or running work.
        get_task = function(id) {
            alias <- private$aliases$get(id, NULL)
            if (is.null(alias)) return(private$scheduler$get_task(id))
            alias$task$execution_started_at <- alias$entry$worker$execution_started_at
            alias$task
        },
        has = function(id) {
            private$aliases$has(id) || private$scheduler$has(id)
        },
        promote = function(id, refresh = FALSE) {
            alias <- private$aliases$get(id, NULL)
            if (is.null(alias)) private$scheduler$promote(id)
            else if (!isTRUE(alias$entry$finished)) {
                if (refresh) private$invalidate_completed(alias$entry$key, private$completed_key(alias$task$sharing))
                alias$entry$delay <- 0
                alias$entry$worker$delay <- 0
                if (isTRUE(alias$entry$scheduled)) private$scheduler$promote(alias$entry$id)
            }
            invisible(NULL)
        },
        cancel = function(id) {
            alias <- private$aliases$get(id, NULL)
            if (is.null(alias)) {
                private$scheduler$cancel(id)
                return(invisible(NULL))
            }
            entry <- alias$entry
            private$remove_alias(alias)
            if (!entry$subscribers$size() && !isTRUE(entry$finished)) {
                successor <- private$successors$get(entry$id, NULL)
                if (is.null(successor) || !successor$subscribers$size()) {
                    private$retire(entry)
                }
            }
            invisible(NULL)
        },
        run_tasks = function(background_limit = Inf) {
            private$scheduler$run_tasks(background_limit)
            private$synchronize()
            invisible(NULL)
        },
        check_tasks = function() {
            private$scheduler$check_tasks()
            private$synchronize()
            invisible(NULL)
        },
        wait_timeout = function(max_timeout = 0.01) {
            private$scheduler$wait_timeout(max_timeout)
        },
        has_work = function() private$scheduler$has_work(),
        running_count = function() private$scheduler$running_count(),
        work_counts = function() {
            counts <- private$scheduler$work_counts()
            counts[["queued"]] <- counts[["queued"]] + private$successors$size()
            counts
        },
        stop = function() {
            if (private$stopping) return(invisible(NULL))
            private$stopping <- TRUE
            private$aliases$clear()
            private$entries$clear()
            private$successors$clear()
            private$refreshed_peers <- list()
            private$cache$clear()
            private$scheduler$stop()
            invisible(NULL)
        }
    )
)
