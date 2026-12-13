for (covr in c("false", "true")) {
    withr::with_envvar(list(R_COVR = covr), {
        test_that(paste("Task creation works", covr), {
            task <- create_task(function() 1 + 1, list())
            expect_s3_class(task, "Task")
        })

        test_that(paste("TaskManager runs task without session", covr), {
            # Starts subprocesses; too slow and timing-sensitive for CRAN machines.
            skip_on_cran()
            tm <- TaskManager$new("test1", use_session = FALSE)

            result <- NULL
            cb <- function(res) {
                result <<- res
            }

            task <- create_task(function(x) x + 1, list(x = 1), callback = cb)
            tm$add_task("t1", task)

            tm$run_tasks()

            # Wait for the task to finish
            for (i in 1:10) {
                Sys.sleep(0.5)
                tm$check_tasks()
                if (!is.null(result)) break
            }

            expect_equal(result, 2)
            tm$stop()
        })

        test_that(paste("TaskManager runs task with session", covr), {
            # Starts subprocesses; too slow and timing-sensitive for CRAN machines.
            skip_on_cran()
            tm <- TaskManager$new("test2", use_session = TRUE)

            result <- NULL
            cb <- function(res) {
                result <<- res
            }

            task <- create_task(function(x) x + 1, list(x = 1), callback = cb)
            tm$add_task("t1", task)

            # Sessions take time to start, so we might need multiple iterations
            for (i in 1:15) {
                tm$run_tasks()
                Sys.sleep(0.5)
                tm$check_tasks()
                if (!is.null(result)) break
            }

            expect_equal(result, 2)
            tm$stop()
        })

        test_that(paste("Task handles errors with session", covr), {
            # Starts subprocesses; too slow and timing-sensitive for CRAN machines.
            skip_on_cran()
            tm <- TaskManager$new("test3", use_session = TRUE)

            err_res <- NULL
            err_cb <- function(e) {
                err_res <<- e
            }

            task <- create_task(function() stop("test error"), list(), error = err_cb)
            tm$add_task("t2", task)

            for (i in 1:15) {
                tm$run_tasks()
                Sys.sleep(0.5)
                tm$check_tasks()
                if (!is.null(err_res)) break
            }

            expect_true(inherits(err_res, "error"))
            expect_match(err_res$parent$message, "test error")
            tm$stop()
        })

        test_that(paste("Task handles errors without session", covr), {
            # Starts subprocesses; too slow and timing-sensitive for CRAN machines.
            skip_on_cran()
            tm <- TaskManager$new("test4", use_session = FALSE)

            err_res <- NULL
            err_cb <- function(e) {
                err_res <<- e
            }

            task <- create_task(function() stop("test error"), list(), error = err_cb)
            tm$add_task("t2", task)

            tm$run_tasks()

            for (i in 1:10) {
                Sys.sleep(0.5)
                tm$check_tasks()
                if (!is.null(err_res)) break
            }

            expect_true(inherits(err_res, "error"))
            expect_match(err_res$parent$message, "test error")
            tm$stop()
        })
    })
}

test_that("TaskManager prunes idle sessions", {
    skip_on_cran()

    # Initialize TaskManager with a short timeout
    tm <- TaskManager$new(
        "test", use_session = TRUE, session_idle_timeout = 2,
        min_idle_sessions = 0)

    # Create a dummy task
    task <- create_task(function() 1, list())
    tm$add_task("1", task)

    # Run the task
    tm$run_tasks()

    # Wait for task completion
    start_time <- Sys.time()
    while (length(tm$.__enclos_env__$private$running_tasks$keys()) > 0 ||
        length(tm$.__enclos_env__$private$pending_tasks$keys()) > 0) {
        tm$check_tasks()
        tm$run_tasks()
        if (Sys.time() - start_time > 10) stop("Task timed out")
        Sys.sleep(0.1)
    }

    # Verify session is idle
    sessions <- tm$.__enclos_env__$private$sessions
    expect_length(sessions, 1)
    expect_equal(sessions[[1]]$get_state(), "idle")

    # Wait for timeout
    Sys.sleep(5)

    # Trigger pruning
    tm$check_tasks()

    # Verify session is removed
    sessions <- tm$.__enclos_env__$private$sessions
    expect_length(sessions, 0)

    tm$stop()
})

test_that("TaskManager refreshes pending task recency", {
    tm <- TaskManager$new(
        "recency", process_recent_first = TRUE,
        max_running_tasks = 1L, cpu_load = 1
    )
    tm$add_task("first", create_task(function() 1, list(), delay = 60))
    tm$add_task("second", create_task(function() 2, list(), delay = 60))
    tm$add_task("first", create_task(function() 3, list(), delay = 60))

    keys <- tm$.__enclos_env__$private$pending_tasks$keys()
    expect_equal(unlist(keys), c("second", "first"))
    tm$stop()
})

test_that("Task cancellation retires its persistent session", {
    withr::local_envvar(R_COVR = "false")
    state <- "idle"
    killed <- FALSE
    interrupted <- FALSE
    session <- list(
        call = function(...) state <<- "busy",
        get_state = function() state,
        read = function() NULL,
        kill = function(grace, close_connections) {
            expect_equal(grace, 0)
            expect_false(close_connections)
            killed <<- TRUE
            state <<- "finished"
        },
        interrupt = function() interrupted <<- TRUE
    )
    task <- create_task(function() NULL, list())

    task$start(session)
    task$kill()

    expect_true(killed)
    expect_false(interrupted)
})

test_that("TaskManager removes a cancelled session from the pool", {
    withr::local_envvar(R_COVR = "false")
    state <- "idle"
    session <- list(
        call = function(...) state <<- "busy",
        get_state = function() state,
        read = function() {
            if (state != "busy") return(NULL)
            state <<- "idle"
            list(code = 200L, error = NULL, result = NULL)
        },
        kill = function(...) NULL,
        close = function(...) NULL
    )
    tm <- TaskManager$new(
        "cancelled session", use_session = TRUE, min_idle_sessions = 0,
        max_running_tasks = 1L, cpu_load = 1
    )
    private <- tm$.__enclos_env__$private
    private$sessions <- list(session)
    tm$add_task("doc", create_task(function() NULL, list()))
    tm$run_tasks()

    tm$add_task("doc", create_task(function() NULL, list()))
    tm$check_tasks()

    expect_equal(state, "idle")
    expect_length(private$sessions, 0L)
    expect_true(private$pending_tasks$has("doc"))
    tm$stop()
})

test_that("TaskManager handles errors while dispatching to a session", {
    withr::local_envvar(R_COVR = "false")
    killed <- FALSE
    session <- list(
        call = function(...) stop("broken pipe"),
        get_state = function() "idle",
        read = function() NULL,
        kill = function(...) killed <<- TRUE,
        close = function(...) NULL
    )
    tm <- TaskManager$new(
        "dispatch error", use_session = TRUE, min_idle_sessions = 0,
        max_running_tasks = 1L, cpu_load = 1
    )
    private <- tm$.__enclos_env__$private
    private$sessions <- list(session)
    task_error <- NULL
    tm$add_task("doc", create_task(
        function() NULL, list(),
        error = function(e) task_error <<- e
    ))

    expect_silent(tm$run_tasks())

    expect_match(conditionMessage(task_error), "broken pipe")
    expect_true(killed)
    expect_length(private$sessions, 0L)
    expect_false(private$running_tasks$has("doc"))
    tm$stop()
})

test_that("TaskManager does not overprovision while a session starts", {
    tm <- TaskManager$new(
        "starting", use_session = TRUE, min_idle_sessions = 0,
        max_running_tasks = 4L, cpu_load = 1
    )
    private <- tm$.__enclos_env__$private
    fake_state <- "starting"
    private$sessions <- list(list(
        get_state = function() fake_state,
        read = function() NULL,
        close = function(...) NULL
    ))

    tm$add_task("doc", create_task(function() 1, list()))
    for (i in 1:3) tm$run_tasks()

    expect_length(private$sessions, 1L)
    expect_true(private$pending_tasks$has("doc"))
    fake_state <- "idle"
    tm$stop()
})

test_that("TaskManager supersedes a running task even at capacity", {
    skip_on_cran()
    tm <- TaskManager$new(
        "supersede", use_session = TRUE,
        max_running_tasks = 1L, cpu_load = 1
    )
    old_result <- NULL
    new_result <- NULL
    tm$add_task("doc", create_task(
        function() {
            Sys.sleep(0.5)
            "old"
        }, list(),
        callback = function(value) old_result <<- value
    ))
    for (i in 1:100) {
        tm$run_tasks()
        tm$check_tasks()
        if (tm$.__enclos_env__$private$running_tasks$has("doc")) break
        Sys.sleep(0.02)
    }

    tm$add_task("doc", create_task(
        function() "new", list(),
        callback = function(value) new_result <<- value
    ))
    expect_false(tm$.__enclos_env__$private$running_tasks$has("doc"))

    for (i in 1:200) {
        tm$check_tasks()
        tm$run_tasks()
        if (!is.null(new_result)) break
        Sys.sleep(0.02)
    }
    expect_null(old_result)
    expect_equal(new_result, "new")
    tm$stop()
})

test_that("TaskManager cleans up after a completion callback fails", {
    withr::local_envvar(R_COVR = "false")
    state <- "idle"
    session <- list(
        call = function(...) state <<- "busy",
        get_state = function() state,
        read = function() {
            if (state != "busy") return(NULL)
            state <<- "idle"
            list(code = 200L, error = NULL, result = 1L)
        },
        kill = function(...) state <<- "finished",
        close = function(...) NULL
    )
    tm <- TaskManager$new(
        "callback failure", use_session = TRUE, min_idle_sessions = 0,
        max_running_tasks = 1L, cpu_load = 1
    )
    private <- tm$.__enclos_env__$private
    private$sessions <- list(session)
    tm$add_task("doc", create_task(
        function() 1L, list(),
        callback = function(value) stop("callback failed")
    ))
    tm$run_tasks()

    expect_error(tm$check_tasks(), NA)

    expect_false(private$running_tasks$has("doc"))
    expect_equal(state, "idle")
    tm$stop()
})

test_that("TaskManager retires a session when polling fails", {
    withr::local_envvar(R_COVR = "false")
    state <- "idle"
    killed <- FALSE
    session <- list(
        call = function(...) state <<- "busy",
        get_state = function() state,
        read = function() stop("broken read pipe"),
        kill = function(...) {
            killed <<- TRUE
            state <<- "finished"
        },
        close = function(...) NULL
    )
    tm <- TaskManager$new(
        "poll failure", use_session = TRUE, min_idle_sessions = 0,
        max_running_tasks = 1L, cpu_load = 1
    )
    private <- tm$.__enclos_env__$private
    private$sessions <- list(session)
    task_error <- NULL
    tm$add_task("doc", create_task(
        function() NULL, list(),
        error = function(e) task_error <<- e
    ))
    tm$run_tasks()

    invisible(capture.output(tm$check_tasks(), type = "message"))

    expect_match(conditionMessage(task_error), "broken read pipe")
    expect_true(killed)
    expect_false(private$running_tasks$has("doc"))
    expect_length(private$sessions, 0L)
    tm$stop()
})

test_that("TaskManager provisions sessions for queued demand", {
    withr::local_envvar(R_COVR = "false")
    tm <- TaskManager$new(
        "queued demand", use_session = TRUE, min_idle_sessions = 0,
        max_running_tasks = 4L, cpu_load = 1
    )
    private <- tm$.__enclos_env__$private
    unlockBinding("max_running_tasks", private)
    private$max_running_tasks <- 3L
    lockBinding("max_running_tasks", private)
    demand <- 3L

    unlockBinding("create_session", private)
    private$create_session <- function() {
        session <- list(
            get_state = function() "starting",
            read = function() NULL,
            kill = function(...) NULL,
            close = function(...) NULL
        )
        private$sessions <- append(private$sessions, list(session))
        session
    }
    lockBinding("create_session", private)

    for (i in seq_len(demand)) {
        tm$add_task(as.character(i), create_task(function() NULL, list()))
    }
    tm$run_tasks()

    expect_length(private$sessions, demand)
    expect_equal(private$pending_tasks$size(), demand)
    tm$stop()
})

test_that("TaskManager dispatches the most recent eligible task first", {
    withr::local_envvar(R_COVR = "false")
    state <- "idle"
    idle_session <- list(
        call = function(...) state <<- "busy",
        get_state = function() state,
        read = function() NULL,
        kill = function(...) state <<- "finished",
        close = function(...) NULL
    )
    starting_session <- function() {
        list(
            get_state = function() "starting",
            read = function() NULL,
            kill = function(...) NULL,
            close = function(...) NULL
        )
    }
    tm <- TaskManager$new(
        "dispatch recency", use_session = TRUE, process_recent_first = TRUE,
        min_idle_sessions = 0, max_running_tasks = 4L, cpu_load = 1
    )
    private <- tm$.__enclos_env__$private
    unlockBinding("max_running_tasks", private)
    private$max_running_tasks <- 3L
    lockBinding("max_running_tasks", private)
    capacity <- private$max_running_tasks
    private$sessions <- c(
        list(idle_session),
        replicate(max(capacity - 1L, 0L), starting_session(), simplify = FALSE)
    )
    ids <- paste0("task-", seq_len(capacity + 2L))
    for (id in ids) {
        tm$add_task(id, create_task(function() NULL, list()))
    }

    tm$run_tasks()

    expect_equal(unlist(private$running_tasks$keys()), tail(ids, 1L))
    tm$stop()
})

test_that("TaskManager shutdown is best-effort and idempotent", {
    withr::local_envvar(R_COVR = "false")
    second_closed <- FALSE
    tm <- TaskManager$new(
        "shutdown", use_session = TRUE, min_idle_sessions = 0,
        max_running_tasks = 2L, cpu_load = 1
    )
    private <- tm$.__enclos_env__$private
    private$sessions <- list(
        list(close = function(...) stop("close failed")),
        list(close = function(...) second_closed <<- TRUE)
    )
    tm$add_task("pending", create_task(function() NULL, list(), delay = 60))

    invisible(capture.output(tm$stop(), type = "message"))

    expect_true(second_closed)
    expect_length(private$sessions, 0L)
    expect_false(tm$has_work())
    expect_error(tm$stop(), NA)
    tm$add_task("after-stop", create_task(function() NULL, list()))
    tm$run_tasks()
    expect_false(tm$has_work())
})

test_that("a background limit reserves slots for promoted work until indexing settles", {
    manager <- TaskManager$new("background metadata", use_session = FALSE)
    scheduler <- manager$.__enclos_env__$private
    scheduler$max_running_tasks <- 3L
    started <- character()
    task <- function(id) {
        force(id)
        job <- new.env(parent = emptyenv())
        job$delay <- 0
        job$started_at <- 0
        job$start <- function(...) started <<- c(started, id)
        job
    }
    for (id in c("first", "next", "foreground", "last")) manager$add_task(id, task(id))
    manager$run_tasks(background_limit = 1L)
    expect_identical(started, "first")
    expect_equal(manager$wait_timeout(0.1), 0.1)
    manager$promote("foreground")
    expect_equal(manager$wait_timeout(0.1), 0)
    manager$run_tasks(background_limit = 1L)
    expect_identical(started, c("first", "foreground"))
    expect_equal(manager$wait_timeout(0.1), 0.1)
    manager$run_tasks()
    expect_identical(started, c("first", "foreground", "next"))
    # The normal CPU-dependent maximum still bounds all work.
    manager$promote("last")
    expect_equal(manager$wait_timeout(0.1), 0.1)
    manager$run_tasks()
    expect_length(started, 3L)
})

test_that("member worker capacity requires available memory and CPU headroom", {
    threshold <- 4 * 1024^3
    cap <- function(bytes) member_worker_limit(function() list(total = 32 * 1024^3, avail = bytes))
    expect_identical(cap(threshold - 1), 2L)
    expect_identical(cap(threshold), 3L)
    for (missing in list(NULL, NA_real_, Inf)) expect_identical(cap(missing), 2L)
    expect_identical(member_worker_limit(function() stop("unavailable")), 2L)

    testthat::local_mocked_bindings(detectCores = function(...) 4L, .package = "parallel")
    manager <- TaskManager$new("members", cpu_load = 0.25, max_running_tasks = cap(threshold))
    withr::defer(manager$stop())
    expect_equal(manager$.__enclos_env__$private$max_running_tasks, 1L)
})
