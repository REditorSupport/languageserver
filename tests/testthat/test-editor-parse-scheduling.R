skip_on_cran()

test_that("background parses leave an editor slot and cannot jump ahead by promotion", {
    manager <- TaskManager$new("parse", max_running_tasks = 3L, reserve_editor = TRUE)
    withr::defer(manager$stop())
    private <- manager$.__enclos_env__$private
    private$max_running_tasks <- 3L
    started <- character()
    job <- function(id, closed, delay = 0) {
        force(id)
        t <- new.env(parent = emptyenv())
        t$background_parse <- closed
        t$started_at <- proc.time()[[3L]]
        t$delay <- delay
        t$start <- function(...) started <<- c(started, id)
        t$kill <- function() NULL
        t
    }
    for (id in letters[1:4]) manager$add_task(id, job(id, TRUE))
    manager$promote("d")
    manager$run_tasks()
    expect_identical(started, c("d", "a"))
    expect_equal(manager$wait_timeout(1), 1)
    manager$add_task("open", job("open", FALSE, delay = 60))
    manager$promote("c")
    manager$run_tasks()
    expect_length(started, 2L)
    manager$promote("open")
    expect_equal(manager$wait_timeout(1), 0)
    manager$run_tasks()
    expect_identical(started, c("d", "a", "open"))
    expect_equal(manager$running_count(), 3L)
})

test_that("ready editor results are installed before a batch of disk results", {
    manager <- TaskManager$new("parse", reserve_editor = TRUE)
    withr::defer(manager$stop())
    running <- manager$.__enclos_env__$private$running_tasks
    delivered <- character()
    ready <- function(id, closed) {
        force(id)
        list(background_parse = closed, check = function() {
                delivered <<- c(delivered, id)
                TRUE
            }, timings = function() c(total = 0, queued = 0, running = 0))
    }
    for (id in c("disk1", "disk2", "edit")) running$set(id, ready(id, id != "edit"))
    manager$check_tasks(time_budget_ms = 0)
    expect_identical(delivered, "edit")
    expect_equal(manager$running_count(), 2L)
    manager$check_tasks(time_budget_ms = Inf)
    expect_identical(delivered, c("edit", "disk1", "disk2"))
})

test_that("direct polling drains ready callbacks and an interactive budget yields after a slow result", {
    for (budgeted in c(FALSE, TRUE)) {
        manager <- if (budgeted) TaskManager$new("interactive", callback_budget_ms = 5)
        else TaskManager$new("standalone")
        running <- manager$.__enclos_env__$private$running_tasks
        delivered <- 0L
        ready <- list(
            check = function() {
                if (delivered == 0L) Sys.sleep(0.025)
                delivered <<- delivered + 1L
                TRUE
            },
            timings = function() c(total = 0, queued = 0, running = 0)
        )
        running$set("first", ready)
        running$set("second", ready)
        manager$check_tasks()
        expect_identical(delivered, if (budgeted) 1L else 2L)
        manager$check_tasks()
        expect_identical(delivered, 2L)
        manager$stop()
    }
})

test_that("a completed, cancelled, or superseded disk parse is never requeued by preemption", {
    for (outcome in c("completed", "editor_cancelled", "disk_replaced")) {
        manager <- TaskManager$new("parse", max_running_tasks = 1L, cancellation_grace = 0.1, reserve_editor = TRUE)
        private <- manager$.__enclos_env__$private
        state <- new.env(parent = emptyenv())
        state$ready <- FALSE
        job <- function(closed) {
            t <- new.env(parent = emptyenv())
            t$background_parse <- closed
            t$delay <- 0
            t$started_at <- 0
            t$start <- function(...) NULL
            t$check <- function() state$ready
            t$discard <- function() NULL
            t$kill <- function() NULL
            t$timings <- function() c(total = 0, queued = 0, running = 0)
            t$retry_background_parse <- function() stop("Obsolete or finished parse must not be retried")
            t
        }
        disk <- job(TRUE)
        manager$add_task("disk", disk)
        manager$run_tasks()
        manager$add_task("editor", job(FALSE))
        manager$promote("editor")
        expect_false(is.null(private$editor_deadline))
        private$editor_deadline <- -Inf
        if (outcome == "completed") state$ready <- TRUE
        if (outcome == "editor_cancelled") manager$cancel("editor")
        if (outcome == "disk_replaced") {
            updated <- job(TRUE)
            manager$add_task("disk", updated)
            private$superseded_tasks$set("disk", -Inf)
        }
        manager$check_tasks()
        if (outcome == "editor_cancelled") expect_identical(manager$get_task("disk"), disk)
        else if (outcome == "disk_replaced") expect_identical(manager$get_task("disk"), updated)
        else expect_false(manager$has("disk"))
        manager$stop()
    }
})

test_that("a requested source displaces speculative disk work and keeps the editor slot", {
    for (workers in c(1L, 3L)) {
        manager <- TaskManager$new("parse", max_running_tasks = workers, cancellation_grace = 60, reserve_editor = TRUE)
        private <- manager$.__enclos_env__$private
        private$max_running_tasks <- workers
        disk_slots <- max(1L, workers - 1L)
        state <- new.env(parent = emptyenv())
        state$started <- state$retried <- state$finished <- character()
        job <- function(id, closed = TRUE) {
            force(id)
            task <- new.env(parent = emptyenv())
            task$background_parse <- closed
            task$started_at <- task$delay <- 0
            task$start <- function(...) state$started <- c(state$started, id)
            task$check <- function() id %in% state$finished
            task$kill <- function() NULL
            task$discard <- function() NULL
            task$timings <- function() c(total = 0, queued = 0, running = 0)
            task$retry_background_parse <- function() {
                state$retried <- c(state$retried, id)
                job(id)
            }
            task
        }
        for (i in seq_len(disk_slots)) {
            id <- paste0("scan", i)
            manager$add_task(id, job(id))
        }
        manager$run_tasks()
        expect_equal(manager$running_count(), disk_slots)
        manager$add_task("owner", job("owner"))
        manager$demand_source("owner", "first waiter", function() FALSE)
        manager$demand_source("owner", "live waiter", function() TRUE)
        private$editor_deadline <- -Inf
        manager$check_tasks(time_budget_ms = Inf)
        expect_length(state$retried, 1L)
        manager$add_task("edit", job("edit", FALSE))
        manager$run_tasks()
        expect_identical(state$started[[disk_slots + 1L]], "edit")
        expect_lte(manager$running_count(), workers)
        state$finished <- "edit"
        manager$check_tasks(time_budget_ms = Inf)
        manager$run_tasks()
        expect_true(private$running_tasks$has("owner"))
        expect_equal(manager$running_count(), disk_slots)

        manager$add_task("next", job("next"))
        manager$demand_source("next", "second owner", function() TRUE)
        private$editor_deadline <- -Inf
        manager$check_tasks(time_budget_ms = Inf)
        manager$run_tasks()
        expect_true(private$running_tasks$has("owner"))
        expect_identical(private$running_tasks$has("next"), workers > 1L)
        expect_false("owner" %in% state$retried)
        expect_equal(manager$running_count(), disk_slots)

        state$finished <- c("owner", "next", paste0("scan", seq_len(disk_slots)))
        for (i in seq_len(10L)) {
            if (!manager$has_work()) break
            manager$check_tasks(time_budget_ms = Inf)
            manager$run_tasks()
        }
        expect_false(manager$has_work())
        expect_equal(private$source_waiters$size(), 0L)
        manager$stop()
    }
})

test_that("cancelled or superseded owner demand does not evict a disk parse", {
    manager <- TaskManager$new("parse", max_running_tasks = 1L, cancellation_grace = 60, reserve_editor = TRUE)
    withr::defer(manager$stop())
    private <- manager$.__enclos_env__$private
    task <- function() {
        value <- new.env(parent = emptyenv())
        value$background_parse <- TRUE
        value$started_at <- value$delay <- 0
        value$start <- function(...) NULL
        value$check <- function() FALSE
        value$kill <- function() NULL
        value$retry_background_parse <- function() stop("No live client requires this slot")
        value
    }
    manager$add_task("scan", task())
    manager$run_tasks()
    manager$add_task("owner", task())
    state <- new.env(parent = emptyenv())
    state$needed <- FALSE
    manager$demand_source("owner", "cancelled", function() state$needed)
    private$editor_deadline <- -Inf
    manager$check_tasks()
    expect_true(private$running_tasks$has("scan"))
    expect_equal(private$source_waiters$size(), 0L)
    state$needed <- TRUE
    manager$demand_source("owner", "old source", function() state$needed)
    manager$add_task("owner", task())
    private$editor_deadline <- -Inf
    manager$check_tasks()
    expect_true(private$running_tasks$has("scan"))
    expect_equal(private$source_waiters$size(), 0L)
})

# Each check advances simulated work by one unit. A killed task can be
# reaped, but only a completed generation may install a result.
fairness_parse_fixture <- function(workers) {
    manager <- TaskManager$new("parse", max_running_tasks = workers, reserve_editor = TRUE,
        process_recent_first = TRUE, cancellation_grace = 60)
    private <- manager$.__enclos_env__$private
    private$max_running_tasks <- workers
    state <- new.env(parent = emptyenv())
    state$started <- state$finished <- state$retried <- character()
    job <- function(id, units, closed, submitted) {
        force(id)
        force(units)
        force(submitted)
        task <- new.env(parent = emptyenv())
        task$background_parse <- closed
        task$started_at <- submitted
        task$delay <- 0
        task$remaining <- units
        task$retired <- FALSE
        task$start <- function(...) state$started <- c(state$started, id)
        task$check <- function() {
            if (task$retired) return(TRUE)
            task$remaining <- task$remaining - 1L
            if (task$remaining > 0L) return(FALSE)
            state$finished <- c(state$finished, id)
            TRUE
        }
        task$kill <- function() {
            task$retired <- TRUE
            NULL
        }
        task$discard <- function() task$retired <- TRUE
        task$timings <- function() c(total = 0, queued = 0, running = 0)
        task$retry_background_parse <- function() {
            state$retried <- c(state$retried, id)
            job(id, units, TRUE, 0)
        }
        task
    }
    list(manager = manager, private = private, state = state, job = job)
}

test_that("continuous ready editor work leaves bounded turns for disk execution and callbacks", {
    for (workers in c(1L, 3L)) {
        f <- fairness_parse_fixture(workers)
        m <- f$manager
        m$add_task("disk", f$job("disk", 3L, TRUE, -1))
        for (tick in seq_len(64L)) {
            for (lane in seq_len(workers)) {
                id <- paste("edit", tick, lane, sep = "-")
                m$add_task(id, f$job(id, 1L, FALSE, 0))
                m$promote(id)
            }
            m$run_tasks()
            expect_lte(m$running_count(), workers)
            if (!is.null(f$private$editor_deadline)) f$private$editor_deadline <- -Inf
            m$check_tasks(time_budget_ms = 0)
            if ("disk" %in% f$state$finished) break
        }
        expect_true(startsWith(f$state$started[[1L]], "edit-"))
        expect_true("disk" %in% f$state$finished)
        expect_identical(sum(f$state$finished == "disk"), 1L)
        expect_lte(match("disk", f$state$started), 8L + workers)
        expect_true(any(startsWith(f$state$finished, "edit-")))
        m$stop()
    }
})

test_that("a continuous stream of demanded owners cannot keep restarting an old disk generation", {
    for (workers in c(1L, 3L)) {
        f <- fairness_parse_fixture(workers)
        m <- f$manager
        disk <- paste0("scan", seq_len(max(1L, workers - 1L)))
        for (i in seq_along(disk)) m$add_task(disk[[i]], f$job(disk[[i]], 4L, TRUE, -10 + i))
        m$run_tasks()
        for (tick in seq_len(80L)) {
            id <- paste0("owner", tick)
            m$add_task(id, f$job(id, 1L, TRUE, 0))
            m$demand_source(id, id, function() TRUE)
            if (!is.null(f$private$editor_deadline)) f$private$editor_deadline <- -Inf
            m$check_tasks(time_budget_ms = 0)
            m$run_tasks()
            expect_lte(m$running_count(), max(1L, workers - 1L))
            if (all(disk %in% f$state$finished)) break
        }
        expect_true(all(disk %in% f$state$finished))
        expect_true(any(startsWith(f$state$finished, "owner")))
        expect_true(length(f$state$retried) > 0L)
        expect_identical(anyDuplicated(f$state$retried), 0L)
        expect_identical(anyDuplicated(f$state$finished), 0L)
        m$stop()
    }
})
