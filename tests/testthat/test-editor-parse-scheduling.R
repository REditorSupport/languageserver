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
