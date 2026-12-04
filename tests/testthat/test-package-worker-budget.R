test_that("ordinary package work shares idle capacity across both schedulers", {
    pool <- function() {
        manager <- new.env(parent = emptyenv())
        class(manager) <- "SharedTaskManager"
        manager$running <- 0L
        manager$queued <- 8L
        manager$work_counts <- function() c(queued = manager$queued, running = manager$running)
        manager$has_work <- function() manager$queued + manager$running > 0L
        manager$run_tasks <- function(background_limit) {
            n <- min(manager$queued, max(0, background_limit - manager$running))
            manager$running <- manager$running + n
            manager$queued <- manager$queued - n
        }
        manager
    }
    resolve <- pool()
    members <- pool()
    next_members <- run_package_workers(resolve, members, TRUE, 1L, FALSE)
    expect_equal(c(resolve$running, members$running), c(1L, 0L))
    expect_true(next_members)
    resolve$running <- 0L
    next_members <- run_package_workers(resolve, members, TRUE, 1L, next_members)
    expect_equal(c(resolve$running, members$running), c(0L, 1L))
    expect_false(next_members)
    run_package_workers(resolve, members, FALSE, 0, next_members)
    expect_equal(c(resolve$running, members$running), c(0L, 1L))
    run_package_workers(resolve, members, TRUE, 4L, next_members)
    expect_equal(c(resolve$running, members$running), c(2L, 1L))
})

test_that("admission reserves CPU for input and accounts for available RAM", {
    gib <- 1024^3
    expect_equal(metadata_worker_budget(4L, 1.9 * gib), c(cpu = 3, memory = 1))
    expect_equal(metadata_worker_budget(1L, 3 * gib), c(cpu = 1, memory = 2))
    expect_equal(metadata_worker_budget(8L, 5 * gib), c(cpu = 7, memory = Inf))
    expect_equal(metadata_worker_budget(NA_integer_, NULL), c(cpu = Inf, memory = Inf))
})
