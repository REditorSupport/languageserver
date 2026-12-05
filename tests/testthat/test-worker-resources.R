resource_fixture <- function(groups, mounts, status = character()) {
    root <- withr::local_tempdir(.local_envir = parent.frame())
    # Linux mountinfo uses slash-rooted paths. On Windows these resolve from
    # the current drive, which can differ between the checkout and tempdir().
    if (.Platform$OS.type == "windows") withr::local_dir(root, .local_envir = parent.frame())
    proc <- file.path(root, "proc")
    dir.create(file.path(proc, "self"), recursive = TRUE)
    writeLines(groups, file.path(proc, "self", "cgroup"))
    writeLines(status, file.path(proc, "self", "status"))
    records <- lapply(seq_along(mounts), function(i) {
        m <- mounts[[i]]
        point <- file.path(root, m[[1L]])
        dir.create(point)
        point <- sub("^[A-Za-z]:/", "/", normalizePath(point, winslash = "/", mustWork = TRUE))
        point <- gsub(" ", "\\040", point, fixed = TRUE)
        paste("31 25 0:27", m[[2L]], point, "rw,nosuid -", m[[3L]], "cgroup", m[[4L]])
    })
    writeLines(unlist(records, use.names = FALSE), file.path(proc, "self", "mountinfo"))
    write <- function(dir, values) {
        dir <- file.path(root, dir)
        dir.create(dir, recursive = TRUE, showWarnings = FALSE)
        for (name in names(values)) writeLines(as.character(values[[name]]), file.path(dir, name))
    }
    list(root = root, proc = proc, write = write,
        read = function(cores = 48, available = 20 * 1024^3, affinity = NULL) {
            worker_resources(cores, available, affinity, linux = TRUE, proc = proc)
        })
}

test_that("cgroup v2 combines process affinity, nested quotas and remaining memory", {
    f <- resource_fixture("0::/tenant/job/team/task", list(c("cgroup v2", "/tenant/job", "cgroup2", "rw")),
        "Cpus_allowed_list:\t0-3,8-12")
    f$write("cgroup v2", c(cpu.max = "600000 100000", memory.max = "6442450944", memory.current = "5368709120"))
    f$write("cgroup v2/team", c(cpu.max = "250000 100000", memory.max = "8589934592", memory.current = "1073741824"))
    f$write("cgroup v2/team/task", c(cpu.max = "max 100000", cpuset.cpus.effective = "0-3,8-11", memory.max = "max"))
    expect_equal(f$read(), list(cores = 2, available = 1024^3))
    expect_equal(f$read(affinity = 9L)$cores, 1)
    expect_equal(f$read(available = 123)$available, 123)
    expect_equal(do.call(metadata_worker_budget, f$read()), c(cpu = 1, memory = 1))
    f$write("cgroup v2/team/task", c(cpu.max = "50000 100000", memory.max = "1000", memory.current = "1200"))
    expect_equal(f$read(), list(cores = 1, available = 0))
})

test_that("legacy controller mounts and namespaced cgroup paths respect inherited limits", {
    groups <- c("12:cpu,cpuacct:/child", "11:cpuset:/child", "9:memory:/parent/child")
    mounts <- list(c("cpu", "/host/container", "cgroup", "rw,cpuacct,cpu"),
        c("cpuset", "/", "cgroup", "rw,cpuset"), c("memory", "/", "cgroup", "rw,memory"))
    f <- resource_fixture(groups, mounts)
    f$write("cpu", c(cpu.cfs_quota_us = "450000", cpu.cfs_period_us = "100000"))
    f$write("cpu/child", c(cpu.cfs_quota_us = "-1", cpu.cfs_period_us = "100000"))
    f$write("cpuset", c(cpuset.cpus = "1-2,5"))
    f$write("cpuset/child", c(cpuset.cpus = ""))
    f$write("memory", c(memory.limit_in_bytes = "10000", memory.usage_in_bytes = "8000", memory.use_hierarchy = "0"))
    f$write("memory/parent", c(memory.limit_in_bytes = "50000", memory.usage_in_bytes = "30000", memory.use_hierarchy = "1"))
    f$write("memory/parent/child", c(memory.limit_in_bytes = "9223372036854771712", memory.usage_in_bytes = "5000"))
    expect_equal(f$read(), list(cores = 3, available = 20000))
    f$write("cpuset/child", c(cpuset.effective_cpus = "1-2"))
    expect_equal(f$read()$cores, 2)
    f$write("memory/parent/child", c(memory.limit_in_bytes = "3000", memory.usage_in_bytes = "unreadable"))
    expect_equal(f$read()$available, 3000)
})

test_that("missing or malformed resource reports use the remaining trustworthy limits", {
    f <- resource_fixture("0::/", list(c("unified", "/", "cgroup2", "rw")), "Cpus_allowed_list:\t0-2,1-3,8")
    f$write("unified", c(cpu.max = "not-a-quota 0", cpuset.cpus.effective = "5-1", memory.max = "max"))
    expect_equal(f$read(cores = NA_real_, available = NULL), list(cores = 5, available = NULL))
    expect_equal(f$read(affinity = c(1L, 1L, 4L))$cores, 2)
    expect_equal(worker_resources(6L, 12, NULL, linux = TRUE, proc = file.path(f$root, "missing")),
        list(cores = 6, available = 12))
    expect_equal(worker_resources(6L, 12, c(1, 3, 5), linux = FALSE), list(cores = 3, available = 12))
    expect_equal(worker_resources(NA_real_, NULL, NULL, linux = FALSE), list(cores = NA_integer_, available = NULL))
    m <- TaskManager$new("synthetic", cpu_load = 0.5, max_running_tasks = 8L, worker_cores = 2L)
    expect_equal(m$.__enclos_env__$private$max_running_tasks, 1)
    m$stop()
})

test_that("an unrelated cgroup bind mount does not narrow a directly mapped membership", {
    f <- resource_fixture("0::/job", list(c("live", "/", "cgroup2", "rw"),
            c("other", "/sibling", "cgroup2", "rw")))
    f$write("live/job", c(cpu.max = "280000 100000", memory.max = "8000", memory.current = "1000"))
    f$write("other/job", c(cpu.max = "10000 100000", memory.max = "100", memory.current = "90"))
    expect_equal(f$read(), list(cores = 2, available = 7000))
})
