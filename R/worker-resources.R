# Read the constraints of the server process, which can be much smaller than
# the host reported by detectCores() and ps_system_memory() in a devcontainer.
worker_resource_file <- function(path) {
    if (!file.exists(path)) return(character())
    tryCatch(suppressWarnings(readLines(path, warn = FALSE)), error = function(e) character())
}

worker_cpuset_count <- function(spec) {
    if (length(spec) != 1L || !grepl("^[0-9]+(-[0-9]+)?(,[0-9]+(-[0-9]+)?)*$", spec)) return(Inf)
    spans <- strsplit(strsplit(spec, ",", fixed = TRUE)[[1L]], "-", fixed = TRUE)
    first <- vapply(spans, function(x) as.numeric(x[[1L]]), numeric(1L))
    last <- vapply(spans, function(x) as.numeric(x[[length(x)]]), numeric(1L))
    if (any(!is.finite(last) | first > last)) return(Inf)
    order <- order(first)
    previous <- c(-1, utils::head(cummax(last[order]), -1L))
    sum(pmax(0, last[order] - pmax(first[order] - 1, previous)))
}

worker_mount_path <- function(path) {
    for (code in c("040", "011", "012", "134")) {
        path <- gsub(paste0("\\", code), intToUtf8(strtoi(code, 8L)), path, fixed = TRUE)
    }
    path
}

worker_cgroup_dirs <- function(member, root, mount) {
    if (!startsWith(member, "/") || !startsWith(root, "/") || !startsWith(mount, "/")) return(character())
    # A subtree mount may show a host-relative membership (/parent/child)
    # or a namespace-relative membership (/child). Only visit visible paths.
    relative <- if (identical(member, root)) "" else if (root != "/" && startsWith(member, paste0(root, "/"))) {
        substring(member, nchar(root) + 2L)
    } else {
        substring(member, 2L)
    }
    parts <- strsplit(relative, "/", fixed = TRUE)[[1L]]
    if (any(parts %in% c("..", "."))) return(character())
    dirs <- mount
    for (part in parts[nzchar(parts)]) dirs <- c(dirs, file.path(dirs[[length(dirs)]], part))
    if (!dir.exists(dirs[[length(dirs)]])) return(character())
    rev(dirs)
}

worker_linux_limits <- function(proc) {
    self <- file.path(proc, "self")
    status <- worker_resource_file(file.path(self, "status"))
    allowed <- sub("^Cpus_allowed_list:[[:space:]]*", "", grep("^Cpus_allowed_list:", status, value = TRUE))
    cpu <- worker_cpuset_count(allowed)
    memory <- Inf
    groups <- worker_resource_file(file.path(self, "cgroup"))
    members <- list()
    for (line in groups) {
        match <- regmatches(line, regexec("^[0-9]+:([^:]*):(/.*)$", line))[[1L]]
        if (!length(match)) next
        controllers <- if (nzchar(match[[2L]])) strsplit(match[[2L]], ",", fixed = TRUE)[[1L]] else "unified"
        for (controller in controllers) members[[controller]] <- match[[3L]]
    }
    scalar <- function(dir, name) {
        text <- worker_resource_file(file.path(dir, name))
        if (length(text) == 1L) suppressWarnings(as.numeric(text)) else NA_real_
    }
    mounts <- list()
    lines <- worker_resource_file(file.path(self, "mountinfo"))
    for (line in lines[grepl(" - cgroup", lines, fixed = TRUE)]) {
        halves <- strsplit(line, " - ", fixed = TRUE)[[1L]]
        if (length(halves) != 2L) next
        fs <- strsplit(halves[[2L]], " ", fixed = TRUE)[[1L]]
        if (length(fs) < 3L || !fs[[1L]] %in% c("cgroup", "cgroup2")) next
        mount <- strsplit(halves[[1L]], " ", fixed = TRUE)[[1L]]
        if (length(mount) < 5L) next
        unified <- fs[[1L]] == "cgroup2"
        controllers <- if (unified) "unified" else intersect(strsplit(fs[[3L]], ",", fixed = TRUE)[[1L]], c("cpu", "cpuset", "memory"))
        for (controller in intersect(controllers, names(members))) {
            member <- members[[controller]]
            root <- worker_mount_path(mount[[4L]])
            dirs <- worker_cgroup_dirs(member, root, worker_mount_path(mount[[5L]]))
            if (!length(dirs)) next
            direct <- root == "/" || member == root || startsWith(member, paste0(root, "/"))
            records <- mounts[[controller]]
            records[[length(records) + 1L]] <- list(direct = direct, dirs = dirs)
            mounts[[controller]] <- records
        }
    }
    for (controller in names(mounts)) {
        unified <- controller == "unified"
        records <- mounts[[controller]]
        direct <- vapply(records, `[[`, logical(1L), "direct")
        # A second bind mount can expose a sibling's limits. Prefer mounts
        # mapped to this membership; use a relative namespace path only
        # when there is a single unambiguous visible mount for the controller.
        if (any(direct)) records <- records[direct] else if (length(records) > 1L) next
        for (record in records) {
            dirs <- record$dirs
            for (i in seq_along(dirs)) {
                dir <- dirs[[i]]
                if (unified || controller == "cpuset") {
                    spec <- worker_resource_file(file.path(dir, if (unified) "cpuset.cpus.effective" else "cpuset.effective_cpus"))
                    if (!length(spec) || !nzchar(spec[[1L]])) spec <- worker_resource_file(file.path(dir, "cpuset.cpus"))
                    cpu <- min(cpu, worker_cpuset_count(spec))
                }
                if (unified || controller == "cpu") {
                    if (unified) {
                        spec <- worker_resource_file(file.path(dir, "cpu.max"))
                        pair <- if (length(spec) == 1L) suppressWarnings(as.numeric(strsplit(trimws(spec), "[[:space:]]+")[[1L]]))
                    } else {
                        pair <- c(scalar(dir, "cpu.cfs_quota_us"), scalar(dir, "cpu.cfs_period_us"))
                    }
                    if (length(pair) == 2L && all(is.finite(pair) & pair > 0)) cpu <- min(cpu, max(1, floor(pair[[1L]] / pair[[2L]])))
                }
                if (unified || controller == "memory") {
                    if (!unified && i > 1L && isTRUE(scalar(dir, "memory.use_hierarchy") == 0)) next
                    limit <- scalar(dir, if (unified) "memory.max" else "memory.limit_in_bytes")
                    if (!is.finite(limit) || limit < 0 || (!unified && limit >= 2^60)) next
                    used <- scalar(dir, if (unified) "memory.current" else "memory.usage_in_bytes")
                    headroom <- if (is.finite(used) && used >= 0) max(0, limit - used) else limit
                    memory <- min(memory, headroom)
                }
            }
        }
    }
    list(cores = cpu, available = memory)
}

worker_resources <- function(cores = suppressWarnings(parallel::detectCores()),
    available = tryCatch(ps::ps_system_memory()$avail, error = function(e) NULL),
    affinity = tryCatch({
        getter <- get0("ps_get_cpu_affinity", envir = asNamespace("ps"), inherits = FALSE)
        if (is.function(getter)) getter()
    }, error = function(e) NULL),
    linux = identical(Sys.info()[["sysname"]], "Linux"), proc = "/proc") {
    limits <- if (linux) worker_linux_limits(proc)
    cpus <- c(cores, limits$cores)
    if (is.numeric(affinity) && length(affinity) && all(is.finite(affinity) & affinity >= 0)) cpus <- c(cpus, length(unique(affinity)))
    cpus <- cpus[is.finite(cpus) & cpus >= 1]
    bytes <- c(available, limits$available)
    bytes <- bytes[is.finite(bytes) & bytes >= 0]
    list(cores = if (length(cpus)) min(cpus) else NA_integer_, available = if (length(bytes)) min(bytes))
}
