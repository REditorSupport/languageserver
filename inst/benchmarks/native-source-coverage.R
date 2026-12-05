# R_LIBS=<installed revision> Rscript --vanilla native-source-coverage.R TRIALS PACKAGE_DIR ...
# Read actual R/ sources in a stable order; time the in-memory summary stage.
arg <- commandArgs(TRUE)
stopifnot(length(arg) >= 2L)
trials <- as.integer(arg[[1L]])
stopifnot(trials >= 1L)
ns <- asNamespace("languageserver")
prior_worker <- NULL
prior_source <- Sys.getenv("LS_INDEX_BENCH_PRIOR_WORKER")
if (nzchar(prior_source)) {
    prior_worker <- new.env(parent = ns)
    sys.source(prior_source, envir = prior_worker)
    for (key in ls(prior_worker)) {
        if (is.function(prior_worker[[key]])) prior_worker[[key]] <- compiler::cmpfun(prior_worker[[key]])
    }
}

measure_package <- function(root) {
    paths <- sort(list.files(file.path(root, "R"), pattern = "\\.[rR]$", full.names = TRUE), method = "radix")
    stopifnot(length(paths) > 0L)
    files <- lapply(paths, function(path) ns$index_worker_read(list(path = path), Inf))
    requests <- lapply(paths, function(path) list(path = path))
    pairs <- split(seq_along(paths), (seq_along(paths) - 1L) %/% 2L)
    modes <- c("R-only", "R-verified/1", "native/1", "native/2", "worker")
    if (!is.null(prior_worker)) modes <- c(modes, "prior-worker")
    if ("ls_source_index_items" %in% names(getDLLRegisteredRoutines("languageserver")$.Call)) {
        modes <- c(modes, "native/2-rebuild-history")
    }
    selected <- Sys.getenv("LS_INDEX_BENCH_MODES")
    if (nzchar(selected)) {
        requested <- strsplit(selected, ",", fixed = TRUE)[[1L]]
        stopifnot(all(requested %in% modes))
        modes <- requested
    }
    counts <- list2env(list(scanned = 0L, direct = 0L, verified = 0L, fallback = 0L,
            exhausted = 0L, pair_eligible = 0L), parent = emptyenv())
    # Observe the text the real R prefilter actually admits. Only the untimed
    # coverage pass checks it against the native ASCII and pair-size gates.
    coverage_scan <- ns$index_worker_records
    probe <- new.env(parent = environment(coverage_scan))
    probe$.Call <- function(symbol, texts, lanes, PACKAGE) {
        eligible <- function(text) {
            if (is.na(text)) return(FALSE)
            bytes <- as.integer(charToRaw(text))
            !any(bytes >= 128L | (bytes < 32L & bytes != 10L))
        }
        accepted <- vapply(texts, eligible, logical(1L))
        counts[["scanned"]] <- counts[["scanned"]] + sum(accepted)
        if (length(texts) == 2L && all(accepted) &&
                sum(nchar(texts, type = "bytes")) >= 4096L) {
            counts[["pair_eligible"]] <- counts[["pair_eligible"]] + 1L
        }
        .Call(symbol, texts, lanes, PACKAGE = PACKAGE)
    }
    environment(coverage_scan) <- probe
    body(coverage_scan) <- body(ns$index_worker_records)
    run <- function(mode, check = FALSE) {
        if (mode %in% c("worker", "prior-worker")) {
            worker <- if (mode == "prior-worker") prior_worker else ns
            answer <- worker$index_worker_batch("native-coverage", root, list(), requests,
                bootstrap = TRUE, time_budget_ms = Inf)
            worker$index_worker_release("native-coverage")
            stopifnot(answer$processed == length(paths), !any(answer$retry))
            return(answer$summaries)
        }
        out <- vector("list", length(paths))
        scan <- if (check) coverage_scan else ns$index_worker_records
        for (pair in pairs) {
            records <- if (mode == "R-only") vector("list", length(pair)) else
                scan(files[pair], if (startsWith(mode, "native/2")) 2L else 1L)
            if (check) counts[["exhausted"]] <- counts[["exhausted"]] + sum(attr(records, "arena_exhausted", exact = TRUE))
            for (j in seq_along(pair)) {
                i <- pair[[j]]
                record <- records[[j]]
                if (mode == "R-verified/1" && !is.null(record)) record[3L] <- list(NULL)
                parsed <- if (!is.null(record)) ns$index_tree_parse(files[[i]]$content, record)
                if (mode == "native/2-rebuild-history" && !is.null(parsed)) parsed$member_data$binding_index <- NULL
                if (check) {
                    route <- if (is.null(parsed)) "fallback" else if (is.null(record[[3L]])) "verified" else "direct"
                    counts[[route]] <- counts[[route]] + 1L
                }
                out[[i]] <- ns$index_shallow_summary(paths[[i]], files[[i]]$content, root, files[[i]]$info, parse_data = parsed)
            }
        }
        out
    }
    oracle <- run("R-only")
    for (mode in unique(c("native/2", setdiff(modes, "R-only")))) {
        summaries <- run(mode, check = mode == "native/2")
        for (i in seq_along(paths)) {
            same <- all.equal(oracle[[i]], summaries[[i]], check.environment = FALSE)
            if (!isTRUE(same)) stop(mode, " ", basename(paths[[i]]), ": ", paste(same, collapse = "; "))
        }
    }
    rm(oracle, summaries)
    elapsed <- cpu <- matrix(0, nrow = trials, ncol = length(modes), dimnames = list(NULL, modes))
    for (trial in seq_len(trials)) {
        # Rotate the order within every repetition; all modes have already warmed up.
        for (mode in modes[1L + (seq_along(modes) + trial - 2L) %% length(modes)]) {
            gc()
            t <- system.time(run(mode), gcFirst = FALSE)
            elapsed[trial, mode] <- t[["elapsed"]]
            cpu[trial, mode] <- t[["user.self"]] + t[["sys.self"]]
        }
    }
    description <- file.path(root, "DESCRIPTION")
    package <- if (file.exists(description)) read.dcf(description, "Package")[1L] else basename(root)
    data.frame(package = package, files = length(paths), scanned = counts[["scanned"]], direct = counts[["direct"]],
        verified = counts[["verified"]], fallback = counts[["fallback"]], exhausted = counts[["exhausted"]],
        pair_eligible = counts[["pair_eligible"]], pairs = length(pairs), mode = modes,
        elapsed_ms = unname(round(1000 * apply(elapsed, 2L, median), 1)),
        cpu_ms = unname(round(1000 * apply(cpu, 2L, median), 1)))
}

generated <- tempfile("native-source-control-")
dir.create(file.path(generated, "generated-control", "R"), recursive = TRUE)
for (i in seq_len(12L)) {
    lines <- sprintf("value_%03d <- sum(c(1, 2L), value_%03d)", (seq_len(300L) - 1L) %% 60L, seq_len(300L) %% 60L)
    writeLines(lines, file.path(generated, "generated-control", "R", paste0(i, ".R")))
}
roots <- c(normalizePath(arg[-1L]), file.path(generated, "generated-control"))
for (i in seq_along(roots)) {
    stats <- measure_package(roots[[i]])
    utils::write.table(stats, stdout(), sep = ",", row.names = FALSE, col.names = i == 1L, quote = FALSE)
    flush(stdout())
}
unlink(generated, recursive = TRUE)
