# A registry is immutable for the lifetime of a document analysis. File paths
# are discovered on configuration/package changes and polled as a single set.
spec_catalog <- c("dplyr", "polars", "data.table", "ggplot2", "box", "R6", "S7")
spec_profiles <- c("table@1", "classes@1", "modules@1", "context@1", "syntax@1", "expressions@1")

spec_catalog_path <- function(package) {
    file.path(system.file("language-spec", "examples", package = "languageserver", mustWork = TRUE),
        paste0(package, ".json"))
}

spec_read_manifest <- local({
    models <- new.env(hash = TRUE, parent = emptyenv())
    function(path) {
        bytes <- spec_json_bytes(path)
        key <- digest::digest(bytes, serialize = FALSE, algo = "sha256")
        model <- models[[key]]
        if (is.null(model)) {
            model <- spec_parse_bytes(bytes, path)
            spec_validate_manifest(model)
            if (length(models) >= 64L) models <<- new.env(hash = TRUE, parent = emptyenv())
            models[[key]] <- model
        }
        model
    }
})

spec_example_manifests <- function(packages = spec_catalog) {
    stats::setNames(lapply(packages, function(pkg) spec_read_manifest(spec_catalog_path(pkg))), packages)
}

spec_registry_index <- function(models, errors = character()) {
    rules <- list()
    for (target in names(models)) {
        for (rule in models[[target]]$rules) {
            if (!all(unlist(rule$requires, use.names = FALSE) %in% spec_profiles)) next
            rule$package <- target
            if (is.null(rule$spec_version)) rule$spec_version <- models[[target]]$version
            if (!is.null(rule$syntax)) rule$query_plan <- spec_rule_query_plan(rule)
            if (!is.null(rule$formals)) rule$formals <- as.character(unlist(rule$formals, use.names = FALSE))
            rules[[length(rules) + 1L]] <- rule
        }
    }
    keys <- vapply(rules, function(rule) {
        match <- rule$match
        spelling <- switch(match$kind, call = match$export, invoke = match$callee_type, match$name)
        paste(match$kind, spelling, sep = ":")
    }, "")
    index <- list2env(split(seq_along(rules), keys), hash = TRUE, parent = emptyenv())
    packages <- vapply(rules, `[[`, "", "package")
    exports <- vapply(rules, function(rule) {
        match <- rule$match
        if (match$kind == "call") match$export else if (!is.null(match$root)) match$root else ""
    }, "")
    keep <- nzchar(exports)
    owners <- lapply(split(packages[keep], unname(exports[keep])), function(x) unique(unname(x)))
    exports <- list2env(owners, hash = TRUE, parent = emptyenv())
    packages <- unique(packages)
    module_searches <- list()
    for (rule in rules) {
        for (effect in rule$effects) {
            if (identical(effect$op, "modules.import") && !is.null(effect$search)) {
                module_searches[[length(module_searches) + 1L]] <- effect$search
            }
        }
    }
    list(rules = rules, index = index, exports = exports,
        has_call_rules = any(startsWith(keys, "call:")), module_searches = unique(module_searches),
        packages = stats::setNames(packages, packages),
        revision = digest::digest(rules, algo = "xxhash64"), errors = errors)
}

spec_registry_build <- function(manifests) {
    packages <- names(manifests)
    if (length(manifests) && (is.null(packages) || anyDuplicated(packages))) stop("Expected uniquely named manifests.")
    for (pkg in packages) {
        model <- manifests[[pkg]]
        spec_validate_manifest(model)
        if (!identical(model$package$name, pkg)) stop("Target mismatch for ", pkg)
    }
    spec_registry_index(manifests)
}

spec_candidates <- function(registry, kind, name = NULL, type = NULL) {
    spelling <- if (identical(kind, "invoke")) type else name
    if (is.null(registry) || !extension_string(spelling) || !nzchar(spelling)) return(list())
    ids <- registry$index[[paste(kind, spelling, sep = ":")]]
    rules <- registry$rules[ids]
    if (length(rules) && !is.null(type) && kind %in% c("member", "operator")) {
        rules <- Filter(function(rule) {
            expected <- rule$match$receiver_type
            is.null(expected) || identical(expected, type)
        }, rules)
    }
    rules
}

# Only the selection tier chooses a base; overlays compose whole rules by ID.
# Failed additions publish no rules for this target, including its old rules.
spec_compose <- function(target, version, base, overlays, read_model) {
    check <- function(model) {
        if (!identical(model$package$name, target)) stop("Manifest targets ", model$package$name, ", expected ", target)
        if (!spec_version_range(model$package$version_range, version)) {
            stop("Incompatible ", target, " ", version, " (manifest declares ", model$package$version_range, ")")
        }
        rules <- lapply(model$rules, function(rule) {
            rule$spec_version <- model$version
            rule
        })
        names(rules) <- vapply(rules, `[[`, "", "id")
        rules
    }
    rules <- check(base)
    for (overlay in overlays) {
        additions <- check(read_model(overlay))
        collisions <- intersect(names(rules), names(additions))
        replace <- unlist(overlay$replace, use.names = FALSE)
        if (!setequal(collisions, replace)) {
            stop("Overlay collisions must equal replace; collisions [", paste(collisions, collapse = ", "),
                "], replace [", paste(replace, collapse = ", "), "]")
        }
        rules[names(additions)] <- additions
    }
    list(rules = unname(rules))
}

spec_path <- function(path, base) {
    if (!extension_string(path) || !nzchar(path) || grepl("^[A-Za-z][A-Za-z0-9+.-]*://", path)) {
        stop("Expected a local file path.")
    }
    path <- path.expand(path)
    if (fs::is_absolute_path(path)) return(as.character(fs::path_norm(path)))
    if (is.null(base) || !nzchar(base)) stop("A relative manifest path requires a workspace or configuration directory.")
    as.character(fs::path_norm(file.path(base, path)))
}

# Watch higher-priority missing DESCRIPTION paths too. Installing/removing a
# package or switching the workspace package invalidates the selected model.
spec_package_location <- function(name, project, libs, watch) {
    if (!is.null(project) && identical(unname(project$name), name)) {
        return(list(path = project$path, version = project$version, source = TRUE))
    }
    for (lib in libs) {
        path <- file.path(lib, name)
        desc <- watch(file.path(path, "DESCRIPTION"))
        if (!file.exists(desc)) next
        info <- read.dcf(desc, fields = c("Package", "Version"))
        if (nrow(info) != 1L || !identical(info[[1L]], name) || is.na(package_version(info[[2L]], strict = FALSE))) {
            stop("Invalid package identity: ", desc)
        }
        return(list(path = path, version = info[[2L]], source = FALSE))
    }
    NULL
}

spec_source_path <- function(source, base, project, libs, watch) {
    if (!is.null(source$path)) return(watch(spec_path(source$path, base)))
    rel <- source$file
    if (!extension_string(rel) || fs::is_absolute_path(rel) || startsWith(rel, "~") ||
            grepl("[:\\\\]", rel) || any(strsplit(rel, "/", fixed = TRUE)[[1L]] %in% c("", ".", ".."))) {
        stop("Expected a package-relative data file.")
    }
    installed <- spec_package_location(source$package, project, libs, watch)
    if (is.null(installed)) stop("Manifest package is not available: ", source$package)
    location <- if (installed$source) file.path(installed$path, "inst") else installed$path
    path <- watch(file.path(location, rel))
    if (file.exists(path)) {
        parent <- normalizePath(location, winslash = "/", mustWork = TRUE)
        resolved <- normalizePath(path, winslash = "/", mustWork = TRUE)
        if (!path_has_parent(resolved, parent)) stop("Manifest package file escapes its directory.")
        watch(resolved)
    }
    path
}

spec_workspace_registry <- function(root, setting, packages, libs) {
    tracked <- new.env(hash = TRUE, parent = emptyenv())
    watch <- function(path) {
        path <- as.character(fs::path_norm(path))
        tracked[[path]] <- TRUE
        path
    }
    errors <- character()
    models <- list()
    base <- root
    # Configuration errors affect the whole configuration; individual target
    # failures leave unrelated packages available.
    config <- tryCatch({
        if (is.character(setting) && length(setting) == 1L) {
            file <- watch(spec_path(setting, root))
            base <- dirname(file)
            setting <- spec_read_json(file)
        } else if (isTRUE(setting)) {
            setting <- list(packages = structure(list(), names = character()))
        } else {
            setting <- spec_config_value(setting)
        }
        spec_validate(setting, "config.schema.json")
        if (length(setting$packages) > 256L) stop("Configuration exceeds 256 target packages.")
        setting
    }, error = function(e) {
        errors <<- conditionMessage(e)
        NULL
    })
    if (!is.null(config)) {
        desc <- if (!is.null(root)) watch(file.path(root, "DESCRIPTION"))
        project <- if (!is.null(desc) && utils::file_test("-f", desc)) tryCatch({
            d <- read.dcf(desc, fields = c("Package", "Version"))
            if (nrow(d) == 1L && !anyNA(d) && !is.na(package_version(d[[2L]], strict = FALSE))) {
                list(name = d[[1L]], version = d[[2L]], path = root)
            }
        }, error = function(e) NULL)
        targets <- unique(c(packages, names(config$packages), project$name))
        for (target in targets) {
            model <- tryCatch({
                options <- config$packages[[target]]
                fallback <- NULL
                pkg <- spec_package_location(target, project, libs, watch)
                if (is.null(pkg)) {
                    if (!is.null(options)) stop("Target package is not available.")
                    next
                }
                source <- options$base
                if (is.null(source) || identical(source, "auto")) {
                    directory <- if (pkg$source) file.path(pkg$path, "inst") else pkg$path
                    official <- watch(file.path(directory, "r-package-semantics", "manifest.json"))
                    if (file.exists(official)) {
                        path <- official
                    } else if (!is.null(options$sidecar)) {
                        path <- spec_source_path(options$sidecar, base, project, libs, watch)
                    } else if (target %in% spec_catalog) {
                        path <- watch(spec_catalog_path(target))
                        fallback <- spec_read_manifest(path)
                        if (!spec_version_range(fallback$package$version_range, pkg$version)) {
                            if (length(options$overlays)) stop("No compatible catalog base for overlays.")
                            next
                        }
                    } else if (length(options$overlays)) {
                        stop("No base manifest for overlays. Set base to an explicit manifest.")
                    } else next
                } else path <- spec_source_path(source, base, project, libs, watch)
                model <- if (is.null(fallback)) spec_read_manifest(path) else fallback
                spec_compose(target, pkg$version, model, options$overlays, function(layer) {
                    spec_read_manifest(spec_source_path(layer, base, project, libs, watch))
                })
            }, error = function(e) {
                errors[[target]] <<- paste0(target, ": ", conditionMessage(e))
                NULL
            })
            if (!is.null(model)) models[[target]] <- model
        }
    }
    registry <- spec_registry_index(models, errors)
    registry$paths <- ls(tracked, all.names = TRUE)
    registry
}

spec_file_state <- function(paths) {
    if (!length(paths)) return(NULL)
    info <- file.info(paths, extra_cols = FALSE)
    list(size = info$size, mtime = as.numeric(info$mtime), ctime = as.numeric(info$ctime))
}

spec_registry <- function(workspace, packages = NULL) {
    setting <- lsp_settings$get("package_semantics")
    if (isFALSE(setting)) return(NULL)
    if (is.null(workspace)) workspace <- list()
    cache <- workspace$spec_cache
    if (is.null(cache)) {
        cache <- new.env(parent = emptyenv())
        if (is.environment(workspace)) workspace$spec_cache <- cache
    }
    if (is.null(packages)) packages <- spec_catalog
    packages <- unique(as.character(packages))
    packages <- packages[!is.na(packages) & grepl("^[A-Za-z](?:[A-Za-z0-9.]*[A-Za-z0-9])?$", packages, perl = TRUE)]
    # Avoid growing the workspace index without bound on dynamically generated
    # package names. A new document can always request its own selected packages.
    if (length(packages) > 256L) {
        # Package names are hints from parsed source. They do not grant a
        # workspace permission to probe an unbounded number of installations.
        packages <- utils::head(packages, 256L)
    }
    selected <- union(cache$packages, packages)
    if (length(selected) > 256L) selected <- packages
    identity <- list(root = workspace$root, setting = lsp_settings$semantics_revision, libs = .libPaths())
    now <- proc.time()[["elapsed"]]
    if (identical(cache$identity, identity) && identical(cache$packages, selected)) {
        if (now < cache$next_poll) return(cache$registry)
        cache$next_poll <- now + 1
        if (identical(cache$state, spec_file_state(cache$registry$paths))) return(cache$registry)
    }
    old_errors <- cache$registry$errors
    registry <- spec_workspace_registry(workspace$root, setting, selected, identity$libs)
    cache$identity <- identity
    cache$packages <- selected
    cache$state <- spec_file_state(registry$paths)
    cache$next_poll <- now + 1
    cache$registry <- registry
    for (err in setdiff(registry$errors, old_errors)) logger$error("Package semantics: ", err)
    registry
}

# Client file watchers can force a refresh without waiting for the next poll.
spec_registry_changed <- function(workspace, path) {
    cache <- workspace$spec_cache
    if (is.null(cache) || !length(cache$registry$paths)) return(FALSE)
    if (!as.character(fs::path_norm(path)) %in% cache$registry$paths) return(FALSE)
    cache$identity <- NULL
    TRUE
}
