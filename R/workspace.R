startup_packages <- c("base", "methods", "datasets", "utils", "grDevices", "graphics", "stats")

# Time limit, in seconds, for an isolated metadata worker. Workers that exceed
# it are abandoned and their metadata is prepared again later. Slow or heavily
# loaded machines, such as shared CI runners, can raise every limit at once by
# setting R_LANGSVR_TIMEOUT_SCALE to a multiplier greater than one.
worker_timeout <- function(seconds, covr = seconds) {
    limit <- if (identical(Sys.getenv("R_COVR"), "true")) covr else seconds
    scale <- suppressWarnings(as.numeric(Sys.getenv("R_LANGSVR_TIMEOUT_SCALE", "1")))
    if (length(scale) != 1L || is.na(scale) || !is.finite(scale) || scale <= 0) scale <- 1
    limit * scale
}

workspace_startup_packages <- local({
    cached <- NULL
    # Build the closure programmatically without parser srcref/srcfile metadata
    # so --with-keep.source installs (e.g. covr) do not serialize a lazy-load
    # srcfile reference that loads languageserver in the child process.
    probe <- as.function(list(call("rev", call(".packages"))), envir = baseenv())
    function() {
        if (!is.null(cached)) return(cached)
        cached <<- tryCatch(
            callr::r(
                probe,
                system_profile = TRUE,
                user_profile = TRUE,
                timeout = worker_timeout(3, covr = 30)
            ),
            error = function(e) {
                logger$info("workspace initialize error: ", e)
                startup_packages
            }
        )
        cached
    }
})

# Resolve package descriptions through the same session catalogue for ordinary
# tokens and projected expressions, including glue interpolations.
package_hover_contents <- function(spelling, context) {
    name <- reference_symbol_names(spelling)
    if (!is.null(context) && name %in% context$unavailable) {
        return(sprintf("Package `%s` is installed in this session. Its namespace metadata is unavailable.", name))
    }
    if ((!is.null(context) && !name %in% context$installed) || !length(find.package(name, quiet = TRUE))) {
        return(sprintf("Package `%s` is not installed.", name))
    }
    desc <- utils::packageDescription(name, fields = c("Title", "Description"))
    sprintf("**%s**\n\n%s", desc$Title, gsub("\\s*\n\\s*", " ", desc$Description))
}

#' Return semantic document scope with compatibility for lightweight fixtures
#' @inheritParams workspace-view
#' @noRd
workspace_document_uris <- function(workspace, uri = NULL) {
    if (is.function(workspace$document_uris_for_context)) {
        workspace$document_uris_for_context(uri)
    } else {
        workspace$documents$keys()
    }
}

workspace_track_source <- function(doc, clock = NULL) {
    if (!inherits(doc, "Document") || identical(doc$source_clock, clock)) return(invisible(NULL))
    document_source_changed(doc)
    doc$source_clock <- clock
    document_source_changed(doc)
    invisible(NULL)
}

# Release dependencies from either side when a source is removed or replaced.
#' @inheritParams server-objects
#' @noRd
workspace_remove_document <- function(self, workspace, uri) {
    doc <- workspace$documents$pop(uri)
    workspace_track_source(doc)
    s3_release_hint_document(self, workspace, uri, doc)
    doc
}

#' Return documents that can reference a definition
#' @inheritParams server-objects
#' @noRd
workspace_reference_document_uris <- function(workspace, definition_uri,
    context_uri = definition_uri, definition_key = NULL) {
    # Local reference keys contain their declaring URI and lexical scope.
    if (!is.null(definition_key) && startsWith(definition_key, "local:")) return(context_uri)
    if (is.function(workspace$document_uris_for_references)) {
        workspace$document_uris_for_references(definition_uri, context_uri)
    } else {
        workspace_document_uris(workspace, context_uri)
    }
}

# The URI spelling of a live buffer wins over a retained document and its
# disk summary, including while the new text is waiting for a parse.
#' @inheritParams workspace-view
#' @noRd
workspace_s4_open_uris <- function(workspace, uri, visible) {
    if (is.null(workspace$documents)) return(character())
    visible <- as.character(unlist(visible, use.names = FALSE))
    open <- visible[vapply(visible, function(id) isTRUE(workspace$documents$get(id)$is_open), logical(1L))]
    open <- c(intersect(uri, open), setdiff(open, uri))
    stats::setNames(open, vapply(open, index_canonical_uri, character(1L)))
}

#' @inheritParams workspace-view
#' @noRd
workspace_s4_source_data <- function(workspace, uri, source) {
    doc <- if (!is.null(workspace$documents)) workspace$documents$get(source, NULL)
    index <- workspace$index
    summary <- if (isTRUE(index$enabled) && !is.null(index$summaries)) index$summaries$get(index_canonical_uri(source), NULL)
    if (isTRUE(doc$is_open) || (!is.null(doc) && identical(source, uri)) || is.null(summary)) {
        if (is.null(doc)) return(workspace$get_parse_data(source))
        if (identical(doc$version, doc$parse_data$version)) return(doc$parse_data)
    } else if (!isFALSE(summary$cacheable)) {
        return(summary)
    }
    NULL
}

#' Find source declarations of an S4 generic in the document's workspace scope
#' @inheritParams workspace-view
#' @noRd
workspace_s4_definitions <- function(workspace, uri, name, methods_only = FALSE) {
    index <- if (isTRUE(workspace$index$enabled) && is.function(workspace$index$s4_declaration_uris)) workspace$index
    indexed <- if (!is.null(index)) index$s4_declaration_uris(name)
    documents <- workspace$documents
    loaded <- if (is.function(workspace$s4_declaration_uris)) workspace$s4_declaration_uris(name)
    if (!is.null(loaded) && !length(loaded) && !length(indexed)) return(list())
    visible <- if (is.null(documents)) uri else workspace_document_uris(workspace, uri)
    visible <- as.character(unlist(visible, use.names = FALSE))
    loaded <- if (is.null(loaded)) visible else intersect(visible, loaded)

    if (length(indexed) && index$contains_path(path_from_uri(uri))) {
        root <- index$package_root_for_uri(uri)
        scope <- if (is.null(root)) index$source_closure(uri) else index$package_source_uris(root)
        indexed <- intersect(indexed, as.character(unlist(scope, use.names = FALSE)))
    } else {
        indexed <- character()
    }
    sources <- union(loaded, indexed)
    if (!length(sources)) return(list())
    open <- workspace_s4_open_uris(workspace, uri, visible)
    if (length(open)) {
        aliases <- unname(open[vapply(sources, index_canonical_uri, character(1L))])
        matched <- !is.na(aliases)
        sources[matched] <- aliases[matched]
        sources <- unique(sources)
    }
    sources <- c(intersect(uri, sources), sort(setdiff(sources, uri)))
    generics <- methods <- list()
    for (source in sources) {
        data <- workspace_s4_source_data(workspace, uri, source)
        for (record in data$s4_declarations[[name]]) {
            if (methods_only && record$kind != "method") next
            target <- location(source, record$range)
            if (record$kind == "generic") generics[[length(generics) + 1L]] <- target
            else methods[[length(methods) + 1L]] <- target
        }
    }
    c(generics, methods)
}

#' A byte-bounded least-recently-used cache
#' @noRd
ByteLruCache <- R6::R6Class(
    "ByteLruCache",
    private = list(
        entries = NULL,
        sizes = NULL,
        current_bytes = 0,
        max_bytes = NULL,
        max_entries = NULL,
        trim = function(protect = character()) {
            while (private$entries$size() > private$max_entries ||
                    private$current_bytes > private$max_bytes) {
                # The common unprotected case can remove the oldest entry
                # without materializing every key on each cache eviction.
                # Older collections versions keep the existing keys path.
                if (!length(protect) && is.function(private$entries$popitem)) {
                    key <- private$entries$popitem(last = FALSE)$key
                    size <- private$sizes$get(key, 0)
                    private$sizes$remove(key)
                    private$current_bytes <- max(private$current_bytes - size, 0)
                    next
                }
                keys <- private$entries$keys()
                if (!length(keys)) break
                candidates <- setdiff(keys, protect)
                self$remove(if (length(candidates)) candidates[[1L]] else keys[[1L]])
            }
        }
    ),
    public = list(
        initialize = function(max_bytes, max_entries = 10L) {
            private$entries <- collections::ordered_dict()
            private$sizes <- collections::dict()
            private$max_bytes <- max(as.numeric(max_bytes), 0)
            private$max_entries <- max(as.integer(max_entries), 1L)
        },
        has = function(key) private$entries$has(key),
        peek = function(key, default = NULL) private$entries$get(key, default),
        get = function(key, default = NULL) {
            if (!private$entries$has(key)) return(default)
            value <- private$entries$pop(key)
            private$entries$set(key, value)
            value
        },
        set = function(key, value, protect = character(), additional_bytes = 0) {
            if (private$entries$has(key)) self$remove(key)
            size <- as.numeric(object.size(value)) + additional_bytes
            # An individual value larger than the whole budget would evict
            # every useful entry and still leave the cache over budget.
            if (size > private$max_bytes) return(invisible(NULL))
            private$entries$set(key, value)
            private$sizes$set(key, size)
            private$current_bytes <- private$current_bytes + size
            private$trim(protect)
            invisible(value)
        },
        remove = function(key) {
            if (!private$entries$has(key)) return(invisible(NULL))
            private$entries$remove(key)
            size <- private$sizes$get(key, 0)
            private$sizes$remove(key)
            private$current_bytes <- max(private$current_bytes - size, 0)
            invisible(NULL)
        },
        clear = function() {
            private$entries$clear()
            private$sizes$clear()
            private$current_bytes <- 0
            invisible(NULL)
        },
        size = function() private$entries$size(),
        capacity = function() list(bytes = private$max_bytes, entries = private$max_entries),
        keys = function() private$entries$keys(),
        bytes = function() private$current_bytes
    )
)

# Keep compact, inert snapshots when decoded package indexes compete for space.
# A request can restore an evicted index without waiting for another package
# resolution task or requiring an edit to the document's library calls.
MemberMetadataCache <- R6::R6Class(
    "MemberMetadataCache",
    private = list(
        snapshots = NULL, indexes = NULL, summaries = NULL, semantic_revision = 0L, cache_identity = NULL,
        max_summary_bytes = NULL,
        summary_sizes = function() {
            vapply(private$summaries$values(), function(cache) {
                if (is.null(cache$.bytes)) 0 else cache$.bytes
            }, numeric(1L))
        },
        reserve_summary = function(size) {
            if (size > private$max_summary_bytes) return(FALSE)
            sizes <- private$summary_sizes()
            total <- sum(sizes)
            for (key in private$summaries$keys()) {
                if (total + size <= private$max_summary_bytes) break
                cache <- private$summaries$get(key)
                # Clear the environment itself: decoded indexes may still
                # reference it after another package becomes most recent.
                total <- total - if (is.null(cache$.bytes)) 0 else cache$.bytes
                rm(list = setdiff(ls(cache, all.names = TRUE), ".reserve"), envir = cache)
                cache$.bytes <- 0
            }
            TRUE
        },
        decoded_part = function(id, raw) {
            if (private$indexes$has(id)) return(private$indexes$get(id))
            value <- member_page_values(raw)
            private$indexes$set(id, value)
            value
        },
        page_reader = function(key, revision, field) {
            prefix <- paste0(":", revision, ":", field, ":")
            force(key)
            function(i, raw) {
                # Old request-local snapshots still read their original pages,
                # but cannot put them back into the cache after replacement.
                if (!identical(private$snapshots$peek(key)$revision, revision)) return(member_page_values(raw))
                private$decoded_part(paste0(prefix, i), raw)
            }
        },
        restore = function(key, entry, lazy) {
            if (!length(entry$maps)) return(member_page_values(entry$compressed))
            header_key <- paste0(":", entry$revision, ":header")
            value <- if (lazy) private$decoded_part(header_key, entry$compressed) else member_page_values(entry$compressed)
            fields <- intersect(entry$fields, member_metadata_catalog_fields)
            value[fields] <- entry$catalog[fields]
            for (name in names(entry$maps)) {
                map <- entry$maps[[name]]
                if (lazy) {
                    value[[name]] <- member_record_view(map, private$page_reader(key, entry$revision, name))
                } else {
                    value[[name]] <- stats::setNames(do.call(c, lapply(map$pages, member_page_values)), names(map$slots))
                }
            }
            value[entry$fields]
        },
        discard_parts = function() {
            live <- vapply(private$snapshots$keys(), function(key) {
                as.character(private$snapshots$peek(key)$revision)
            }, "")
            for (id in private$indexes$keys()) {
                if (startsWith(id, ":")) {
                    if (!sub("^:([0-9]+):.*", "\\1", id) %in% live) private$indexes$remove(id)
                } else if (!private$snapshots$has(id)) {
                    private$indexes$remove(id)
                }
            }
        },
        summary_cache = function(key) {
            cache <- private$summaries$pop(key, NULL)
            if (is.null(cache)) cache <- new.env(parent = emptyenv())
            # Inference reserves space before each write, including decoded
            # cache hits, so retained summaries share one bounded budget.
            cache$.reserve <- private$reserve_summary
            private$summaries$set(key, cache)
            cache
        }
    ),
    public = list(
        initialize = function(max_bytes, max_entries = 16L) {
            private$cache_identity <- new.env(parent = emptyenv())
            private$snapshots <- ByteLruCache$new(max_bytes, max_entries)
            # Full decoded indexes and small pages share the same byte limit.
            # The number of full indexes is bounded by the resident snapshots.
            private$indexes <- ByteLruCache$new(max_bytes, max_entries * 8)
            private$summaries <- collections::ordered_dict()
            private$max_summary_bytes <- min(max(as.numeric(max_bytes), 0), 4 * 1024^2)
        },
        has = function(key) private$snapshots$has(key),
        get = function(key, default = NULL) {
            if (!self$has(key)) return(default)
            snapshot <- private$snapshots$get(key)
            cache <- private$summary_cache(key)
            if (private$indexes$has(key)) return(private$indexes$get(key))
            # Snapshots were validated on insertion. Restoring their unchanged
            # syntax need not hash every package definition on each request.
            value <- private$restore(key, snapshot, lazy = FALSE)
            value$cache <- cache
            private$indexes$set(key, value)
            value
        },
        view = function(key, default = NULL) {
            entry <- private$snapshots$get(key, NULL)
            if (is.null(entry)) return(default)
            if (!length(entry$maps)) return(self$get(key, default))
            value <- private$restore(key, entry, lazy = TRUE)
            value$cache <- private$summary_cache(key)
            value
        },
        catalog = function(key) {
            entry <- private$snapshots$get(key)
            if (is.null(entry)) NULL else entry$catalog
        },
        set = function(key, value, protect = character()) {
            snapshot <- as.list(value)
            index <- member_index_thaw(snapshot)
            if (is.null(index)) return(invisible(NULL))
            private$semantic_revision <- private$semantic_revision + 1L
            # A replacement must use validated returns and fresh summaries,
            # even when the caller supplied an already decoded index.
            value <- as.list(index)
            snapshot$method_results <- index$method_results
            snapshot$cache <- NULL
            # Selection, imports and dispatch need only this compact catalog.
            # Keep it in the snapshot budget without decoding function bodies.
            catalog <- snapshot[intersect(member_metadata_catalog_fields, names(snapshot))]
            catalog$functions <- Filter(function(name) {
                member_head(snapshot$definitions[[name]], "function")
            }, intersect(snapshot$exports, names(snapshot$definitions)))
            entry <- member_metadata_storage(snapshot, catalog, private$semantic_revision)
            private$snapshots$set(key, entry, protect)
            private$indexes$remove(key)
            private$summaries$pop(key, NULL)
            if (self$has(key)) {
                value$cache <- private$summary_cache(key)
                if (!length(entry$maps)) private$indexes$set(key, value, protect)
            }
            private$discard_parts()
            for (expired in setdiff(private$summaries$keys(), self$keys())) private$summaries$remove(expired)
            invisible(value)
        },
        remove = function(key) {
            if (self$has(key)) private$semantic_revision <- private$semantic_revision + 1L
            private$snapshots$remove(key)
            private$indexes$remove(key)
            private$discard_parts()
            private$summaries$pop(key, NULL)
            invisible(NULL)
        },
        clear = function() {
            if (self$size()) private$semantic_revision <- private$semantic_revision + 1L
            private$snapshots$clear()
            private$indexes$clear()
            private$summaries$clear()
            invisible(NULL)
        },
        size = function() private$snapshots$size(),
        revision = function() private$semantic_revision,
        identity = function() private$cache_identity,
        keys = function() private$snapshots$keys(),
        bytes = function() private$snapshots$bytes() + private$indexes$bytes() + sum(private$summary_sizes())
    )
)

#' A data structure for a session workspace
#'
#' A `Workspace` is initialized at the start of a session, when the language
#' server is started. Its goal is to contain the `Namespace`s of the packages
#' that are loaded during the session for quick reference.
#' @noRd
Workspace <- R6::R6Class("Workspace",
    private = list(
        scope_index = NULL,
        scope_uris = NULL,
        scope_contexts = NULL,
        scope_context_generations = NULL,
        scope_reference_generations = NULL,
        scope_references = NULL,
        scope_namespaces = NULL,
        scope_namespace_sets = NULL,
        import_globals_cache = NULL,
        s3_package_cache = NULL,
        s3_package_cache_state = NULL,
        s4_document_sources = NULL,
        s4_names_by_uri = NULL,
        s4_document_state = NULL,
        namespace_poll_time = -Inf,
        namespace_poll_mtime = NULL,
        refresh_scope_cache = function(uris) {
            if (is.null(private$scope_contexts) ||
                    !identical(private$scope_index, self$index) ||
                    !identical(private$scope_uris, uris)) {
                private$scope_index <- self$index
                private$scope_uris <- uris
                private$scope_contexts <- collections::dict()
                private$scope_references <- collections::dict()
                private$scope_context_generations <- collections::dict()
                private$scope_reference_generations <- collections::dict()
                private$scope_namespaces <- collections::dict()
                private$scope_namespace_sets <- collections::dict()
            }
        },
        import_package_bindings = function(bindings, pkg, except = character(),
            include_lazydata = FALSE) {
            ns <- tryCatch(self$get_namespace(pkg), error = function(e) NULL)
            if (is.null(ns)) return(FALSE)
            nonfuncts <- ns$get_symbols(want_functs = FALSE, exported_only = TRUE)
            if (include_lazydata) {
                nonfuncts <- c(nonfuncts, ns$get_lazydata())
            }
            for (symbol in setdiff(nonfuncts, except)) {
                bindings[[symbol]] <- NULL
            }
            for (symbol in setdiff(ns$get_symbols(want_functs = TRUE, exported_only = TRUE), except)) {
                bindings[[symbol]] <- ns$get_diagnostic_stub(symbol)
            }
            TRUE
        },
        package_import_bindings = function(package_root) {
            if (is.null(package_root) || !length(package_root) || !nzchar(package_root)) {
                return(list())
            }
            key <- index_normalize_path(package_root)
            desc_file <- file.path(package_root, "DESCRIPTION")
            ns_file <- file.path(package_root, "NAMESPACE")
            desc_mt <- if (file.exists(desc_file)) as.numeric(file.mtime(desc_file)) else NA_real_
            ns_mt <- if (file.exists(ns_file)) as.numeric(file.mtime(ns_file)) else NA_real_
            cached <- private$import_globals_cache$get(key, NULL)
            is_fresh <- !is.null(cached) &&
                identical(cached$desc_mt, desc_mt) &&
                identical(cached$ns_mt, ns_mt) &&
                !any(vapply(cached$missing_pkgs, function(pkg) {
                    !is.null(tryCatch(self$get_namespace(pkg), error = function(e) NULL))
                }, logical(1L)))
            if (is_fresh) {
                return(cached$bindings)
            }
            bindings <- new.env(hash = TRUE, parent = emptyenv())
            missing_pkgs <- character()
            for (pkg in extract_depends_packages(desc_file)) {
                if (!private$import_package_bindings(bindings, pkg, include_lazydata = TRUE)) {
                    missing_pkgs <- c(missing_pkgs, pkg)
                }
            }
            ns_imports <- extract_namespace_imports(ns_file)
            for (directive in ns_imports$directives) {
                if (directive$type == "import") {
                    for (pkg in directive$packages) {
                        if (!private$import_package_bindings(
                            bindings, pkg, except = directive$except
                        )) {
                            missing_pkgs <- c(missing_pkgs, pkg)
                        }
                    }
                } else {
                    ns <- tryCatch(self$get_namespace(directive$package), error = function(e) NULL)
                    if (is.null(ns)) {
                        missing_pkgs <- c(missing_pkgs, directive$package)
                    }
                    for (i in seq_along(directive$symbols)) {
                        sym <- directive$symbols[[i]]
                        target <- directive$targets[[i]]
                        bindings[[sym]] <- if (is.null(ns)) {
                            any_args_function
                        } else {
                            ns$get_diagnostic_stub(target)
                        }
                    }
                }
            }
            result <- as.list(bindings, all.names = TRUE)
            self$diagnostics_globals_cache <- NULL
            private$import_globals_cache$set(key, list(
                desc_mt = desc_mt,
                ns_mt = ns_mt,
                missing_pkgs = unique(missing_pkgs),
                bindings = result
            ))
            result
        }
    ),
    public = list(
        root = NULL,
        workspace_for_uri = NULL,
        open_documents_only = FALSE,
        namespaces = NULL,
        global_env = NULL,
        documents = NULL,
        index = NULL,

        # from NAMESPACE importFrom()
        imported_objects = NULL,
        # from NAMESPACE import()
        imported_packages = NULL,
        namespace_file_mt = NULL,

        startup_packages = NULL,
        package_context = NULL,
        startup_member_packages = NULL,
        loaded_packages = NULL,
        help_cache = NULL,
        parse_cache = NULL,  # Performance: Cache parse results by content hash
        diagnostics_cache = NULL,  # Performance: Cache diagnostics by content hash
        diagnostics_globals_cache = NULL,
        type_hierarchy_cache = NULL,
        member_metadata = NULL,
        analysis_caches = NULL,
        spec_cache = NULL,
        s3_metadata = NULL,
        s3_revision = 0L,
        source_clock = NULL,
        s3_hint_workers = NULL,

        initialize = function(root, open_documents_only = FALSE, package_context = NULL) {
            self$source_clock <- new.env(parent = emptyenv())
            self$source_clock$revision <- 0
            self$package_context <- package_context
            self$open_documents_only <- open_documents_only
            self$root <- root
            self$documents <- collections::dict()
            self$index <- if (!open_documents_only) WorkspaceIndex$new(root)
            self$imported_objects <- collections::dict()
            self$imported_packages <- character(0)
            self$global_env <- GlobalEnv$new(self$documents)
            self$namespaces <- collections::dict()
            # Internally packages are kept in attach order; resolution searches
            # in reverse. The host supplies the order returned by search().
            self$startup_packages <- if (!is.null(package_context)) rev(package_context$attached)
                else if (open_documents_only) startup_packages else workspace_startup_packages()
            self$startup_member_packages <- character()
            self$loaded_packages <- self$startup_packages
            if (is.null(package_context)) {
                for (pkgname in self$loaded_packages) self$namespaces$set(pkgname, PackageNamespace$new(pkgname))
            }
            self$help_cache <- ByteLruCache$new(2 * 1024^2, 128L)
            parse_cache_mb <- lsp_settings$get("parse_cache_max_mb")
            if (!is.numeric(parse_cache_mb) || length(parse_cache_mb) != 1L ||
                    is.na(parse_cache_mb) || parse_cache_mb < 0) {
                parse_cache_mb <- 64
            }
            diagnostics_cache_mb <- lsp_settings$get(
                "diagnostics_cache_max_mb")
            if (!is.numeric(diagnostics_cache_mb) ||
                    length(diagnostics_cache_mb) != 1L ||
                    is.na(diagnostics_cache_mb) || diagnostics_cache_mb < 0) {
                diagnostics_cache_mb <- 16
            }
            self$parse_cache <- ByteLruCache$new(
                parse_cache_mb * 1024^2, max_entries = 10L)
            self$diagnostics_cache <- ByteLruCache$new(
                diagnostics_cache_mb * 1024^2, max_entries = 100L)
            self$diagnostics_globals_cache <- NULL
            private$import_globals_cache <- collections::dict()
            self$type_hierarchy_cache <- collections::dict()
            self$member_metadata <- MemberMetadataCache$new(32 * 1024^2, max_entries = 16L)
            if (!open_documents_only && isTRUE(lsp_settings$get("member_completion"))) {
                self$load_startup_members()
            }
            self$s3_metadata <- S3MetadataCache$new()
            private$s3_package_cache <- ByteLruCache$new(1024^2, max_entries = 64L)
            if (!open_documents_only && isTRUE(lsp_settings$get("s3_dispatch"))) {
                catalogs <- workspace_startup_s3()
                for (package in names(catalogs)) self$s3_metadata$set(package, catalogs[[package]])
            }
        },

        load_startup_members = function() {
            members <- workspace_startup_members()
            packages <- intersect(self$startup_packages, names(members))
            self$startup_member_packages <- union(intersect(self$startup_packages, self$startup_member_packages), packages)
            for (package in packages) {
                # A document may already have upgraded this dataset-only
                # seed to a complete namespace model. Keep that valid model.
                current <- self$member_metadata$catalog(package)
                if (isTRUE(nzchar(current$generation))) next
                self$member_metadata$set(package, members[[package]], protect = self$startup_member_packages)
            }
            invisible(NULL)
        },

        load_package = function(pkgname) {
            if (!(pkgname %in% self$loaded_packages)) {
                ns <- tryCatch(self$get_namespace(pkgname), error = function(e) NULL)
                logger$info("ns: ", ns)
                if (!is.null(ns)) {
                    self$loaded_packages <- c(self$loaded_packages, pkgname)
                    logger$info("loaded_packages: ", self$loaded_packages)
                }
            }
        },

        load_packages = function(packages) {
            for (package in packages) {
                self$load_package(package)
            }
        },

        document_uris_for_context = function(uri = NULL) {
            all_uris <- self$documents$keys()
            private$refresh_scope_cache(all_uris)
            if (is.null(uri) || !length(uri) || !nzchar(uri) ||
                    is.null(self$index) || !isTRUE(self$index$enabled)) {
                return(all_uris)
            }
            if (!self$index$contains_path(path_from_uri(uri))) {
                return(all_uris)
            }
            generation <- self$index$scope_generation(uri)
            if (private$scope_contexts$has(uri) &&
                    identical(private$scope_context_generations$get(uri), generation)) {
                return(private$scope_contexts$get(uri))
            }
            if (private$scope_namespaces$has(uri)) private$scope_namespaces$remove(uri)
            package_root <- self$index$package_root_for_uri(uri)
            result <- if (!is.null(package_root)) {
                all_uris[vapply(all_uris, function(document_uri) {
                    identical(
                        self$index$package_root_for_uri(document_uri),
                        package_root
                    )
                }, logical(1L))]
            } else {
                closure <- self$index$source_closure(uri)
                all_uris[vapply(all_uris, function(document_uri) {
                    index_canonical_uri(document_uri) %in% closure
                }, logical(1L))]
            }
            private$scope_contexts$set(uri, result)
            private$scope_context_generations$set(uri, generation)
            result
        },

        document_uris_for_references = function(definition_uri,
            context_uri = definition_uri) {
            all_uris <- self$documents$keys()
            private$refresh_scope_cache(all_uris)
            if (is.null(definition_uri) || !length(definition_uri) ||
                    !nzchar(definition_uri) || is.null(self$index) ||
                    !isTRUE(self$index$enabled)) {
                return(self$document_uris_for_context(context_uri))
            }
            definition_path <- path_from_uri(definition_uri)
            if (!self$index$contains_path(definition_path)) {
                return(self$document_uris_for_context(context_uri))
            }
            generation <- self$index$scope_generation(definition_uri, references = TRUE)
            if (private$scope_references$has(definition_uri) &&
                    identical(private$scope_reference_generations$get(definition_uri), generation)) {
                return(private$scope_references$get(definition_uri))
            }
            package_root <- self$index$package_root_for_uri(definition_uri)
            result <- if (!is.null(package_root)) {
                all_uris[vapply(all_uris, function(document_uri) {
                    identical(
                        self$index$package_root_for_uri(document_uri),
                        package_root
                    )
                }, logical(1L))]
            } else {
                closure <- self$index$dependent_closure(definition_uri)
                all_uris[vapply(all_uris, function(document_uri) {
                    index_canonical_uri(document_uri) %in% closure
                }, logical(1L))]
            }
            private$scope_references$set(definition_uri, result)
            private$scope_reference_generations$set(definition_uri, generation)
            result
        },

        loaded_packages_for_context = function(uri = NULL) {
            if (is.null(uri) || !length(uri) || !nzchar(uri) ||
                    is.null(self$index) || !isTRUE(self$index$enabled)) {
                return(self$loaded_packages)
            }
            packages <- union(self$startup_packages, self$imported_packages)
            for (document_uri in self$document_uris_for_context(uri)) {
                doc <- self$documents$get(document_uri, NULL)
                if (!is.null(doc)) packages <- union(packages, doc$loaded_packages)
            }
            packages
        },

        guess_namespace = function(object, isf = FALSE, uri = NULL) {
            if (!nzchar(object)) {
                return(NULL)
            }

            packages <- c(
                WORKSPACE,
                rev(self$loaded_packages_for_context(uri))
            )

            for (pkgname in packages) {
                ns <- self$get_namespace(pkgname, uri = uri)
                if (isf) {
                    if (!is.null(ns) && ns$exists_funct(object)) {
                        logger$info("guess namespace:", pkgname)
                        return(pkgname)
                    }
                } else {
                    if (!is.null(ns) && ns$exists(object)) {
                        logger$info("guess namespace:", pkgname)
                        return(pkgname)
                    }
                }
            }

            if (self$imported_objects$has(object)) {
                pkgname <- self$imported_objects$get(object)
                logger$info("object from:", pkgname)
                return(pkgname)
            }
            NULL
        },

        get_namespace = function(pkgname, uri = NULL) {
            if (pkgname == WORKSPACE) {
                if (is.null(uri)) {
                    self$global_env
                } else {
                    uris <- self$document_uris_for_context(uri)
                    if (!private$scope_namespaces$has(uri)) {
                        # Package files often share the same scope. Keep one
                        # aggregate symbol map for that set of documents.
                        key <- get_content_hash(uris)
                        if (!private$scope_namespace_sets$has(key)) {
                            private$scope_namespace_sets$set(key,
                                GlobalEnv$new(self$documents, uris))
                        }
                        private$scope_namespaces$set(uri,
                            private$scope_namespace_sets$get(key))
                    }
                    private$scope_namespaces$get(uri)
                }
            } else if (!is.null(self$package_context) && (!pkgname %in% self$package_context$installed ||
                    pkgname %in% self$package_context$unavailable)) {
                NULL
            } else if (self$namespaces$has(pkgname)) {
                self$namespaces$get(pkgname)
            } else if (length(find.package(pkgname, quiet = TRUE))) {
                ns <- tryCatch(PackageNamespace$new(pkgname), error = function(e) NULL)
                if (!is.null(ns)) {
                    self$namespaces$set(pkgname, ns)
                }
                ns
            } else {
                NULL
            }
        },

        get_signature = function(funct, pkgname = NULL, exported_only = TRUE,
            uri = NULL) {
            if (is.null(pkgname)) {
                pkgname <- self$guess_namespace(funct, isf = TRUE, uri = uri)
                if (is.null(pkgname)) {
                    return(NULL)
                }
            }
            ns <- self$get_namespace(pkgname, uri = uri)
            if (!is.null(ns)) {
                ns$get_signature(funct, exported_only = exported_only)
            }
        },

        get_formals = function(funct, pkgname = NULL, exported_only = TRUE,
            uri = NULL) {
            if (is.null(pkgname)) {
                pkgname <- self$guess_namespace(funct, isf = TRUE, uri = uri)
                if (is.null(pkgname)) {
                    return(NULL)
                }
            }
            ns <- self$get_namespace(pkgname, uri = uri)
            if (!is.null(ns)) {
                ns$get_formals(funct, exported_only = exported_only)
            }
        },

        get_help = function(topic, pkgname = NULL, uri = NULL) {
            if (is.null(pkgname)) {
                pkgname <- self$guess_namespace(topic, uri = uri)
            }
            if (!is.null(self$package_context) &&
                    (is.null(pkgname) || !(pkgname %in% c(WORKSPACE, self$package_context$installed)) ||
                        pkgname %in% self$package_context$unavailable)) return(NULL)
            # note: the parantheses are neccessary
            hfile <- tryCatch({
                if (is.null(pkgname)) {
                    utils::help((topic))
                } else {
                    utils::help((topic), (pkgname))
                }
            },
            error = function(e) character(0)
            )

            if (length(hfile) > 0) {
                identity <- tryCatch(package_metadata_help_identity(hfile), error = function(e) NULL)
                key <- digest::digest(list(paths = as.character(hfile), identity = identity,
                        context = package_metadata_help_context(), rich = lsp_settings$get("rich_documentation")), algo = "xxhash64")
                if (self$help_cache$has(key)) {
                    self$help_cache$get(key)
                } else {
                    result <- NULL

                    if (lsp_settings$get("rich_documentation") &&
                            requireNamespace("rmarkdown", quietly = TRUE) &&
                            rmarkdown::pandoc_available()) {
                        html <- get_help(hfile, "html")
                        # Make header look prettier:
                        pattern <- r"(<table.*?<td>(.*?)\s*{(.*?)}<\/td>.*?<\/table>\n*<h2>\s*(.*?)\s*<\/h2>)"
                        replacement <- r"(<b>\1</b> <i>{\2}</i><p>\3</p><hr/>)"
                        html <- gsub(pattern, replacement, html, perl = TRUE)
                        result <- html_to_markdown(html)
                    }

                    if (is.null(result)) {
                        result <- get_help(hfile, "text")
                        # Rd2txt and older help-cache entries can contain terminal
                        # overstrikes (e.g. "_\bA"). Editors render and copy plain
                        # characters. Preserve real underscores and indentation.
                        if (!is.null(result)) result <- gsub(".\b", "", result, perl = TRUE)
                    }

                    if (!is.null(result)) {
                        self$help_cache$set(key, result)
                    }
                    result
                }
            }
        },

        get_documentation = function(topic, pkgname = NULL, isf = FALSE,
            uri = NULL) {
            if (is.null(pkgname)) {
                pkgname <- self$guess_namespace(topic, isf = isf, uri = uri)
                if (is.null(pkgname)) {
                    return(NULL)
                }
            }
            ns <- self$get_namespace(pkgname, uri = uri)
            if (!is.null(ns)) {
                ns$get_documentation(topic)
            }
        },

        get_definition = function(symbol, pkgname = NULL, exported_only = TRUE,
            uri = NULL, content_scheme = NULL) {
            if (is.null(pkgname)) {
                pkgname <- self$guess_namespace(symbol, isf = FALSE, uri = uri)
                if (is.null(pkgname)) {
                    return(NULL)
                }
            }
            ns <- self$get_namespace(pkgname, uri = uri)
            if (!is.null(ns)) {
                if (inherits(ns, "PackageNamespace")) {
                    ns$get_definition(symbol, exported_only = exported_only,
                        content_scheme = content_scheme)
                } else {
                    ns$get_definition(symbol, exported_only = exported_only)
                }
            }
        },

        s4_declaration_uris = function(name) {
            # A miss needs neither a scope walk nor a scan over all package
            # files. Accepted parses and document transfers change this state.
            state <- c(self$s3_revision, self$documents$size())
            if (!identical(private$s4_document_state, state)) {
                documents <- self$documents$values()
                names_by_file <- lapply(documents, function(doc) {
                    if (identical(doc$version, doc$parse_data$version)) names(doc$parse_data$s4_declarations)
                })
                uris <- vapply(documents, function(doc) doc$uri, character(1L))
                by_name <- split(rep.int(uris, lengths(names_by_file)), unlist(names_by_file, use.names = FALSE))
                private$s4_document_sources <- list2env(by_name, hash = TRUE, parent = emptyenv())
                registered <- lengths(names_by_file) > 0L
                private$s4_names_by_uri <- list2env(stats::setNames(names_by_file[registered], uris[registered]),
                    hash = TRUE, parent = emptyenv())
                private$s4_document_state <- state
            }
            get0(name, private$s4_document_sources, inherits = FALSE, ifnotfound = character())
        },

        get_definitions_for_uri = function(uri) {
            parse_data <- self$get_parse_data(uri)
            if (is.null(parse_data)) {
                return(list())
            }
            parse_data$definitions
        },

        get_definitions_for_query = function(pattern) {
            if (!is.null(self$index) && isTRUE(self$index$enabled)) {
                result <- self$index$definitions_for_query(pattern)
                summaries <- self$index$summaries
                remaining <- setdiff(self$documents$keys(), summaries$keys())
                # Clients can spell a file URI differently from its index key.
                remaining <- Filter(function(uri) !summaries$has(index_canonical_uri(uri)), remaining)
                documents <- lapply(remaining, self$documents$get)
            } else {
                result <- list()
                documents <- self$documents$values()
            }
            for (doc in documents) {
                parse_data <- doc$parse_data
                if (is.null(parse_data)) next
                records <- class_search_definitions(parse_data$definitions, parse_data$class_data$declarations)
                if (!length(records)) next
                matches <- fuzzy_find(names(records), pattern)
                result <- c(result, lapply(
                    unname(records[matches]),
                    function(def) {
                        c(uri = doc$uri, def)
                    }
                ))
            }
            result
        },

        get_parse_data = function(uri) {
            self$documents$get(uri, NULL)$parse_data
        },

        invalidate_s3_context = function(uri = NULL) {
            previous <- self$s3_revision
            self$s3_revision <- previous + 1L
            # A normal edit changes only this document's registrations. Keep
            # a warm name map current without visiting unrelated documents.
            # A transfer, inventory change or unspecified invalidation still
            # rebuilds lazily on the next lookup.
            if (!is.null(uri) && !is.null(private$s4_document_state)) {
                count <- self$documents$size()
                if (identical(private$s4_document_state, c(previous, count))) {
                    doc <- self$documents$get(uri, NULL)
                    fresh <- if (!is.null(doc) && identical(doc$version, doc$parse_data$version)) names(doc$parse_data$s4_declarations)
                    old <- private$s4_names_by_uri[[uri]]
                    if (!identical(old, fresh)) {
                        for (name in setdiff(old, fresh)) {
                            remaining <- setdiff(private$s4_document_sources[[name]], uri)
                            if (length(remaining)) private$s4_document_sources[[name]] <- remaining
                            else rm(list = name, envir = private$s4_document_sources)
                        }
                        for (name in setdiff(fresh, old)) {
                            private$s4_document_sources[[name]] <- c(private$s4_document_sources[[name]], uri)
                        }
                        if (length(fresh)) private$s4_names_by_uri[[uri]] <- fresh
                        else if (length(old)) rm(list = uri, envir = private$s4_names_by_uri)
                    }
                    private$s4_document_state <- c(self$s3_revision, count)
                }
            }
            invisible(NULL)
        },

        get_s3_package_imports = function(uri) {
            # Check scalar revisions and small package vectors before querying
            # document scopes or iterating through individual disk summaries.
            state <- list(index = self$index, index_revision = self$index$revision,
                revision = self$s3_revision, documents = self$documents$size(),
                startup = self$startup_packages, imported = self$imported_packages)
            if (!identical(state, private$s3_package_cache_state)) {
                private$s3_package_cache$clear()
                private$s3_package_cache_state <- state
            }
            private$s3_package_cache$get(uri, NULL)
        },

        set_s3_package_imports = function(uri, packages) {
            private$s3_package_cache$set(uri, packages)
            invisible(NULL)
        },

        # An embedded workspace has no closed-file index. Drop aggregate
        # namespaces immediately because their symbol maps retain parse data.
        remove_open_document = function(uri) {
            workspace_track_source(self$documents$pop(uri))
            self$global_env <- GlobalEnv$new(self$documents)
            private$refresh_scope_cache(self$documents$keys())
            self$diagnostics_globals_cache <- NULL
            self$type_hierarchy_cache$clear()
            self$update_loaded_packages()
        },

        update_loaded_packages = function() {
            self$invalidate_s3_context()
            if (!is.null(self$package_context)) {
                self$loaded_packages <- self$startup_packages
                return(invisible(NULL))
            }
            loaded_packages <- union(self$startup_packages, self$imported_packages)
            for (doc in self$documents$values()) {
                loaded_packages <- union(loaded_packages, doc$loaded_packages)
            }
            self$loaded_packages <- loaded_packages
        },

        get_diagnostics_globals = function(uri = NULL) {
            if (!is.null(uri) && !is.null(self$index) &&
                    isTRUE(self$index$enabled)) {
                if (!self$index$files$size() && !self$index$discovering) {
                    self$index$discover(full = FALSE)
                }
                package_root <- self$index$package_root_for_uri(uri)
                import_root <- if (!is.null(package_root)) {
                    package_root
                } else if (is_package(self$root)) {
                    self$root
                } else {
                    NULL
                }
                globals <- list2env(
                    private$package_import_bindings(import_root),
                    hash = TRUE,
                    parent = emptyenv()
                )
                uris <- if (is.null(package_root)) {
                    self$index$source_closure(uri, update = TRUE)
                } else {
                    self$index$package_source_uris(package_root)
                }
                for (summary_uri in uris) {
                    summary <- self$index$summaries$get(summary_uri, NULL)
                    if (is.null(summary)) {
                        if (is.null(self$index$task_manager)) {
                            summary <- self$index$update_path(path_from_uri(summary_uri))
                        } else {
                            self$index$queue_path(path_from_uri(summary_uri), invalidate = FALSE)
                        }
                    }
                    if (is.null(summary)) next
                    doc <- self$documents$get(summary_uri, NULL)
                    parse_data <- if (!is.null(doc)) doc$parse_data else NULL
                    if (!is.null(parse_data) && (!identical(doc$content, doc$parsed_content) ||
                                !identical(doc$version, parse_data$version) ||
                                !identical(doc$index_content_hash, summary$content_hash))) parse_data <- NULL
                    if (!is.null(parse_data)) {
                        for (symbol in parse_data$nonfuncts) {
                            if (nzchar(symbol) &&
                                    !exists(symbol, envir = globals, inherits = FALSE)) {
                                globals[[symbol]] <- NULL
                            }
                        }
                        for (symbol in names(parse_data$functions)) {
                            if (nzchar(symbol)) {
                                globals[[symbol]] <- parse_data$functions[[symbol]]
                            }
                        }
                    } else {
                        for (symbol in names(summary$definitions)) {
                            if (!nzchar(symbol)) next
                            fn <- if (!is.null(summary$functions)) {
                                summary$functions[[symbol]]
                            } else {
                                NULL
                            }
                            if (!is.null(fn)) {
                                globals[[symbol]] <- fn
                            } else if (!exists(symbol, envir = globals, inherits = FALSE)) {
                                globals[[symbol]] <- NULL
                            }
                        }
                    }
                }
                return(globals)
            }
            import_bindings <- if (is_package(self$root)) {
                private$package_import_bindings(self$root)
            } else {
                list()
            }
            if (!is.null(self$diagnostics_globals_cache)) {
                return(self$diagnostics_globals_cache)
            }
            globals <- list2env(
                import_bindings,
                hash = TRUE,
                parent = emptyenv()
            )
            if (is_package(self$root)) {
                source_dir <- normalizePath(
                    file.path(self$root, "R"),
                    winslash = "/",
                    mustWork = FALSE
                )
                for (doc in self$documents$values()) {
                    document_dir <- normalizePath(
                        dirname(path_from_uri(doc$uri)),
                        winslash = "/",
                        mustWork = FALSE
                    )
                    if (document_dir != source_dir) next
                    parse_data <- doc$parse_data
                    if (is.null(parse_data)) next
                    for (symbol in parse_data$nonfuncts) {
                        if (nzchar(symbol) &&
                                !exists(symbol, envir = globals, inherits = FALSE)) {
                            globals[[symbol]] <- NULL
                        }
                    }
                    list2env(parse_data$functions, globals)
                }
            }
            self$diagnostics_globals_cache <- globals
            globals
        },

        update_parse_data = function(uri, parse_data) {
            doc <- self$documents$get(uri)
            workspace_track_source(doc, self$source_clock)
            previous_parse <- doc$parse_data
            if (is.null(previous_parse)) previous_parse <- doc$superseded_parse_data
            diagnostics_changed <- !identical(previous_parse$nonfuncts, parse_data$nonfuncts) ||
                !identical(previous_parse$functions, parse_data$functions)
            self$diagnostics_globals_cache <- NULL
            self$type_hierarchy_cache$clear()
            # Indexed providers can publish immediately. Legacy providers
            # materialize main-process XML through parse_data_xml on demand.
            doc$update_parse_data(parse_data)
            self$invalidate_s3_context(uri)
            if (!is.null(self$index)) self$index$finish_document(uri)
            if (!is.null(self$index) && isTRUE(self$index$enabled)) {
                index_uri <- index_canonical_uri(uri)
                previous <- self$index$summaries$get(index_uri, NULL)
                cacheable <- if (is.null(previous)) {
                    !isTRUE(doc$is_open)
                } else {
                    !isFALSE(previous$cacheable)
                }
                summary <- self$index$update_content(
                    uri, doc$content, metadata = doc$disk_metadata, cacheable = cacheable,
                    parse_data = if (isTRUE(parse_data$parse_error) ||
                            !is.null(parse_data$source_specs)) parse_data else NULL)
                doc$index_content_hash <- summary$content_hash
                if (is.null(parse_data$source_specs) && !is.null(summary) &&
                        !isTRUE(parse_data$parse_error)) {
                    summary$definitions <- as.list(parse_data$definitions)
                    summary$functions <- as.list(parse_data$functions)
                    self$index$set_summary(summary)
                }
                if (diagnostics_changed) self$index$invalidate_document_diagnostics(uri)
            }
        },

        import_from_namespace_file = function() {
            if (length(self$root) == 0) {
                return(NULL)
            }
            namespace_file <- file.path(self$root, "NAMESPACE")
            if (!file.exists(namespace_file)) {
                return(NULL)
            }
            namespace_file_mt <- file.mtime(namespace_file)
            if (is.na(namespace_file_mt)) {
                return(NULL)
            }
            self$namespace_file_mt <- namespace_file_mt
            self$diagnostics_globals_cache <- NULL
            private$import_globals_cache$clear()
            if (!is.null(self$diagnostics_cache)) {
                self$diagnostics_cache$clear()
            }
            ns_imports <- extract_namespace_imports(namespace_file)
            if (length(ns_imports$packages)) {
                logger$info("load packages:", ns_imports$packages)
                self$load_packages(ns_imports$packages)
                self$imported_packages <- c(
                    self$imported_packages, ns_imports$packages)
            }
            for (object in names(ns_imports$objects)) {
                self$imported_objects$set(object, ns_imports$objects[[object]])
            }
            self$update_loaded_packages()
        },

        poll_namespace_file = function(throttle = FALSE) {
            now <- proc.time()[[3L]]
            if (isTRUE(throttle) && now - private$namespace_poll_time < 1 &&
                    identical(private$namespace_poll_mtime, self$namespace_file_mt)) {
                return(NULL)
            }
            private$namespace_poll_time <- now
            private$namespace_poll_mtime <- self$namespace_file_mt
            if (length(self$root) == 0) {
                return(NULL)
            }
            namespace_file <- file.path(self$root, "NAMESPACE")
            if (!file.exists(namespace_file)) {
                if (!is.null(self$namespace_file_mt)) {
                    self$namespace_file_mt <- NULL
                    self$imported_objects$clear()
                    self$imported_packages <- character(0)
                    self$diagnostics_globals_cache <- NULL
                    private$import_globals_cache$clear()
                    if (!is.null(self$diagnostics_cache)) {
                        self$diagnostics_cache$clear()
                    }
                    self$update_loaded_packages()
                    return(invisible(TRUE))
                }
                return(NULL)
            }
            namespace_file_mt <- file.mtime(namespace_file)
            # avoid change that is too recent
            if (is.na(namespace_file_mt) || Sys.time() - namespace_file_mt < 1) {
                return(NULL)
            }
            if (is.null(self$namespace_file_mt) || self$namespace_file_mt < namespace_file_mt) {
                self$imported_objects$clear()
                self$imported_packages <- character(0)
                self$import_from_namespace_file()
                return(invisible(TRUE))
            }
            NULL
        }
    )
)

extract_depends_packages <- function(desc_file) {
    if (!file.exists(desc_file)) {
        return(character())
    }
    depends <- tryCatch(
        read.dcf(desc_file, fields = "Depends")[1L, 1L],
        error = function(e) NA_character_
    )
    if (is.na(depends) || !nzchar(depends)) {
        return(character())
    }
    dep_pkgs <- trimws(strsplit(depends, ",", fixed = TRUE)[[1L]])
    dep_pkgs <- trimws(sub("\\s*\\([\\s\\S]*\\)$", "", dep_pkgs, perl = TRUE))
    setdiff(dep_pkgs[nzchar(dep_pkgs)], "R")
}

extract_namespace_imports <- function(namespace_file, unconditional = FALSE) {
    packages <- character()
    objects <- list()
    directives <- list()
    if (!file.exists(namespace_file)) {
        return(list(
            packages = packages,
            objects = objects,
            directives = directives
        ))
    }
    exprs <- tryCatch(
        parse(namespace_file, keep.source = FALSE),
        error = function(e) NULL
    )
    as_char <- function(args) {
        vapply(args, function(x) {
            if (is.character(x) || is.name(x)) as.character(x)[1L] else ""
        }, character(1L), USE.NAMES = FALSE)
    }
    parse_directive <- function(expr) {
        if (!is.call(expr) || !length(expr)) return(invisible(NULL))
        op <- as.character(expr[[1L]])[1L]
        if (op == "{") {
            for (sub_expr in as.list(expr[-1L])) {
                parse_directive(sub_expr)
            }
            return(invisible(NULL))
        }
        if (op == "if") {
            if (unconditional) return(invisible(NULL))
            cond <- tryCatch(
                isTRUE(eval(expr[[2L]], baseenv())),
                error = function(e) NA
            )
            if (is.na(cond)) {
                if (length(expr) >= 3L) parse_directive(expr[[3L]])
                if (length(expr) >= 4L) parse_directive(expr[[4L]])
            } else if (cond) {
                if (length(expr) >= 3L) parse_directive(expr[[3L]])
            } else if (length(expr) >= 4L) {
                parse_directive(expr[[4L]])
            }
            return(invisible(NULL))
        }
        if (op %in% c("=", "<-") && length(expr) >= 3L) {
            parse_directive(expr[[3L]])
            return(invisible(NULL))
        }
        if (length(expr) < 2L) return(invisible(NULL))
        args <- as.list(expr[-1L])
        arg_names <- names(args)
        if (op == "import") {
            is_except <- if (is.null(arg_names)) {
                rep(FALSE, length(args))
            } else {
                arg_names == "except"
            }
            pkgs <- as_char(args[!is_except])
            pkgs <- pkgs[nzchar(pkgs)]
            if (!length(pkgs)) return(invisible(NULL))
            except <- if (any(is_except)) {
                ex_expr <- args[is_except][[1L]]
                if (is.call(ex_expr) && identical(ex_expr[[1L]], quote(c))) {
                    as_char(as.list(ex_expr[-1L]))
                } else {
                    as_char(list(ex_expr))
                }
            } else {
                character()
            }
            except <- except[nzchar(except)]
            packages <<- c(packages, pkgs)
            directives[[length(directives) + 1L]] <<- list(
                type = "import",
                packages = pkgs,
                except = except
            )
        } else if (op %in% c("importFrom", "importMethodsFrom") && length(args) >= 2L) {
            pkg <- as_char(args[1L])
            if (!nzchar(pkg)) return(invisible(NULL))
            rest <- args[-1L]
            if (!is.null(names(rest)) && "except" %in% names(rest)) {
                return(invisible(NULL))
            }
            targets <- as_char(rest)
            aliases <- names(rest)
            syms <- targets
            if (!is.null(aliases)) {
                has_alias <- nzchar(aliases)
                syms[has_alias] <- aliases[has_alias]
            }
            keep <- nzchar(syms) & nzchar(targets)
            syms <- syms[keep]
            targets <- targets[keep]
            if (!length(syms)) return(invisible(NULL))
            if (op == "importFrom") {
                for (sym in syms) {
                    objects[[sym]] <<- pkg
                }
            }
            directives[[length(directives) + 1L]] <<- list(
                type = op,
                package = pkg,
                symbols = syms,
                targets = targets
            )
        }
    }
    for (expr in as.list(exprs)) {
        parse_directive(expr)
    }
    list(
        packages = unique(packages),
        objects = objects,
        directives = directives
    )
}

workspace_startup_s3_prepare <- function(requested) {
    callr::r(package_call(s3_prepare_packages),
        args = list(
            packages = requested$packages,
            cache_dir = requested$cache_dir,
            lib_paths = requested$lib_paths
        ),
        libpath = requested$lib_paths, system_profile = FALSE, user_profile = FALSE,
        timeout = worker_timeout(8, covr = 60))
}

# Share complete startup catalogs for matching worker inputs. Failed attempts
# retain partial catalogs and allow a later workspace to retry after a cooldown;
# active documents can also recover through asynchronous package resolution.
# Custom prepare hooks inject fault/cooldown fixtures in unit tests unless
# persist = TRUE explicitly opts into the shared disk bundle cache.
workspace_startup_s3_cache <- function(
    prepare = NULL,
    clock = function() proc.time()[[3L]],
    persist = is.null(prepare)) {
    cached <- list()
    previous <- NULL
    complete <- FALSE
    retry_at <- 0
    failures <- 0L
    force(prepare)
    force(clock)
    force(persist)
    function() {
        requested <- list(packages = workspace_startup_packages(), lib_paths = .libPaths(),
            cache_dir = package_metadata_cache_root())
        if (!identical(requested, previous)) {
            cached <<- list()
            complete <<- FALSE
            retry_at <<- 0
            failures <<- 0L
            previous <<- requested
        }
        if (complete || clock() < retry_at) return(cached)
        bundle_key <- if (isTRUE(persist)) {
            package_metadata_startup_bundle_key("startup-s3",
                requested$packages, requested$lib_paths)
        }
        if (!is.null(bundle_key)) {
            hit <- package_metadata_startup_s3_read(bundle_key, requested$packages)
            if (!is.null(hit)) {
                cached <<- hit
                complete <<- TRUE
                return(cached)
            }
        }
        runner <- if (is.null(prepare)) workspace_startup_s3_prepare else prepare
        result <- tryCatch(runner(requested),
            error = function(e) {
                logger$info("S3 startup metadata:", e)
                NULL
            })
        if (is.list(result)) {
            cached <<- result
            complete <<- package_metadata_startup_s3_complete(result, requested$packages)
            if (complete && !is.null(bundle_key)) {
                package_metadata_startup_s3_write(bundle_key, requested$packages, result)
            }
        }
        if (!complete) {
            failures <<- min(failures + 1L, 2L)
            # Start the cooldown after the worker finishes, including timeouts.
            retry_at <<- clock() + 30 * failures
        }
        cached
    }
}

workspace_startup_s3 <- workspace_startup_s3_cache()

workspace_startup_members_prepare <- function(requested) {
    callr::r(package_call(member_prepare_startup_data),
        args = c(requested, list(include_status = TRUE)),
        libpath = requested$lib_paths, system_profile = FALSE, user_profile = FALSE,
        timeout = worker_timeout(8, covr = 60))
}

# Startup datasets have no library() or namespace expression in the document.
# Prepare their bounded member models once in an isolated worker, then share
# only snapshots across workspaces. Failed workers can retry on a later setup.
workspace_startup_members_cache <- function(
    prepare = NULL,
    persist = is.null(prepare)) {
    cached <- list()
    previous <- NULL
    complete <- FALSE
    force(prepare)
    force(persist)
    function() {
        requested <- list(packages = workspace_startup_packages(), lib_paths = .libPaths(),
            cache_dir = package_metadata_cache_root())
        if (!identical(requested, previous)) {
            cached <<- list()
            complete <<- FALSE
            previous <<- requested
        }
        if (complete) return(cached)
        if (!length(requested$packages)) {
            cached <<- list()
            complete <<- TRUE
            return(cached)
        }
        bundle_key <- if (isTRUE(persist)) {
            package_metadata_startup_bundle_key("startup-members-bundle",
                requested$packages, requested$lib_paths)
        }
        if (!is.null(bundle_key)) {
            hit <- package_metadata_startup_members_read(bundle_key, requested$packages)
            if (!is.null(hit)) {
                cached <<- hit
                complete <<- TRUE
                return(cached)
            }
        }
        runner <- if (is.null(prepare)) workspace_startup_members_prepare else prepare
        result <- tryCatch(runner(requested),
            error = function(e) {
                logger$info("startup member metadata:", e)
                NULL
            })
        if (is.null(result)) return(cached)
        unpacked <- package_metadata_startup_members_unpack(result, requested$packages)
        if (!isTRUE(unpacked$valid)) return(cached)
        cached <<- unpacked$snapshots
        complete <<- isTRUE(unpacked$complete)
        if (complete && !is.null(bundle_key)) {
            package_metadata_startup_members_write(bundle_key, requested$packages, unpacked)
        }
        cached
    }
}

workspace_startup_members <- workspace_startup_members_cache()
