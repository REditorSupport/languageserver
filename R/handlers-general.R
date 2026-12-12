#' Remove common credential variables from the debug session header
#' @noRd
session_environment <- function(environment = Sys.getenv()) {
    sensitive <- grepl("(^|_)(PAT|TOKEN|PASSWORD|PASSWD|SECRET|API_KEY|ACCESS_KEY|PRIVATE_KEY|CLIENT_SECRET)($|_)",
        names(environment), ignore.case = TRUE)
    environment[sensitive] <- "<redacted>"
    as.list(environment)
}

#' `initialize` handler
#'
#' Handler to the `initialize` [Request].
#'
#' @noRd
on_initialize <- function(self, id, params) {
    trace <- params$trace
    if (!is.null(trace) && trace %in% c("messages", "verbose")) {
        lsp_settings$set("trace", TRUE)
    }

    logger$info("session: ", list(
        system = as.list(Sys.info()),
        pid = Sys.getpid(),
        wd = getwd(),
        args = commandArgs(),
        ver = unclass(R.version),
        locale = Sys.getlocale(),
        env = session_environment(),
        libpaths = .libPaths(),
        namespaces = local({
            nss <- loadedNamespaces()
            vs <- lapply(nss, function(ns) format(utils::packageVersion(ns)))
            names(vs) <- nss
            vs
        }),
        search = search()
    ))
    logger$info("initialization config: ", params)
    self$processId <- params$processId
    self$rootUri <- uri_escape_unicode(params$rootUri)
    self$rootPath <- path_from_uri(self$rootUri)
    
    if (is.list(params$workspaceFolders) && length(params$workspaceFolders) > 0) {
        logger$info("workspaceFolders provided: ", length(params$workspaceFolders))
        for (folder in params$workspaceFolders) {
            self$add_workspace(uri_escape_unicode(folder$uri))
        }
    } else {
        self$add_workspace(self$rootUri)
    }
    logger$info("workspaces initialized: ", self$workspaces$size())

    self$initializationOptions <- params$initializationOptions
    self$ClientInfo <- params$clientInfo
    self$ClientCapabilities <- params$capabilities
    server_capabilities <- update_server_capabilities(
        ServerCapabilities, self$ClientCapabilities)
    server_capabilities <- merge_list(
        server_capabilities,
        lsp_settings$get("server_capabilities"))
    server_capabilities <- disable_dynamic_formatting_capabilities(server_capabilities, self$ClientCapabilities)
    server_capabilities <- configure_code_action_documentation(self, server_capabilities)
    server_capabilities <- configure_text_document_content(self, server_capabilities)
    self$ServerCapabilities <- server_capabilities
    self$deliver(Response$new(id = id, result = list(capabilities = server_capabilities)))
}

#' `initialized` handler
#'
#' Handler to the `initialized` [Notification].
#'
#' @noRd
on_initialized <- function(self, params) {
    logger$info("on_initialized")
    register_backend_watches(self)
    sync_formatting_capabilities(self, initialized = TRUE)
    # a bit like devtools::load_all()
    self$load_workspaces()
    # TODO: result lint result of the package
    # lint_result <- lintr::lint_package(rootPath)
}

#' `shutdown` request handler
#'
#' Handler to the `shutdown` [Request].
#' @noRd
on_shutdown <- function(self, id, params) {
    self$shutdown_requested <- TRUE
    if (is.function(self$end_all_progress)) self$end_all_progress()
    if (!is.null(self$text_document_content)) self$text_document_content$clear()
    if (is.function(self$stop_task_managers)) self$stop_task_managers()
    if (!is.null(self$workspaces)) for (workspace in self$workspaces$values()) {
        index <- workspace$index
        if (isTRUE(index$cache_dirty)) index$checkpoint_cache()
    }
    self$deliver(Response$new(id = id, result = NULL))
}


#' `exit` notification handler
#'
#' Handler to the `exit` [Notification].
#' @noRd
on_exit <- function(self, params) {
    if (is.function(self$end_all_progress)) self$end_all_progress()
    if (!is.null(self$text_document_content)) self$text_document_content$clear()
    self$exit_flag <- TRUE
}

#' `cancel` request notification handler
#'
#' Handler to the `cancelRequest` [Notification].
#' @noRd
cancel_request <- function(self, params) {
    request_id <- params$id
    request_key <- request_id_key(request_id)
    if (!is.null(request_id)) {
        cancel_formatting_requests(self, id = request_id)
        check_implementation_requests(self, cancel_id = request_id)
    }
    if (!is.null(self$index_requests)) {
        if (!is.null(self$editor_index_requests)) self$editor_index_requests$pop(request_key, NULL)
        request <- self$index_requests$pop(request_key, NULL)
        if (!is.null(request$workspace) && is.null(request$lens_scan)) request$workspace$index$prune_pending <- TRUE
        if (!is.null(request)) self$deliver(ResponseErrorMessage$new(request$id, "RequestCancelled", "Request cancelled by client"))
    }
    for (uri in self$pending_replies$keys()) {
        queues <- self$pending_replies$get(uri)
        for (queue in queues) {
            retained <- list()
            while (queue$size()) {
                item <- queue$pop()
                if (identical(request_id_key(item$id), request_key)) {
                    if (!is.null(item$selection_task)) self$parse_task_manager$cancel(item$selection_task)
                    if (is.function(self$get_workspace)) s3_forget_hint_waiters(self$get_workspace(uri), uri, item$id)
                    self$deliver(ResponseErrorMessage$new(
                        item$id,
                        "RequestCancelled",
                        "Request cancelled by client"
                    ))
                } else {
                    retained[[length(retained) + 1L]] <- item
                }
            }
            for (item in retained) queue$push(item)
        }
    }
}
