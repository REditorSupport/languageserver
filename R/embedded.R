#' Start a message-based language server for open documents
#'
#' Creates an independent server in the current R runtime. This entry point is
#' suitable for dedicated webR workers and other hosts without subprocesses.
#' Send complete, unframed LSP JSON-RPC messages in arrival order. The host
#' forwards each returned string to its language client. On disposal, send
#' `shutdown` and `exit`, or release the function and its worker.
#'
#' The server uses the editor's text (including unsaved incremental changes)
#' and the R packages available in the runtime. Definitions, references and
#' rename consult open documents in the same workspace folder. Changes of
#' workspace folders regroup unsaved buffers. Project-wide renames require a
#' client that confirms annotated edits, except for lexical body locals and
#' standalone workspaces containing only untitled buffers. Changes are
#' applied immediately and parsed on demand before servicing a request. User
#' scripts are never sourced. Pull diagnostics report R syntax errors and, when lintr is installed,
#' its infix-spacing rule. They respect the diagnostics setting and do not load
#' project lint configuration. A diagnostics backend other than lintr receives
#' syntax diagnostics. Full-document formatting uses styler when installed.
#' Native formatter/backend selection and other workspace configuration keys
#' are not synchronized.
#'
#' @param package_context Optional function returning the package context of a
#'   separate R execution session. Return a list with character vectors
#'   `installed` (visible package names) and `attached` (first-to-last search
#'   order), or `NULL` to use this R interpreter's own library. The host makes
#'   compatible package files available on `.libPaths()` before sending a
#'   request. `attached` includes packages whose metadata is unavailable.
#'   The optional character vector `unavailable` identifies installed packages
#'   whose namespaces the analysis runtime cannot inspect. Their names can
#'   still complete. An unqualified name may resolve to a later package when
#'   an earlier package cannot be inspected.
#'   Change the optional `revision` to invalidate the server's package caches
#'   when package names and attachment order stay the same. R retains loaded
#'   namespaces and DLLs. When replacing or removing a package already loaded
#'   in the analysis runtime, the host must start a fresh R runtime (a new
#'   worker in webR), create a new dispatcher, and replay initialization and
#'   open documents.
#' @return A function taking a single JSON string and returning a character
#'   vector of unframed JSON replies. Notifications normally return `character(0)`.
#' @seealso [run()] for stdio and TCP transports, and the
#'   [embedded host guide](https://reditorsupport.github.io/languageserver/articles/embedded.html)
#'   for an initialization and editing example.
#' @export
run_embedded <- function(package_context = NULL) {
    if (!is.null(package_context) && !is.function(package_context)) stop("Expected a package context function")
    workspaces <- new.env(hash = TRUE, parent = emptyenv())
    folders <- character()
    context <- NULL
    capabilities <- NULL
    formatting <- FALSE
    diagnostics <- TRUE
    lint <- TRUE
    refresh_id <- 0
    generated <- NULL
    state <- "new"

    diagnostic_mode <- function() {
        if (!isTRUE(getOption("languageserver.diagnostics", diagnostics))) return("off")
        if (identical(getOption("languageserver.diagnostics_backend", if (lint) "lintr" else ""), "lintr")) {
            return("lintr")
        }
        "syntax"
    }

    workspace_for <- function(uri, roots = folders, pool = workspaces, create = FALSE) {
        key <- embedded_workspace_key(uri, roots, generated)
        previous <- pool[[key]]
        if (is.null(previous) && !create) return(NULL)
        if (is.null(previous) || !identical(previous$package_context, context)) {
            ws <- Workspace$new(NULL, open_documents_only = TRUE, package_context = context)
            # Namespace, help, member and document parse caches belong to one
            # package context. Keep editor text and versions across transitions.
            if (!is.null(previous)) for (doc in previous$documents$values()) {
                fresh <- Document$new(doc$uri, doc$language, doc$version, doc$content)
                fresh$did_open()
                ws$documents$set(doc$uri, fresh)
            }
            pool[[key]] <- ws
        }
        pool[[key]]
    }

    update_folders <- function(roots) {
        roots <- unique(as.character(roots))
        roots <- roots[nzchar(roots)]
        if (length(roots)) roots <- ifelse(endsWith(roots, "/"), roots, paste0(roots, "/"))
        roots <- roots[order(nchar(roots), decreasing = TRUE)]
        if (identical(roots, folders)) return()
        # Build the new scopes before swapping them. Preserve every unsaved
        # buffer and version, but discard parse caches for the old topology.
        next_pool <- new.env(hash = TRUE, parent = emptyenv())
        for (ws in as.list(workspaces)) for (doc in ws$documents$values()) {
            target <- workspace_for(doc$uri, roots, next_pool, create = TRUE)
            fresh <- Document$new(doc$uri, doc$language, doc$version, doc$content)
            fresh$did_open()
            target$documents$set(doc$uri, fresh)
        }
        folders <<- roots
        workspaces <<- next_pool
    }

    provide <- function(method, id, params, uri) {
        # Synchronize on requests only. Even if the host cannot supply a
        # snapshot, didOpen/didChange must retain every buffer edit.
        if (!is.null(package_context)) {
            latest <- embedded_package_context(package_context())
            if (!identical(context, latest)) {
                context <<- latest
                if (!is.null(generated)) generated$clear()
            }
        }
        if (identical(method, "workspace/textDocumentContent") && !is.null(generated)) {
            text <- generated$get(params$uri)
            if (is.null(text)) return(ResponseErrorMessage$new(id, "RequestFailed", "Document unavailable"))
            return(Response$new(id, list(text = text)))
        }
        if (identical(method, "completionItem/resolve")) {
            uri <- params$data$context_uri
            if (is.null(uri)) uri <- params$data$uri
            ws <- workspace_for(if (is.null(uri)) "" else uri)
            # Older completion items may lack a document URI. Resolve their
            # package metadata without retaining an empty workspace.
            if (is.null(ws) && is.null(uri)) {
                ws <- workspace_for("", pool = new.env(parent = emptyenv()), create = TRUE)
            }
            if (is.null(ws)) return(Response$new(id, params))
            if (!is.null(ws$package_context)) {
                pkg <- if (identical(params$data$type, "package")) completion_matching_name(params) else params$data$package
                if (length(pkg) == 1L && pkg %in% ws$package_context$unavailable) {
                    if (identical(params$data$type, "package")) {
                        params$documentation <- list(kind = "plaintext", value = sprintf(
                            "Package `%s` is installed in this session. Its namespace metadata is unavailable.", pkg))
                        return(Response$new(id, params))
                    }
                    return(ResponseErrorMessage$new(id, "RequestCancelled", "Package metadata is unavailable"))
                }
                if (length(pkg) == 1L && !pkg %in% c(WORKSPACE, ws$package_context$installed)) {
                    return(ResponseErrorMessage$new(id, "RequestCancelled", "The package is no longer available"))
                }
            }
            embedded_parse_open(ws)
            return(completion_item_resolve_reply(id, ws, params, capabilities$textDocument$completion))
        }
        if (is.null(uri)) return(ResponseErrorMessage$new(id, "MethodNotFound", method))
        if (embedded_generated_uri(uri, generated) && method %in% c(
            "textDocument/rename", "textDocument/prepareRename", "textDocument/formatting")) {
            return(ResponseErrorMessage$new(id, "RequestFailed", "Generated package source is read-only."))
        }
        ws <- workspace_for(uri)
        doc <- if (!is.null(ws)) ws$documents$get(uri, NULL)
        if (identical(method, "textDocument/diagnostic")) {
            mode <- diagnostic_mode()
            return(Response$new(id, embedded_diagnostics(doc, mode != "off", mode == "lintr", params$previousResultId)))
        }
        operation <- switch(method,
            "textDocument/completion" = function() completion_reply(id, uri, ws, doc, point,
                capabilities$textDocument$completion),
            "textDocument/hover" = function() hover_reply(id, uri, ws, doc, point),
            "textDocument/signatureHelp" = function() signature_reply(id, uri, ws, doc, point, capabilities),
            "textDocument/definition" = function() embedded_definition(id, uri, ws, doc, point, generated),
            "textDocument/references" = function() references_reply(id, uri, ws, doc, point,
                include_declaration = !isFALSE(params$context$includeDeclaration)),
            "textDocument/rename" = function() embedded_rename(id, uri, ws, doc, point,
                params, capabilities, folders, prepare = FALSE),
            "textDocument/prepareRename" = function() embedded_rename(id, uri, ws, doc, point,
                params, capabilities, folders, prepare = TRUE),
            "textDocument/documentHighlight" = function() document_highlight_reply(id, uri, ws, doc, point),
            "textDocument/documentSymbol" = function() document_symbol_reply(id, uri, ws, doc,
                capabilities$textDocument$documentSymbol),
            "textDocument/foldingRange" = function() document_folding_range_reply(id, uri, ws, doc),
            "textDocument/selectionRange" = function() selection_range_reply(id, uri, ws, doc,
                lapply(params$positions, doc$from_lsp_position)),
            "textDocument/semanticTokens/range" = function() semantic_tokens_range_reply(id, uri, ws, doc, params$range),
            "textDocument/semanticTokens/full" = function() semantic_tokens_full_reply(id, uri, ws, doc),
            "textDocument/formatting" = if (formatting) {
                function() Response$new(id, styler_document_edits(uri, doc, params$options))
            }
        )
        if (is.null(operation)) return(ResponseErrorMessage$new(id, "MethodNotFound", method))
        if (is.null(doc)) return(Response$new(id))
        if (identical(method, "textDocument/definition") && !identical(doc$version, doc$parse_data$version)) {
            early <- pending_local_definition(id, ws, doc, doc$from_lsp_position(params$position))
            if (!is.null(early)) return(early)
        }
        # Document structure belongs to the requested buffer. Interpolation
        # highlighting can also depend on imports and bindings in open peers.
        structural <- method %in% c("textDocument/documentSymbol", "textDocument/foldingRange",
            "textDocument/selectionRange")
        tokens <- method %in% c("textDocument/semanticTokens/full", "textDocument/semanticTokens/range")
        if ((structural || tokens) && (is.null(params$position) || is.null(ws$package_context))) {
            if (structural || is.null(semantic_interpolation_config(doc$parse_data))) {
                result <- operation()
                if (!is.null(result)) return(result)
            }
            embedded_parse_open(ws, list(doc))
            if (structural || is.null(semantic_interpolation_config(doc$parse_data))) {
                result <- operation()
                return(if (is.null(result)) Response$new(id) else result)
            }
        }
        embedded_parse_open(ws)
        point <- if (!is.null(params$position)) doc$from_lsp_position(params$position)
        if (!is.null(ws$package_context) && !is.null(point)) {
            blocked <- embedded_hidden_package(ws, doc, point)
            if (!is.null(blocked)) {
                if (identical(method, "textDocument/completion")) {
                    return(Response$new(id, list(isIncomplete = FALSE, items = list())))
                }
                if (identical(method, "textDocument/hover") && !is.null(blocked$range)) {
                    message <- package_hover_contents(blocked$name, ws$package_context)
                    return(Response$new(id, list(contents = message, range = blocked$range)))
                }
                return(Response$new(id))
            }
        }
        result <- operation()
        if (is.null(result)) Response$new(id) else result
    }

    dispatch <- function(packet) {
        method <- packet$method
        params <- packet$params
        id <- packet$id
        request <- !is.null(id)
        if (identical(method, "exit") && !request) {
            workspaces <<- NULL
            generated <<- NULL
            state <<- "closed"
            return(NULL)
        }
        if (state == "closed") return(NULL)
        if (identical(method, "initialize") && request && state == "new") {
            roots <- vapply(params$workspaceFolders, "[[", character(1), "uri")
            if (!length(roots)) roots <- params$rootUri
            update_folders(roots)
            capabilities <<- params$capabilities
            formatting <<- requireNamespace("styler", quietly = TRUE)
            state <<- "ready"
            features <- ServerCapabilities[c("positionEncoding", "textDocumentSync",
                "completionProvider", "hoverProvider", "signatureHelpProvider",
                "definitionProvider", "referencesProvider", "renameProvider",
                "documentSymbolProvider", "documentHighlightProvider", "foldingRangeProvider", "selectionRangeProvider",
                "semanticTokensProvider")]
            if (isTRUE(capabilities$textDocument$rename$prepareSupport)) features$renameProvider <- RenameOptions
            if (isTRUE(capabilities$workspace$workspaceFolders)) {
                features$workspace <- list(workspaceFolders = ServerCapabilities$workspace$workspaceFolders)
            }
            features$semanticTokensProvider$full <- TRUE
            features$semanticTokensProvider$range <- TRUE
            features$diagnosticProvider <- list(interFileDependencies = FALSE, workspaceDiagnostics = FALSE)
            features$documentFormattingProvider <- formatting
            if (is.list(capabilities$workspace$textDocumentContent)) {
                generated <<- TextDocumentContent$new()
                features$workspace$textDocumentContent <- list(schemes = list(generated$scheme))
            }
            return(Response$new(id, list(capabilities = features)))
        }
        if (state != "ready" || identical(method, "initialize")) {
            if (!request) return(NULL)
            code <- if (state == "new") "ServerNotInitialized" else "InvalidRequest"
            return(ResponseErrorMessage$new(id, code, paste("Server is", state)))
        }
        if (identical(method, "shutdown") && request) {
            workspaces <<- NULL
            generated <<- NULL
            state <<- "shutdown"
            return(Response$new(id))
        }

        uri <- params$textDocument$uri
        if (!request) {
            if (identical(method, "workspace/didChangeWorkspaceFolders")) {
                uris <- function(items) vapply(items, "[[", character(1), "uri")
                removed <- uris(params$event$removed)
                if (length(removed)) removed <- ifelse(endsWith(removed, "/"), removed, paste0(removed, "/"))
                update_folders(c(setdiff(folders, removed), uris(params$event$added)))
            }
            if (identical(method, "workspace/didChangeConfiguration")) {
                previous <- diagnostic_mode()
                settings <- params$settings
                if (!is.null(settings$r$lsp)) settings <- settings$r$lsp
                if (!is.null(settings$diagnostics)) diagnostics <<- isTRUE(settings$diagnostics)
                if (!is.null(settings$diagnostics_backend)) lint <<- identical(settings$diagnostics_backend, "lintr")
                if (!identical(previous, diagnostic_mode()) && isTRUE(capabilities$workspace$diagnostics$refreshSupport)) {
                    refresh_id <<- refresh_id + 1
                    return(Request$new(paste0("diagnostics-", refresh_id), "workspace/diagnostic/refresh"))
                }
            }
            if (!is.null(uri)) {
                ws <- workspace_for(uri, create = identical(method, "textDocument/didOpen"))
                if (!is.null(ws)) {
                    embedded_text_sync(ws, method, uri, params)
                    if (method == "textDocument/didClose" && !ws$documents$size()) {
                        rm(list = embedded_workspace_key(uri, folders, generated), envir = workspaces)
                    }
                }
            }
            return(NULL)
        }
        provide(method, id, params, uri)
    }

    function(message) {
        if (!is.character(message) || length(message) != 1L || is.na(message)) {
            stop("Expected one unframed JSON-RPC message string")
        }
        packet <- tryCatch(jsonlite::fromJSON(message, simplifyVector = FALSE), error = identity)
        if (inherits(packet, "error")) {
            return(as.character(ResponseErrorMessage$new(NULL, "ParseError", conditionMessage(packet))$to_json()))
        }
        if (is.list(packet) && is.null(packet$method) && !is.null(packet$id) &&
                any(c("result", "error") %in% names(packet))) return(character())
        if (!is.list(packet) || !identical(packet$jsonrpc, "2.0") ||
                !is.character(packet$method) || length(packet$method) != 1L) {
            return(as.character(ResponseErrorMessage$new(NULL, "InvalidRequest", "Expected a JSON-RPC method")$to_json()))
        }
        reply <- tryCatch(dispatch(packet), error = function(error) {
            if (!is.null(packet$id)) ResponseErrorMessage$new(packet$id, "InternalError", conditionMessage(error))
        })
        if (is.null(reply)) character() else as.character(reply$to_json())
    }
}

embedded_generated_uri <- function(uri, generated) {
    !is.null(generated) && startsWith(uri, paste0(generated$scheme, ":/"))
}

# CellUri.generate in VS Code keeps the notebook's authority, path and query.
# The cell handle and the base64url-encoded notebook scheme share its fragment.
embedded_notebook_uri <- function(uri) {
    if (!startsWith(uri, "vscode-notebook-cell:")) return(uri)
    fragment <- sub("^[^#]*#", "", uri)
    scheme <- "file"
    handle <- "^[WXYZabcdefz][0-6]+s"
    if (grepl(handle, fragment)) {
        encoded <- gsub("%3[dD]", "=", sub(handle, "", fragment))
        scheme <- tryCatch(rawToChar(jsonlite::base64_dec(chartr("-_", "+/", encoded))),
            error = function(e) "")
        if (!grepl("^[A-Za-z][A-Za-z0-9+.-]*$", scheme, useBytes = TRUE)) return(uri)
    }
    path <- sub("#.*$", "", substring(uri, nchar("vscode-notebook-cell:") + 1L))
    if (scheme == "file" && startsWith(path, "/") && !startsWith(path, "//")) path <- paste0("//", path)
    paste0(scheme, ":", path)
}

embedded_workspace_key <- function(uri, roots, generated = NULL) {
    # Keep language features available inside a package definition without
    # adding its declarations or references to any editable document's scope.
    if (embedded_generated_uri(uri, generated)) return(uri)
    folder <- roots[startsWith(embedded_notebook_uri(uri), roots)]
    if (length(folder)) folder[[1L]] else "<default>"
}

embedded_package_context <- function(context) {
    if (is.null(context)) return(NULL)
    if (!is.list(context) || !is.character(context$installed) || !is.character(context$attached) ||
            anyNA(context$installed) || anyNA(context$attached) ||
            any(!nzchar(context$installed)) || any(!nzchar(context$attached))) {
        stop("Expected installed and attached character vectors in the package context")
    }
    unavailable <- context$unavailable
    if (is.null(unavailable)) unavailable <- character()
    if (!is.character(unavailable) || anyNA(unavailable) || any(!nzchar(unavailable))) {
        stop("Expected unavailable package names as a character vector")
    }
    list(installed = unique(unname(context$installed)),
        attached = intersect(context$attached, context$installed),
        unavailable = intersect(unavailable, context$installed), revision = context$revision)
}

# The parser identifies the namespace qualifier separately from its member.
# A private tooling package may exist in this worker even when the user's
# runtime cannot load it. Keep its package title, symbols and help private.
#' @inheritParams server-objects
#' @noRd
embedded_hidden_package <- function(workspace, document, point) {
    visible <- setdiff(workspace$package_context$installed, workspace$package_context$unavailable)
    token <- document$detect_token(point)
    row <- member_navigation_token(document$parse_data, point)
    syntax <- document$parse_data$syntax_data
    # A string's physical escapes differ from a decoded glue expression. Its
    # providers perform namespace lookups against the projected workspace.
    if (row && syntax$token[[row]] == "STR_CONST") return(NULL)
    if (row && syntax$token[[row]] == "SYMBOL_PACKAGE") {
        name <- reference_symbol_names(syntax$text[[row]])
        if (name %in% visible) return(NULL)
        loc <- token$range
        return(list(name = name, range = range(
            document$to_lsp_position(loc$start$row, loc$start$col),
            document$to_lsp_position(loc$end$row, loc$end$col))))
    }
    if (!is.null(token$package) && !token$package %in% visible) return(list(name = token$package))
    NULL
}

# Locals declared in a function body are scoped to its document. Formals
# can also be named by callers in closed files, even though their key is local.
#' @inheritParams server-objects
#' @noRd
embedded_local_rename <- function(workspace, document, point) {
    parsed <- document$parse_data
    site <- glue_reference_site(workspace, document, point)
    index <- parsed$reference_index
    if (!is.null(site)) {
        if (!identical(site$target$kind, "lexical") || !identical(site$target$uri, document$uri)) return(FALSE)
        name <- site$name
        key <- site$key
    } else {
        row <- member_navigation_token(parsed, point)
        if (!row || !parsed$syntax_data$token[[row]] %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL") ||
                !is.null(data_mask_site(parsed, point)) ||
                !is.null(member_navigation_at(workspace, document, point)) ||
                !is.null(s4_reference_target(workspace, document, point, include_binding = TRUE))) return(FALSE)
        token <- document$detect_token(point)
        if (!identical(token$accessor, "") || !nzchar(token$token)) return(FALSE)
        name <- token$token
        key <- reference_key_at(index, token$range$start, name)
    }
    if (is.null(key) || !startsWith(key, "local:")) return(FALSE)
    definitions <- reference_indices(index, name, key)
    definitions <- definitions[index$is_definition[definitions]]
    if (!length(definitions)) return(FALSE)
    declarations <- vapply(definitions, function(i) navigation_token(parsed,
        index$line[[i]] + 1L, index$code_point_col[[i]] + 1L), integer(1L))
    all(declarations > 0L) && all(parsed$syntax_data$token[declarations] == "SYMBOL")
}

#' @inheritParams server-objects
#' @noRd
embedded_rename <- function(id, uri, workspace, document, point, params, capabilities, folders, prepare) {
    reply <- if (prepare) prepare_rename_reply(id, uri, workspace, document, point)
        else rename_reply(id, uri, workspace, document, point, params$newName)
    if (!is.null(reply$error) || is.null(reply$result)) return(reply)
    scratch <- !length(folders) && all(startsWith(as.character(workspace$documents$keys()), "untitled:"))
    if (scratch || (embedded_local_rename(workspace, document, point) &&
            (prepare || identical(names(reply$result$changes), uri)))) return(reply)
    edit <- capabilities$workspace$workspaceEdit
    if (!isTRUE(edit$documentChanges) || !is.list(edit$changeAnnotationSupport) ||
            !isTRUE(capabilities$textDocument$rename$honorsChangeAnnotations)) {
        return(ResponseErrorMessage$new(id, "RequestFailed",
            "Rename could miss references in closed files. Use a workspace-indexed language server for this symbol."))
    }
    if (prepare) return(reply)
    changes <- reply$result$changes
    if (!length(changes)) return(reply)
    documents <- lapply(names(changes), function(target) {
        target_document <- workspace$documents$get(target)
        edits <- lapply(changes[[target]], function(e) {
            e$annotationId <- "openDocuments"
            e
        })
        list(textDocument = list(uri = target, version = target_document$version), edits = edits)
    })
    Response$new(id, list(documentChanges = documents, changeAnnotations = list(
        openDocuments = list(label = "Rename in open documents only", needsConfirmation = TRUE,
            description = "Closed files have not been searched and their references will not be updated."))))
}

#' @inheritParams server-objects
#' @noRd
embedded_text_sync <- function(workspace, method, uri, params) {
    item <- params$textDocument
    documents <- workspace$documents
    doc <- documents$get(uri, NULL)
    if (method == "textDocument/didOpen") {
        doc <- Document$new(uri, item$languageId, item$version, split_document_lines(item$text))
        doc$did_open()
        documents$set(uri, doc)
    } else if (!is.null(doc)) {
        if (method == "textDocument/didChange" && item$version > doc$version) {
            doc$apply_content_changes(item$version, params$contentChanges)
        } else if (method == "textDocument/didSave" && !is.null(params$text)) {
            doc$set_content(doc$version, split_document_lines(params$text))
        } else if (method == "textDocument/didClose") {
            doc$did_close()
            workspace$remove_open_document(uri)
        }
    }
    invisible(NULL)
}

# Coalesce consecutive edits. A request may resolve a symbol in any other open
# buffer in the same workspace, including one which has never had a request.
#' @inheritParams server-objects
#' @noRd
embedded_parse_open <- function(workspace, documents = workspace$documents$values()) {
    changed <- FALSE
    for (doc in documents) {
        if (identical(doc$version, doc$parse_data$version) &&
                identical(doc$content, doc$parsed_content)) next
        parsed <- parse_document(doc$uri, doc$content, doc$is_rmarkdown, include_xml = FALSE,
            attachment_exclusions = doc$attachment_exclusions)
        parsed$version <- doc$version
        workspace$update_parse_data(doc$uri, parsed)
        doc$loaded_packages <- normalize_package_request(parsed$packages)
        changed <- TRUE
    }
    if (changed) workspace$update_loaded_packages()
    invisible(NULL)
}

# A native server can ask its client to open a temporary file. A worker's
# private filesystem is invisible to the editor. Expose only open buffers and
# generated documents which the client negotiated and can actually retrieve.
#' @inheritParams server-objects
#' @noRd
embedded_definition <- function(id, uri, workspace, document, point, generated) {
    reply <- definition_reply(id, uri, workspace, document, point, rootPath = NULL,
        text_document_content = generated)
    target <- reply$result
    if (is.null(target)) return(reply)
    single <- !is.null(target$uri)
    locations <- if (single) list(target) else target
    visible <- Filter(function(location) {
        is.character(location$uri) && (workspace$documents$has(location$uri) ||
            (!is.null(generated) && !is.null(generated$get(location$uri))))
    }, locations)
    if (!length(visible)) return(Response$new(id))
    Response$new(id, if (single) visible[[1L]] else visible)
}

# Pull only the requested buffer. Parse errors are available even in a minimal
# library. Explicit linters and parse_settings = FALSE keep project .lintr
# expressions outside a runtime created solely for editor analysis.
#' @inheritParams optional-server-objects
#' @noRd
embedded_diagnostics <- function(document, enabled, use_lintr, previous_id) {
    full <- list(kind = "full", items = list())
    if (!enabled || is.null(document)) return(full)
    use_lintr <- use_lintr && requireNamespace("lintr", quietly = TRUE)
    content <- document$content
    if (document$is_rmarkdown) {
        content <- literate_r_content(content, document$regions)
        hash <- literate_parse_hash(content, document$regions)
    } else {
        hash <- get_content_hash(content)
    }
    full$resultId <- paste0(hash, if (use_lintr) "-lintr" else "-syntax")
    if (identical(full$resultId, previous_id)) return(list(kind = "unchanged", resultId = full$resultId))

    if (document$is_rmarkdown) {
        items <- lapply(document$regions$cells, function(cell) {
            if (!cell$executable || !identical(tolower(cell$engine), "r") || cell$body_start > cell$body_end) return(list())
            rows <- seq.int(cell$body_start, cell$body_end)
            embedded_chunk_diagnostics(document, content[rows], cell$body_start - 1L, use_lintr)
        })
        if (length(items)) full$items <- unlist(items, recursive = FALSE)
    } else {
        full$items <- embedded_chunk_diagnostics(document, content, 0L, use_lintr)
    }
    full
}

#' @inheritParams server-objects
#' @noRd
embedded_chunk_diagnostics <- function(document, content, offset, use_lintr) {
    parsed <- tryCatch(parse(text = content, srcfile = srcfilecopy("<text>", content)), error = identity)
    if (inherits(parsed, "error")) return(list(embedded_syntax_diagnostic(parsed, document, content, offset)))
    if (!use_lintr) return(list())
    lints <- lintr::lint(text = paste(content, collapse = "\n"),
        linters = list(infix_spaces_linter = lintr::infix_spaces_linter()),
        cache = FALSE, parse_settings = FALSE)
    unname(lapply(lints, function(lint) {
        lint$line_number <- lint$line_number + offset
        diagnostic_from_lint(lint, document$content)
    }))
}

#' @inheritParams server-objects
#' @noRd
embedded_syntax_diagnostic <- function(error, document, content, offset) {
    header <- strsplit(conditionMessage(error), "\n", fixed = TRUE)[[1L]][[1L]]
    location <- "(?:^| \\()<text>:(\\d+):(\\d+)(?:: |\\)$)"
    row <- error$lineno
    col <- error$colno
    if (is.null(row) || is.null(col)) {
        row <- col <- 1L
        parsed <- regmatches(header, regexec(location, header, perl = TRUE))[[1L]]
        if (length(parsed)) {
            row <- as.numeric(parsed[[2L]])
            col <- as.numeric(parsed[[3L]])
        } else {
            # R < 4.3 gives only the line for errors such as a repeated formal.
            parsed <- regmatches(header, regexec(" on line ([0-9]+)$", header))[[1L]]
            if (length(parsed)) {
                row <- as.numeric(parsed[[2L]])
                header <- sub(" on line [0-9]+$", "", header)
            }
        }
    }
    header <- sub(location, "", header, perl = TRUE)
    # R reports unexpected EOF on a synthetic line after the final
    # newline. Keep the range inside the source chunk.
    line <- max(1L, min(row, length(content)))
    text <- content[[line]]
    width <- nchar(text)
    column <- if (row > line) width else
        index_physical_columns(max(0, col - 1), 1L, text, grepl("\t", text, fixed = TRUE))
    line <- offset + line - 1L
    list(source = "R", severity = DiagnosticSeverity$Error, message = header,
        range = range(document$to_lsp_position(line, min(column, width)),
            document$to_lsp_position(line, min(column + 1, width))))
}
