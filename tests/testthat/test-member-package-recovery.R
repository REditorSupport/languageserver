skip_on_cran()

test_that("Incomplete namespace members retain syntax-confirmed package requests", {
    for (code in c("recoveryfixture::frame$", "recoveryfixture:::object@",
            "f(recoveryfixture::frame$", "recoveryfixture::frame$ # trailing comment",
            "function() { recoveryfixture::frame$", "bad <- )\nrecoveryfixture::frame$",
            "recoveryfixture::frame$\n# trailing comment")) {
        content <- strsplit(code, "\n", fixed = TRUE)[[1L]]
        parsed <- parse_document("file:///package-recovery.R", content)
        expect_true(parsed$parse_error, info = code)
        expect_identical(parsed$member_data$packages, "recoveryfixture", info = code)
    }
    expect_identical(member_incomplete_packages('"recoveryfixture"::frame$'), "recoveryfixture")
    expect_identical(member_incomplete_packages("f(firstfixture::frame, secondfixture::frame$"), "secondfixture")
})

test_that("Package recovery ignores comments, strings, and unrelated incomplete syntax", {
    for (content in list("# recoveryfixture::frame$", '"recoveryfixture::frame$"',
            '"recoveryfixture::frame$', "`recoveryfixture::frame$`",
            'f("recoveryfixture::frame$")$', "recoveryfixture::frame",
            "opaque(recoveryfixture", "`::`()$")) {
        expect_length(member_incomplete_packages(content), 0L)
    }
    expect_length(member_incomplete_packages(rep("# comment", 130L)), 0L)
    expect_length(member_incomplete_packages(strrep(" ", 65537L)), 0L)
})

test_that("Recovered namespace requests do not create source bindings", {
    content <- "data <- recoveryfixture::frame$"
    index <- member_document_index(content)
    expect_identical(index$packages, "recoveryfixture")
    expect_length(index$items, 0L)
    expect_length(index$bindings, 0L)
    expect_length(index$imports, 0L)
})

test_that("A dangling accessor retains earlier attachments in a wrapped block", {
    content <- c("{", "tryCatch(finally = library(exitfixture), expr = {",
        "  library(recoveryfixture)", "  observations$", "})", "}", "library(lastfixture)")
    uri <- "file:///wrapped-recovery.R"
    doc <- Document$new(uri, "r", 1L, content)
    parsed <- parse_document(uri, content)
    parsed$version <- 1L
    doc$update_parse_data(parsed)
    index <- member_generic_index("recoveryfixture")
    index$roots <- list(observations = member_value(type = "list", fields = list(column = member_literal(1L))))
    metadata <- MemberMetadataCache$new(32 * 1024^2)
    metadata$set("recoveryfixture", member_index_freeze(index))
    items <- member_completion(uri, list(member_metadata = metadata), doc,
        list(row = 3L, col = nchar(content[[4L]])), FALSE, 20L)
    expect_identical(vapply(items, `[[`, "", "label"), "column")
    packages <- function(imports) vapply(imports, function(item) member_name(item$expr[[2L]]), "")
    expect_identical(packages(parsed$member_data$imports), c("recoveryfixture", "lastfixture"))
    # A caller sourcing the incomplete script may replay only its intact roots.
    valid <- parsed$member_data$items[member_complete_item_ids(parsed)]
    expect_identical(packages(do.call(c, lapply(valid, `[[`, "imports"))), "lastfixture")
    for (scope in c("if (flag) {", "f <- function() {")) {
        scoped <- parse_document(uri, replace(content, 1L, scope))
        expect_length(scoped$member_data$recovered_imports, 0L)
    }

    lines <- c("suppressPackageStartupMessages({", "library(firstfixture)",
        "library(", "  uncertain", ")", "library(laterfixture)", "})")
    projection <- parse(text = lines, keep.source = TRUE)
    expect_identical(packages(member_projected_imports(projection, 3L)), "firstfixture")
})

test_that("incomplete R cells request metadata for their own verified receivers", {
    content <- c(
        "prosepkg::object$", "```{python}", "otherpkg::object$", "```",
        "```{r}", rep("# padding", 150L), "f(unusedpkg::object, modelpkg::make(", "  1L", ")$ # tail", "```",
        "```{r}", "g(privatepkg:::value@, next_arg)", "```",
        "```{r}", 'quoted <- "unfinished', "fakepkg::object$", "```",
        "```{r}", '"stringpkg::object$"$', "```"
    )
    for (ext in c("Rmd", "qmd")) {
        uri <- paste0("file:///recovery.", ext)
        parsed <- parse_document(uri, content, is_rmarkdown = TRUE)
        expect_setequal(member_package_request(parsed)$namespace_packages, c("modelpkg", "privatepkg"))
        expect_length(parsed$definitions, 0L)
    }
})

test_that("A dangling accessor in a first-written finally keeps its receiver in a Quarto cell", {
    content <- c("Prose", "```{r}", "tryCatch(finally = {", "  library(recoveryfixture)",
        "  observations$", "}, expr = TRUE)", "```")
    uri <- "file:///wrapped-recovery.qmd"
    doc <- Document$new(uri, "quarto", 1L, content)
    parsed <- parse_document(uri, content, is_rmarkdown = TRUE)
    parsed$version <- doc$version
    doc$update_parse_data(parsed)
    snapshot <- member_generic_index("recoveryfixture")
    snapshot$roots <- list(observations = member_value(type = "list", fields = list(column = member_literal(1L))))
    metadata <- MemberMetadataCache$new(32 * 1024^2)
    metadata$set("recoveryfixture", member_index_freeze(snapshot))
    items <- member_completion(uri, list(member_metadata = metadata), doc,
        list(row = 4L, col = nchar(content[[5L]])), FALSE, 20L)
    expect_identical(vapply(items, `[[`, "", "label"), "column")
})

test_that("a cold Quarto member request prepares its namespace before replying", {
    skip_on_cran()
    root <- withr::local_tempdir()
    client <- language_client(working_dir = root)
    path <- file.path(root, "cold.qmd")
    line <- 'processx::process$new("unused")$'
    did_open(client, path, text = c("```{r}", line, "```"), languageId = "quarto")
    reply <- respond_completion(client, path, c(1L, nchar(line)), retry = FALSE)
    labels <- vapply(reply$items, `[[`, character(1L), "label")
    expect_true("is_alive" %in% labels)
})

test_that("Parse recovery schedules namespace metadata without changing valid imports", {
    uri <- "file:///package-recovery-routing.R"
    doc <- Document$new(uri, language = "r", version = 1L, content = "recoveryfixture::frame$")
    workspace <- new.env(parent = emptyenv())
    workspace$documents <- collections::dict()
    workspace$documents$set(uri, doc)
    workspace$index <- list(topology_revision = 0L, enabled = FALSE)
    workspace$update_parse_data <- function(uri, data) doc$update_parse_data(data)
    workspace$update_loaded_packages <- function() stop("Incomplete syntax must retain valid imports")
    server <- new.env(parent = emptyenv())
    server$get_workspace <- function(...) workspace
    server$queue_pending_replies <- function(...) NULL
    tasks <- list()
    server$resolve_task_manager <- list(add_task = function(uri, task) {
        tasks[[length(tasks) + 1L]] <<- task
    })
    testthat::local_mocked_bindings(resolve_task = function(self, uri, document, packages,
        delay = 0, namespace_packages = character()) {
        list(packages = packages, namespace_packages = namespace_packages)
    }, .package = "languageserver")
    parsed <- parse_document(uri, doc$content)
    parse_callback(server, uri, 1L, parsed, cache = FALSE)
    expect_length(tasks, 1L)
    expect_identical(tasks[[1L]]$namespace_packages, "recoveryfixture")
    expect_length(tasks[[1L]]$packages, 0L)
    parse_callback(server, uri, 1L, parsed, cache = FALSE)
    expect_length(tasks, 1L)

    doc$loaded_packages <- "priorfixture"
    doc$requested_packages <- list(packages = "priorfixture", namespace_packages = "oldnamespace")
    doc$set_content(2L, c("bad <- )", "nextfixture::object@"))
    parsed <- parse_document(uri, doc$content)
    parse_callback(server, uri, 2L, parsed, cache = FALSE)
    expect_length(tasks, 2L)
    expect_identical(tasks[[2L]]$packages, "priorfixture")
    expect_identical(tasks[[2L]]$namespace_packages, c("oldnamespace", "nextfixture"))
    expect_identical(doc$loaded_packages, "priorfixture")

    doc$set_content(3L, c("library(stats)", "pkg::"))
    parsed <- parse_document(uri, doc$content)
    parse_callback(server, uri, 3L, parsed, cache = FALSE)
    expect_length(tasks, 3L)
    expect_identical(tasks[[3L]]$packages, c("priorfixture", "stats"))
    parse_callback(server, uri, 3L, parsed, cache = FALSE)
    expect_length(tasks, 3L)
})

test_that("complete and partial parses submit only enabled hint packages to workers", {
    prior <- lsp_settings$get("roxygen_type_hints")
    withr::defer(lsp_settings$set("roxygen_type_hints", prior))
    lsp_settings$set("roxygen_type_hints", FALSE)
    testthat::local_mocked_bindings(resolve_task = function(self, uri, document, packages, namespace_packages) {
        list(packages = packages, namespace_packages = namespace_packages)
    }, .package = "languageserver")
    for (partial in c(FALSE, TRUE)) {
        uri <- "file:///hint-package-routing.R"
        content <- c("#' @return (`doconly::Box`)", "make <- function() used::make()", if (partial) "unfinished <-")
        doc <- Document$new(uri, version = 1L, content = content)
        workspace <- Workspace$new(NULL)
        workspace$documents$set(uri, doc)
        sent <- NULL
        server <- list(get_workspace = function(...) workspace, queue_pending_replies = function(...) NULL,
            resolve_task_manager = list(add_task = function(uri, task) sent <<- task))
        parsed <- parse_document(uri, content, include_xml = FALSE)
        expect_identical(parsed$parse_error, partial)
        expect_identical(parsed$member_data$hint_only_packages, "doconly")
        parse_callback(server, uri, 1L, parsed, cache = FALSE)
        expect_identical(sent$namespace_packages, "used")
        expect_identical(doc$requested_packages, sent)
    }
})

package_recovery_wait_fixture <- function(code) {
    content <- strsplit(code, "\n", fixed = TRUE)[[1L]]
    uri <- "file:///package-recovery-wait.R"
    doc <- Document$new(uri, language = "r", version = 1L, content = content)
    parsed <- parse_document(uri, content)
    parsed$version <- 1L
    doc$update_parse_data(parsed)
    doc$requested_packages <- list(packages = character(), namespace_packages = "recoveryfixture")
    workspace <- list(documents = collections::dict(), member_metadata = collections::dict())
    workspace$documents$set(uri, doc)
    server <- new.env(parent = emptyenv())
    server$get_workspace <- function(...) workspace
    server$resolve_task_manager <- list(has = function(...) TRUE, promote = function(...) NULL)
    server$member_task_manager <- list(has = function(...) TRUE, promote = function(...) NULL)
    list(server = server, workspace = workspace, document = doc, uri = uri,
        point = list(row = length(content) - 1L, col = nchar(tail(content, 1L))))
}

test_that("Cold member requests wait for only the receiver's pending namespace", {
    for (code in c("recoveryfixture::frame$", "value <- recoveryfixture::frame\nvalue$")) {
        fixture <- package_recovery_wait_fixture(code)
        expect_true(member_metadata_waiting(fixture$server, fixture$uri, fixture$document, fixture$point))
        fixture$workspace$member_metadata$set("recoveryfixture", list(package = "recoveryfixture", roots = list()))
        expect_false(member_metadata_waiting(fixture$server, fixture$uri, fixture$document, fixture$point))
    }
    fixture <- package_recovery_wait_fixture("list(local = TRUE)$")
    expect_false(member_metadata_waiting(fixture$server, fixture$uri, fixture$document, fixture$point))
    fixture <- package_recovery_wait_fixture("recoveryfixture::frame$")
    fixture$server$member_task_manager <- list(has = function(...) FALSE)
    expect_false(member_metadata_waiting(fixture$server, fixture$uri, fixture$document, fixture$point))
})

test_that("Bare member receivers wait for a visible package that could supply them", {
    waiting <- function(lines, row = length(lines), ready = list()) {
        fixture <- package_recovery_wait_fixture(paste(lines, collapse = "\n"))
        fixture$document$requested_packages <- list(packages = c("firstfixture", "lastfixture"), namespace_packages = character())
        for (pkg in names(ready)) fixture$workspace$member_metadata$set(pkg, ready[[pkg]])
        point <- list(row = row - 1L, col = regexpr("$", lines[[row]], fixed = TRUE)[[1L]])
        member_metadata_waiting(fixture$server, fixture$uri, fixture$document, point)
    }
    imports <- c("library(firstfixture)", "library(lastfixture)")
    expect_true(waiting(c(imports, "observations$")))
    expect_false(waiting(c("observations$column", imports), 1L))
    expect_false(waiting(c(imports, "observations <- list(column = 1)", "observations$")))
    expect_false(waiting(c(imports, "function(observations) observations$")))
    expect_false(waiting(c(imports, "list(column = 1)$")))
    catalog <- list(roots = list(observations = member_literal(1L)))
    expect_false(waiting(c(imports, "observations$"), ready = list(lastfixture = catalog)))
    expect_true(waiting(c(imports, "observations$"), ready = list(firstfixture = catalog)))
    alias <- c(imports[[1L]], "suppressMessages({", "  x <- observations", "  copy <- x",
        imports[[2L]], "  copy$", "})")
    expect_true(waiting(alias, 6L, ready = list(lastfixture = catalog)))
    expect_false(waiting(alias, 6L, ready = list(firstfixture = catalog)))
    alias[[3L]] <- "  x <- observations; observations <- list(local = TRUE)"
    expect_true(waiting(alias, 6L, ready = list(lastfixture = catalog)))
})

test_that("Startup dataset-only catalogs wait for regular namespace objects", {
    for (code in c("recoveryfixture::frame$", "value <- recoveryfixture::frame\nvalue$",
            "list(known = recoveryfixture::observations, missing = recoveryfixture::frame)$missing$")) {
        fixture <- package_recovery_wait_fixture(code)
        partial <- list(package = "recoveryfixture", dataset_only = TRUE,
            roots = list(observations = member_value(type = "list", fields = list(column = member_literal(1L)))))
        fixture$workspace$member_metadata$set("recoveryfixture", partial)
        expect_true(member_metadata_waiting(fixture$server, fixture$uri, fixture$document, fixture$point), info = code)
        partial$dataset_only <- FALSE
        fixture$workspace$member_metadata$set("recoveryfixture", partial)
        expect_false(member_metadata_waiting(fixture$server, fixture$uri, fixture$document, fixture$point))
        partial$dataset_only <- TRUE
        partial$namespace_attempted <- TRUE
        fixture$workspace$member_metadata$set("recoveryfixture", partial)
        expect_false(member_metadata_waiting(fixture$server, fixture$uri, fixture$document, fixture$point))
        partial$error <- "failed namespace preparation"
        fixture$workspace$member_metadata$set("recoveryfixture", partial)
        expect_true(member_metadata_waiting(fixture$server, fixture$uri, fixture$document, fixture$point))
        fixture$server$member_task_manager <- list(has = function(...) FALSE)
        expect_false(member_metadata_waiting(fixture$server, fixture$uri, fixture$document, fixture$point))
    }
})

test_that("Readiness distinguishes dataset-only models in the member metadata cache", {
    fixture <- package_recovery_wait_fixture("recoveryfixture::frame$")
    fixture$workspace$member_metadata <- MemberMetadataCache$new(32 * 1024^2)
    fixture$server$get_workspace <- function(...) fixture$workspace
    index <- member_generic_index("")
    index$package <- "recoveryfixture"
    index$dataset_only <- TRUE
    index$roots <- list(observations = member_value(type = "list", fields = list(column = member_literal(1L))))
    fixture$workspace$member_metadata$set("recoveryfixture", member_index_freeze(index))
    expect_true(member_metadata_waiting(fixture$server, fixture$uri, fixture$document, fixture$point))
    index$namespace_attempted <- TRUE
    fixture$workspace$member_metadata$set("recoveryfixture", member_index_freeze(index))
    expect_false(member_metadata_waiting(fixture$server, fixture$uri, fixture$document, fixture$point))
})

test_that("Startup public datasets are usable before a namespace upgrade", {
    for (code in c("recoveryfixture::observations$", "value <- recoveryfixture::observations\nvalue$")) {
        fixture <- package_recovery_wait_fixture(code)
        fixture$workspace$member_metadata$set("recoveryfixture", list(package = "recoveryfixture", dataset_only = TRUE,
                roots = list(observations = member_value(type = "list", fields = list(column = member_literal(1L))))))
        expect_false(member_metadata_waiting(fixture$server, fixture$uri, fixture$document, fixture$point), info = code)
    }
    fixture <- package_recovery_wait_fixture("recoveryfixture:::observations$")
    fixture$workspace$member_metadata$set("recoveryfixture", list(package = "recoveryfixture", dataset_only = TRUE,
            roots = list(observations = member_value(type = "list", fields = list(column = member_literal(1L))))))
    expect_true(member_metadata_waiting(fixture$server, fixture$uri, fixture$document, fixture$point))
})

test_that("The first namespace member request queues independently of S3", {
    fixture <- package_recovery_wait_fixture("recoveryfixture::frame$")
    server <- fixture$server
    server$pending_replies <- collections::dict()
    queue <- collections::queue()
    server$pending_replies$set(fixture$uri, list(`textDocument/completion` = queue))
    server$ClientCapabilities <- list()
    fixture$workspace$member_metadata$set("recoveryfixture", list(package = "recoveryfixture", dataset_only = TRUE,
            roots = list(observations = member_value(type = "list", fields = list(column = member_literal(1L))))))
    replies <- list()
    server$deliver <- function(reply) replies[[length(replies) + 1L]] <<- reply
    promoted <- 0L
    server$member_task_manager$promote <- function(...) promoted <<- promoted + 1L
    text_document_completion(server, 1L, list(textDocument = list(uri = fixture$uri),
            position = list(line = fixture$point$row, character = fixture$point$col)))
    expect_length(replies, 0L)
    expect_equal(queue$size(), 1L)
    expect_identical(promoted, 1L)
})

test_that("Member worker failures wake pending namespace completion requests", {
    fixture <- package_recovery_wait_fixture("recoveryfixture::frame$")
    ready <- character()
    testthat::local_mocked_bindings(create_task = function(target, args, callback, error, ...) list(error = error),
        s3_queue_ready = function(self, uri) ready <<- c(ready, uri), .package = "languageserver")
    task <- resolve_member_task(fixture$server, fixture$uri, fixture$document, character(), "recoveryfixture")
    task$error(simpleError("worker failed"))
    expect_identical(ready, fixture$uri)
})
