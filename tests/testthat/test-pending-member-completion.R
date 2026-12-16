skip_on_cran()

pending_member_fixture <- function(lines) {
    fixture <- provider_fixture(lines)
    fixture$document$did_open()
    server <- new.env(parent = emptyenv())
    server$get_workspace <- function(...) fixture$workspace
    server$deliver <- function(reply) {
        server$response <- reply
    }
    server$pending_replies <- collections::dict()
    server$pending_replies$set(fixture$uri, list(`textDocument/completion` = collections::queue()))
    server$ClientCapabilities <- list(textDocument = list(completion = list(completionItem = list(
        snippetSupport = TRUE, labelDetailsSupport = TRUE))))
    fixture$server <- server
    fixture
}

pending_member_edit <- function(fixture, row, line) {
    doc <- fixture$document
    before <- doc$line0(row)
    changed <- range(position(row, 0L), doc$to_lsp_position(row, nchar(before)))
    doc$apply_content_changes(doc$version + 1L, list(list(range = changed, text = line)))
}

pending_member_request <- function(fixture, row, col) {
    fixture$server$response <- NULL
    text_document_completion(fixture$server, 1L, list(textDocument = list(uri = fixture$uri),
            position = fixture$document$to_lsp_position(row, col)))
    fixture$server$response$result
}

test_that("pending member prefix completion matches the accepted semantic response", {
    cases <- list(
        list(code = c("box <- list(alpha = 1L, amber = function(value) TRUE)", "box $ old"),
            line = "box $ al", col = 8L, labels = "alpha"),
        list(code = c("box <- list(alpha = 1L, amber = function(value) TRUE)", "box$old"),
            line = "box$aZZ", col = 5L, labels = c("alpha", "amber")),
        list(code = c("\u03b1 <- list(\u03b2eta = 1L)", "\u03b1$old"),
            line = "\u03b1$\u03b2", col = 3L, labels = "\u03b2eta"),
        list(code = c('Box <- R6::R6Class("Box", public = list(advance = function(x = 1) x))',
                "box <- Box$new()", "box$old"), line = "box$adv", col = 7L, labels = "advance"),
        list(code = c('Person <- methods::setClass("Person", slots = c(age = "numeric"))',
                "person <- Person()", "person@old"), line = "person@a", col = 8L, labels = "age"),
        list(code = c('Person <- S7::new_class("Person", properties = list(age = S7::class_double))',
                "person <- Person()", "person@old"), line = "person@a", col = 8L, labels = "age"),
        list(code = c('get_box <- function(x) UseMethod("get_box")',
                "get_box.fruit <- function(x) list(apple = 1L)", 'box <- get_box(structure(1L, class = "fruit"))',
                "box$old"), s3 = TRUE,
            line = "box$app", col = 7L, labels = "apple")
    )
    for (case in cases) {
        f <- pending_member_fixture(case$code)
        if (isTRUE(case$s3)) {
            f$workspace$s3_metadata <- S3MetadataCache$new()
            f$workspace$s3_metadata$set("base", s3_prepare_namespace("base"))
        }
        row <- length(case$code) - 1L
        pending_member_edit(f, row, case$line)
        pending <- pending_member_request(f, row, case$col)
        expect_setequal(vapply(pending$items, `[[`, "", "label"), case$labels)
        expect_identical(f$document$parse_data$version, 1L)
        parsed <- parse_document(f$uri, f$document$content, include_xml = FALSE)
        parsed$version <- f$document$version
        f$document$update_parse_data(parsed)
        expect_identical(pending, pending_member_request(f, row, case$col))
    }
})

test_that("a pending member edit waits for inherited parameter types in the same document", {
    f <- pending_member_fixture(c(
        'Box <- R6::R6Class("Box", public = list(read = function() list(first = 1)))',
        "#' @param item (`Box`) An input.", "described <- function(item) item",
        "#' @inheritParams described", "fn <- function(item) item$read()",
        "cached <- list()", "cached$foo <- fn(opaque())", "cached$old"))
    f$server$request_handlers <- list(`textDocument/completion` = text_document_completion)
    row <- length(f$document$content) - 1L
    pending_member_edit(f, row, "cached$f")
    expect_null(pending_member_request(f, row, 8L))
    parsed <- parse_document(f$uri, f$document$content, include_xml = FALSE)
    parsed$version <- f$document$version
    f$document$update_parse_data(parsed)
    expect_identical(drain_pending_replies(f$server, f$uri, parsed$version)$processed, 1L)
    delivered <- f$server$response$result
    expect_identical(vapply(delivered$items, `[[`, "", "label"), "foo")
    expect_identical(delivered, pending_member_request(f, row, 8L))
})

test_that("inheritance elsewhere in a package does not delay an ordinary member edit", {
    f <- pending_member_fixture(c("box <- list(alpha = 1L)", "box$old"))
    f$workspace$index <- list(package_has_hint_inheritance = function(uri) TRUE)
    expect_true(hint_package_inherits(f$workspace, f$document))
    pending_member_edit(f, 1L, "box$al")
    reply <- pending_member_request(f, 1L, 6L)
    expect_identical(vapply(reply$items, `[[`, "", "label"), "alpha")
    expect_identical(f$server$pending_replies$get(f$uri)[["textDocument/completion"]]$size(), 0L)
})

test_that("member semantic waits are preserved for dependencies and edits of other expressions", {
    for (setup in c("binding", "import", "local", "assignment", "receiver", "metadata", "s3_pending")) {
        lines <- switch(setup,
            local = c("box <- list(a = 1L)", "fun <- function() {", "box$old", "}"),
            assignment = c("box <- list(a = 1L)", "field <- box$old"),
            metadata = c("box <- pendingpkg::make()", "box$old"),
            c("box <- list(a = 1L)", "other <- list(b = TRUE)", "box$old"))
        f <- pending_member_fixture(lines)
        row <- if (setup == "local") 2L else length(lines) - 1L
        if (setup == "binding") pending_member_edit(f, 0L, "box <- list(other = TRUE)")
        if (setup == "import") pending_member_edit(f, 1L, "library(another)")
        if (setup == "metadata") {
            f$server$member_task_manager <- list(has = function(uri) TRUE)
            f$document$requested_packages <- list(namespace_packages = "pendingpkg")
        }
        if (setup == "s3_pending") {
            testthat::local_mocked_bindings(s3_metadata_waiting = function(self, uri, document, ...) {
                identical(document$version, document$parse_data$version)
            }, .package = "languageserver")
        }
        line <- switch(setup, assignment = "field <- box$a", receiver = "other$b", "box$a")
        pending_member_edit(f, row, line)
        expect_null(pending_member_request(f, row, nchar(line)), info = setup)
        expect_equal(f$server$pending_replies$get(f$uri)[["textDocument/completion"]]$size(), 1L,
            info = setup)
    }
})

test_that("an accepted receiver uses the live package catalog on every pending request", {
    f <- pending_member_fixture(c("library(recoveryfixture)", "observations$old"))
    f$workspace$member_metadata <- MemberMetadataCache$new(32 * 1024^2)
    set_field <- function(name) {
        index <- member_generic_index("recoveryfixture")
        index$roots <- list(observations = member_value(type = "list",
                fields = stats::setNames(list(member_literal(1L)), name)))
        f$workspace$member_metadata$set("recoveryfixture", member_index_freeze(index))
    }
    pending_member_edit(f, 1L, "observations$field")
    for (name in c("old_field", "fresh_field")) {
        set_field(name)
        result <- pending_member_request(f, 1L, 13L)
        expect_identical(vapply(result$items, `[[`, "", "label"), name)
    }
    parsed <- parse_document(f$uri, f$document$content, include_xml = FALSE)
    parsed$version <- f$document$version
    f$document$update_parse_data(parsed)
    expect_identical(result, pending_member_request(f, 1L, 13L))
})
