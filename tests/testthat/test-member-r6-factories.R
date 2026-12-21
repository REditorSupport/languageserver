# A local namespace with the same inert factory syntax and native registration
# records as Arrow. No library is opened and the placeholder routines never run.
r6_factory_fixture <- function(reader = FALSE) {
    ns <- new.env(parent = new.env(parent = baseenv()))
    ns$ReadableFile <- R6::R6Class("ReadableFile", public = list(
        initialize = function(pointer) self$pointer <- pointer, pointer = NULL,
        ReadAt = function(position, nbytes = NULL) NULL
    ))
    ns$ReadableFile$create <- function(path) {
        io___ReadableFile__Open(clean_path_abs(path))
    }
    ns$io___ReadableFile__Open <- function(path) {
        .Call(`_arrow_io___ReadableFile__Open`, path)
    }
    environment(ns$ReadableFile$create) <- environment(ns$io___ReadableFile__Open) <- ns
    dll <- list(name = "arrow")
    exports <- "ReadableFile"
    symbols <- "_arrow_io___ReadableFile__Open"
    if (reader) {
        ns$RecordBatchFileReader <- R6::R6Class("RecordBatchFileReader", public = list(get_batch = function(i) NULL))
        ns$RecordBatchFileReader$create <- function(file) {
            if (inherits(file, c("raw", "Buffer"))) {
                file <- BufferReader$create(file)
            }
            assert_is(file, "InputStream")
            ipc___RecordBatchFileReader__Open(file)
        }
        ns$ipc___RecordBatchFileReader__Open <- function(file) {
            .Call(`_arrow_ipc___RecordBatchFileReader__Open`, file)
        }
        environment(ns$RecordBatchFileReader$create) <- environment(ns$ipc___RecordBatchFileReader__Open) <- ns
        exports <- c(exports, "RecordBatchFileReader")
        symbols <- c(symbols, "_arrow_ipc___RecordBatchFileReader__Open")
    }
    for (symbol in symbols) {
        ns[[symbol]] <- structure(list(name = symbol, dll = dll, numParameters = 1L), class = "CallRoutine")
    }
    input <- member_namespace_input(ns, package = "arrow", exports = exports)
    index <- member_package_index(input)
    member_prepare_r6_roots(index, input, ns)
    snapshot <- function(version = "26.0.1") {
        member_prepare_r6_factories(index, member_arrow_factory_contracts(ns, version, dll))
        index$roots <- member_public_roots(index, input)
        index$namespace_roots <- stats::setNames(index$roots, paste0("arrow::", names(index$roots)))
        member_index_freeze(index)
    }
    list(ns = ns, index = index, snapshot = snapshot)
}

test_that("Native return contracts require a matching version, factory, wrapper and DLL", {
    fixture <- r6_factory_fixture()
    expect_length(fixture$snapshot("27.0.0")$method_results, 0L)
    expect_length(fixture$snapshot("25.0.0")$method_results, 0L)
    fixture$ns$ReadableFile$create <- function(path) list(other = path)
    expect_length(fixture$snapshot()$method_results, 0L)

    fixture <- r6_factory_fixture()
    fixture$ns$io___ReadableFile__Open <- function(path) NULL
    expect_length(fixture$snapshot()$method_results, 0L)

    fixture <- r6_factory_fixture()
    fixture$ns[["_arrow_io___ReadableFile__Open"]]$dll <- list(name = "other")
    expect_length(fixture$snapshot()$method_results, 0L)

    fixture <- r6_factory_fixture()
    fixture$ns$.Call <- function(...) NULL
    expect_length(fixture$snapshot()$method_results, 0L)

    fixture <- r6_factory_fixture()
    marker <- withr::local_tempfile()
    remove("io___ReadableFile__Open", envir = fixture$ns)
    makeActiveBinding("io___ReadableFile__Open", function() writeLines("called", marker), fixture$ns)
    expect_length(fixture$snapshot()$method_results, 0L)
    expect_false(file.exists(marker))
})

test_that("factory cache identity changes when identical syntax resolves a different wrapper", {
    fixture <- r6_factory_fixture()
    ns <- fixture$ns
    generator <- ns$ReadableFile
    generator$parent_env <- baseenv()
    # Supply the version and DLL normally read from an installed namespace.
    testthat::local_mocked_bindings(
        member_r6_factory_contracts = function(ns, package) member_arrow_factory_contracts(ns, "26.0.1", list(name = "arrow")),
        .package = "languageserver"
    )
    key <- function() package_metadata_namespace_state(ns, "arrow")
    original <- key()
    expect_identical(key(), original)
    scope <- new.env(parent = ns)
    scope$io___ReadableFile__Open <- function(path) list(other = path)
    environment(generator$create) <- scope
    expect_false(identical(key(), original))
    expect_length(fixture$snapshot()$method_results, 0L)
})

test_that("Native factories use verified results without applying the initializer to the path", {
    snapshot <- r6_factory_fixture(reader = TRUE)$snapshot()
    index <- member_index_thaw(snapshot)
    infer <- function(expr) member_infer(expr, index)
    instance <- infer(quote(arrow::ReadableFile$create(path = "file")))
    expect_identical(instance$r6_class$name, "ReadableFile")
    expect_identical(instance$r6_role, "instance")
    expect_null(instance$fields$pointer$literal)
    expect_identical(infer(quote(arrow::ReadableFile$new("ptr")))$fields$pointer$literal, "ptr")
    expect_identical(infer(quote(arrow::ReadableFile$create(p = path)))$r6_role, "instance")
    reader <- infer(quote(arrow::RecordBatchFileReader$create(arrow::ReadableFile$create(path))))
    expect_identical(reader$r6_class$name, "RecordBatchFileReader")
    expect_true("get_batch" %in% names(reader$fields))
    expect_null(infer(quote(arrow::RecordBatchFileReader$create(path = f)))$r6_role)
    for (expr in list(quote(arrow::ReadableFile$create()), quote(arrow::ReadableFile$create(path = )),
            quote(arrow::ReadableFile$create(unknown = path)), quote(arrow::ReadableFile$create(path, path)),
            quote(arrow::ReadableFile$create(...)))) {
        expect_null(infer(expr)$r6_role)
    }
    snapshot$definitions[["ReadableFile$create"]] <- quote(function(path) NULL)
    index <- member_index_thaw(snapshot)
    expect_null(infer(quote(arrow::ReadableFile$create(path)))$r6_role)
})

test_that("A cached factory cannot replace an unbound or locally shadowed callable", {
    snapshot <- r6_factory_fixture()$snapshot()
    metadata <- MemberMetadataCache$new(1024^2)
    metadata$set("arrow", snapshot)
    labels <- function(...) {
        lines <- c(..., "value$")
        f <- provider_fixture(lines)
        f$workspace$member_metadata <- metadata
        items <- member_completion(f$uri, f$workspace, f$document, list(row = length(lines) - 1L, col = 6L), TRUE, 200L)
        vapply(items, `[[`, character(1L), "label")
    }
    use <- "value <- ReadableFile$create(path)"
    expect_length(labels(use), 0L)
    expect_true("ReadAt" %in% labels("library(arrow)", use))
    expect_true("ReadAt" %in% labels("F <- arrow::ReadableFile", "value <- F$create(path)"))
    expect_true("ReadAt" %in% labels("open <- arrow::ReadableFile$create", "value <- open(path)"))
    expect_true("ReadAt" %in% labels("api <- list(open = arrow::ReadableFile$create)", "value <- api$open(path)"))
    shadow <- "ReadableFile <- list(create = function(x) list(other = 1L))"
    expect_identical(labels("library(arrow)", shadow, use), "other")
    expect_identical(labels(shadow, use), "other")
    expect_length(labels("library(arrow)", "ReadableFile <- list()", use), 0L)
    expect_true("ReadAt" %in% labels(shadow, "value <- arrow::ReadableFile$create(path)"))
})
