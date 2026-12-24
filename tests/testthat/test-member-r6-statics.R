r6_static_fixture <- function(bindings) {
    ns <- list2env(bindings, parent = baseenv())
    input <- member_namespace_input(ns, package = "staticfixture", exports = names(bindings))
    index <- member_package_index(input)
    member_prepare_r6_roots(index, input, ns)
    index$roots <- member_public_roots(index, input)
    index$namespace_roots <- stats::setNames(index$roots, paste0("staticfixture::", names(index$roots)))
    member_index_thaw(member_index_freeze(index))
}

r6_static_items <- function(index, lines) {
    f <- provider_fixture(lines)
    f$workspace$member_metadata <- collections::dict()
    f$workspace$member_metadata$set("staticfixture", index)
    point <- list(row = length(lines) - 1L, col = nchar(tail(lines, 1L)))
    items <- member_completion(f$uri, f$workspace, f$document, point, TRUE, 200L)
    if (!length(items)) return(list())
    stats::setNames(items, vapply(items, `[[`, character(1L), "label"))
}

test_that("bounded R6 exports retain only their own callable definitions across aliases", {
    Box <- R6::R6Class("Box", public = list(payload = 1L))
    Box$create <- function(path) list(source = path)
    Hidden <- R6::R6Class("Hidden")
    Hidden$discard <- function(path) list(other = path)
    full <- r6_static_fixture(list(Box = Box, Hidden = Hidden))
    index <- member_generic_index("")
    index$package <- "staticfixture"
    member_public_r6_roots(index, full, c(A = "Box", B = "Box"))
    index$namespace_roots <- stats::setNames(index$roots, paste0("staticfixture::", names(index$roots)))
    model <- member_index_thaw(member_index_freeze(index))
    expect_identical(names(model$package_roots), "Box")
    expect_length(model$definitions, 1L)
    expect_identical(r6_static_items(model, "staticfixture::A$")$create$detail, "create(path)")
    expect_identical(names(r6_static_items(model, c("library(staticfixture)", "B$create(path)$"))), "source")
})

test_that("Package R6 generators expose custom methods without invoking their bindings", {
    marker <- withr::local_tempfile()
    Box <- R6::R6Class("Box", public = list(
        initialize = function(size = 1L) writeLines("initialize", marker)
    ))
    Box$create <- function(path) {
        writeLines("create", marker)
        list(source = path)
    }
    makeActiveBinding("active_factory", function() writeLines("active", marker), Box)
    delayedAssign("deferred_factory", writeLines("promise", marker), assign.env = Box)
    index <- r6_static_fixture(list(Box = Box))
    items <- r6_static_items(index, "staticfixture::Box$")
    expect_setequal(names(items), c("create", "new"))
    expect_identical(items$new$detail, "new(size = 1L)")
    expect_identical(items$create$detail, "create(path)")
    expect_identical(items$create$kind, CompletionItemKind$Method)
    expect_identical(names(r6_static_items(index, "staticfixture::Box$create(path)$")), "source")
    expect_identical(names(r6_static_items(index, c("library(staticfixture)", "B <- Box", "B$create(path)$"))), "source")
    expect_false(file.exists(marker))
})

test_that("generator methods retain their caller's self argument", {
    Box <- R6::R6Class("Box")
    Box$create <- function(self) self
    index <- r6_static_fixture(list(Box = Box))
    for (code in list(
        "staticfixture::Box$create(list(other = 1))$",
        c("library(staticfixture)", "Box$create(self = list(other = 1))$"),
        c("open <- staticfixture::Box$create", "open(list(other = 1))$"),
        c("api <- list(open = staticfixture::Box$create)", "api$open(list(other = 1))$")
    )) {
        expect_identical(names(r6_static_items(index, code)), "other")
    }
})

test_that("Package R6 generator overrides and named functions retain their own signatures", {
    Box <- R6::R6Class("Box", public = list(payload = 1L))
    Box$new <- function(other) list(replacement = other)
    environment(Box$new) <- Box
    factory <- eval(str2lang("function(source, verbose = FALSE) list(named = source)"), baseenv())
    Box$load <- factory
    index <- r6_static_fixture(list(Box = Box, factory = factory))
    items <- r6_static_items(index, "staticfixture::Box$")
    expect_identical(items$new$detail, "new(other)")
    expect_identical(names(r6_static_items(index, "staticfixture::Box$new(1L)$")), "replacement")
    expect_identical(items$load$detail, "load(source, verbose = FALSE)")
    expect_identical(items$load$data$function_id, "factory")
    expect_identical(names(r6_static_items(index, "staticfixture::Box$load(path)$")), "named")

    bounded <- member_generic_index("")
    bounded$package <- "staticfixture"
    member_public_r6_roots(bounded, index, c(Box = "Box"))
    bounded$namespace_roots[["staticfixture::Box"]] <- bounded$roots$Box
    for (model in list(index, bounded)) {
        f <- provider_fixture("staticfixture::Box$load(path)")
        f$workspace$member_metadata <- collections::dict()
        f$workspace$member_metadata$set("staticfixture", model)
        target <- member_definition_location(f$uri, f$workspace, f$document, list(row = 0L, col = 20L))
        expect_identical(target$key, "factory")
        expect_identical(target$body[[3L]], quote(list(named = source)))
    }
})

test_that("A generator built with a different R6 new() body still uses initialize()", {
    Box <- R6::R6Class("Box", public = list(initialize = function(path) NULL))
    # Binary packages carry the build-time R6 constructor with them.
    body(Box$new) <- substitute({
        invisible(NULL)
        construct
    }, list(construct = body(Box$new)))
    index <- r6_static_fixture(list(Box = Box))
    items <- r6_static_items(index, "staticfixture::Box$")
    expect_identical(names(items), "new")
    expect_identical(items$new$detail, "new(path)")
})
