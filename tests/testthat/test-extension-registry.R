test_that("extension configuration loads a registry once per distinct package list", {
    calls <- list()
    local_mocked_bindings(load_analysis_extensions = function(packages) {
        calls[[length(calls) + 1L]] <<- packages
        if (length(packages)) list(package = packages[[1L]])
    })
    settings <- Settings$new()
    expect_null(settings$extension_providers)
    settings$set("extensions", list("palette.ext", "unit.ext", "palette.ext"))
    expect_identical(settings$get("extensions"), c("palette.ext", "unit.ext"))
    settings$set("extensions", c("palette.ext", "unit.ext"))
    expect_length(calls, 1L)
    expect_identical(settings$extension_providers$package, "palette.ext")
    settings$set("extensions", list())
    expect_null(settings$extension_providers)
    expect_identical(calls, list(c("palette.ext", "unit.ext"), character()))
})

test_that("only installed packages advertising the API can supply callbacks", {
    messages <- character()
    local_mocked_bindings(logger = list(error = function(...) {
        messages <<- c(messages, paste0(..., collapse = ""))
    }))
    expect_null(load_analysis_extensions(c("not.an.installed.test.extension", "stats")))
    expect_match(messages[[1L]], "not installed")
    expect_match(messages[[2L]], "DESCRIPTION", fixed = TRUE)
    expect_identical(extension_package_names(list(path = "./local-file.R")), character())
})

test_that("another package can contribute literal names using only the public test API", {
    # This fixture models an enum independently of frame inference or Polars.
    colors <- list(api_version = 1L, target = "palette", roots = "paint", selectors = "color",
        infer_call = function(call, ctx) NULL,
        locate_reference = function(site, ctx) {
            if (site$argument != 1L) return(NULL)
            list(names = c("coral", "navy"), origins = list(NULL, NULL), complete = TRUE)
        })
    expect_identical(analyze_extension(colors, 'palette::paint$color("c")', 1, 24)$names,
        c("coral", "navy"))
    expect_null(analyze_extension(colors, 'other::paint$color("c")', 1, 22))
    expect_null(analyze_extension(colors, 'palette::paint$fill("c")', 1, 23))
    expect_error(analyze_extension(colors, "", 0, 1), "one-based")
    future <- colors
    future$api_version <- 2L
    expect_error(analyze_extension(future, "", 1, 1), "API version")
    malformed <- colors
    malformed$selectors <- NA_character_
    expect_error(extension_descriptor(malformed, "test"), "selectors")

    both <- extension_index(list(colors, colors))
    expect_identical(attr(both, "by_selector")$color, 1:2)
})

test_that("a qualified function can opt into a particular named argument", {
    palettes <- list(api_version = 1L, target = "grDevices", functions = "hcl.colors",
        infer_call = function(call, ctx) NULL,
        locate_reference = function(site, ctx) {
            arg <- site$call$args[[site$argument]]
            if (arg$name != "palette") return(NULL)
            list(names = c("Inferno", "Viridis"), origins = list(NULL, NULL), complete = FALSE)
        })
    run <- function(code) analyze_extension(palettes, code, 1L, regexpr('"', code, fixed = TRUE)[[1L]] + 1L)
    expect_identical(run('grDevices::hcl.colors(5L, palette = "")')$names, c("Inferno", "Viridis"))
    expect_null(run('other::hcl.colors(5L, palette = "")'))
    expect_null(run('grDevices:::hcl.colors(5L, palette = "")'))
    expect_null(run('grDevices::hcl.colors(5L, alpha = "")'))
})
