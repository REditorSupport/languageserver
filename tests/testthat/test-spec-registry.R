spec_test_model <- function(package = "Example", id = "read", tag = "value", range = ">= 1.0, < 2.0") {
    list(format = "r-package-semantics", version = "0.1",
        package = list(name = package, version_range = range),
        rules = list(list(id = id, requires = list(),
            match = list(kind = "call", export = id),
            effects = list(list(op = "core.type", id = paste0(package, "::", tag))))))
}

spec_test_write <- function(value, path) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    writeLines(as.character(jsonlite::toJSON(value, auto_unbox = TRUE, null = "null")), path, useBytes = TRUE)
}

spec_test_pkg <- function(lib, name, version = "1.0.3") {
    path <- file.path(lib, name)
    dir.create(path, recursive = TRUE)
    writeLines(c(paste("Package:", name), paste("Version:", version)), file.path(path, "DESCRIPTION"))
    path
}

test_that("runtime validation agrees with the published format corpus", {
    corpus <- spec_read_json(system.file("language-spec", "validation-cases.json", package = "languageserver"))
    for (example in corpus) {
        if (example$valid) expect_no_error(spec_validate_manifest(example$manifest))
        else expect_error(spec_validate_manifest(example$manifest))
    }
    expect_error(spec_validate_manifest(jsonlite::parse_json('{"format":"a","format":"b"}')), "Duplicate")
    expect_true(spec_version_range(">= 1.0-2, <= 1.1", "1.0.2.0"))
    expect_false(spec_version_range("> 2.0, <= 2.0"))
    future <- spec_test_model()
    future$rules[[1L]]$requires <- list("x-future@1")
    future$rules[[1L]]$effects <- list(list(op = "x-future.operation"), list(op = "core.type", id = "Example::new"))
    expect_length(spec_registry_build(list(Example = future))$rules, 0L)
    expect_error(spec_registry_build(list(other = spec_test_model())), "mismatch")
})

test_that("installed metadata, project-relative overrides and installed companion overlays compose", {
    root <- withr::local_tempdir()
    lib <- withr::local_tempdir()
    pkg <- spec_test_pkg(lib, "Example")
    helper <- spec_test_pkg(lib, "TeamModels")
    models <- file.path(root, "semantics")
    official <- file.path(pkg, "r-package-semantics", "manifest.json")
    local <- file.path(models, "local.json")
    fallback <- file.path(models, "fallback.json")
    community <- file.path(helper, "models", "extra.json")
    config <- file.path(models, "project.json")
    spec_test_write(spec_test_model(tag = "official"), official)
    spec_test_write(spec_test_model(tag = "sidecar"), fallback)
    spec_test_write(spec_test_model(id = "extra"), community)
    spec_test_write(spec_test_model(tag = "custom"), local)
    source <- list(package = "TeamModels", file = "models/extra.json")
    target <- list(base = "auto", sidecar = list(path = "fallback.json"), overlays = list(
        source, list(path = "local.json", replace = list("read"))))
    build <- function(value) {
        spec_test_write(list(packages = list(Example = value)), config)
        spec_workspace_registry(root, "semantics/project.json", character(), lib)
    }
    reg <- build(target)
    expect_length(reg$errors, 0L)
    expect_identical(vapply(reg$rules, `[[`, "", "id"), c("read", "extra"))
    expect_identical(spec_candidates(reg, "call", "read")[[1L]]$effects[[1L]]$id, "Example::custom")
    expect_false("TeamModels" %in% loadedNamespaces())
    expect_identical(build(list(base = "auto", sidecar = list(path = "fallback.json")))$rules[[1L]]$effects[[1L]]$id,
        "Example::official")
    expect_identical(build(list(base = list(path = "local.json")))$rules[[1L]]$effects[[1L]]$id,
        "Example::custom")
    unlink(official)
    expect_identical(build(list(base = "auto", sidecar = list(path = "fallback.json")))$rules[[1L]]$effects[[1L]]$id,
        "Example::sidecar")
    spec_test_write(spec_test_model(range = ">= 2.0"), official)
    incompatible <- build(target)
    expect_match(incompatible$errors[["Example"]], "Incompatible")
    expect_length(incompatible$rules, 0L)
    expect_match(build(list(base = list(package = "TeamModels", file = "../x.json")))$errors[["Example"]],
        "package-relative")
    writeLines('{"package": {"name": "Example","name":"other"}}', official)
    expect_match(build(target)$errors[["Example"]], "Duplicate JSON key")
})

test_that("overlay replacement is explicit, atomic and specific to its target", {
    root <- withr::local_tempdir()
    lib <- withr::local_tempdir()
    for (name in c("Example", "Other")) {
        pkg <- spec_test_pkg(lib, name)
        spec_test_write(spec_test_model(name), file.path(pkg, "r-package-semantics", "manifest.json"))
    }
    path <- file.path(root, "overlay.json")
    spec_test_write(spec_test_model(tag = "new"), path)
    get <- function(replace) {
        spec_workspace_registry(root, list(packages = list(Example = list(overlays = list(
            list(path = path, replace = as.list(replace)))))), c("Example", "Other"), lib)
    }
    for (replace in list(character(), "renamed-by-upstream", c("read", "missing"))) {
        registry <- get(replace)
        expect_match(registry$errors[["Example"]], "Overlay collisions")
        expect_identical(vapply(registry$rules, `[[`, "", "package"), "Other")
    }
    expect_length(get("read")$rules, 2L)
    spec_test_write(spec_test_model("Other"), path)
    expect_match(get("read")$errors[["Example"]], "expected Example")
})

test_that("workspace source identity, cache reuse and disabling select compiled rules", {
    root <- withr::local_tempdir()
    workspace <- list2env(list(root = root), parent = emptyenv())
    writeLines(c("Package: Example", "Version: 1.0"), file.path(root, "DESCRIPTION"))
    official <- file.path(root, "inst/r-package-semantics/manifest.json")
    spec_test_write(spec_test_model(), official)
    before <- lsp_settings$get("package_semantics")
    withr::defer(lsp_settings$set("package_semantics", before))
    lsp_settings$set("package_semantics", TRUE)
    first <- spec_registry(workspace, "Example")
    expect_length(first$errors, 0L)
    expect_length(first$rules, 1L)
    expect_identical(first$exports$read, "Example")
    local_mocked_bindings(spec_workspace_registry = function(...) stop("cache missed"),
        .env = parent.frame())
    expect_identical(first, spec_registry(workspace, "Example"))
    lsp_settings$set("package_semantics", FALSE)
    expect_null(spec_registry(workspace))
})

test_that("watched paths include higher-priority missing manifests and additions", {
    root <- withr::local_tempdir()
    workspace <- list2env(list(root = root), parent = emptyenv())
    writeLines(c("Package: Example", "Version: 1.0"), file.path(root, "DESCRIPTION"))
    reg <- spec_registry(workspace, "Example")
    official <- file.path(root, "inst/r-package-semantics/manifest.json")
    expect_true(as.character(fs::path_norm(official)) %in% reg$paths)
    spec_test_write(spec_test_model(), official)
    expect_true(spec_registry_changed(workspace, official))
    current <- spec_registry(workspace, "Example")
    expect_false(identical(reg$revision, current$revision))
    expect_length(current$rules, 1L)
    spec_test_write(spec_test_model(id = "new"), official)
    workspace$spec_cache$next_poll <- 0
    current <- spec_registry(workspace, "Example")
    expect_identical(current$rules[[1L]]$id, "new")
    expect_length(spec_candidates(current, "call", "read"), 0L)
})

test_that("relative JSON configs resolve separately per workspace and reload after fixing a broken edit", {
    roots <- c(withr::local_tempdir(), withr::local_tempdir())
    workspaces <- lapply(roots, function(root) list2env(list(root = root), parent = emptyenv()))
    for (i in seq_along(roots)) {
        writeLines(c("Package: Example", "Version: 1.1"), file.path(roots[[i]], "DESCRIPTION"))
        spec_test_write(spec_test_model(id = paste0("rule", i)), file.path(roots[[i]], "spec", "model.json"))
        spec_test_write(list(packages = list(Example = list(base = list(path = "model.json")))),
            file.path(roots[[i]], "spec", "config.json"))
    }
    before <- lsp_settings$get("package_semantics")
    withr::defer(lsp_settings$set("package_semantics", before))
    lsp_settings$set("package_semantics", "spec/config.json")
    left <- spec_registry(workspaces[[1L]], "Example")
    right <- spec_registry(workspaces[[2L]], "Example")
    expect_identical(left$rules[[1L]]$id, "rule1")
    expect_identical(right$rules[[1L]]$id, "rule2")
    path <- file.path(roots[[1L]], "spec", "model.json")
    local_mocked_bindings(logger = list(error = function(...) NULL))
    writeLines("{", path)
    expect_true(spec_registry_changed(workspaces[[1L]], path))
    expect_false(spec_registry_changed(workspaces[[2L]], path))
    error <- spec_registry(workspaces[[1L]], "Example")
    expect_length(error$rules, 0L)
    expect_length(error$errors, 1L)
    expect_identical(right, spec_registry(workspaces[[2L]], "Example"))
    spec_test_write(spec_test_model(id = "restored"), path)
    workspaces[[1L]]$spec_cache$next_poll <- 0
    expect_identical(spec_registry(workspaces[[1L]], "Example")$rules[[1L]]$id, "restored")
})

test_that("missing companion packages and negative configuration caches recover", {
    root <- withr::local_tempdir()
    lib <- withr::local_tempdir()
    spec_test_pkg(lib, "Example")
    config <- list(packages = list(Example = list(base = list(package = "AuthorModels", file = "model.json"))))
    bad <- spec_workspace_registry(root, config, "Example", lib)
    expect_length(bad$rules, 0L)
    expect_match(bad$errors[["Example"]], "AuthorModels")
    expect_true(as.character(fs::path_norm(file.path(lib, "AuthorModels", "DESCRIPTION"))) %in% bad$paths)
    package <- spec_test_pkg(lib, "AuthorModels")
    spec_test_write(spec_test_model(), file.path(package, "model.json"))
    good <- spec_workspace_registry(root, config, "Example", lib)
    expect_length(good$errors, 0L)
    expect_length(good$rules, 1L)
})

test_that("version constraints, formals and payload types are checked before use", {
    model <- spec_test_model()
    model$rules[[1L]]$formals <- list(".data", "...", "by")
    expect_identical(spec_registry_build(list(Example = model))$rules[[1L]]$formals, c(".data", "...", "by"))
    for (bad in list(list("x", "x"), list(NA_character_), list(""), "not-an-array", list(1))) {
        model$rules[[1L]]$formals <- bad
        expect_error(spec_validate_manifest(model))
    }
    check_range <- function(range, version) spec_version_range(range, version)
    expect_true(check_range(">= 1.0, == 1.1.0, < 2.0", "1.1"))
    expect_false(check_range("> 1.1, == 1.1", "1.1"))
    expect_false(check_range("<= 1.0", "1.2"))
    expect_false(check_range(">= 1.2", "1.0"))
    expect_false(spec_version_range("< 1.1, >= 1.1.0"))
    expect_true(spec_version_range("> 1.1, < 1.2"))
})
