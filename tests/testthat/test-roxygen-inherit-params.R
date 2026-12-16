skip_on_cran()

inherit_fixture <- function(code) {
    f <- provider_fixture(code)
    hints <- f$document$parse_data$member_data$type_hints
    topics <- attr(hints, "topics", exact = TRUE)
    function(name) {
        key <- names(Filter(function(topic) identical(topic$topic, name), topics))
        stopifnot(length(key) == 1L)
        resolved <- roxygen_effective_params(hints[[key]], f$workspace, f$document)
        lapply(resolved, function(x) if (is.character(x)) x else x$types)
    }
}

test_that("parameter inheritance respects source groups, prose overrides and donor order", {
    probe <- inherit_fixture(c(
        "#' @inheritParams first", "#' @inheritParams second", "mix <- function(.x, y, n, flag) NULL",
        "#' @inheritParams first", "#' @param y My own description.", "mask <- function(x, y, n) NULL",
        "#' @inheritParams first", "part <- function(x, n) NULL",
        "#' @inheritParams mix", "chain <- function(x, y, n, flag) NULL",
        "#' @param x,y (`Left | Right`) Joint argument.", "#' @param n Local prose.",
        "#' @return (`Left`) Returned value.", "first <- function(x, y, n) NULL",
        "#' @param x (`Other`) Alternative.", "#' @param n (`integer`) Count.", "#' @param flag (`logical`) Switch.",
        "second <- function(x, n, flag) NULL"))
    types <- c("Left", "Right")
    expect_identical(probe("mix"), list(.x = types, y = types, flag = "logical"))
    expect_identical(probe("chain"), list(x = types, y = types, flag = "logical"))
    expect_length(probe("mask"), 0L)
    expect_length(probe("part"), 0L)
})

test_that("literal inheritance selectors filter documentation without evaluating code", {
    probe <- inherit_fixture(c(
        "#' @param a (`A`) A.", "#' @param b (`B`) B.", "#' @param c (`C`) C.",
        "donor <- function(a, b, c) NULL", "#' @inheritParams donor b:c", "one <- function(a,b,c) NULL",
        "#' @inheritParams donor -a -c", "two <- function(a,b,c) NULL",
        "#' @inheritParams donor -(a:b)", "three <- function(a,b,c) NULL",
        "#' @inheritParams donor a", "#' @inheritParams donor c", "multi <- function(a,b,c) NULL",
        "#' @inheritParams donor stop('unexpected')", "bad <- function(a,b,c) NULL",
        "#' @inheritParams donor 2:3L", "positions <- function(a,b,c) NULL"))
    expect_identical(probe("one"), list(b = "B", c = "C"))
    expect_identical(probe("two"), list(b = "B"))
    expect_identical(probe("three"), list(c = "C"))
    expect_identical(probe("multi"), list(a = "A", c = "C"))
    expect_length(probe("bad"), 0L)
    expect_identical(probe("positions"), list(b = "B", c = "C"))
})

test_that("general inheritance respects roxygen2 field merging, source order and argument filters", {
    sources <- c("#' @param x (`First`) First x.", "#' @param y (`First`) First y.",
        "first <- function(x, y) NULL", "#' @param x (`Second`) Second x.",
        "#' @param y (`Second`) Second y.", "second <- function(x, y) NULL")
    check <- function(tags, x = "First", y = "First") {
        probe <- inherit_fixture(c(sources, paste("#'", tags), "use <- function(x, y) NULL",
                "#' @inheritParams use", "nested <- function(x, y) NULL"))
        for (name in c("use", "nested")) expect_identical(probe(name), list(x = x, y = y))
    }
    check(c("@inherit first params", "@inheritParams second"))
    check(c("@inherit first", "@inheritParams second"))
    check(c("@inheritParams second", "@inherit first params"), "Second", "Second")
    check(c("@inherit first title", "@inheritParams second"), "Second", "Second")
    check(c("@inherit first title", "@inheritParams second", "@inherit first params"))
    check(c("@inherit first", "@inheritParams first y", "@inheritParams second"), "Second", "First")
    check(c("@inherit first title", "@inheritParams second", "@inheritParams first y"), "Second", "First")
    check(c("@inherit first params", "@param x (`Own`) Local."), "Own")
    probe <- inherit_fixture(c(sources, "#' @inherit missing params", "#' @inheritParams first",
            "unresolved <- function(x) x", "#' @inheritParams unresolved", "#' @inherit first",
            "transitive <- function(x) x"))
    expect_length(probe("unresolved"), 0L)
    expect_length(probe("transitive"), 0L)
    probe <- inherit_fixture(c(sources, "#' @param x (`Operator`) Input.", "`[.data` <- function(x) NULL",
            "#' @inherit [.data params", "#' @inheritParams first", "selected <- function(x) x",
            "#' @inherit [.missing params", "#' @inheritParams first", "unverified <- function(x) x"))
    expect_identical(probe("selected"), list(x = "Operator"))
    expect_length(probe("unverified"), 0L)
    probe <- inherit_fixture(c(sources, "#' @param x (`Named`) Input.", "`two words` <- function(x) NULL",
            "#' @inheritParams `two words`", "quoted <- function(x) NULL",
            "#' @inherit first params {", "#' @inheritParams second", "broken <- function(x) NULL"))
    expect_identical(probe("quoted"), list(x = "Named"))
    expect_length(probe("broken"), 0L)
})

test_that("only unique, visible source topics donate, including explicitly named NULL topics", {
    probe <- inherit_fixture(c(
        "#' @name model-input", "#' @param x (`Box`) A box.", "NULL",
        "#' @inheritParams model-input", "ok <- function(x) NULL",
        "#' @param x (`Hidden`) A box.", "#' @noRd", "hidden <- function(x) NULL",
        "#' @inheritParams hidden", "not_public <- function(x) NULL",
        "#' @param x (`Uncertain`) A box.", "#' @rdname common", "first <- function(x) NULL",
        "#' @rdname common", "shared <- function(x) NULL", "#' @inheritParams first", "ambiguous <- function(x) NULL",
        "#' @inheritParams elsewhere::model-input", "external <- function(x) NULL",
        "#' @inheritParams cycleB", "cycleA <- function(x) NULL", "#' @inheritParams cycleA", "cycleB <- function(x) NULL"))
    expect_identical(probe("ok"), list(x = "Box"))
    for (name in c("not_public", "ambiguous", "external", "cycleA", "cycleB")) expect_length(probe(name), 0L)
})

test_that("generator rename edits a standalone donor's physical annotation only", {
    code <- c('Box <- R6::R6Class("Box", public = list(value = 1L))',
        "#' @name input-box", "#' @param x (`Box`) Input.", "NULL",
        "#' @inheritParams input-box", "read_value <- function(x) x$value")
    f <- provider_fixture(code)
    w <- Workspace$new(NULL)
    w$documents$set(f$uri, f$document)
    w$update_parse_data(f$uri, f$document$parse_data)
    result <- rename_reply(1L, f$uri, w, f$document, list(row = 0L, col = 1L), "Packet")
    expect_null(result$error)
    edits <- result$result$changes[[f$uri]]
    expect_setequal(vapply(edits, function(edit) edit$range$start$line, integer(1L)), c(0L, 2L))
    items <- member_completion(f$uri, w, f$document, list(row = 5L, col = nchar("read_value <- function(x) x$")), FALSE, 100L)
    expect_true("value" %in% vapply(items, `[[`, "", "label"))
})

test_that("package topic lookup observes duplicate, renamed and removed source files", {
    root <- index_normalize_path(withr::local_tempdir())
    for (pkg in c("homepkg", "neighbor")) {
        dir.create(file.path(root, pkg, "R"), recursive = TRUE)
        writeLines(paste("Package:", pkg), file.path(root, pkg, "DESCRIPTION"))
        writeLines("", file.path(root, pkg, "NAMESPACE"))
    }
    workspace <- Workspace$new(root)
    open <- function(pkg, name, code) {
        path <- file.path(root, pkg, "R", name)
        writeLines(code, path)
        uri <- path_to_uri(path)
        doc <- Document$new(uri, version = 1L, content = code)
        doc$did_open()
        workspace$documents$set(uri, doc)
        update(doc, code)
        doc
    }
    update <- function(doc, code) {
        doc$set_content(doc$version + 1L, code)
        parsed <- parse_document(doc$uri, code)
        parsed$version <- doc$version
        workspace$update_parse_data(doc$uri, parsed)
    }
    donor <- c("#' @param x (`integer`) A number.", "parent <- function(x) x")
    extra <- open("neighbor", "neighbor.R", donor)
    parent <- open("homepkg", "parent.R", donor)
    child <- open("homepkg", "child.R", c("#' @inheritParams parent", "child <- function(x) x"))
    installed <- open("homepkg", "qualified.R", c("#' @param y (`Direct`) Local override.",
            "#' @inheritParams homepkg::parent", "#' @inheritParams parent", "use <- function(x, y) x"))
    qualified <- installed$parse_data$member_data$type_hints[[1L]]
    # The installed donor could document x, so its source namesake cannot
    # supply x, even as a later unqualified fallback. Direct hints still apply.
    expect_identical(roxygen_effective_params(qualified, workspace, installed), list(y = "Direct"))
    hints <- child$parse_data$member_data$type_hints[[1L]]
    effective <- function() roxygen_effective_params(hints, workspace, child)$x
    expect_identical(effective()$uri, parent$uri)
    expect_identical(effective()$types, "integer")
    duplicate <- open("homepkg", "second.R", c("#' @name parent", "#' @param x (`Other`) Another type.", "NULL"))
    expect_null(effective())
    workspace$index$remove(duplicate$uri)
    workspace$documents$remove(duplicate$uri)
    expect_identical(effective()$types, "integer")
    update(parent, c("#' @name changed", donor))
    expect_null(effective())
    update(parent, readLines(path_from_uri(parent$uri)))
    expect_identical(effective()$types, "integer")
    workspace$index$remove(parent$uri)
    workspace$documents$remove(parent$uri)
    expect_null(effective())
    expect_true(workspace$index$has_definition("parent", extra$uri))
})
