test_that("notebook navigation and rename use the owning workspace folder", {
    folder <- function(uri) list(uri = uri, name = uri)
    a <- "vscode-notebook-cell:/a/report.ipynb#cell-1"
    b <- "vscode-notebook-cell:/b/report.ipynb#W0sZmlsZQ%3D%3D"
    helpers <- "file:///a/helpers.R"
    e <- embedded_client(list(folder("file:///a"), folder("file:///b")), client = list(
        workspace = list(workspaceEdit = list(documentChanges = TRUE, changeAnnotationSupport = list())),
        textDocument = list(rename = list(honorsChangeAnnotations = TRUE))))
    e$open(helpers, "folder_a_helper <- function() 1\ncell_a_helper()")
    e$open(a, "folder_a_helper()\ncell_a_helper <- function() 2")
    e$open(b, "cell_a_helper()\ncell_b_helper <- function() 3")

    expect_identical(e$ask("definition", a, 0, 3)$result$uri, helpers)
    expect_identical(e$ask("definition", helpers, 1, 3)$result$uri, a)
    expect_null(e$ask("definition", b, 0, 3)$result)
    rename <- e$ask("rename", a, 1, 3, newName = "renamed")
    expect_null(rename$error)
    edits <- rename$result$documentChanges
    expect_setequal(vapply(edits, function(x) x$textDocument$uri, ""), c(a, helpers))
})

test_that("notebook folder routing retains the owning scheme and authority", {
    roots <- c("vscode-vfs://first/path%20to/project/", "vscode-vfs://second/path%20to/project/",
        "file://first/path%20to/project/")
    cell <- "vscode-notebook-cell://first/path%20to/project/n.ipynb#W0s"
    expect_identical(embedded_workspace_key(paste0(cell, "dnNjb2RlLXZmcw%3D%3D"), roots), roots[[1L]])
    expect_identical(embedded_workspace_key(paste0(cell, "ZmlsZQ=="), roots), roots[[3L]])
    expect_identical(embedded_workspace_key(paste0(cell, "dW50aXRsZWQ="), roots), "<default>")
    expect_identical(embedded_workspace_key(paste0(cell, "!!"), roots), "<default>")
})

test_that("opening generated source preserves navigation and never adds writable rename targets", {
    e <- embedded_client(client = list(workspace = list(textDocumentContent = list())))
    scratch <- "untitled:Scratch"
    e$open(scratch, "model.matrix <- function(...) 0\nmodel.matrix()\nstats::lm(1)")
    generated <- e$ask("definition", scratch, 2, 8)$result$uri
    text <- e$send("workspace/textDocumentContent", list(uri = generated), id = 1L)$result$text
    e$open(generated, text)
    lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
    row <- grep("model.matrix(", lines, fixed = TRUE)[[1L]]
    col <- regexpr("model.matrix", lines[[row]], fixed = TRUE)[[1L]]
    package_target <- e$ask("definition", generated, row - 1L, col)$result$uri
    expect_true(endsWith(package_target, "/stats/model.matrix.R"))
    refs <- e$ask("references", scratch, 0, 3, context = list(includeDeclaration = TRUE))$result
    expect_length(refs, 2L)
    expect_identical(unique(vapply(refs, "[[", "", "uri")), scratch)
    rename <- e$ask("rename", scratch, 0, 3, newName = "my_model_matrix")
    expect_null(rename$error)
    expect_identical(names(rename$result$changes), scratch)
    expect_length(rename$result$changes[[scratch]], 2L)
    expect_match(e$ask("prepareRename", generated)$error$message, "read-only")
    expect_match(e$ask("rename", generated, newName = "bad")$error$message, "read-only")
    if (e$capabilities$documentFormattingProvider) {
        expect_match(e$ask("formatting", generated)$error$message, "read-only")
    }
    expect_identical(e$ask("definition", scratch, 2, 8)$result$uri, generated)
})
