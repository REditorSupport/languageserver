test_that("source paths in an embedded workspace come from open document URIs", {
    withr::local_dir(withr::local_tempdir())
    file.create("worker-only.R")
    root <- "vscode-vfs://github/owner/project/"
    main <- paste0(root, "main.R")
    sibling <- paste0(root, "sibling%20only.R")
    client <- embedded_client()
    client$open(sibling, "")
    client$open(paste0(root, "sub/nested.R"), "")
    client$open("vscode-vfs://other/owner/project/foreign.R", "")
    client$open("vscode-vfs://github/owner/project/other-revision.R?ref=2", "")
    client$open("vscode-notebook-cell:/owner/project/report.ipynb#cell", "")
    client$open(main, 'source("")\nbase::sys.source(file = "sub/ne")')
    items <- client$ask("completion", main, 0L, 8L)$result$items
    expect_identical(vapply(items, "[[", "", "label"), c("main.R", "sibling only.R", "sub/"))
    expect_identical(items[[2L]]$textEdit$newText, "sibling only.R")
    expect_equal(items[[3L]]$kind, CompletionItemKind$Folder)
    nested <- client$ask("completion", main, 1L, 31L)$result$items
    expect_identical(vapply(nested, "[[", "", "label"), "nested.R")
    expect_identical(nested[[1L]]$textEdit$range$start$character, 29L)
    client$open(main, "glue::glue(\"{source('')}\")")
    nested_call <- client$ask("completion", main, 0L, 21L)$result$items
    expect_identical(vapply(nested_call, "[[", "", "label"), c("main.R", "sibling only.R", "sub/"))
    client$open(main, 'source("")')
    client$close(sibling)
    expect_identical(vapply(client$ask("completion", main, 0L, 8L)$result$items, "[[", "", "label"), c("main.R", "sub/"))

    client$open("file:///main.R", 'source("sub/")')
    client$open("file:///sub/project-helper.R", "")
    from_root <- client$ask("completion", "file:///main.R", 0L, 12L)$result$items
    expect_identical(vapply(from_root, "[[", "", "label"), "project-helper.R")

    client$open("untitled:unsaved", 'source("")')
    expect_identical(client$ask("completion", "untitled:unsaved", 0L, 8L)$result$items, list())
    client$change(main, 2L, list(list(text = 'source("~/")')))
    expect_identical(client$ask("completion", main, 0L, 10L)$result$items, list())
})

test_that("embedded rename uses the host binding for glue interpolations", {
    folder <- "file:///project"
    uri <- paste0(folder, "/glue-example.R")
    client <- embedded_client(list(list(uri = folder, name = "project")))
    code <- c("global_value <- 1", "f <- function(arg) {", "  local_value <- arg",
        '  glue::glue("{local_value} {arg} {global_value}")', "}")
    client$open(uri, paste(code, collapse = "\n"))
    direct <- client$ask("rename", uri, 2L, 5L, newName = "other")
    usage <- client$ask("rename", uri, 3L, 18L, newName = "other")
    expect_null(usage$error)
    expect_equal(usage$result$changes, direct$result$changes)
    expect_length(usage$result$changes[[uri]], 2L)
    prepare <- client$ask("prepareRename", uri, 3L, 18L)
    expect_identical(prepare$result, list(start = list(line = 3L, character = 15L), end = list(line = 3L, character = 26L)))
    for (col in c(30L, 38L)) {
        expect_match(client$ask("rename", uri, 3L, col, newName = "other")$error$message, "closed files")
        expect_match(client$ask("prepareRename", uri, 3L, col)$error$message, "closed files")
    }
})
