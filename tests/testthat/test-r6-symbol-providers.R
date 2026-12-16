skip_on_cran()

r6_symbol_fixture <- function(lines, language = "r") {
    fixture <- provider_fixture(lines)
    if (language != "r") {
        fixture$document <- Document$new(fixture$uri, language = language, version = 1L, content = lines)
        data <- parse_document(fixture$uri, lines, is_rmarkdown = TRUE)
        data$version <- 1L
        data$xml_doc <- xml2::read_xml(data$xml_data)
        fixture$document$update_parse_data(data)
        fixture$workspace$documents$set(fixture$uri, fixture$document)
    }
    fixture$workspace$get_documentation <- function(...) NULL
    fixture$workspace$get_help <- function(...) NULL
    fixture$workspace$get_signature <- function(...) NULL
    fixture
}

r6_symbol_hover <- function(fixture, row, symbol) {
    col <- regexpr(symbol, fixture$document$line0(row), fixed = TRUE)[[1L]]
    hover_reply(1L, fixture$uri, fixture$workspace, fixture$document, list(row = row, col = col))$result
}

r6_symbol_signature <- function(fixture, row = fixture$document$nline - 1L) {
    signature_reply(1L, fixture$uri, fixture$workspace, fixture$document,
        list(row = row, col = nchar(fixture$document$line0(row))))$result
}

test_that("R6 member signature help remains available in quoted arguments", {
    definition <- 'C <- R6::R6Class("Widget", public = list(run = function(first, second) NULL))'
    for (call in list('object$run(1, "a, (fake)")', 'object$run(1, r"[a, \" (fake)]")',
            c('object$run(1, r"[first', 'fake(" text]")'))) {
        fixture <- r6_symbol_fixture(c(definition, "object <- C$new()", call))
        col <- regexpr("fake", tail(call, 1L), fixed = TRUE)[[1L]] + 2L
        result <- signature_reply(1L, fixture$uri, fixture$workspace, fixture$document,
            list(row = length(call) + 1L, col = col))$result
        expect_identical(result$signatures[[1L]]$label, "run(first, second)")
        expect_identical(result$activeParameter, 1L)
    }
})

test_that("R6 scope completion and hover identify the referenced class", {
    for (section in c("public", "private", "active")) {
        fixture <- r6_symbol_fixture(c(
            'Base <- R6::R6Class("Parent", public = list(run = function() NULL))',
            sprintf('C <- R6::R6Class("Widget", inherit = Base, %s = list(probe = function() {', section),
            "  self", "  private", "  super",
            if (section == "private") "}, secret = 1))" else "}), private = list(secret = 1))"
        ))
        for (row in 2:4) {
            symbol <- trimws(fixture$document$line0(row))
            expected <- switch(symbol, self = "R6 instance of `Widget`",
                private = "Private environment of `Widget`", super = "Superclass methods of `Parent`")
            items <- context_scope_completion(fixture$uri, fixture$workspace, substr(symbol, 1L, 2L),
                list(row = row, col = 4L), FALSE, Inf, character())
            item <- items[[match(symbol, vapply(items, `[[`, character(1L), "label"))]]
            expect_identical(item$documentation$value, expected)
            expect_identical(item$detail, paste("[scope]", gsub("`", "", expected, fixed = TRUE)))
            resolved <- completion_item_resolve_reply(1L, fixture$workspace, item, list())$result
            expect_identical(resolved$documentation$value, expected)
            hover <- r6_symbol_hover(fixture, row, symbol)
            expect_identical(hover$contents, c("```r\nenvironment\n```", expected))
            expect_identical(hover$range$start$character, 2L)
            expect_identical(hover$range$end$character, 2L + nchar(symbol))
        }
    }
})

test_that("R6 reference hover follows aliases and respects lexical shadowing", {
    fixture <- r6_symbol_fixture(c(
        'C <- R6::R6Class("Widget", public = list(probe = function() {',
        "  alias <- self", "  nested <- function() alias", "  self <- 1", "  self",
        "}), private = list(secret = 1))"
    ))
    expect_identical(r6_symbol_hover(fixture, 1L, "self")$contents[[2L]], "R6 instance of `Widget`")
    expect_identical(r6_symbol_hover(fixture, 2L, "alias")$contents[[2L]], "R6 instance of `Widget`")
    expect_false(any(grepl("Widget", r6_symbol_hover(fixture, 4L, "self")$contents, fixed = TRUE)))
    fixture <- r6_symbol_fixture(c(
        'C <- R6::R6Class("Widget", public = list(probe = function(self, private, super) {',
        "  self", "  private", "  super", "}))"
    ))
    for (row in 1:3) {
        expect_false(any(grepl("of `Widget`", r6_symbol_hover(fixture, row, trimws(fixture$document$line0(row)))$contents,
                    fixed = TRUE)))
    }
    fixture <- r6_symbol_fixture(c("self <- 1", "f <- function() self"))
    expect_false(any(grepl("R6", r6_symbol_hover(fixture, 1L, "self")$contents, fixed = TRUE)))
})

test_that("R6 member writes preserve references across symbol and member providers", {
    for (reference in c("self", "super", "private", "alias")) {
        for (write in c("%s$source <- NULL", "%s$source = NULL", '%s[["source"]] <- NULL',
                if (reference != "super") "%s[[n]] <- NULL",
                "if (n > 0) %s$source <- NULL", "for (i in n) %s$source <- NULL")) {
            fixture <- r6_symbol_fixture(c(
                'Parent <- R6::R6Class("Parent", public = list(source = NULL, filter = function(predicate) self))',
                'Pipeline <- R6::R6Class("Pipeline", inherit = Parent, public = list(',
                "  limit = function(n = 10L) {", "    alias <- self",
                sprintf(paste0("    ", write), reference),
                "    self$source <- head(self$source, n)",
                "    self$filter(predicate = n)", "    super$filter(predicate = n)",
                "    private$remember(n = n)", "    alias$limit(n = n)",
                "  }), private = list(source = NULL, remember = function(n) self))"
            ))
            for (case in list(
                list(row = 6L, reference = "self", label = "filter", signature = "filter(predicate)",
                    description = "R6 instance of `Pipeline`", owner = "Public method of R6 class `Parent`"),
                list(row = 7L, reference = "super", label = "filter", signature = "filter(predicate)",
                    description = "Superclass methods of `Parent`", owner = "Public method of R6 class `Parent`"),
                list(row = 8L, reference = "private", label = "remember", signature = "remember(n)",
                    description = "Private environment of `Pipeline`", owner = "Private method of R6 class `Pipeline`"),
                list(row = 9L, reference = "alias", label = "limit", signature = "limit(n = 10L)",
                    description = "R6 instance of `Pipeline`", owner = "Public method of R6 class `Pipeline`"))) {
                line <- fixture$document$line0(case$row)
                col <- regexpr(case$label, line, fixed = TRUE)[[1L]]
                items <- context_scope_completion(fixture$uri, fixture$workspace, case$reference,
                    list(row = case$row, col = 4L + nchar(case$reference)), FALSE, Inf, character())
                item <- items[[match(case$reference, vapply(items, `[[`, character(1L), "label"))]]
                expect_identical(item$documentation$value, case$description)
                expect_identical(r6_symbol_hover(fixture, case$row, case$reference)$contents[[2L]], case$description)
                items <- member_completion(fixture$uri, fixture$workspace, fixture$document,
                    list(row = case$row, col = col - 1L), FALSE, 200L)
                item <- items[[match(case$label, vapply(items, `[[`, character(1L), "label"))]]
                expect_identical(item$detail, case$signature)
                expect_identical(item$documentation$value, case$owner)
                expect_identical(r6_symbol_hover(fixture, case$row, case$label)$contents,
                    c(sprintf("```r\n%s\n```", case$signature), case$owner))
                signature <- signature_reply(1L, fixture$uri, fixture$workspace, fixture$document,
                    list(row = case$row, col = nchar(line) - 1L))$result$signatures[[1L]]
                expect_identical(signature$label, case$signature)
                expect_identical(signature$documentation$value, case$owner)
            }
        }
    }
})

test_that("R6 member writes preserve context in large and incomplete methods", {
    for (complete in c(TRUE, FALSE)) {
        fixture <- r6_symbol_fixture(c(
            'C <- R6::R6Class("Widget", public = list(run = function(value = 1) self, probe = function() {',
            "  self$data <- NULL", if (complete) rep("  1", 150L),
            "  self$run(value = 2)", "  self", if (complete) "}))"
        ))
        row <- fixture$document$nline - if (complete) 3L else 2L
        expect_identical(r6_symbol_hover(fixture, row + 1L, "self")$contents[[2L]], "R6 instance of `Widget`")
        expect_identical(r6_symbol_hover(fixture, row, "run")$contents[[1L]], "```r\nrun(value = 1)\n```")
        items <- member_completion(fixture$uri, fixture$workspace, fixture$document,
            list(row = row, col = 8L), FALSE, 200L)
        item <- items[[match("run", vapply(items, `[[`, character(1L), "label"))]]
        expect_identical(item$detail, "run(value = 1)")
        signature <- signature_reply(1L, fixture$uri, fixture$workspace, fixture$document,
            list(row = row, col = 20L))$result$signatures[[1L]]
        expect_identical(signature$label, "run(value = 1)")
    }
})

test_that("R6 member write recovery discards changed field values and respects rebinding", {
    fixture <- r6_symbol_fixture(c(
        'C <- R6::R6Class("Widget", public = list(data = list(old = 1), other = list(kept = 1), probe = function() {',
        "  self$data$new <- 2", "  self$data", "  self$other$kept", "}))"
    ))
    expect_identical(r6_symbol_hover(fixture, 2L, "data")$contents, "Public field of R6 class `Widget`")
    items <- member_completion(fixture$uri, fixture$workspace, fixture$document,
        list(row = 3L, col = 13L), FALSE, 200L)
    expect_identical(vapply(items, `[[`, character(1L), "label"), "kept")
    for (write in c("{ self$data <- NULL; self <- 1 }",
            "if (flag) self <- 1 else self$data <- NULL", "for (self in values) self$data <- NULL",
            "self$data <- (self <- 1)", "class(self) <- 'changed'")) {
        fixture <- r6_symbol_fixture(c(
            'C <- R6::R6Class("Widget", public = list(data = NULL, probe = function() {',
            paste0("  ", write), "  self", "}))"
        ))
        items <- context_scope_completion(fixture$uri, fixture$workspace, "self",
            list(row = 2L, col = 6L), FALSE, Inf, character())
        item <- items[[match("self", vapply(items, `[[`, character(1L), "label"))]]
        expect_null(item$documentation)
    }
})

test_that("R6 hover recovers large methods while preserving earlier assignments", {
    fixture <- r6_symbol_fixture(c(
        'C <- R6::R6Class("Widget", public = list(',
        rep("  earlier = function() NULL,", 150L),
        "  probe = function() {", "    alias <- self", rep("    1", 150L),
        "    self", "    alias", "    self <- 42", "    self", "  }))"
    ))
    expect_identical(r6_symbol_hover(fixture, 303L, "self")$contents[[2L]], "R6 instance of `Widget`")
    expect_identical(r6_symbol_hover(fixture, 304L, "alias")$contents[[2L]], "R6 instance of `Widget`")
    expect_false(any(grepl("Widget", r6_symbol_hover(fixture, 306L, "self")$contents, fixed = TRUE)))
    fixture <- r6_symbol_fixture(c(
        'C <- R6::R6Class("Widget", public = list(probe = function() {', "  self"
    ))
    expect_true(fixture$document$parse_data$parse_error)
    expect_identical(r6_symbol_hover(fixture, 1L, "self")$contents[[2L]], "R6 instance of `Widget`")
})

test_that("R6 scope recovery selects the block at the cursor", {
    fixture <- r6_symbol_fixture(c(
        'C <- R6::R6Class("Widget", public = list(probe = function() {',
        "  { self <- 1 }", "  self", "  { private <- 1; private }", "  super", "}))"
    ))
    expect_false(any(grepl("of `Widget`", r6_symbol_hover(fixture, 2L, "self")$contents, fixed = TRUE)))
    expect_false(any(grepl("of `Widget`", r6_symbol_hover(fixture, 3L, "private")$contents, fixed = TRUE)))
    expect_null(member_symbol(fixture$uri, fixture$workspace, fixture$document,
            member_symbol_location(fixture$document, list(row = 4L, col = 3L)))$value$r6_role)
})

test_that("Non-portable R6 context bindings carry class descriptions", {
    fixture <- r6_symbol_fixture(c(
        'classname <- "Widget"',
        "C <- R6::R6Class(classname = classname, portable = FALSE, public = list(probe = function() {",
        "  clone", "  .__enclos_env__", "  .__active__", "}), active = list(value = function() stop()))"
    ))
    for (row in 2:4) {
        symbol <- trimws(fixture$document$line0(row))
        hover <- r6_symbol_hover(fixture, row, symbol)
        expect_match(hover$contents[[2L]], "of `Widget`", fixed = TRUE)
        items <- context_scope_completion(fixture$uri, fixture$workspace, symbol,
            list(row = row, col = nchar(fixture$document$line0(row))), FALSE, Inf, character())
        expect_identical(items[[1L]]$documentation$value, hover$contents[[2L]])
    }
    expect_identical(r6_symbol_hover(fixture, 2L, "clone")$contents[[1L]], "```r\nclone(deep = FALSE)\n```")
})

test_that("R6 reference hover excludes strings, comments and prose and uses UTF-16 ranges", {
    for (text in c("  # self", '  "self"', '  r"(self)"')) {
        fixture <- r6_symbol_fixture(c(
            'C <- R6::R6Class("Widget", public = list(probe = function() {', text, "}))"
        ))
        expect_null(r6_symbol_hover(fixture, 1L, "self"))
    }
    fixture <- r6_symbol_fixture(c(
        "```{r}", 'C <- R6::R6Class("Widget", public = list(probe = function() {',
        '  "\U0001f680"; self', "}))", "```", "self"
    ), language = "quarto")
    hover <- r6_symbol_hover(fixture, 2L, "self")
    expect_identical(hover$contents[[2L]], "R6 instance of `Widget`")
    expect_identical(hover$range$start$character, 8L)
    expect_identical(hover$range$end$character, 12L)
    expect_null(r6_symbol_hover(fixture, 5L, "self"))
})

test_that("R6 new hover, completion and signature use public initialize formals", {
    marker <- withr::local_tempfile()
    fixture <- r6_symbol_fixture(c(
        sprintf('C <- R6::R6Class("Widget", public = list(initialize = function(value, flag = {writeLines("ran", %s); TRUE}, ...) stop("initialize")))',
            encodeString(marker, quote = '"')),
        "C$new(flag = "
    ))
    signature <- r6_symbol_signature(fixture)
    expect_true(startsWith(signature$signatures[[1L]]$label, "new(value, flag = "))
    expect_identical(extract_parameter_names(signature$signatures[[1L]]$label), c("value", "flag", "..."))
    expect_identical(signature$signatures[[1L]]$documentation$value, "Create an R6 instance of `Widget`")
    expect_identical(signature$activeParameter, 1L)
    hover <- r6_symbol_hover(fixture, 1L, "new")
    expect_identical(hover$contents[[1L]], sprintf("```r\n%s\n```", signature$signatures[[1L]]$label))
    expect_identical(hover$contents[[2L]], "Create an R6 instance of `Widget`")
    items <- member_completion(fixture$uri, fixture$workspace, fixture$document,
        list(row = 1L, col = 4L), FALSE, 200L)
    expect_identical(items[[1L]]$detail, signature$signatures[[1L]]$label)
    expect_identical(items[[1L]]$documentation$value, "Create an R6 instance of `Widget`")
    arguments <- member_call_arguments(fixture$uri, fixture$workspace, fixture$document,
        list(row = 1L, col = 13L), "")
    # The cursor is in flag's value, whose computed default stays inert.
    expect_length(arguments, 0L)
    expect_false(file.exists(marker))
})

test_that("R6 constructors distinguish inherited, overridden and missing initializers", {
    parent <- 'Base <- R6::R6Class("Parent", public = list(initialize = function(value, flag = TRUE) NULL))'
    for (case in list(
        list(definition = 'C <- R6::R6Class("Widget", inherit = Base)', expected = "new(value, flag = TRUE)"),
        list(definition = 'C <- R6::R6Class("Widget", inherit = Base, public = list(initialize = function(key = 1) NULL))', expected = "new(key = 1)"),
        list(definition = 'C <- R6::R6Class("Widget")', expected = "new()"),
        list(definition = 'C <- R6::R6Class("Widget", private = list(initialize = function(secret) NULL))', expected = "new()"),
        list(definition = 'C <- R6::R6Class("Widget", inherit = unknown)', expected = "new(...)"),
        list(definition = 'C <- R6::R6Class("Widget", public = list(initialize = NULL))', expected = "new()"),
        list(definition = 'C <- R6::R6Class("Widget", public = list(initialize = unknown))', expected = "new(...)"))) {
        fixture <- r6_symbol_fixture(c(parent, case$definition, "Alias <- C", "Alias$new("))
        expect_identical(r6_symbol_signature(fixture)$signatures[[1L]]$label, case$expected)
        expect_identical(r6_symbol_hover(fixture, 3L, "new")$contents,
            c(sprintf("```r\n%s\n```", case$expected), "Create an R6 instance of `Widget`"))
        expect_identical(r6_symbol_hover(fixture, 3L, "Alias")$contents[[2L]], "R6 class generator of `Widget`")
    }
    fixture <- r6_symbol_fixture(c(parent, "C <- list(new = function(ordinary = 1) NULL)", "C$new("))
    expect_identical(r6_symbol_signature(fixture)$signatures[[1L]]$label, "new(ordinary = 1)")
    expect_identical(r6_symbol_hover(fixture, 2L, "new")$contents, "```r\nnew(ordinary = 1)\n```")
    fixture <- r6_symbol_fixture(c(parent, "construct <- Base$new", "construct(flag = "))
    expect_identical(r6_symbol_signature(fixture)$signatures[[1L]]$label, "construct(value, flag = TRUE)")
    expect_identical(r6_symbol_hover(fixture, 2L, "construct")$contents[[2L]], "Create an R6 instance of `Parent`")
})

test_that("Runtime R6 metadata retains declared names and constructor signatures", {
    marker <- withr::local_tempfile()
    generator <- R6::R6Class("RuntimeWidget", public = list(
        initialize = function(value, flag = TRUE) writeLines("ran", marker)
    ))
    index <- member_package_index(list(package = "fixture"))
    value <- member_r6_runtime_shape(generator, index)
    symbol <- member_symbol_info("new", value$fields$new, NULL, index)
    expect_identical(symbol$signature, "new(value, flag = TRUE)")
    expect_identical(symbol$description, "Create an R6 instance of `RuntimeWidget` (package `fixture`)")
    expect_identical(value$fields$new$result_shape$r6_class$name, "RuntimeWidget")
    value <- member_r6_runtime_shape(R6::R6Class("EmptyWidget"), index)
    expect_identical(member_symbol_info("new", value$fields$new, NULL, index)$signature, "new()")
    expect_false(file.exists(marker))
})

test_that("R6 references and new providers refresh on the first request after edits", {
    skip_on_cran()
    root <- withr::local_tempdir()
    client <- language_client(working_dir = root)
    path <- file.path(root, "widget.R")
    uri <- path_to_uri(path)
    did_open(client, path, text = 'C <- R6::R6Class("Widget")\nC')
    # Finish initial parsing before testing edit promotion. Starting several
    # instrumented servers and indexing the package workspace are separate
    # from the first-request-after-edit behavior this regression exercises.
    expect_identical(respond_hover(client, path, c(1L, 1L), retry = FALSE)$contents[[2L]],
        "R6 class generator of `Widget`")
    notify(client, "workspace/didChangeConfiguration", list(settings = list(parse_delay = 0.5)))
    code <- c('C <- R6::R6Class("Widget", public = list(',
        "  initialize = function(value, flag = TRUE) NULL,", "  probe = function() self))")
    notify(client, "textDocument/didChange", list(textDocument = list(uri = uri, version = 2L),
            contentChanges = list(list(text = paste(code, collapse = "\n")))))
    items <- respond_completion(client, path, c(2L, 22L), retry = FALSE)$items
    item <- items[[match("self", vapply(items, `[[`, character(1L), "label"))]]
    expect_identical(item$documentation$value, "R6 instance of `Widget`")
    expect_identical(respond_hover(client, path, c(2L, 23L), retry = FALSE)$contents[[2L]], "R6 instance of `Widget`")
    code <- c(code, "C$new(flag = ")
    notify(client, "textDocument/didChange", list(textDocument = list(uri = uri, version = 3L),
            contentChanges = list(list(text = paste(code, collapse = "\n")))))
    result <- respond_signature(client, path, c(3L, 13L), retry = FALSE)
    expect_identical(result$signatures[[1L]]$label, "new(value, flag = TRUE)")
    expect_identical(result$activeParameter, 1L)
    expect_identical(respond_hover(client, path, c(3L, 3L), retry = FALSE)$contents[[2L]], "Create an R6 instance of `Widget`")
    code <- c(code[1:3], "object <- C$new(1)", "object$probe(")
    notify(client, "textDocument/didChange", list(textDocument = list(uri = uri, version = 4L),
            contentChanges = list(list(text = paste(code, collapse = "\n")))))
    result <- respond_signature(client, path, c(4L, 13L), retry = FALSE)
    expect_identical(result$signatures[[1L]]$documentation$value, "Public method of R6 class `Widget`")
    result <- respond_hover(client, path, c(4L, 8L), retry = FALSE)
    expect_identical(result$contents[[2L]], "Public method of R6 class `Widget`")
    items <- respond_completion(client, path, c(4L, 8L), retry = FALSE)$items
    item <- items[[match("probe", vapply(items, `[[`, character(1L), "label"))]]
    expect_identical(item$documentation$value, "Public method of R6 class `Widget`")
})

test_that("Stale comment ranges do not hide edited R6 references", {
    fixture <- r6_symbol_fixture(c('C <- R6::R6Class("Widget", public = list(probe = function() {',
            "  # self", "}))"))
    fixture$document$set_content(2L, c(fixture$document$content[[1L]], "  self", "}))"))
    expect_false(is.null(member_symbol_location(fixture$document, list(row = 1L, col = 3L))))
})

test_that("R6 members share declaring-class information across providers", {
    parent <- 'Base <- R6::R6Class("Parent", public = list(run = function(value = 1) self, field = 42), private = list(hidden = function(key = 2) self))'
    fixture <- r6_symbol_fixture(c(
        parent,
        'C <- R6::R6Class("Widget", inherit = Base, public = list(',
        "  own = function(flag = TRUE) self, probe = function() {",
        "    self$run(value = 2)", "    self$own(flag = FALSE)", "    private$secret(key = 1)",
        "    super$hidden(key = 2)", "    self$field", "    self$active",
        "  }), private = list(secret = function(key = 0) NULL), active = list(active = function() stop()))"
    ))
    for (case in list(
        list(row = 3L, label = "run", signature = "run(value = 1)", description = "Public method of R6 class `Parent`"),
        list(row = 4L, label = "own", signature = "own(flag = TRUE)", description = "Public method of R6 class `Widget`"),
        list(row = 5L, label = "secret", signature = "secret(key = 0)", description = "Private method of R6 class `Widget`"),
        list(row = 6L, label = "hidden", signature = "hidden(key = 2)", description = "Private method of R6 class `Parent`"))) {
        line <- fixture$document$line0(case$row)
        col <- regexpr(case$label, line, fixed = TRUE)[[1L]] + 1L
        items <- member_completion(fixture$uri, fixture$workspace, fixture$document,
            list(row = case$row, col = col), FALSE, 200L)
        item <- items[[match(case$label, vapply(items, `[[`, character(1L), "label"))]]
        expect_identical(item$documentation$value, case$description)
        resolved <- completion_item_resolve_reply(1L, fixture$workspace, item, list())$result
        expect_identical(resolved$documentation$value, case$description)
        expect_identical(r6_symbol_hover(fixture, case$row, case$label)$contents,
            c(sprintf("```r\n%s\n```", case$signature), case$description))
        signature <- signature_reply(1L, fixture$uri, fixture$workspace, fixture$document,
            list(row = case$row, col = nchar(line) - 1L))$result$signatures[[1L]]
        expect_identical(signature$label, case$signature)
        expect_identical(signature$documentation$value, case$description)
    }
    expect_identical(r6_symbol_hover(fixture, 7L, "field")$contents,
        c("```r\n42\n```", "Public field of R6 class `Parent`"))
    expect_identical(r6_symbol_hover(fixture, 8L, "active")$contents, "Active binding of R6 class `Widget`")
})

test_that("R6 method aliases and non-portable methods retain class information", {
    for (body in c("    call <- self$run; call(flag = TRUE)", "    run(flag = TRUE)")) {
        fixture <- r6_symbol_fixture(c(
            'C <- R6::R6Class("Widget", portable = FALSE, public = list(',
            "  run = function(flag = FALSE) self, probe = function() {", body, "  }))"
        ))
        label <- if (startsWith(body, "    call")) "call" else "run"
        signature <- signature_reply(1L, fixture$uri, fixture$workspace, fixture$document,
            list(row = 2L, col = nchar(body) - 1L))$result$signatures[[1L]]
        expect_identical(signature$label, paste0(label, "(flag = FALSE)"))
        expect_identical(signature$documentation$value, "Public method of R6 class `Widget`")
        col <- regexpr(paste0(label, "("), body, fixed = TRUE)[[1L]] + 1L
        hover <- hover_reply(1L, fixture$uri, fixture$workspace, fixture$document, list(row = 2L, col = col))$result
        expect_identical(hover$contents[[2L]], "Public method of R6 class `Widget`")
    }
})

test_that("Scope completion enriches class-valued variables and preserves source documentation", {
    fixture <- r6_symbol_fixture(c(
        "f <- function() {", 'C <- R6::R6Class("Widget")',
        "# An instance used by this method.", "object <- C$new()", "alias <- object", "object", "}"
    ))
    for (indexed in c(TRUE, FALSE)) {
        if (!indexed) fixture$document$parse_data$completion_data <- NULL
        items <- scope_completion(fixture$uri, fixture$workspace, "", list(row = 5L, col = 2L))
        labels <- vapply(items, `[[`, character(1L), "label")
        for (label in c("object", "alias", "C")) {
            item <- items[[match(label, labels)]]
            expected <- if (label == "C") "R6 class generator of `Widget`" else "R6 instance of `Widget`"
            expect_identical(item$documentation$value, expected)
            resolved <- completion_item_resolve_reply(1L, fixture$workspace, item, list())$result
            expect_match(resolved$documentation$value, expected, fixed = TRUE)
            if (label == "object") expect_match(resolved$documentation$value, "An instance used by this method.", fixed = TRUE)
        }
    }
    fixture <- r6_symbol_fixture(c(
        'C <- R6::R6Class("Widget")',
        "object <- C$new()", "f <- function(object) {", "  object", "}"))
    item <- scope_completion(fixture$uri, fixture$workspace, "object", list(row = 3L, col = 4L))[[1L]]
    expect_null(item$documentation)
})

test_that("R6 constructor argument completion and hover include the class", {
    fixture <- r6_symbol_fixture(c(
        'C <- R6::R6Class("Widget", public = list(initialize = function(value, flag = TRUE) NULL))',
        "C$new(flag = TRUE)"
    ))
    items <- member_call_arguments(fixture$uri, fixture$workspace, fixture$document,
        list(row = 1L, col = 13L), "")
    expect_true(all(vapply(items, function(item) {
        identical(item$documentation$value, "Create an R6 instance of `Widget`")
    }, logical(1L))))
    expect_identical(r6_symbol_hover(fixture, 1L, "flag")$contents,
        c("```r\nnew(value, flag = TRUE)\n```", "Create an R6 instance of `Widget`"))
})

test_that("Ordinary token completion includes the inferred R6 class", {
    fixture <- r6_symbol_fixture(c('C <- R6::R6Class("Widget")', "object <- C$new()", "obj"))
    fixture$workspace$loaded_packages <- character()
    fixture$workspace$imported_objects <- collections::dict()
    fixture$workspace$get_namespace <- function(...) NULL
    items <- completion_reply(1L, fixture$uri, fixture$workspace, fixture$document,
        list(row = 2L, col = 3L), list())$result$items
    item <- items[[match("object", vapply(items, `[[`, character(1L), "label"))]]
    expect_identical(item$documentation$value, "R6 instance of `Widget`")
})

test_that("R6 field descriptions distinguish the owner from the contained class", {
    fixture <- r6_symbol_fixture(c(
        'Inner <- R6::R6Class("Inner")',
        'Outer <- R6::R6Class("Outer", public = list(value = Inner$new()))',
        "object <- Outer$new()", "object$value"
    ))
    expect_identical(r6_symbol_hover(fixture, 3L, "value")$contents,
        c("```r\nenvironment\n```", "Public field of R6 class `Outer`\n\nR6 instance of `Inner`"))
})

test_that("R6 class descriptions are retained alongside package documentation", {
    generator <- R6::R6Class("Widget", public = list(run = function(value = 1) NULL))
    index <- member_package_index(list(package = "fixture"))
    value <- member_r6_runtime_shape(generator, index)$fields$new$result_shape$fields$run
    value$function_key <- "Widget$run"
    symbol <- member_symbol_info("run", value, NULL, index)
    doc <- list(description = "Run the operation.", markdown = "Run **the operation**.", arguments = list(value = "Input value."))
    workspace <- list(get_documentation = function(...) doc)
    result <- member_symbol_documentation(workspace, symbol, "file:///fixture.R")
    expect_identical(result$description, "Public method of R6 class `Widget` (package `fixture`)\n\nRun the operation.")
    expect_identical(result$markdown, "Public method of R6 class `Widget` (package `fixture`)\n\nRun **the operation**.")
    item <- list(label = "run", documentation = list(kind = "markdown", value = symbol$description),
        data = list(type = "member", package = "fixture", function_id = "Widget$run"))
    expect_identical(completion_item_resolve_reply(1L, workspace, item, list())$result$documentation$value,
        result$description)
})

test_that("R6 default expressions preserve aliases and nested formal shadowing", {
    fixture <- r6_symbol_fixture(c(
        'C <- R6::R6Class("Widget", public = list(probe = function(arg = {',
        "  alias <- self", "  alias", "}) NULL))"
    ))
    expect_identical(r6_symbol_hover(fixture, 2L, "alias")$contents[[2L]], "R6 instance of `Widget`")
    fixture <- r6_symbol_fixture(c(
        'C <- R6::R6Class("Widget", public = list(probe = function(arg = function(self, inner) {',
        "  self", "}) NULL))"
    ))
    location <- member_symbol_location(fixture$document, list(row = 1L, col = 4L))
    symbol <- member_symbol(fixture$uri, fixture$workspace, fixture$document, location)
    expect_null(symbol$description)
    items <- scope_completion(fixture$uri, fixture$workspace, "", list(row = 1L, col = 4L))
    labels <- vapply(items, `[[`, character(1L), "label")
    expect_true("inner" %in% labels)
    expect_null(items[[match("self", labels)]]$documentation)
})

test_that("compact source references retain descriptor-miss recovery after serialization", {
    fixture <- r6_symbol_fixture(c(
        'C <- R6::R6Class("Widget", public = list(',
        '  run = function(value = 1) NULL, probe = function(arg = {',
        '    alias <- self', '    alias$run(value = 2)', '  }) NULL))'))
    parsed <- fixture$document$parse_data
    member <- unserialize(serialize(parsed$member_data, NULL))
    # Locate source environments through their source index rather than
    # depending on the constructor argument's precise AST route.
    find_srcfile <- function(node) {
        if (is.call(node) && member_head(node, "function") && length(node) >= 4L) {
            return(attr(node[[4L]], "srcfile"))
        }
        if (is.call(node) || is.pairlist(node) || is.expression(node)) {
            for (i in seq_along(node)) {
                if (identical(node[[i]], quote(expr = ))) next
                found <- find_srcfile(node[[i]])
                if (!is.null(found)) return(found)
            }
        }
        NULL
    }
    srcfile <- find_srcfile(member$items[[1L]]$expr)
    expect_true(is.environment(srcfile))
    expect_false(exists("parseData", envir = srcfile, inherits = FALSE))
    expect_true(is.environment(srcfile$.languageserver_function_parts))
    expect_gt(member$source_bytes, 0)
    for (item in member$items) {
        if (!is.null(item$source)) rm(list = ls(item$source$functions, all.names = TRUE), envir = item$source$functions)
    }
    parsed$member_data <- member
    expect_identical(r6_symbol_hover(fixture, 3L, "run")$contents,
        c("```r\nrun(value = 1)\n```", "Public method of R6 class `Widget`"))
    expect_identical(signature_reply(1L, fixture$uri, fixture$workspace, fixture$document,
        list(row = 3L, col = 22L))$result$signatures[[1L]]$label, "run(value = 1)")
})

test_that("R6 member providers recover large methods and formal defaults", {
    fixture <- r6_symbol_fixture(c(
        'C <- R6::R6Class("Widget", public = list(',
        rep("  earlier = function() NULL,", 150L),
        "  run = function(value = 1) NULL, probe = function() {",
        "    alias <- self", rep("    1", 150L), "    alias$run(value = 2)", "  }))"
    ))
    row <- 303L
    expect_identical(r6_symbol_hover(fixture, row, "run")$contents,
        c("```r\nrun(value = 1)\n```", "Public method of R6 class `Widget`"))
    items <- member_completion(fixture$uri, fixture$workspace, fixture$document,
        list(row = row, col = 12L), FALSE, 200L)
    expect_identical(items[[1L]]$documentation$value, "Public method of R6 class `Widget`")
    signature <- signature_reply(1L, fixture$uri, fixture$workspace, fixture$document,
        list(row = row, col = 22L))$result$signatures[[1L]]
    expect_identical(signature$label, "run(value = 1)")
    expect_identical(signature$documentation$value, "Public method of R6 class `Widget`")

    fixture <- r6_symbol_fixture(c(
        'C <- R6::R6Class("Widget", public = list(',
        "  run = function(value = 1) NULL, probe = function(arg = {",
        "    alias <- self", "    alias$run(value = 2)", "  }) NULL))"
    ))
    expect_identical(r6_symbol_hover(fixture, 3L, "run")$contents[[2L]], "Public method of R6 class `Widget`")
    signature <- signature_reply(1L, fixture$uri, fixture$workspace, fixture$document,
        list(row = 3L, col = 22L))$result$signatures[[1L]]
    expect_identical(signature$label, "run(value = 1)")
})

test_that("Recursive R6 class-name inference retains the traversal depth limit", {
    fixture <- r6_symbol_fixture(c(
        "factory <- function() R6::R6Class(classname = factory())", "factory()$new()"
    ))
    index <- member_context_index(fixture$workspace, fixture$uri, fixture$document, c(1L, 0L))
    budget <- new.env(parent = emptyenv())
    budget$remaining <- 300L
    budget$exhausted <- FALSE
    value <- member_infer(quote(factory()), index, budget = budget)
    expect_true(budget$exhausted)
    expect_gt(budget$remaining, 0L)
    expect_null(value$r6_class$name)
})

test_that("Completion replies offer R6 constructor arguments and resolve them correctly", {
    fixture <- r6_symbol_fixture(c(
        'Inner <- R6::R6Class("Inner")', "value <- Inner$new()",
        'C <- R6::R6Class("Widget", public = list(initialize = function(value, flag = TRUE) NULL))',
        "C$new(va"
    ))
    fixture$workspace$loaded_packages <- character()
    fixture$workspace$imported_objects <- collections::dict()
    fixture$workspace$get_namespace <- function(...) NULL
    for (col in c(6L, 8L)) {
        items <- completion_reply(1L, fixture$uri, fixture$workspace, fixture$document,
            list(row = 3L, col = col), list())$result$items
        items <- Filter(function(item) !is.null(item$data$parameter), items)
        labels <- vapply(items, `[[`, character(1L), "label")
        expect_true("value" %in% labels)
        if (col == 6L) expect_true("flag" %in% labels)
        item <- items[[match("value", labels)]]
        expect_identical(item$insertText, "value = ")
        expect_identical(item$documentation$value, "Create an R6 instance of `Widget`")
        resolved <- completion_item_resolve_reply(1L, fixture$workspace, item,
            list(completionItem = list(labelDetailsSupport = TRUE)))$result
        expect_identical(resolved$detail, "new(value, flag = TRUE)")
        expect_identical(resolved$documentation$value, "Create an R6 instance of `Widget`")
        expect_null(resolved$labelDetails)
    }
})

test_that("R6 generator controls and generated clones retain their actual signatures", {
    code <- 'C <- R6::R6Class("C", public = list(field = 1, read = function() self$field))'
    generator <- R6::R6Class("C")
    for (name in c("debug", "undebug", "set", "lock", "unlock", "is_locked")) {
        fixture <- r6_symbol_fixture(c(code, sprintf("C$%s(", name)))
        sig <- r6_symbol_signature(fixture)$signatures[[1L]]$label
        expect_identical(sig, get_signature(name, member_function_syntax(generator[[name]])))
    }
    hover <- function(code, expr, token) {
        fixture <- r6_symbol_fixture(c(code, expr))
        r6_symbol_hover(fixture, fixture$document$nline - 1L, token)$contents
    }
    expect_match(hover(code, "C$new()$clone()", "clone")[[1L]], "clone(deep = FALSE)", fixed = TRUE)
    for (deep in c("", "deep = TRUE")) {
        cloned <- c(code, "obj <- C$new()", "copy <- obj$clone", paste0("other <- copy(", deep, ")"))
        expect_match(hover(cloned, "other$read()", "read")[[1L]], "read()", fixed = TRUE)
    }
    stored <- c(code, "obj <- C$new()", "tools <- list(copy = obj$clone)", "other <- tools$copy()")
    expect_match(hover(stored, "other$read()", "read")[[1L]], "read()", fixed = TRUE)
    child <- c(code, 'D <- R6::R6Class("D", inherit = C, public = list(copy = function() super$clone()))')
    expect_match(hover(child, "D$new()$copy()$read()", "read")[[1L]], "read()", fixed = TRUE)
    for (option in c("FALSE", "flag")) {
        parent <- sprintf('C <- R6::R6Class("C", cloneable = %s, public = list(field = 1))', option)
        expect_null(hover(c(parent, 'D <- R6::R6Class("D", inherit = C)'), "D$new()$clone()", "clone"))
    }
    custom <- sub("public =", "private = list(deep_clone = function(name, value) stop()), public =", code)
    contents <- hover(c(custom, "other <- C$new()$clone(deep = TRUE)"), "other$field", "field")
    expect_false(any(grepl("1", contents, fixed = TRUE)))
})

test_that("source-preserved R6 caches contain only the user's source locations", {
    code <- c('C <- R6::R6Class("C", public = list(', "  initialize = function(value = 1) NULL,",
        "  read = function() self))", "obj <- C$new()", "C$new", "obj$read")
    fixture <- r6_symbol_fixture(code)
    doc <- fixture$document
    for (row in c(4L, 5L)) {
        point <- list(row = row, col = nchar(code[[row + 1L]]))
        doc$member_receivers$clear()
        resolved <- member_resolve_cursor(fixture$uri, fixture$workspace, doc, point, member_cursor(doc, point))
        methods <- if (row == 4L) resolved$value$fields else resolved$value$fields["clone"]
        for (method in methods) {
            fn <- method$function_expr
            expect_true(member_head(fn, "function"))
            expect_true(length(fn) == 3L || is.null(fn[[4L]]))
        }
        expect_identical(doc$member_receivers$size(), 1L)
        expect_lt(doc$member_receivers$bytes(), 100 * 1024)
        target <- definition_reply(1L, fixture$uri, fixture$workspace, doc, point)$result
        expect_identical(target$uri, fixture$uri)
        expect_equal(target$range$start$line, if (row == 4L) 1L else 2L)
    }
})

test_that("R6 set controls affect subsequent constructions and respect generator locks", {
    decl <- 'C <- R6::R6Class("C", public = list(before = 1), lock_class = TRUE)'
    body <- c("alias <- C", 'alias$set("public", "ignored", 1)', "alias$unlock()", "old <- C$new()",
        'alias$set("public", "read", function() self$before)',
        'alias$set(name = "clone", which = "public", value = function(deep = FALSE) list(custom = TRUE), overwrite = TRUE)',
        "alias$lock()", 'C$set("public", "ignored", 1)')
    probe <- function(code, query) {
        fixture <- r6_symbol_fixture(c(code, query))
        items <- member_completion(fixture$uri, fixture$workspace, fixture$document,
            list(row = fixture$document$nline - 1L, col = nchar(query)), FALSE, 200L)
        vapply(items, `[[`, "", "label")
    }
    for (prefix in list(c(decl, body), c("f <- function() {", decl, body))) {
        expect_identical(probe(prefix, "C$new()$"), c("before", "clone", "read"))
        expect_identical(probe(prefix, "C$new()$clone()$"), "custom")
        expect_identical(probe(prefix, "old$clone()$"), c("before", "clone"))
    }
    fixture <- r6_symbol_fixture(c(decl, body, "C$new()$read()"))
    result <- definition_reply(1L, fixture$uri, fixture$workspace, fixture$document,
        list(row = fixture$document$nline - 1L, col = 9L))$result
    expect_identical(result$uri, fixture$uri)
    expect_equal(result$range, range(position(5L, 20L), position(5L, 26L)))
    expect_length(probe(c(decl, "C$unlock()", 'C$set("public", key, function() NULL, overwrite = TRUE)'),
            "C$new()$clone()$"), 0L)
    conditional <- c(decl, "C$unlock()", 'if (flag) C$set("public", "clone", function() list(custom = TRUE), overwrite = TRUE)')
    for (prefix in list(conditional, c("f <- function() {", conditional))) {
        expect_length(probe(prefix, "C$new()$clone()$"), 0L)
    }
})

test_that("assigning an R6 control result updates the generator before binding the result", {
    registered <- c('C <- R6::R6Class("C")', "old <- C$new()",
        'result <- C$set("public", "run", function(x) x)')
    calls <- c("C$new()$run()", "old$run()", "result$run()")
    labels <- function(fixture, row) {
        line <- fixture$document$line0(row)
        point <- list(row = row, col = max(gregexpr("$", line, fixed = TRUE)[[1L]]))
        items <- completion_reply(1L, fixture$uri, fixture$workspace, fixture$document, point, list())$result$items
        items <- Filter(function(item) identical(item$data$type, "member"), items)
        vapply(items, `[[`, "", "label")
    }
    for (local in c(FALSE, TRUE)) {
        code <- if (local) c("build <- function() {", registered, calls, "}") else c(registered, calls)
        fixture <- r6_symbol_fixture(code)
        row <- match(calls[[1L]], code) - 1L
        expect_true("run" %in% labels(fixture, row))
        expect_false("run" %in% labels(fixture, row + 1L))
        expect_false(any(c("new", "run") %in% labels(fixture, row + 2L)))
        target <- definition_reply(1L, fixture$uri, fixture$workspace, fixture$document,
            list(row = row, col = 9L))$result
        expect_identical(target$uri, fixture$uri)
        expect_equal(target$range, range(position(row - 1L, 26L), position(row - 1L, 31L)))
    }
    factory <- r6_symbol_fixture(c("build <- function() {", registered, "C$new()", "}", "build()$run()"))
    expect_true("run" %in% labels(factory, 6L))

    rebound <- r6_symbol_fixture(c('C <- R6::R6Class("C", lock_class = TRUE)', "alias <- C",
            "unlocked = C$unlock()", 'C <- C$set("public", "run", function() 1)',
            "alias$new()$run()", "C$new()$run()"))
    expect_true("run" %in% labels(rebound, 4L))
    expect_false("run" %in% labels(rebound, 5L))

    guarded <- r6_symbol_fixture(c('C <- R6::R6Class("C", public = list(original = 1))',
            'later <- function() C$set("public", "delayed", 1)',
            'expr <- quote(C$set("public", "quoted", 1))', "C$new()$original",
            'if (flag) result <- C$set("public", "clone", function() list(other = 1), overwrite = TRUE)',
            "C$new()$clone()$original"))
    expect_identical(labels(guarded, 3L), c("clone", "original"))
    expect_false("original" %in% labels(guarded, 5L))
})

test_that("opaque deep copies retain environment locks and active bindings", {
    index <- member_generic_index("")
    generator <- member_infer(quote(R6::R6Class("C", public = list(read = function() 1, field = 1),
                active = list(computed = function() stop()), private = list(deep_clone = function(name, value) value))),
        index)
    instance <- member_r6_clone_result(generator$fields$new$result_shape, member_literal(TRUE))
    expect_false(member_r6_writable(instance, "new_name"))
    expect_false(member_r6_writable(instance, "read"))
    expect_false(member_r6_writable(instance, "computed"))
    expect_true(member_r6_writable(instance, "field"))
    expect_identical(instance$fields$computed$reason, "active_property")
})
