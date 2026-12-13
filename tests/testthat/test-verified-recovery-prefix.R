test_that("unrelated malformed expressions keep completed long functions and their lexical scopes", {
    content <- c("box <- list(outer = 1L)", "large <- function() {",
        rep("    # inside the same function", 130), "    box <- list(inner = 2L)", "}")
    public <- function(lines) {
        f <- provider_fixture(lines)
        point <- list(row = length(lines) - 1L, col = nchar(tail(lines, 1L)))
        vapply(member_completion(f$uri, f$workspace, f$document, point, FALSE, 100L), `[[`, "", "label")
    }
    expected <- parse_document("file:///verify.R", content, include_xml = FALSE)
    for (suffix in list("result <- box$", "f(pkg::x$", "result <- sum(", c("result <- sum(", "  1,"),
            c("if (ok) {", "  value <-"))) {
        actual <- parse_document("file:///verify.R", c(content, suffix), include_xml = FALSE)
        expect_true(actual$parse_error)
        complete <- member_complete_item_ids(actual)
        expect_identical(lapply(actual$member_data$items[complete], `[[`, "start"),
            lapply(expected$member_data$items, `[[`, "start"))
        expect_identical(lapply(actual$member_data$items[complete], `[[`, "end"),
            lapply(expected$member_data$items, `[[`, "end"))
        expect_identical(names(actual$definitions), names(expected$definitions))
    }
    expect_identical(public(c(content, "result <- box$")), "outer")
})

test_that("the failed original parse must independently prove every prefix root", {
    code <- c("func <- function() {", rep("  # body", 130L), "  local <- 5L", "}", "after <- sum(")
    recover <- function(lines) {
        src <- srcfilecopy("<text>", lines)
        error <- tryCatch(parse(text = lines, keep.source = TRUE, srcfile = src), error = identity)
        stopifnot(inherits(error, "error"))
        list(result = recover_partial_content(lines, src, error, verify_member_prefix = TRUE),
            original = utils::getParseData(src))
    }
    data <- recover(code)
    z <- data$result
    expect_identical(z$member_restart, length(code))
    for (field in c("line1", "col1", "line2", "col2")) {
        original <- data$original
        root <- which(original$parent == 0L & original$token == "expr")[[1L]]
        original[[field]][root] <- original[[field]][root] + 1L
        expect_null(member_verified_restart(code, z$content, z$incomplete_lines, original, z$syntax))
    }
    orphan <- data$original
    terminal <- which(orphan$terminal & orphan$line1 == 1L)[[1L]]
    orphan$parent[terminal] <- max(orphan$id) + 10L
    expect_null(member_verified_restart(code, z$content, z$incomplete_lines, orphan, z$syntax))
    changed <- code
    changed[[4L]] <- "  y <- 2L"
    expect_null(member_verified_restart(changed, z$content, z$incomplete_lines, data$original, z$syntax))
    expect_null(recover(c(head(code, -1L), "sibling <- 2L; after <- sum("))$result$member_restart)
})

test_that("a crossing projected function restarts at its header and keeps its original bounded recovery", {
    before <- c("outer <- list(real = 1L)", "first <- function() {", rep("    # padding", 130L),
        "    outer <- list(hidden = 2L)", "}")
    body <- c("second <- function() {", rep("    # second", 130L), "    local <- list(field = 3L)",
        "    result <- local$", "}")
    code <- c(before, body)
    sf <- srcfilecopy("<text>", code)
    error <- tryCatch(parse(text = code, srcfile = sf, keep.source = TRUE), error = identity)
    recovered <- recover_partial_content(code, sf, error, verify_member_prefix = TRUE)
    expect_identical(recovered$member_restart, length(before) + 1L)
    expect_lt(recovered$member_restart, recovered$incomplete_lines[[1L]] + 1L)

    # Every row up to the restart was covered by the original, unmodified
    # parse. Member items inside the damaged function match an independent
    # bounded recovery which starts at precisely the same function header.
    uri <- "file:///verify.R"
    p <- parse_document(uri, code, include_xml = FALSE)
    known <- parse_document(uri, before, include_xml = FALSE)
    items <- p$member_data$items
    old <- Filter(function(it) it$start[[1L]] < length(before), items)
    expect_identical(lapply(old, `[[`, "start"), lapply(known$member_data$items, `[[`, "start"))
    expect_identical(lapply(old, `[[`, "end"), lapply(known$member_data$items, `[[`, "end"))
    fallback <- member_document_index(body)$items
    tail <- Filter(function(it) it$start[[1L]] >= length(before), items)
    shift <- c(length(before), 0L)
    expect_identical(lapply(tail, `[[`, "start"), lapply(fallback, function(it) it$start + shift))
    expect_identical(lapply(tail, `[[`, "end"), lapply(fallback, function(it) it$end + shift))
    expect_identical(lapply(tail, function(it) deparse(it$expr)), lapply(fallback, function(it) deparse(it$expr)))

    # A different statement ending on the same physical line as the function
    # header would be lost if we restarted on that line.
    shared <- c(before, paste("sibling <- 2;", body[[1L]]), body[-1L])
    sf <- srcfilecopy("<text>", shared)
    error <- tryCatch(parse(text = shared, srcfile = sf, keep.source = TRUE), error = identity)
    expect_null(recover_partial_content(shared, sf, error, verify_member_prefix = TRUE)$member_restart)
})
