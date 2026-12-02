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
    expect_true(z$verified_member_prefix)
    for (field in c("line1", "col1", "line2", "col2")) {
        original <- data$original
        root <- which(original$parent == 0L & original$token == "expr")[[1L]]
        original[[field]][root] <- original[[field]][root] + 1L
        expect_false(member_prefix_verified(code, z$content, z$incomplete_lines, original, z$syntax))
    }
    orphan <- data$original
    terminal <- which(orphan$terminal & orphan$line1 == 1L)[[1L]]
    orphan$parent[terminal] <- max(orphan$id) + 10L
    expect_false(member_prefix_verified(code, z$content, z$incomplete_lines, orphan, z$syntax))
    changed <- code
    changed[[4L]] <- "  y <- 2L"
    expect_false(member_prefix_verified(changed, z$content, z$incomplete_lines, data$original, z$syntax))
    expect_false(recover(c(head(code, -1L), "sibling <- 2L; after <- sum("))$result$verified_member_prefix)
})
