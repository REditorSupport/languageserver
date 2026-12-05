test_that("native offsets agree with Unicode scalar boundaries in any order", {
    cache <- .Call("ls_position_cache", PACKAGE = "languageserver")
    on.exit(.Call("ls_position_cache_clear", cache, PACKAGE = "languageserver"))
    for (code in list(rep(c(97L, 0xe9L, 0x4f62L, 0x10400L), 1731L),
            rep(c(0x10400L, 98L, 99L, 100L), 1731L))) {
        text <- intToUtf8(code)
        units <- c(0L, cumsum(1L + (code > 0xffff)))
        bytes <- c(0L, cumsum(1L + (code > 0x7f) + (code > 0x7ff) + (code > 0xffff)))
        cp <- seq_along(units) - 1L
        inverse <- rep(NA_integer_, tail(units, 1L) + 1L)
        inverse[units + 1L] <- cp
        for (order in list(cp, rev(cp), c(128L, 1L, 511L, 127L, 0L, 4L),
                c(NA_integer_, 258L, -1L, 257L, 256L, 257L, 0L, 20000L))) {
            clipped <- pmax(0L, pmin(length(code), order))
            clipped[is.na(clipped)] <- length(code)
            expect_identical(code_point_to_unit(text, order, cache), units[clipped + 1L])
            expect_identical(.Call("ls_position_columns", text, order, 2L, cache, PACKAGE = "languageserver"),
                bytes[clipped + 1L])
            clipped <- pmax(0L, pmin(tail(units, 1L), order))
            clipped[is.na(clipped)] <- tail(units, 1L)
            expect_identical(code_point_from_unit(text, order, cache), inverse[clipped + 1L])
        }
        # Include the second half of an astral character on either side of
        # a checkpoint, plus the complete unordered unit vector.
        all <- rev(seq_along(inverse) - 1L)
        expect_identical(code_point_from_unit(text, all, cache), inverse[all + 1L])
        where <- list(row = 3L, col = 257L)
        expect_identical(tree_byte_point(where, text, cache), c(3L, bytes[[258L]]))
        .Call("ls_position_cache_clear", cache, PACKAGE = "languageserver")
        expect_identical(tree_byte_point(where, text, cache), c(3L, bytes[[258L]]))
    }
    latin <- iconv("a\u00e9z", from = "UTF-8", to = "latin1")
    expect_identical(tree_byte_point(list(row = 0L, col = 2L), latin, cache), c(0L, 3L))
    expect_identical(tree_byte_point(list(row = 1L, col = NA_integer_), latin, cache), c(1L, NA_integer_))
    # An unmarked string uses the original locale's character boundaries
    # before the prefix is translated for Tree-sitter.
    withr::local_locale(c(LC_CTYPE = "C"))
    native <- rawToChar(as.raw(c(97, 233, 120)))
    observed <- function(expr) tryCatch(expr, error = conditionMessage)
    expect_identical(observed(tree_byte_point(list(row = 0L, col = 2L), native, cache)),
        observed(c(0L, nchar(enc2utf8(substr(native, 1L, 2L)), type = "bytes"))))
})

test_that("selection on an indexed long line follows changed text and moved rows", {
    part <- strrep(paste0("ab", intToUtf8(0x10400), "\u03b1"), 2500L)
    line <- paste0('"', part, '"; fun(target)')
    doc <- Document$new("file:///positions.R", version = 1L, content = c("# head", line))
    doc$did_open()
    ws <- list(get_parse_data = function(uri) NULL)
    check <- function(row, start) {
        p <- doc$from_lsp_position(position(row, start + 2L))
        result <- selection_range_reply(1L, doc$uri, ws, doc, list(p))$result[[1L]]
        expect_identical(result$range, range(position(row, start), position(row, start + 6L)))
    }
    start <- 2500L * 5L + 8L
    check(1L, start)
    doc$apply_content_changes(2L, list(list(range = range(position(0L, 0L), position(0L, 0L)), text = "# x\n")))
    check(2L, start)
    doc$apply_content_changes(3L, list(list(range = range(position(2L, 1L), position(2L, 2L)), text = intToUtf8(0x10400))))
    check(2L, start + 1L)
    doc$did_close()
    expect_null(doc$position_cache)
})
