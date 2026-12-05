test_that("paged metadata looks up named records without restoring unrelated syntax", {
    keys <- sprintf("helper%03d", seq_len(100L))
    index <- member_generic_index("")
    index$package <- "pagefixture"
    index$definitions <- stats::setNames(as.list(seq_along(keys)), keys)
    index$definitions[[1L]] <- quote(function(value = 7L) list(value = value))
    index$definitions[[2L]] <- as.name(keys[[1L]])
    index$definitions[3L] <- list(NULL)
    index$package_roots <- stats::setNames(lapply(seq_along(keys), member_literal), keys)
    index$exports <- keys[1:2]
    frozen <- member_index_freeze(index)
    cache <- MemberMetadataCache$new(4 * 1024^2)
    cache$set("pagefixture", frozen)
    decoded <- cache$.__enclos_env__$private$indexes
    expect_false(decoded$has("pagefixture"))
    cache$set("other", member_index_freeze(member_generic_index("")))
    loads <- 0L
    decode <- member_page_values
    testthat::local_mocked_bindings(member_page_values = function(raw) {
        loads <<- loads + 1L
        decode(raw)
    }, .package = "languageserver")

    view <- cache$view("pagefixture")
    initial <- loads
    cache$catalog("other")
    order <- cache$keys()
    expect_s3_class(view$definitions, "member_metadata_records")
    expect_s3_class(view$package_roots, "member_metadata_records")
    expect_identical(names(view$definitions), keys)
    expect_identical(length(view$definitions), length(keys))
    expect_false(is.list(view$definitions))
    visited <- FALSE
    expect_error(for (record in view$definitions) visited <- TRUE)
    expect_false(visited)
    expect_error(view$definitions[[keys[[1L]]]] <- 0L)
    expect_null(view$definitions[["missing"]])
    expect_null(member_lookup(view$package_roots, "unknown"))
    expect_identical(loads, initial)
    expect_identical(member_definition(view$definitions, keys[[2L]]), frozen$definitions[[1L]])
    expect_identical(loads, initial + 1L)
    expect_null(view$definitions[[3L]])
    subset <- c(keys[[100L]], keys[[1L]], "unknown", keys[[100L]])
    expect_identical(view$definitions[subset], frozen$definitions[subset])
    expect_identical(loads, initial + 2L)
    expect_identical(view$package_roots[[keys[[20L]]]], frozen$package_roots[[20L]])
    expect_identical(loads, initial + 3L)
    expect_identical(cache$keys(), order)
    expect_false(decoded$has("pagefixture"))
    expect_identical(cache$catalog("pagefixture")$functions, keys[[1L]])
    expect_identical(member_record_values(view$package_roots), frozen$package_roots)
    restored <- cache$get("pagefixture")
    restored$cache <- NULL
    expect_identical(restored, frozen)
})

test_that("replaced and evicted metadata pages preserve snapshot identity and the byte limit", {
    keys <- paste0("field", seq_len(160L))
    index <- member_generic_index("")
    index$package <- "changing"
    index$package_roots <- stats::setNames(lapply(seq_along(keys), function(i) list(payload = rep.int(i, 512L))), keys)
    cache <- MemberMetadataCache$new(112 * 1024)
    cache$set("changing", member_index_freeze(index))
    first <- cache$view("changing")
    before <- cache$revision()
    decode <- member_page_values
    loads <- 0L
    testthat::local_mocked_bindings(member_page_values = function(raw) {
        loads <<- loads + 1L
        decode(raw)
    }, .package = "languageserver")
    expect_identical(first$package_roots[[1L]]$payload, rep.int(1L, 512L))
    expect_identical(first$package_roots[[33L]]$payload, rep.int(33L, 512L))
    expect_identical(first$package_roots[[1L]]$payload, rep.int(1L, 512L))
    expect_equal(loads, 3L)
    expect_lte(cache$bytes(), 2 * 112 * 1024)
    index$package_roots[[1L]] <- list(payload = "changed")
    cache$set("changing", member_index_freeze(index))
    fresh <- cache$view("changing")
    expect_gt(cache$revision(), before)
    expect_identical(fresh$package_roots[[1L]]$payload, "changed")
    expect_identical(first$package_roots[[1L]]$payload, rep.int(1L, 512L))
    expect_identical(fresh$package_roots[[1L]]$payload, "changed")
    cache$remove("changing")
    expect_null(cache$view("changing"))
    expect_equal(cache$bytes(), 0)
    expect_identical(fresh$package_roots[[1L]]$payload, "changed")
    expect_equal(cache$bytes(), 0)
})
