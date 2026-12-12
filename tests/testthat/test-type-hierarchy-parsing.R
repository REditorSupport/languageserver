parse_type_hierarchy_xdoc <- function(code) {
    parsed <- parse(text = code, keep.source = TRUE)
    xml2::read_xml(xmlparsedata::xml_parse_data(parsed))
}

test_that("a leading dot can belong to a generic or an ordinary private function", {
    fixture <- provider_fixture(c(".onLoad <- function(lib, pkg) {}",
            '.draw <- function(x) UseMethod(".draw")', ".draw.widget <- function(x) x"))
    at <- function(row) {
        prepare_type_hierarchy_reply(1L, fixture$uri, fixture$workspace, fixture$document,
            list(row = row, col = 2L))$result
    }
    expect_length(at(0L), 0L)
    expect_identical(at(2L)[[1L]]$name, "widget")
})

test_that("worker class facts preserve member and inheritance outputs without XML", {
    code <- c('Base <- R6Class("Base", public = list(value = 1))',
        'Alias <- R6::R6Class("Child", inherit = "Base", public = list(run = function(x) { list(nested = x) }), private = list(secret = 2))',
        'setClass("Entity", contains = c("Parent", "Other"), slots = c("odd slot" = "numeric"))',
        'setMethod("show", "Entity", function(object) object)',
        'setRefClass("Reference", contains = "Parent", fields = list(value = "numeric"), methods = list(run = function() value))')
    fixture <- provider_fixture(code)
    parsed <- fixture$document$parse_data
    xdoc <- parsed$xml_doc
    index <- parsed$class_data
    expect_gt(index$bytes, 0)
    restored <- unserialize(serialize(index, NULL))
    for (type in c("R6", "S4", "RefClass")) {
        for (name in c("Base", "Alias", "Child", "Entity", "Reference", "Parent", "Other")) {
            key <- class_index_key(type, name)
            super <- switch(type, R6 = find_r6_supertypes, S4 = find_s4_supertypes,
                RefClass = find_refclass_supertypes)(fixture$document, xdoc, name, fixture$uri)
            sub <- switch(type, R6 = find_r6_subtypes, S4 = find_s4_subtypes,
                RefClass = find_refclass_subtypes)(fixture$document, xdoc, name, fixture$uri)
            expect_equal(get0(key, restored$supertypes, inherits = FALSE, ifnotfound = list()), super)
            expect_equal(get0(key, restored$subtypes, inherits = FALSE, ifnotfound = list()), sub)
        }
    }
    for (def in parsed$definitions) {
        if (def$type %in% c("R6", "S4", "RefClass")) {
            expected <- extract_class_members(fixture$document, xdoc, def)
            expect_equal(class_member_symbols(fixture$document, parsed, def), expected)
        }
    }
    fixture$workspace$type_hierarchy_cache <- collections::dict()
    parsed$xml_doc <- parsed$xml_data <- NULL
    super <- find_type_supertypes(fixture$workspace,
        list(name = "Child", classType = "R6", uri = fixture$uri))
    sub <- find_type_subtypes(fixture$workspace,
        list(name = "Base", classType = "R6", uri = fixture$uri))
    expect_equal(map_chr(super, "name"), "Base")
    expect_equal(map_chr(sub, "name"), "Child")
    expect_null(parsed$xml_doc)
})

test_that("indexed supertypes deduplicate names in the same order as legacy providers", {
    for (type in c("S4", "RefClass")) {
        constructor <- if (type == "S4") "setClass" else "setRefClass"
        fixture <- provider_fixture(sprintf(
            '%s("Child", contains = c("Parent", "Other", "Parent"))', constructor))
        fixture$workspace$type_hierarchy_cache <- collections::dict()
        parsed <- fixture$document$parse_data
        classes <- parsed$class_data
        definition <- list(name = "Child", classType = type, uri = fixture$uri)
        parsed$class_data <- NULL
        expected <- find_type_supertypes(fixture$workspace, definition)
        expect_identical(map_chr(expected, "name"), c("Parent", "Other"))

        fixture$workspace$type_hierarchy_cache$clear()
        parsed$class_data <- classes
        parsed$xml_doc <- parsed$xml_data <- NULL
        actual <- find_type_supertypes(fixture$workspace, definition)
        expect_identical(actual, expected)
        expect_null(parsed$xml_doc)
        cache_key <- paste("super", fixture$uri, type, "Child", sep = "\r")
        expect_identical(fixture$workspace$type_hierarchy_cache$get(cache_key), expected)
        expect_identical(find_type_supertypes(fixture$workspace, definition), expected)
    }
})

test_that("S4 hierarchy parsing handles named arguments", {
    code <- c(
        'setClass("BaseEntity")',
        'setClass("User", contains = "BaseEntity", slots = c(name = "character"))',
        'setClass("AdminUser", contains = "User")',
        'setMethod("show", "User", function(object) object)'
    )
    document <- Document$new("file:///s4.R", content = code)
    xdoc <- parse_type_hierarchy_xdoc(code)

    definition <- detect_s4class(xdoc, "User", document, document$uri)
    expect_equal(definition$range, range(position(1, 10), position(1, 14)))

    supertypes <- find_s4_supertypes(document, xdoc, "User", document$uri)
    expect_equal(map_chr(supertypes, "name"), "BaseEntity")
    expect_equal(supertypes[[1]]$range, range(position(1, 29), position(1, 39)))

    subtypes <- find_s4_subtypes(document, xdoc, "User", document$uri)
    expect_equal(map_chr(subtypes, "name"), "AdminUser")
    expect_equal(subtypes[[1]]$range, range(position(2, 10), position(2, 19)))

    members <- extract_s4_members(
        document, xdoc, list(name = "User", type = "S4")
    )
    expect_setequal(map_chr(members, "name"), c("name", "show"))
})

test_that("RefClass hierarchy parsing handles named arguments", {
    code <- c(
        'setRefClass("BaseReference")',
        paste0(
            'setRefClass("UserReference", contains = "BaseReference", ',
            'fields = list(name = "character", metadata = list(source = "character")), ',
            'methods = list(greet = function() paste("hi", sep = "-")))'
        ),
        'setRefClass("AdminReference", contains = "UserReference")'
    )
    document <- Document$new("file:///refclass.R", content = code)
    xdoc <- parse_type_hierarchy_xdoc(code)

    definition <- detect_refclass(xdoc, "UserReference", document, document$uri)
    expect_equal(definition$range, range(position(1, 13), position(1, 26)))

    supertypes <- find_refclass_supertypes(
        document, xdoc, "UserReference", document$uri
    )
    expect_equal(map_chr(supertypes, "name"), "BaseReference")
    expect_equal(supertypes[[1]]$range, range(position(1, 41), position(1, 54)))

    subtypes <- find_refclass_subtypes(
        document, xdoc, "UserReference", document$uri
    )
    expect_equal(map_chr(subtypes, "name"), "AdminReference")
    expect_equal(subtypes[[1]]$range, range(position(2, 13), position(2, 27)))

    members <- extract_refclass_members(
        document, xdoc, list(name = "UserReference", type = "RefClass")
    )
    expect_setequal(map_chr(members, "name"), c("name", "metadata", "greet"))
})

test_that("R6 hierarchy parsing finds inheritance and real members", {
    code <- c(
        'Base <- R6Class("Base", public = list(base_field = 1))',
        paste0(
            'Child <- R6::R6Class("Child", inherit = Base, ',
            'public = list(value = 1, run = function(x) { list(nested = x) }), ',
            'private = list(secret = 2, hide = function() secret), ',
            "active = list(label = function() value), cloneable = TRUE)"
        ),
        'Sibling <- R6Class("Sibling", inherit = Base, public = list())'
    )
    document <- Document$new("file:///r6.R", content = code)
    xdoc <- parse_type_hierarchy_xdoc(code)

    assignment <- detect_r6class(xdoc, "Child", document, document$uri)
    expect_equal(assignment$name, "Child")
    expect_equal(assignment$classType, "R6")

    string_definition <- detect_r6class(xdoc, "Sibling", document, document$uri)
    expect_equal(string_definition$name, "Sibling")

    supertypes <- find_r6_supertypes(document, xdoc, "Child", document$uri)
    expect_equal(map_chr(supertypes, "name"), "Base")
    expect_equal(supertypes[[1L]]$classType, "R6")

    subtypes <- find_r6_subtypes(document, xdoc, "Base", document$uri)
    expect_setequal(map_chr(subtypes, "name"), c("Child", "Sibling"))

    members <- extract_r6_members(
        document, xdoc, list(name = "Child", type = "R6")
    )
    expect_setequal(
        map_chr(members, "name"),
        c("value", "run", "secret", "hide", "label")
    )
    expect_false("nested" %in% map_chr(members, "name"))
    expect_setequal(
        map_chr(members, "detail"),
        c("public", "private", "active")
    )
    kinds <- setNames(map_int(members, "kind"), map_chr(members, "name"))
    expect_equal(kinds[["value"]], SymbolKind$Field)
    expect_equal(kinds[["run"]], SymbolKind$Method)

    expect_equal(
        extract_class_members(
            document, xdoc, list(name = "Child", type = "R6")
        ),
        members
    )
})

test_that("S3 and setMethod definitions are detected without false positives", {
    code <- c(
        "print.widget <- function(x, ...) x",
        "format.widget = function(x, ...) x",
        'setMethod("show", "Special", function(object) object)',
        "plain_name <- 1"
    )
    document <- Document$new("file:///methods.R", content = code)
    xdoc <- parse_type_hierarchy_xdoc(code)

    s3_scopes <- xdoc_find_enclosing_scopes(xdoc, 1L, 2L, top = TRUE)
    s3 <- detect_s3class(s3_scopes, "print.widget", document, document$uri)
    expect_equal(s3$name, "widget")
    expect_equal(s3$classType, "S3")

    eq_s3_scopes <- xdoc_find_enclosing_scopes(xdoc, 2L, 2L, top = TRUE)
    eq_s3 <- detect_s3class(eq_s3_scopes, "format.widget", document, document$uri)
    expect_equal(eq_s3$name, "widget")
    expect_equal(eq_s3$classType, "S3")

    method_scopes <- xdoc_find_enclosing_scopes(xdoc, 3L, 20L, top = TRUE)
    s4 <- detect_s3class(method_scopes, "Special", document, document$uri)
    expect_equal(s4$name, "Special")
    expect_equal(s4$classType, "S4")

    expect_null(detect_s3class(xdoc, "plain_name", document, document$uri))
    expect_identical(
        find_s3_supertypes(document, xdoc, "widget", document$uri),
        list()
    )
    expect_identical(
        find_s3_subtypes_child(document, xdoc, "widget", document$uri),
        list()
    )
})

test_that("Type detection and member extraction support = assignments, quoted names, and comments", {
    code <- c(
        'Alias = R6Class("Parent", public = list(',
        "  field # comment before equals",
        "    = 1,",
        '  "quoted_method" = function() field',
        "))",
        'setRefClass("RefWithQuoted", fields = list("quoted_field" = "character", plain_field # comment',
        '  = "numeric"), methods = list("quoted_method" = function() NULL))',
        "{ Unnamed = R6Class(public = list(x = 1)) }"
    )
    uri <- "file:///eq-and-quoted-types.R"
    document <- Document$new(uri, content = code)
    xdoc <- parse_type_hierarchy_xdoc(code)
    workspace <- list(get_parse_data = function(...) list(xml_doc = xdoc))

    detected <- detect_type_definition(uri, workspace, document, list(row = 0L, col = 1L), "Alias")
    expect_equal(detected$name, "Alias")
    expect_equal(detected$classType, "R6")

    unnamed_detected <- detect_type_definition(uri, workspace, document, list(row = 7L, col = 3L), "Unnamed")
    expect_equal(unnamed_detected$name, "Unnamed")
    expect_equal(unnamed_detected$classType, "R6")

    r6_alias <- detect_r6class(xdoc, "Alias", document, uri)
    expect_equal(r6_alias$name, "Alias")
    expect_equal(r6_alias$classType, "R6")

    r6_members <- extract_r6_members(document, xdoc, list(name = "Parent", type = "R6"))
    expect_setequal(map_chr(r6_members, "name"), c("field", "quoted_method"))

    ref_members <- extract_refclass_members(document, xdoc, list(name = "RefWithQuoted", type = "RefClass"))
    expect_setequal(map_chr(ref_members, "name"), c("quoted_field", "plain_field", "quoted_method"))
})

test_that("Type detection uses the token under the cursor", {
    code <- c(
        'Parent <- R6Class("Parent")',
        'Child <- R6Class("Child", inherit = Parent)',
        "Child"
    )
    uri <- "file:///detected-r6.R"
    document <- Document$new(uri, content = code)
    xdoc <- parse_type_hierarchy_xdoc(code)
    workspace <- list(get_parse_data = function(request_uri) {
        expect_identical(request_uri, uri)
        list(xml_doc = xdoc)
    })

    detected <- detect_type_definition(
        uri, workspace, document, list(row = 1L, col = 1L), "Child"
    )
    expect_equal(detected$name, "Child")
    expect_equal(detected$classType, "R6")

    no_parse <- list(get_parse_data = function(...) list(xml_doc = NULL))
    expect_null(detect_type_definition(
        uri, no_parse, document, list(row = 1L, col = 1L), "Child"
    ))
    expect_null(detect_type_definition(
        uri, workspace, document, list(row = 1L, col = 6L), ""
    ))

    fallback <- detect_type_definition(
        uri, workspace, document, list(row = 2L, col = 2L), "Child"
    )
    expect_equal(fallback$name, "Child")
    expect_equal(fallback$classType, "R6")
    expect_null(detect_type_definition(
        uri, workspace, document, list(row = 99L, col = 0L), "Child"
    ))
})

test_that("Type detection falls through to S3 definitions and null results", {
    fixture <- provider_fixture(c(
        "print.widget <- function(x) x",
        "plain_name <- 1"
    ))
    s3 <- detect_type_definition(
        fixture$uri,
        fixture$workspace,
        fixture$document,
        list(row = 0L, col = 2L),
        "print.widget"
    )
    expect_equal(s3$name, "widget")
    expect_equal(s3$classType, "S3")

    expect_null(detect_type_definition(
        fixture$uri,
        fixture$workspace,
        fixture$document,
        list(row = 1L, col = 2L),
        "plain_name"
    ))

    no_xml <- list(
        documents = fixture$workspace$documents,
        type_hierarchy_cache = collections::dict(),
        get_parse_data = function(...) list(xml_doc = NULL)
    )
    expect_length(find_type_supertypes(no_xml, list(
        name = "widget",
        uri = fixture$uri,
        classType = "S3"
    )), 0L)
})

test_that("R6 hierarchy accepts quoted inheritance", {
    code <- c(
        'Base <- R6Class("Base")',
        'Child <- R6Class("Child", inherit = "Base")'
    )
    document <- Document$new("file:///quoted-r6.R", content = code)
    xdoc <- parse_type_hierarchy_xdoc(code)

    supertypes <- find_r6_supertypes(
        document, xdoc, "Child", document$uri
    )
    expect_equal(map_chr(supertypes, "name"), "Base")
})

test_that("type hierarchy caches empty and S3 hierarchy results", {
    fixture <- provider_fixture("print.widget <- function(x) x")
    fixture$workspace$type_hierarchy_cache <- collections::dict()
    definition <- list(
        name = "widget",
        uri = fixture$uri,
        classType = "S3"
    )

    expect_length(find_type_supertypes(fixture$workspace, definition), 0L)
    cache_size <- fixture$workspace$type_hierarchy_cache$size()
    expect_length(find_type_supertypes(fixture$workspace, definition), 0L)
    expect_equal(fixture$workspace$type_hierarchy_cache$size(), cache_size)

    missing <- list(
        documents = collections::dict(),
        type_hierarchy_cache = collections::dict()
    )
    missing$documents$set(definition$uri, NULL)
    expect_length(find_type_supertypes(missing, definition), 0L)

    fixture$workspace$type_hierarchy_cache$set(
        paste("sub", fixture$uri, "S3", "widget", sep = "\r"),
        list(list(name = "cached"))
    )
    expect_equal(
        find_type_subtypes(fixture$workspace, definition)[[1L]]$name,
        "cached"
    )
})

test_that("Element ranges reject absent or incomplete parse nodes", {
    document <- Document$new("file:///ranges.R", content = '"quoted"')
    xdoc <- parse_type_hierarchy_xdoc('"quoted"')
    string <- xml2::xml_find_first(xdoc, "//STR_CONST")

    expect_equal(
        get_element_range(document, string),
        range(position(0L, 1L), position(0L, 7L))
    )
    expect_null(get_element_range(document, xml2::xml_missing()))

    incomplete <- xml2::read_xml("<SYMBOL line1='1' col1='1'>x</SYMBOL>")
    expect_null(get_element_range(document, incomplete))
    expect_null(extract_class_members(
        document, xdoc, list(name = "Anything", type = "unknown")
    ))
    expect_null(extract_class_members(
        document, xdoc, list(name = "Anything")
    ))
})

test_that("subtype searches accept mixed indexed and XML snapshots and cache by context", {
    root <- provider_fixture(c(
        'R6Kid <- R6Class("R6Kid", inherit = Parent)',
        'setClass("S4Kid", contains = "Parent")',
        'setRefClass("RefKid", contains = "Parent")'))
    peer_uri <- "file:///peer.R"
    peer_code <- c('setClass("S4Kid", contains = "Parent")',
        'setClass("Sibling", contains = "Parent")')
    peer <- Document$new(peer_uri, version = 1L, content = peer_code)
    parsed <- parse_document(peer_uri, peer_code)
    parsed$version <- peer$version
    peer$update_parse_data(parsed)
    ws <- root$workspace
    ws$documents$set(peer_uri, peer)
    ws$type_hierarchy_cache <- collections::dict()
    ws$document_uris_for_context <- function(uri) {
        if (uri == peer_uri) peer_uri else c(root$uri, peer_uri)
    }

    # A snapshot without class facts still supplies its XML to the providers.
    root$document$parse_data$class_data <- NULL
    root$document$parse_data$class_declarations <- NULL
    children <- function(type, context = root$uri) {
        find_type_subtypes(ws, list(name = "Parent", classType = type, uri = root$uri), context)
    }
    expect_identical(map_chr(children("R6"), "name"), "R6Kid")
    expect_identical(map_chr(children("RefClass"), "name"), "RefKid")
    both <- children("S4")
    expect_identical(map_chr(both, "name"), c("S4Kid", "Sibling"))
    expect_identical(map_chr(both, "uri"), c(root$uri, peer_uri))
    expect_identical(map_chr(children("S4", peer_uri), "uri"), rep(peer_uri, 2L))
    expect_identical(children("S4"), both)
    expect_length(children("S3"), 0L)
})

test_that("current and XML-only snapshots query class signatures without document XPath", {
    f <- provider_fixture(c('setMethod("show", signature(x = "Special"), function(x) NULL)',
        'Alias <- factory(R6::R6Class("Nested"))', 'unrelated'))
    parsed <- f$document$parse_data
    legacy <- list(xml_doc = parsed$xml_doc)
    testthat::local_mocked_bindings(parse_data_xml = function(...) stop("unexpected document XPath"))
    for (snapshot in list(parsed, legacy)) {
        ws <- list(get_parse_data = function(...) snapshot)
        lookup <- function(row, col) detect_type_definition(f$uri, ws, f$document, list(row = row, col = col), "")
        method <- lookup(0L, 37L)
        expect_identical(method$name, "Special")
        expect_identical(method$classType, "S4")
        expect_identical(lookup(1L, 35L)$name, "Nested")
        expect_null(lookup(2L, 2L))
    }
})


test_that("S3 hierarchy recognizes a named UseMethod argument", {
    fixture <- provider_fixture(c(
        'local.generic <- function(x) base::UseMethod(generic = "local.generic")',
        'local.generic.Model <- function(x) x',
        'unused <- function(x) UseMethod(other, object = "lookalike")',
        'lookalike.Wrong <- function(x) x'
    ))
    lookup <- function(row) detect_type_definition(fixture$uri, fixture$workspace, fixture$document,
        list(row = row, col = 1L), "")
    expect_identical(lookup(1L)$name, "Model")
    expect_identical(lookup(1L)$classType, "S3")
    expect_null(lookup(3L))
})
