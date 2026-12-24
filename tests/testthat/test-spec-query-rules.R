test_that("package syntax guards compile only portable event/capture projections", {
    rule <- list(id = "shape", syntax = "select(call(argument=argument(value=string()@key))@site, site, key)")
    expect_identical(spec_rule_query_plan(rule)$columns, c("site", "key"))
    for (bad in c("select(r_node('expr')@site, site)", "select(call()@x, site=x)",
            "select(call(argument=argument(value=string()@key))@site, site=key)",
            "select(call(argument=argument(value=string()@site)), site)",
            "select(call()@site, site, width=width(site))",
            "select(call()@site, site, where=start(site) < param('cursor'))")) {
        rule$syntax <- bad
        expect_error(spec_rule_query_plan(rule), info = bad)
    }
    model <- spec_example_manifests("box")$box
    id <- length(model$rules)
    model$rules[[id]]$effects[[1L]]$module$name <- "typo"
    expect_error(spec_validate_manifest(model), "undeclared syntax capture")
    model <- spec_example_manifests("S7")$S7
    model$version <- "0.1"
    expect_error(spec_validate_manifest(model))
})

test_that("portable captures bind the same operand spellings in both parsers", {
    rule <- utils::tail(spec_example_manifests("box")$box$rules, 1L)[[1L]]
    plan <- spec_rule_query_plan(rule)
    code <- 'rés <- io$runner(other$runner); list(x=1)$runner'
    project <- function(parser) {
        index <- syntax_query_index(code, parser)
        captures <- syntax_query_execute(plan, index$value)
        expect_identical(captures$status, "complete")
        spellings <- syntax_query_run(syntax_query_compile(
            "select(node()@n, n, first=start(n), last=end(n))"), index)$rows
        raw <- charToRaw(enc2utf8(code))
        lapply(captures$rows, function(ids) unname(vapply(ids, function(i) {
            at <- match(i, spellings$n)
            rawToChar(raw[seq.int(spellings$first[at] + 1L, spellings$last[at])])
        }, "")))
    }
    r <- project("r")
    expect_identical(project("tree-sitter"), r)
    expect_identical(r$key, rep("runner", 3L))
    expect_identical(r$module, c("io", "other", "list(x=1)"))
})

test_that("matched occurrences are cached per snapshot and ambiguous operands decline", {
    rule <- list(id = "args", syntax = "select(call(argument=argument(value=string()@key))@site, site, key)")
    rule$query_plan <- spec_rule_query_plan(rule)
    code <- c('demo::pick("a")', 'demo::pick("a","b")', 'demo::pick(x)')
    doc <- Document$new("file:///query-captures.R", "r", 1L, code)
    accepted <- function() {
        parsed <- parse_document(doc$uri, doc$content, include_xml = FALSE)
        parsed$version <- doc$version
        doc$update_parse_data(parsed)
        spec_query_structure(doc)
    }
    tree <- accepted()
    roots <- doc$parse_data$syntax_data$roots
    expect_true(spec_rule_syntax_matches(rule, tree, roots[[1L]]))
    cap <- spec_rule_captures(rule, tree, roots[[1L]])
    expect_identical(spec_name(doc$parse_data$syntax_data, cap$key), "a")
    expect_true(is.na(spec_rule_syntax_matches(rule, tree, roots[[2L]])))
    expect_false(spec_rule_syntax_matches(rule, tree, roots[[3L]]))
    expect_length(ls(tree$matches), 1L)

    doc$set_content(2L, c('demo::pick(x)', code[-1L]))
    fresh <- accepted()
    expect_false(spec_rule_syntax_matches(rule, fresh, doc$parse_data$syntax_data$roots[[1L]]))
    expect_true(spec_rule_syntax_matches(rule, tree, roots[[1L]]))

    original <- syntax_query_execute
    local_mocked_bindings(syntax_query_execute = function(plan, index, ...) original(plan, index, budget = 0L))
    tree$matches <- new.env(parent = emptyenv())
    expect_true(is.na(spec_rule_syntax_matches(rule, tree, roots[[1L]])))
    expect_true(is.na(spec_rule_syntax_matches(rule, NULL, roots[[1L]])))
})

test_that("source completion requires structural evidence as well as package identity", {
    model <- spec_example_manifests("S7")$S7
    props <- which(vapply(model$rules, function(r) identical(r$id, "property-string"), FALSE))
    code <- paste('C <- S7::new_class("C", properties = list(s = S7::class_character))',
        'x <- C(s = "value")', 'S7::prop(x, "s")', sep = "\n")
    case <- list(code = code, query = list(kind = "definition", at = 'prop(x, "s")', offset = 9L))
    run <- function(m) {
        f <- spec_fixture(case, spec_registry_build(list(S7 = m)), tempdir())
        f$site$mark$origin
    }
    expect_false(is.null(run(model)))
    model$rules[[props]]$syntax <- "select(call(argument=argument(value=number()))@site, site)"
    expect_null(run(model))
})
