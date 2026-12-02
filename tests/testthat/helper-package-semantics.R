spec_fixture <- function(case, registry, root) {
    for (path in names(case$files)) {
        target <- file.path(root, path)
        dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
        writeLines(case$files[[path]], target, useBytes = TRUE)
    }
    uri <- path_to_uri(file.path(root, "main.R"))
    code <- split_document_lines(case$code)
    doc <- Document$new(uri, language = "r", version = 1L, content = code)
    parsed <- parse_document(uri, code, include_xml = FALSE)
    parsed$version <- 1L
    doc$update_parse_data(parsed)
    ws <- list(root = root, documents = collections::dict(), namespaces = collections::dict(),
        imported_objects = collections::dict(), imported_packages = character())
    ws$documents$set(uri, doc)
    q <- case$query
    start <- regexpr(q$at, case$code, fixed = TRUE)[[1L]] - 1L
    stopifnot(start >= 0)
    point <- function(input, index) {
        prefix <- substr(input, 1L, index)
        lines <- split_document_lines(prefix)
        list(row = length(lines) - 1L, col = nchar(utils::tail(lines, 1L)))
    }
    pos <- point(case$code, start + (q$offset %s3_or% nchar(q$at)))
    model <- spec_document_model(ws, doc, registry)
    # Errors or an unavailable registry cannot pass a negative conformance case.
    stopifnot(!is.null(model))
    site <- spec_site(ws, doc, pos, registry)
    if (q$kind == "schema") {
        a <- point(case$code, start)
        s <- parsed$syntax_data
        id <- which(s$token == "expr" & s$line1 == a$row + 1L & s$col1 == a$col + 1L &
                s$line2 == pos$row + 1L & s$col2 == pos$col)
        schema <- model$facts[[as.character(id[[1L]])]]$schema
    } else schema <- site$mark$schema
    list(model = model, site = site, schema = schema, pos = pos, uri = uri, doc = doc, ws = ws)
}
