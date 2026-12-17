# ?Syntax
# : can indicate :: :::
# - can indicate <-
# > can indicate |>
binary_opts <- c(
    ":", "\\$", "@", "\\^",
    "%[^#]*%", "\\+", "-", "\\*", "/",
    "<", ">", "=", "!", "&", "\\|", "~",
    "\\?"
)
binary_opts_regex <- paste0(binary_opts, collapse = "|")
binary_opts_ending_regex <- paste0("^[^#]*(", binary_opts_regex, ")\\s*(#.*)?$")
incomplete_ending_regex <- paste0("^[^#]*(", binary_opts_regex, "|,)\\s*(#.*)?$")

is_binary_line <- function(line) {
    grepl(binary_opts_ending_regex, line, perl = TRUE)
}

is_incomplete_line <- function(line) {
    grepl(incomplete_ending_regex, line, perl = TRUE)
}

#' Merge two lists
#'
#' @noRd
merge_list <- function(x, y) {
    x[names(y)] <- y
    x
}

#' tryCatch with stack captured
#'
#' @noRd
tryCatchStack <- function(expr, ...) {
    expr <- substitute(expr)
    env <- parent.frame()
    capture_calls <- function(e) {
        calls <- sys.calls()
        ncalls <- length(calls)
        e$calls <- calls[-c(seq_len(frame + 7), ncalls - 1, ncalls)]
        class(e) <- c("errorWithStack", class(e))
        signalCondition(e)
    }
    frame <- sys.nframe()
    tryCatch(withCallingHandlers(eval(expr, env), error = capture_calls), ...)
}

print.errorWithStack <- function(x, ...) {
    cat("Error: ", conditionMessage(x), "\n", sep = "")

    call <- conditionCall(x)
    if (!is.null(call)) {
        cat("Call: ")
        print(call)
    }

    if (length(x$calls)) {
        cat("Stack trace:\n")
        rev_calls <- rev(x$calls)
        for (i in seq_along(rev_calls)) {
            cat(i, ": ", sep = "")
            print(rev_calls[[i]])
        }
    }
    invisible(x)
}

tryCatchTimeout <- function(expr, timeout = Inf, ...) {
    expr <- substitute(expr)
    envir <- parent.frame()
    setTimeLimit(timeout, transient = TRUE)
    on.exit(setTimeLimit())
    tryCatch(eval(expr, envir), ...)
}

capture_print <- function(x) {
    paste0(utils::capture.output(print(x)), collapse = "\n")
}

#' Call a workspace method with URI context when the implementation supports it
#' @noRd
call_with_optional_uri <- function(fun, ..., uri = NULL) {
    args <- list(...)
    parameters <- names(formals(fun))
    if (!is.null(uri) && ("uri" %in% parameters || "..." %in% parameters)) {
        args$uri <- uri
    }
    do.call(fun, args)
}

get_expr_type <- function(expr) {
    if (is.call(expr)) {
        func <- deparse(expr[[1]], nlines = 1)
        if (func == "function") {
            "function"
        } else if (func %in% c("c", "matrix", "array")) {
            "array"
        } else if (func == "list") {
            "list"
        } else if (func %in% c("R6Class", "R6::R6Class", "R6:::R6Class")) {
            "R6"
        } else if (func == "S7::new_class") {
            "S7"
        } else if (func %in% c("setClass", "methods::setClass")) {
            "S4"
        } else if (func %in% c("setRefClass", "methods::setRefClass")) {
            "RefClass"
        } else {
            "variable"
        }
    } else {
        typeof(expr)
    }
}

uri_escape_unicode <- function(uri) {
    if (length(uri) == 0) {
        return(character())
    }
    # URLencode otherwise skips the entire URI after finding one escape.
    # Encode remaining Unicode and spaces while preserving existing octets.
    encoded <- utils::URLencode(enc2utf8(uri), repeated = TRUE)
    gsub("%25([[:xdigit:]]{2})", "%\\1", encoded)
}

#' Paths and uris
#' @noRd
path_from_uri <- function(uri) {
    if (length(uri) == 0) {
        return(character())
    }

    if (startsWith(uri, "file:///")) {
        start_char <- if (.Platform$OS.type == "windows") 9 else 8
        path <- substr(uri, start_char, nchar(uri))
    } else if (startsWith(uri, "vscode-notebook-cell:")) {
        # Windows: vscode-notebook-cell:/c:/Users/Username/Documents/Notebooks/MyNotebook.ipynb#MyCellId
        # Unix: vscode-notebook-cell:/home/username/Documents/Notebooks/MyNotebook.ipynb#MyCellId
        # WSL: vscode-notebook-cell://wsl+ubuntu-20.04/home/username/Documents/Notebooks/MyNotebook.ipynb#MyCellId
        path <- sub("^vscode-notebook-cell:(.+)#.*$", "\\1", uri)
        if (startsWith(path, "//")) {
            path <- sub("^//[^/]+(/.+)$", "\\1", path)
        } else if (.Platform$OS.type == "windows" &&
                grepl("^/[[:alpha:]]:/", path)) {
            path <- substring(path, 2L)
        }
    } else {
        return("")
    }

    # URLdecode gives unknown encoding, we need to mark them as UTF-8
    path <- utils::URLdecode(path)
    Encoding(path) <- "UTF-8"
    path
}

#' @noRd
#' @rdname path_from_uri
path_to_uri <- function(path) {
    if (length(path) == 0) {
        return(character())
    }
    path <- path.expand(path)
    if (.Platform$OS.type == "windows") {
        prefix <- "file:///"
        path <- gsub("\\", "/", path, fixed = TRUE)
    } else {
        prefix <- "file://"
    }
    # Escape the path before adding the URI scheme. Slashes and a Windows
    # drive colon delimit the path; all other reserved characters are literal.
    encoded <- utils::URLencode(enc2utf8(path), reserved = TRUE, repeated = TRUE)
    encoded <- gsub("%2F", "/", encoded, fixed = TRUE)
    if (.Platform$OS.type == "windows") {
        encoded <- sub("^([[:alpha:]])%3A", "\\1:", encoded)
    }
    paste0(prefix, encoded)
}


path_has_parent <- function(x, y) {
    if (is.null(y)) {
        return(FALSE)
    }
    if (.Platform$OS.type == "windows") {
        tryCatch(
            # https://github.com/REditorSupport/languageserver/issues/279
            fs::path_has_parent(x, y),
            error = function(e) {
                # try encode to native encoding
                fs::path_has_parent(enc2native(x), enc2native(y))
            }
        )
    } else {
        fs::path_has_parent(x, y)
    }
}

with_wd <- function(wd, expr) {
    if (is.null(wd)) {
        wd <- getwd()
    }
    oldwd <- setwd(wd)
    on.exit(setwd(oldwd))
    expr
}

equal_position <- function(x, y) {
    x$line == y$line && x$character == y$character
}

equal_range <- function(x, y) {
    equal_position(x$start, y$start) && equal_position(x$end, y$end)
}

equal_definition <- function(x, y) {
    x$uri == y$uri && equal_range(x$range, y$range)
}

#' Check if a language id denotes an R Markdown or Quarto document
#' @noRd
is_literate_language <- function(language) {
    if (is.null(language) || !length(language) || is.na(language[[1L]])) {
        return(FALSE)
    }
    language <- tolower(language[[1L]])
    language %in% c(
        "rmd", "rmarkdown", "r-markdown",
        "qmd", "quarto", "quarto-markdown", "quarto_markdown"
    ) || grepl("^quarto(?:[-_]?markdown)?$", language, perl = TRUE)
}

#' Check if a file is an R Markdown or Quarto file
#' @noRd
is_rmarkdown <- function(uri, language = NULL) {
    filename <- path_from_uri(uri)
    extension_match <- endsWith(tolower(filename), ".rmd") ||
        endsWith(tolower(filename), ".rmarkdown") ||
        endsWith(tolower(filename), ".qmd")
    extension_match || is_literate_language(language)
}

#' Check if a point is in an R region
#' @inheritParams server-objects
#' @noRd
check_r_region <- function(document, point) {
    !document$is_rmarkdown ||
        !is.null(literate_r_cell_at(document$regions, point$row))
}

#' Check if a token is in a R code block in an Rmarkdown file
#'
#' In an RMarkdown document, tokens can be either inside an R code block or
#' in the text. This function will return `FALSE` if the token is in the text
#' and `TRUE` if it is in a code block. For any other files, it always returns `TRUE`.
#'
#' @inheritParams server-objects
#' @noRd
check_scope <- function(uri, document, point) {
    check_r_region(document, point) && !enclosed_by_quotes(document, point)
}

is_ascii_string <- function(x) {
    length(x) == 1L && !is.na(x) && is_ascii_vector(x)
}

is_ascii_vector <- function(x) {
    !any(grepl("[^\\x00-\\x7F]", x, perl = TRUE, useBytes = TRUE))
}

has_stringi <- function() requireNamespace("stringi", quietly = TRUE)

# Quote each code point separately so a literal backslash followed by E,
# regex punctuation, or a non-ASCII character can be matched in either engine.
unicode_literal_pattern <- function(pattern, separator = "") {
    points <- utf8ToInt(enc2utf8(pattern))
    if (anyNA(points)) return("(?!)")
    paste(sprintf("\\x{%X}", points), collapse = separator)
}

match_with <- function(x, token) {
    if (is.na(token)) return(rep(NA, length(x)))
    if (!nzchar(token)) return(!is.na(x))
    if (is_ascii_string(token) && is_ascii_vector(x)) {
        matches <- .Call("match_with_c", PACKAGE = "languageserver", x, token)
    } else if (has_stringi()) {
        matches <- stringi::stri_detect_fixed(x, token, case_insensitive = TRUE)
    } else {
        pattern <- paste0("(*UTF)(*UCP)(?i)", unicode_literal_pattern(token))
        matches <- grepl(pattern, enc2utf8(x), perl = TRUE)
    }
    matches[is.na(matches)] <- FALSE
    matches
}

fuzzy_find <- function(x, pattern) {
    if (is.na(pattern)) return(rep(NA, length(x)))
    if (!nzchar(pattern)) return(!is.na(x))
    if (is_ascii_string(pattern) && is_ascii_vector(x)) {
        matches <- .Call("fuzzy_find_c", PACKAGE = "languageserver", x, pattern)
    } else {
        subsequence <- unicode_literal_pattern(pattern, ".*")
        if (has_stringi()) {
            matches <- stringi::stri_detect_regex(x, subsequence, case_insensitive = TRUE, dotall = TRUE)
        } else {
            matches <- grepl(paste0("(*UTF)(*UCP)(?is)", subsequence), enc2utf8(x), perl = TRUE)
        }
    }
    matches[is.na(matches)] <- FALSE
    matches
}


#' Safer version of `seq` which returns empty vector if b < a
#' @noRd
seq_safe <- function(a, b) {
    seq(a, b, length = max(0, b - a + 1))
}


#' Extract the R code blocks of a Rmarkdown file
#' @noRd
extract_blocks <- function(content) {
    literate_r_blocks(content)
}

get_signature <- function(symbol, expr) {
    signature <- format(expr[1:2])
    signature <- paste0(trimws(signature, which = "left"), collapse = "")
    signature <- paste0(symbol, sub("^function\\s*", "", signature))
    signature <- gsub("\\s*NULL$", "", signature)
    signature
}

#' Strip out all the non R blocks in a R markdown file
#' @param content a character vector
#' @noRd
purl <- function(content, parseable_only = FALSE) {
    literate_r_content(content, parseable_only = parseable_only)
}


#' Calculate character offset based on the protocol
#' @noRd
ncodeunit <- function(s) {
    lengths(iconv(s, from = "UTF-8", to = "UTF-16BE", toRaw = TRUE)) / 2
}


#' Determine code points given code units
#'
#' @param line a character of text
#' @param units 0-indexed UTF-16 code units
#'
#' @noRd
code_point_from_unit <- function(line, units, cache = NULL) {
    if (is.double(units) && any(is.infinite(units))) {
        units[is.infinite(units)] <- NA_integer_
    }
    .Call("ls_position_columns", line, as.integer(units), 1L, cache, PACKAGE = "languageserver")
}

#' Determine code units given code points
#'
#' @param line a character of text
#' @param pts 0-indexed code points
#'
#' @noRd
code_point_to_unit <- function(line, pts, cache = NULL) {
    if (is.double(pts) && any(is.infinite(pts))) {
        pts[is.infinite(pts)] <- NA_integer_
    }
    if (is.double(pts)) pts[pts < 0] <- 0
    .Call("ls_position_columns", line, as.integer(pts), 0L, cache, PACKAGE = "languageserver")
}


#' Check if a path is a directory
#' @noRd
is_directory <- function(path) {
    is_dir <- file.info(path)$isdir
    !is.na(is_dir) && is_dir
}

#' Find the root package folder
#'
#' This function searches backwards in the folder structure until it finds
#' a DESCRIPTION file or it reaches the top-level directory.
#'
#' @noRd
find_package <- function(path = getwd()) {
    start_path <- getwd()
    on.exit(setwd(start_path))
    if (!file.exists(path)) {
        return(NULL)
    }
    setwd(path)
    prev_path <- ""
    while (!file.exists(file.path(prev_path, "DESCRIPTION"))) {
        if (identical(prev_path, getwd())) {
            return(NULL)
        }
        prev_path <- getwd()
        setwd("..")
    }
    normalizePath(prev_path)
}

#' check if a path is a package folder
#'
#' @param rootPath a character representing a path
#'
#' @noRd
is_package <- function(rootPath) {
    file <- file.path(rootPath, "DESCRIPTION")
    length(file) && file.exists(file) && !dir.exists(file)
}

get_root_path_for_uri <- function(uri, rootPath) {
    if (length(rootPath)) {
        # valid workspace folder
        rootPath
    } else if (nzchar(path <- path_from_uri(uri))) {
        # null workspace folder
        dirname(path)
    } else {
        # untitled document
        getwd()
    }
}

#' read a character from stdin
#'
#' @noRd
stdin_read_char <- function(n) {
    .Call("stdin_read_char", PACKAGE = "languageserver", n)
}

#' read a line from stdin
#'
#' @noRd
stdin_read_line <- function() {
    .Call("stdin_read_line", PACKAGE = "languageserver")
}

#' check if the current process becomes an orphan
#'
#' @noRd
process_is_detached <- function() {
    .Call("process_is_detached", PACKAGE = "languageserver")
}

#' throttle a function execution
#'
#' Execute a function if the last execution time is older than a specified
#' value.
#'
#' @param fun the function to execute
#' @param t an integer, the threshold in seconds
#'
#' @noRd
throttle <- function(fun, t = 1) {
    last_execution_time <- 0
    function(...) {
        if (Sys.time() - last_execution_time > t) {
            last_execution_time <<- Sys.time()
            fun(...)
        }
    }
}

# Unicode White_Space, including non-breaking spaces and U+0085 (NEXT LINE).
unicode_whitespace <- r"([\p{Z}\x09-\x0D\x{85}])"

empty_string_to_null <- function(x) if (nzchar(x)) x else NULL

scan_token <- function(text, col, forward = TRUE) {
    if (length(text) == 0) {
        return(list(
            full_token = "",
            right_token = "",
            package = "",
            accessor = "",
            token = ""
        ))
    }
    if (!isTRUE(forward)) {
        forward <- FALSE
    }

    .Call("scan_token_c",
        PACKAGE = "languageserver",
        text, as.integer(col), forward
    )
}

str_trunc <- function(string, width, ellipsis = "...") {
    trunc <- !is.na(string) && nchar(string) > width
    if (trunc) {
        width2 <- width - nchar(ellipsis)
        paste0(substr(string, 1, width2), ellipsis)
    } else {
        string
    }
}

uncomment <- function(x) gsub("^\\s*#+'?\\s*", "", x)

roxygen2_namespace <- function() {
    if (!requireNamespace("roxygen2", quietly = TRUE)) return(NULL)
    namespace <- asNamespace("roxygen2")
    if (getNamespaceVersion(namespace) < "7.0.0") NULL else namespace
}

convert_comment_to_documentation <- function(comment) {
    result <- NULL
    namespace <- roxygen2_namespace()
    roxy <- if (!is.null(namespace)) {
        tryCatch(namespace$parse_text(c(comment, "NULL"), env = NULL),
            error = function(e) NULL)
    }
    if (length(roxy)) {
        result <- list(
            title = NULL,
            description = NULL,
            arguments = list(),
            markdown = NULL
        )
        items <- lapply(roxy[[1]]$tags, function(item) {
            if (item$tag == "title") {
                result$title <<- item$val
            } else if (item$tag == "description") {
                result$description <<- item$val
            } else if (item$tag == "param") {
                result$arguments[[item$val$name]] <<- item$val$description
            }

            format_roxy_tag(item)
        })
        if (is.null(result$description)) {
            result$description <- result$title
        }
        result$markdown <- paste0(items, collapse = "\n")
    }
    if (is.null(result)) {
        result <- paste0(uncomment(comment), collapse = "  \n")
    }
    result
}

format_roxy_tag <- function(item) {
    if (item$tag %in% c("title", "description")) {
        tag <- ""
        content <- format_roxy_text(item$val)
    } else {
        tag <- sprintf("`@%s` ", item$tag)
        content <- if (item$tag %in% c("usage", "example", "examples", "eval", "evalRd")) {
            sprintf("\n```r\n%s\n```", trimws(item$raw))
        } else if (is.character(item$val) && length(item$val) > 1) {
            paste0(sprintf("`%s`", item$val), collapse = " ")
        } else if (is.list(item$val)) {
            sprintf("`%s` %s", item$val$name, format_roxy_text(item$val$description))
        } else {
            format_roxy_text(item$raw)
        }
    }
    paste0(tag, content, "  \n")
}

format_roxy_text <- function(text) {
    gsub("\n", "  \n", text, fixed = TRUE)
}

#' @param doc (`Rd`) Parsed help topic containing the tagged Rd section.
#' @noRd
find_doc_item <- function(doc, tag) {
    for (item in doc) {
        if (attr(item, "Rd_tag") == tag) {
            return(item)
        }
    }
}

get_help_rd <- function(hfile) {
    getNamespace("utils")$.getHelpFile(package_metadata_help_file(hfile))
}

package_help_owner <- new.env(parent = emptyenv())

get_help <- function(hfile, format = c("html", "text")) {
    format <- match.arg(format)

    paths <- as.character(hfile)

    if (length(paths) == 0) {
        return(NULL)
    }

    pkgname <- basename(dirname(dirname(paths[[1]])))
    identity <- tryCatch(package_metadata_help_identity(hfile), error = function(e) NULL)
    context <- package_metadata_help_context()
    cache <- analysis_cache(package_help_owner, "rendered-help", context)
    key <- digest::digest(list(paths, identity, format), algo = "xxhash64")
    found <- if (!is.null(identity)) analysis_cache_get(cache, key) else list(hit = FALSE)
    if (found$hit) return(found$value)
    cache_path <- if (!is.null(identity)) package_metadata_cache_path(paste0("help-", format), identity,
        list(paths, context = context))
    cached <- package_metadata_cache_read(cache_path, identity, is.character)
    if (!is.null(cached)) return(analysis_cache_set(cache, key, cached))
    rd <- get_help_rd(hfile)

    if (format == "html") {
        result <- paste0(utils::capture.output(
            tools::Rd2HTML(rd, package = pkgname, outputEncoding = "UTF-8")
        ), collapse = "\n")
        result <- gsub(".*<body>\n*(.*)\n*</body>.*", "\\1", result)
    } else if (format == "text") {
        result <- paste0(utils::capture.output(
            tools::Rd2txt(rd, package = pkgname, outputEncoding = "UTF-8")
        ), collapse = "\n")
    } else {
        stop("Invalid format")
    }

    result <- enc2utf8(result)
    package_metadata_cache_write(cache_path, identity, result)
    if (!is.null(identity)) analysis_cache_set(cache, key, result)
    result
}

# Rd divides sentences at both inline markup and source line breaks. Keep
# the author's spacing around markup, then unwrap prose between blocks.
rd_inline <- function(doc) {
    paste0(vapply(doc, function(item) {
        tag <- attr(item, "Rd_tag")
        if (is.null(tag)) tag <- ""
        if (tag == "\\R") return("**R**")
        if (tag %in% c("\\dots", "\\ldots")) return("...")
        if (tag %in% c("USERMACRO", "COMMENT")) return("")
        if (tag == "\\cr") return("\n\n")
        if (is.character(item)) return(item)
        # These arguments describe alternatives, not consecutive fragments.
        if (tag == "\\enc") return(rd_inline(item[[1L]]))
        if (tag %in% c("\\if", "\\ifelse")) {
            if (rd_inline(item[[1L]]) == "text") return(rd_inline(item[[2L]]))
            return(if (tag == "\\ifelse") rd_inline(item[[3L]]) else "")
        }
        if (tag == "\\href") {
            url <- rd_inline(item[[1L]])
            label <- rd_inline(item[[2L]])
            if (grepl("^https?://[^<>[:space:]]+$", url)) return(paste0(label, " (<", url, ">)"))
            return(label)
        }
        equation <- tag %in% c("\\eqn", "\\deqn")
        text <- if (equation && length(item) == 2L) rd_inline(item[[2L]]) else rd_inline(item)
        if (equation || tag %in% c("\\code", "\\env", "\\verb")) {
            # A code span can itself contain quoted R names.
            runs <- gregexpr("`+", text)[[1L]]
            fence <- strrep("`", 1L + max(0L, attr(runs, "match.length")))
            if (startsWith(text, "`") || endsWith(text, "`")) text <- paste0(" ", text, " ")
            return(paste0(fence, text, fence))
        }
        text
    }, character(1L)), collapse = "")
}

rd_markdown_list <- function(doc, tag) {
    # In itemize/enumerate, each item marker precedes its content as a
    # sibling. In describe, each item contains a term and its definition.
    starts <- which(vapply(doc, function(x) identical(attr(x, "Rd_tag"), "\\item"), logical(1L)))
    if (!length(starts)) return(rd_markdown_prose(doc))
    ends <- c(starts[-1L] - 1L, length(doc))
    lines <- vapply(seq_along(starts), function(i) {
        prefix <- if (tag == "\\enumerate") paste0(i, ". ") else "- "
        if (tag == "\\describe") {
            item <- doc[[starts[[i]]]]
            body <- paste0("**", convert_doc_string(item[[1L]]), "** ", convert_doc_string(item[[2L]]))
        } else {
            body <- convert_doc_string(doc[seq_safe(starts[[i]] + 1L, ends[[i]])])
        }
        # Indent nested lists and continuation paragraphs under their marker.
        indent <- strrep(" ", nchar(prefix))
        paste0(prefix, gsub("\n(?=.)", paste0("\n", indent), body, perl = TRUE))
    }, character(1L))
    paste(lines, collapse = "\n")
}

rd_markdown_prose <- function(doc) {
    lines <- trimws(strsplit(rd_inline(doc), "\n", fixed = TRUE)[[1L]])
    prose <- trimws(paste(lines, collapse = "\n"))
    prose <- gsub("\n{3,}", "\n\n", prose)
    gsub("(?<!\n)\n(?!\n)", " ", prose, perl = TRUE)
}

#' @param doc Rd content to render, which can be a list, a text fragment or a missing section.
#' @noRd
convert_doc_string <- function(doc) {
    tags <- vapply(doc, function(x) {
        tag <- attr(x, "Rd_tag")
        if (is.null(tag)) "" else tag
    }, character(1L))
    block <- tags %in% c("\\itemize", "\\enumerate", "\\describe", "\\section", "\\subsection", "\\preformatted")
    if (!any(block)) return(rd_markdown_prose(doc))

    # Keep each block separate from adjacent runs of prose. Only the latter
    # can be unwrapped without destroying Markdown indentation and newlines.
    starts <- which(block | c(TRUE, block[-length(block)]))
    ends <- c(starts[-1L] - 1L, length(doc))
    blocks <- vapply(seq_along(starts), function(i) {
        start <- starts[[i]]
        if (!block[[start]]) return(rd_markdown_prose(doc[start:ends[[i]]]))
        item <- doc[[start]]
        tag <- tags[[start]]
        if (tag %in% c("\\section", "\\subsection")) {
            paste0("**", convert_doc_string(item[[1L]]), "**\n\n", convert_doc_string(item[[2L]]))
        } else if (tag == "\\preformatted") {
            text <- gsub("^\n|\n[ \t]*$", "", rd_inline(item))
            paste0("    ", gsub("\n", "\n    ", text, fixed = TRUE))
        } else {
            rd_markdown_list(item, tag)
        }
    }, character(1L))
    paste(blocks[nzchar(blocks)], collapse = "\n\n")
}

glue <- function(.x, ...) {
    param <- list(...)
    for (key in names(param)) {
        .x <- gsub(paste0("{", key, "}"), param[[key]], .x, fixed = TRUE)
    }
    .x
}

#' Materialize legacy XML only when a provider needs it
#' @noRd
parse_data_xml <- function(parse_data) {
    if (is.null(parse_data)) return(NULL)
    if (!is.null(parse_data$xml_doc)) return(parse_data$xml_doc)
    xdoc <- tryCatch({
        xml <- parse_data$xml_data
        if (is.null(xml) && isTRUE(parse_data$xml_deferred)) xml <- syntax_xml(parse_data$syntax_data)
        if (is.null(xml)) NULL else xml2::read_xml(xml)
    }, error = function(e) NULL)
    if (!is.null(xdoc)) {
        attr(xdoc, "top_level_index") <- xdoc_top_level_index(
            xdoc, parse_data$syntax_data, parse_data$navigation_data)
    }
    if (is.environment(parse_data)) parse_data$xml_doc <- xdoc
    xdoc
}

xdoc_top_level_index <- function(x, syntax = NULL, navigation = NULL) {
    if (!is.null(syntax) && !is.null(navigation)) {
        # XML is needed by legacy providers, but syntax facts are already
        # built in the worker. Map preorder rows once instead of rediscovering
        # token attributes and assignment predicates on the main thread.
        all_nodes <- xml_find_all_(x, "descendant::*")
        if (length(all_nodes) == length(syntax$id)) {
            rank <- syntax$order_rank
            roots <- syntax$roots[syntax$token[syntax$roots] %in% c("expr", "expr_or_assign_or_help")]
            definitions <- all_nodes[rank[navigation$node]]
            names <- syntax$text[navigation$name]
            return(list(
                nodes = all_nodes[rank[roots]],
                line1 = syntax$line1[roots], col1 = syntax$col1[roots],
                line2 = syntax$line2[roots], col2 = syntax$col2[roots],
                definitions = definitions,
                definitions_by_name = list2env(split(seq_along(names), names),
                    hash = TRUE, parent = emptyenv()),
                tokens = c(list(nodes = all_nodes[rank[syntax$terminals]]), syntax$tokens),
                syntax = syntax, navigation = navigation, all_nodes = all_nodes
            ))
        }
    }
    nodes <- xml_children(x)
    nodes <- nodes[xml_name(nodes) %in% c("expr", "expr_or_assign_or_help")]
    # An explicit descendant axis avoids libxml2 repeatedly merging terminal
    # node sets for //*, which becomes quadratic in long, flat scripts.
    tokens <- xml_find_all_(x, "descendant-or-self::*[@line1 and not(*)]")
    token_line1 <- as.integer(xml_attr(tokens, "line1"))
    token_col1 <- as.integer(xml_attr(tokens, "col1"))
    token_line2 <- as.integer(xml_attr(tokens, "line2"))
    token_col2 <- as.integer(xml_attr(tokens, "col2"))
    # XML from the parser lists terminal tokens in source order. Check the
    # non-overlap invariant once so hand-built XML can use the XPath fallback.
    previous <- seq_len(max(length(tokens) - 1L, 0L))
    following <- previous + 1L
    ordered <- !anyNA(c(token_line1, token_col1, token_line2, token_col2)) &&
        all(token_line2[previous] < token_line1[following] |
            token_line2[previous] == token_line1[following] &
                token_col2[previous] < token_col1[following])
    definition_symbols <- xml_find_all_(x, paste(
        "(//LEFT_ASSIGN | //EQ_ASSIGN)/preceding-sibling::expr[count(*)=1]/SYMBOL",
        "//RIGHT_ASSIGN/following-sibling::expr[count(*)=1]/SYMBOL",
        sep = " | "
    ))
    definitions <- xml_parent(xml_parent(definition_symbols))
    definition_names <- xml_text(definition_symbols)
    list(
        nodes = nodes,
        line1 = as.integer(xml_attr(nodes, "line1")),
        col1 = as.integer(xml_attr(nodes, "col1")),
        line2 = as.integer(xml_attr(nodes, "line2")),
        col2 = as.integer(xml_attr(nodes, "col2")),
        definitions = definitions,
        definitions_by_name = list2env(
            split(seq_along(definition_names), definition_names),
            hash = TRUE, parent = emptyenv()
        ),
        tokens = if (ordered) list(
            nodes = tokens,
            line1 = token_line1,
            col1 = token_col1,
            line2 = token_line2,
            col2 = token_col2,
            is_string = xml_name(tokens) == "STR_CONST"
        )
    )
}

xdoc_find_enclosing_scopes <- function(x, line, col, top = FALSE) {
    index <- attr(x, "top_level_index", exact = TRUE)
    if (!is.null(index$syntax)) {
        rows <- .Call("syntax_enclosing_c", index$syntax, as.integer(c(line, col)), PACKAGE = "languageserver")
        scopes <- index$all_nodes[index$syntax$order_rank[rows]]
        if (top) {
            root <- xml_find_all_(x, "/exprlist")
            return(structure(c(unclass(root), unclass(scopes)), class = "xml_nodeset"))
        }
        return(scopes)
    }
    condition <- paste(
        "(@line1 < {line} or (@line1 = {line} and @col1 <= {col})) and",
        "(@line2 > {line} or (@line2 = {line} and @col2 >= {col}-1))"
    )
    condition <- glue(condition, line = line, col = col)
    expression <- "*[self::expr or self::expr_or_assign_or_help]"
    enclosing <- paste0("descendant-or-self::", expression, "[", condition, "]")

    if (is.null(index)) {
        xpath <- paste0("/exprlist/", expression, "[", condition, "]/", enclosing)
        scopes <- xml_find_all_(x, xpath)
    } else {
        selected <-
            (index$line1 < line |
                index$line1 == line & index$col1 <= col) &
            (index$line2 > line |
                index$line2 == line & index$col2 >= col - 1L)
        scopes <- xml_find_all_(index$nodes[selected], enclosing)
    }

    if (top) {
        root <- xml_find_all_(x, "/exprlist")
        structure(c(unclass(root), unclass(scopes)), class = "xml_nodeset")
    } else {
        scopes
    }
}

xdoc_find_definitions <- function(x, line, col, name, xpath) {
    index <- attr(x, "top_level_index", exact = TRUE)
    if (!is.null(index$syntax)) {
        signature <- grepl("/expr[FUNCTION", xpath, fixed = TRUE)
        mode <- if (signature) "signature" else if (grepl("/parent::expr", xpath, fixed = TRUE)) "hover" else "definition"
        token <- if (signature) 0L else navigation_token(list(syntax_data = index$syntax), line, col)
        template <- get(paste0(mode, "_xpath"))
        syntax <- index$syntax
        token_start <- if (token) syntax$line1[[token]] * syntax$maxcol + syntax$col1[[token]] else NA_integer_
        token_end <- if (token) syntax$line2[[token]] * syntax$maxcol + syntax$col2[[token]] else NA_integer_
        expected <- glue(template, row = line, start = token_start, end = token_end, token_quote = xml_single_quote(name))
        if (identical(xpath, expected)) {
            rows <- navigation_definitions(list(syntax_data = syntax, navigation_data = index$navigation),
                line, col, name, mode, token)
            return(index$all_nodes[syntax$order_rank[rows]])
        }
    }
    if (is.null(index$definitions_by_name)) {
        scopes <- xdoc_find_enclosing_scopes(x, line, col, top = TRUE)
        return(xml_find_all_(scopes, xpath))
    }
    selected <- get0(name, envir = index$definitions_by_name,
        inherits = FALSE, ifnotfound = integer())
    scopes <- xdoc_find_enclosing_scopes(x, line, col)
    contexts <- structure(
        c(unclass(index$definitions[selected]), unclass(scopes)),
        class = "xml_nodeset"
    )
    # The global root supplies assignment expressions in document order.
    # Formal parameters and for variables come from enclosing scopes. With
    # those contexts indexed, retain the original predicates and ordering
    # while avoiding repeated descendant scans through unrelated functions.
    shallow_xpath <- gsub(
        "(* | descendant-or-self::expr | descendant-or-self::expr_or_assign_or_help)",
        "(* | self::expr | self::expr_or_assign_or_help)",
        xpath, fixed = TRUE
    )
    xml_find_all_(contexts, shallow_xpath)
}

xdoc_find_token <- function(x, line, col) {
    index <- attr(x, "top_level_index", exact = TRUE)$tokens
    if (!is.null(index)) {
        selected <- .Call(
            "navigation_find_token_c", PACKAGE = "languageserver",
            index$line1, index$col1, index$line2, index$col2,
            index$is_string, as.integer(c(line, col))
        )
        if (selected > 0L) return(index$nodes[[selected]])
        return(xml_find_first_(x, "/*[false()]"))
    }
    xpath <- glue("//*[not(*)][(@line1 < {line} or (@line1 = {line} and @col1 <= {col})) and (@line2 > {line} or (@line2 = {line} and @col2 >= {col}-1))]",
        line = line, col = col)
    tokens <- xml_find_all_(x, xpath)
    if (!length(tokens)) {
        return(xml_find_first_(x, "/*[false()]"))
    }

    # A cursor at the boundary before a string literal can match both the
    # literal and the preceding punctuation. Prefer the string in this case,
    # while retaining document order for other token boundaries.
    token_names <- xml_name(tokens)
    is_string <- token_names == "STR_CONST"
    if (any(is_string)) {
        return(tokens[is_string][[1]])
    }

    tokens[[1]]
}

xml_single_quote <- function(x) {
    x <- gsub("'", "&apos;", x, fixed = TRUE)
    x
}

html_to_markdown <- function(html) {
    html_file <- file.path(tempdir(), "temp.html")
    md_file <- file.path(tempdir(), "temp.md")
    logger$info("Converting html to markdown using", html_file, md_file)
    write_text_lines(html, html_file)
    result <- tryCatch({
        pandoc_version <- rmarkdown::pandoc_version()
        format <- if (pandoc_version >= "2.0") "gfm" else "markdown_github"
        options <- if (pandoc_version >= "2.11") c("--lua-filter", system.file(package = "languageserver", "lua/html-to-markdown.lua"))
        rmarkdown::pandoc_convert(html_file, to = format, output = md_file, options = options)
        paste0(read_text_lines(md_file, encoding = "utf-8"), collapse = "\n")
    }, error = function(e) {
        logger$info("html_to_markdown failed: ", conditionMessage(e))
        NULL
    })
    result
}

format_file_size <- function(bytes) {
    obj_size <- structure(bytes, class = "object_size")
    format(obj_size, units = "auto")
}

is_text_file <- function(path, n = 1000) {
    bytes <- readBin(path, "raw", n = n + 3)
    bin <- if (length(bytes) > n) bytes[seq_len(n)] else bytes
    encoding <- text_bom_encoding(bytes)
    if (!is.null(encoding)) {
        # Zero bytes are normal in UTF-16/32 code units, but a NUL in UTF-8
        # cannot be read into an R string.
        return(encoding != "UTF-8" || !any(bin == as.raw(0)))
    }
    # R strings cannot contain NUL. rawToChar() silently strips trailing NULs.
    if (!any(bin == as.raw(0))) {
        if (validUTF8(rawToChar(bin))) return(TRUE)
        # A sample can end inside a two-, three-, or four-byte UTF-8 character.
        # Complete that character without inspecting the next one.
        for (i in seq_len(length(bytes) - length(bin))) {
            next_byte <- bytes[length(bin) + i]
            if (bitwAnd(as.integer(next_byte), 0xc0) != 0x80) break
            if (validUTF8(rawToChar(bytes[seq_len(length(bin) + i)]))) return(TRUE)
        }
    }
    if (has_stringi()) {
        detected <- stringi::stri_enc_detect(bin)[[1L]]
        return(identical(detected$Confidence[1L], 1))
    }

    FALSE
}

compare_position <- function(position1, position2) {
    if (position1$line < position2$line ||
        (position1$line == position2$line &&
            position1$character < position2$character)) {
        -1L
    } else if (position1$line > position2$line ||
        (position1$line == position2$line &&
            position1$character > position2$character)) {
        1L
    } else {
        0L
    }
}

range_overlap <- function(range1, range2) {
    !(compare_position(range1$end, range2$start) < 0 ||
        compare_position(range1$start, range2$end) > 0 ||
        compare_position(range2$end, range1$start) < 0 ||
        compare_position(range2$start, range1$end) > 0)
}

# TODO(r-lib/xml2#327): Remove this workaround if upstream bottleneck is resolved.
# placeholder xml_ns() object to skip this call on xml2 invocations
empty_ns <- character()
names(empty_ns) <- character()
class(empty_ns) <- "xml_namespace"

xml_find_all_ <- function(x, xpath, ns = empty_ns, ...) {
    xml_find_all(x, xpath, ns = ns, ...)
}

xml_find_first_ <- function(x, xpath, ns = empty_ns) {
    xml_find_first(x, xpath, ns = ns)
}

xml_find_chr_ <- function(x, xpath, ns = empty_ns) {
    xml_find_chr(x, xpath, ns = ns)
}

xml_find_num_ <- function(x, xpath, ns = empty_ns) {
    xml_find_num(x, xpath, ns = ns)
}

xml_find_lgl_ <- function(x, xpath, ns = empty_ns) {
    xml_find_lgl(x, xpath, ns = ns)
}

xml_child_ <- function(x, search = 1L, ns = empty_ns) {
    xml_child(x, search = search, ns = ns)
}
