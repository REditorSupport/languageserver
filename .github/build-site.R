# Run from the repository root. A release checkout without a pkgdown site
# bootstraps a single site whose guides label development-only features.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 2L) stop("Usage: build-site.R [destination [release-source]]", call. = FALSE)
destination <- if (length(args)) args[[1L]] else "docs"
dir.create(destination, recursive = TRUE, showWarnings = FALSE)
destination <- normalizePath(destination, mustWork = TRUE)
release <- if (length(args) == 2L) normalizePath(args[[2L]], mustWork = TRUE)

localize_links <- function(directory, site_url, mode) {
    site_url <- sub("/*$", "/", site_url)
    project_path <- xml2::url_parse(site_url)$path
    version_path <- paste0(project_path, if (mode == "devel") "dev/")
    within_version <- function(urls) {
        paths <- substring(urls, nchar(site_url) + 1L)
        if (mode == "devel") paths <- sub("^dev/", "", paths)
        paths
    }
    pages <- list.files(directory, pattern = "\\.html$", recursive = TRUE)
    for (page in pages[!startsWith(pages, "dev/")]) {
        file <- file.path(directory, page)
        html <- xml2::read_html(file, options = c("RECOVER", "NONET"))
        error_page <- identical(page, "404.html")
        # A 404 may be served at any URL within the project. Its assets and
        # navigation need project-root paths, also when previewed on localhost.
        prefix <- if (error_page) {
            version_path
        } else {
            strrep("../", length(strsplit(page, "/", fixed = TRUE)[[1L]]) - 1L)
        }
        attributes <- if (error_page) {
            c(href = "//a[@href] | //link[@rel and @rel!='canonical' and @rel!='alternate']",
                src = "//script[@src] | //img[@src]")
        } else {
            c(href = "//a[@href]")
        }
        changed <- FALSE
        for (attribute in names(attributes)) {
            nodes <- xml2::xml_find_all(html, attributes[[attribute]])
            urls <- xml2::xml_attr(nodes, attribute)
            paths <- within_version(urls)
            # Rd and the installed vignette carry public URLs. In the site,
            # follow those links inside the same version and preserve fragments.
            owned <- !is.na(urls) & startsWith(urls, site_url) &
                (error_page | grepl("^(articles|reference|news)/", paths))
            if (any(owned)) {
                xml2::xml_set_attr(nodes[owned], attribute, paste0(prefix, paths[owned]))
                changed <- TRUE
            }
        }
        # pkgdown's compatibility pages use a meta refresh, separate from
        # their canonical metadata; keep the redirect itself within this build.
        refresh <- xml2::xml_find_all(html, "//meta[@http-equiv='refresh' and @content]")
        content <- xml2::xml_attr(refresh, "content")
        redirects <- startsWith(content, paste0("0;URL=", site_url))
        if (any(redirects)) {
            target <- within_version(substring(content[redirects], nchar("0;URL=") + 1L))
            xml2::xml_set_attr(refresh[redirects], "content", paste0("0;URL=", prefix, target))
            changed <- TRUE
        }
        if (error_page && mode != "default") {
            switcher <- xml2::xml_find_all(html, "//a[@id='site-version']")
            xml2::xml_set_attr(switcher, "href",
                paste0(project_path, if (mode == "release") "dev/index.html" else "index.html"))
            changed <- TRUE
        }
        if (changed) xml2::write_html(html, file)
    }
    # The search widget uses these paths directly from every page in its site.
    file <- file.path(directory, "search.json")
    if (file.exists(file)) {
        entries <- jsonlite::read_json(file)
        # Empty pkgdown search sections can leave {"path": []} placeholders.
        entries <- Filter(function(entry) {
            is.character(entry$path) && length(entry$path) == 1L && nzchar(entry$path)
        }, entries)
        for (i in seq_along(entries)) {
            url <- entries[[i]]$path
            if (startsWith(url, site_url)) entries[[i]]$path <- paste0(version_path, within_version(url))
        }
        jsonlite::write_json(entries, file, auto_unbox = TRUE, null = "null")
    }
}

build_version <- function(source, mode) {
    library <- tempfile("pkgdown-lib-")
    dir.create(library)
    status <- system2(file.path(R.home("bin"), "R"), c(
        "CMD", "INSTALL", "-l", shQuote(library), shQuote(source)
    ))
    if (status != 0L) stop("Could not install package from ", source, call. = FALSE)
    # Isolate both the installed package and the process that renders its help.
    callr::r(function(source, destination, mode) {
        setwd(source)
        if (mode != "release" || file.exists(".github/check-docs.R")) {
            sys.source(".github/check-docs.R", new.env())
        }
        Sys.setenv(PKGDOWN_DEV_MODE = mode)
        config <- yaml::read_yaml("_pkgdown.yml")
        override <- list(destination = destination)
        if (mode != "default") {
            switcher <- if (mode == "release") {
                list(text = "Development site", href = "dev/index.html")
            } else {
                list(text = "Release site", href = "../index.html")
            }
            switcher$id <- "site-version"
            override$navbar <- list(
                structure = list(right = c("site-version", unlist(config$navbar$structure$right))),
                components = list(`site-version` = switcher)
            )
        }
        pkg <- pkgdown::as_pkgdown(".", override = override)
        pkgdown::build_site_github_pages(pkg, dest_dir = destination, install = FALSE, new_process = FALSE)
    }, args = list(source = source, destination = destination, mode = mode),
    libpath = c(library, .libPaths()), show = TRUE)
    output <- if (mode == "devel") file.path(destination, "dev") else destination
    localize_links(output, yaml::read_yaml(file.path(source, "_pkgdown.yml"))$url, mode)
}

if (!is.null(release) && file.exists(file.path(release, "_pkgdown.yml"))) {
    build_version(release, "release")
    build_version(getwd(), "devel")
} else {
    build_version(getwd(), "default")
}
