# Run from the repository root. A release tag with its own pkgdown sources is
# published at the root, with the current checkout under dev/.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 2L) stop("Usage: build-site.R [destination [release-source]]", call. = FALSE)
destination <- if (length(args)) args[[1L]] else "docs"
dir.create(destination, recursive = TRUE, showWarnings = FALSE)
destination <- normalizePath(destination, mustWork = TRUE)
release <- if (length(args) == 2L) normalizePath(args[[2L]], mustWork = TRUE)

# Installed Rd and the shipped vignette link to online articles by absolute URL.
# In those same pages on a preview or development site, keep readers in their
# current build. Other links and all pkgdown-generated navigation stay native.
localize_help_links <- function(directory, canonical) {
    pages <- c(file.path(directory, "articles/quick-start.html"),
        list.files(file.path(directory, "reference"), "\\.html$", full.names = TRUE))
    prefix <- paste0(canonical, "/")
    for (page in pages[file.exists(pages)]) {
        doc <- xml2::read_html(page, options = c("RECOVER", "NONET"))
        links <- xml2::xml_find_all(doc, "//main//a[@href]")
        urls <- xml2::xml_attr(links, "href")
        paths <- substring(urls, nchar(prefix) + 1L)
        owned <- startsWith(urls, prefix) & grepl("^(articles|reference|news)/", paths)
        if (!any(owned)) next
        xml2::xml_set_attr(links[owned], "href", paste0("../", paths[owned]))
        xml2::write_html(doc, page)
    }
}

build_version <- function(source, mode, nav_link) {
    config <- yaml::read_yaml(file.path(source, "_pkgdown.yml"))
    canonical <- sub("/+$", "", config$url)
    # For a local preview, supply its absolute URL so pkgdown targets that host.
    url <- sub("/+$", "", Sys.getenv("PKGDOWN_SITE_URL", unset = canonical))
    parsed <- xml2::url_parse(url)
    if (!parsed$scheme %in% c("http", "https") || !nzchar(parsed$server) ||
            nzchar(parsed$query) || nzchar(parsed$fragment)) {
        stop("PKGDOWN_SITE_URL must be an absolute HTTP(S) URL without a query or fragment")
    }
    override <- list(url = url, destination = destination, navbar = list(
        structure = list(right = c("version-info", unlist(config$navbar$structure$right))),
        components = list(`version-info` = nav_link)
    ))

    library <- tempfile("pkgdown-lib-")
    dir.create(library)
    status <- system2(file.path(R.home("bin"), "R"), c(
        "CMD", "INSTALL", "-l", shQuote(library), shQuote(source)
    ))
    if (status != 0L) stop("Could not install package from ", source, call. = FALSE)
    # Build and check the help against this checkout's installation, including
    # when master and the release tag declare the same package version.
    callr::r(function(source, destination, mode, override) {
        setwd(source)
        if (mode != "release" || file.exists(".github/check-docs.R")) {
            sys.source(".github/check-docs.R", new.env())
        }
        Sys.setenv(PKGDOWN_DEV_MODE = mode)
        pkg <- pkgdown::as_pkgdown(".", override = override)
        pkgdown::build_site_github_pages(pkg, dest_dir = destination, install = FALSE, new_process = FALSE)
        invisible(NULL)
    }, args = list(source, destination, mode, override), libpath = c(library, .libPaths()), show = TRUE)

    if (mode == "devel" || url != canonical) {
        directory <- if (mode == "devel") file.path(destination, "dev") else destination
        localize_help_links(directory, canonical)
    }
}

if (!is.null(release) && file.exists(file.path(release, "_pkgdown.yml"))) {
    build_version(release, "release", list(text = "Development site", href = "dev/index.html"))
    build_version(getwd(), "devel", list(text = "Release site", href = "../index.html"))
} else {
    compatibility <- list(text = "Release compatibility", href = "articles/development.html#compare-feature-availability")
    build_version(getwd(), "unreleased", compatibility)
}
