# Check the assembled Pages artifact, including /dev/ when present.
# Run from the repository root with Rscript .github/check-site-links.R [site-root].
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L) stop("Usage: check-site-links.R [site-root]", call. = FALSE)
root <- if (length(args)) args[[1L]] else "docs"
files <- list.files(root, recursive = TRUE, all.files = TRUE)
if (!"index.html" %in% files) stop("Build the site before checking its links.", call. = FALSE)

site <- sub("/*$", "/", Sys.getenv("PKGDOWN_SITE_URL", unset = yaml::read_yaml("_pkgdown.yml")$url))
base <- xml2::url_parse(site)
pages <- grep("\\.html?$", files, value = TRUE)
read_page <- function(path) {
    doc <- xml2::read_html(file.path(root, path), options = c("RECOVER", "NONET"))
    document_url <- xml2::url_absolute(path, site)
    base_href <- xml2::xml_attr(xml2::xml_find_first(doc, "//base[@href]"), "href")
    hrefs <- xml2::xml_text(xml2::xml_find_all(doc, "//*[not(self::base)]/@href | //@src | //@data-search-index"))
    refresh <- xml2::xml_attr(xml2::xml_find_all(doc, "//meta[@http-equiv='refresh']"), "content")
    redirect <- sub("^[0-9]+\\s*;\\s*url\\s*=\\s*", "", refresh, ignore.case = TRUE)
    list(
        base = if (is.na(base_href)) document_url else xml2::url_absolute(base_href, document_url),
        anchors = xml2::xml_text(xml2::xml_find_all(doc, "//@id | //a/@name")),
        links = unique(c(hrefs, redirect[redirect != refresh]))
    )
}
documents <- lapply(stats::setNames(pages, pages), read_page)

# pkgdown search results carry the destination page and heading in separate fields.
indexes <- grep("(^|/)search\\.json$", files, value = TRUE)
for (path in indexes) {
    entries <- jsonlite::fromJSON(file.path(root, path), simplifyVector = FALSE)
    entries <- Filter(function(x) is.character(x$path) && length(x$path) == 1L, entries)
    links <- vapply(entries, function(x) {
        if (is.null(x$id)) x$path else paste0(x$path, "#", x$id)
    }, character(1L))
    documents[[path]] <- list(base = xml2::url_absolute(path, site), links = unique(links))
}

check_page <- function(path) {
    page <- documents[[path]]
    links <- trimws(page$links)
    # Non-HTTP schemes such as data: contain no path in the Pages artifact.
    links <- links[!grepl("^[A-Za-z][A-Za-z0-9+.-]*:", links) | grepl("^https?:", links, ignore.case = TRUE)]
    if (!length(links)) return(character())
    urls <- xml2::url_parse(xml2::url_absolute(links, page$base))
    same_host <- tolower(urls$server) == tolower(base$server)
    same_site <- same_host & (startsWith(urls$path, base$path) | urls$path == sub("/$", "", base$path))
    relative <- !grepl("^(https?:)?//", links, ignore.case = TRUE)
    errors <- links[relative & !same_site]
    for (i in which(same_site)) {
        target <- substring(urls$path[[i]], nchar(base$path) + 1L)
        if (!nzchar(target) || endsWith(target, "/")) target <- paste0(target, "index.html")
        if (!target %in% files && paste0(target, "/index.html") %in% files) target <- paste0(target, "/index.html")
        if (!target %in% files && paste0(target, ".html") %in% files) target <- paste0(target, ".html")
        fragment <- urls$fragment[[i]]
        missing_anchor <- target %in% pages && nzchar(fragment) && tolower(fragment) != "top" &&
            !fragment %in% documents[[target]]$anchors
        if (!target %in% files || missing_anchor) {
            errors <- c(errors, links[[i]])
        }
    }
    if (length(errors)) paste0(path, " -> ", errors) else character()
}

errors <- unique(unlist(lapply(names(documents), check_page), use.names = FALSE))
if (length(errors)) stop(paste(c("Broken local links:", errors), collapse = "\n"), call. = FALSE)
cat(sprintf("Checked local links, assets, fragments and search targets across %d HTML pages.\n", length(pages)))
