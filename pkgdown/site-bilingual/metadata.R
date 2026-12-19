update_site_metadata <- function(site, examples) {
  version <- site_version()
  url <- release_url()
  archive <- archive_name()
  install <- if (candidate) c("## Installation", "",
    paste0("ggforma ", version, " is a local candidate and requires R 4.3.0 or later."),
    "", paste0("Download the [checked source package](downloads/", archive, ")."),
    "Install the dependencies first and run this command in the download folder.", "",
    "```r", paste0('install.packages("', archive, '", repos = NULL, type = "source")'),
    "```", "") else c("## Installation", "",
    paste0("Use R 4.3.0 or later. Install [ggforma ", version, "](", url, ") from its GitHub tag."),
    "", "```r", source_install(), "```", "",
    "Optional dependencies for composition and export examples", "",
    "```r", example_install(), "```", "",
    paste0("For the prebuilt vignettes, download [", archive, "](", asset_url(archive), ") ",
           "and compare its SHA-256 with [SHA256SUMS.txt](", asset_url("SHA256SUMS.txt"), ")."),
    "With the dependencies installed, run this in the download directory.", "",
    "```r", archive_install(), "```", "")
  for (name in c("index.md", "llms.txt")) {
    path <- file.path(site, name)
    text <- readLines(path, encoding = "UTF-8", warn = FALSE)
    start <- match("## Installation", text)
    end <- which(seq_along(text) > start & startsWith(text, "## "))[1L]
    stopifnot(!anyNA(c(start, end)))
    text <- c(text[seq_len(start - 1L)], install, text[seq.int(end, length(text))])
    text <- gsub("vignettes/composition.qmd", "articles/composition.html", text, fixed = TRUE)
    if (name == "llms.txt") {
      for (folder in c("articles", "reference")) {
        files <- list.files(file.path(site, folder), pattern = "[.]md$")
        for (file in setdiff(files, "index.md")) {
          text <- gsub(paste0("](", file, ")"), paste0("](", folder, "/", file, ")"), text, fixed = TRUE)
        }
      }
    }
    writeLines(enc2utf8(text), path, useBytes = TRUE)
  }
  path <- file.path(site, "authors.md")
  text <- readLines(path, encoding = "UTF-8", warn = FALSE)
  text <- gsub("R package version [[:digit:].]+[[:digit:]]", paste("R package version", version), text)
  writeLines(enc2utf8(text), path, useBytes = TRUE)
  news <- readLines("NEWS.md", encoding = "UTF-8", warn = FALSE)
  news <- sub("^# ggforma ", "## ggforma ", news)
  writeLines(enc2utf8(c("# Changelog", "", news)), file.path(site, "news/index.md"), useBytes = TRUE)

  # The overlay replaces pkgdown's search box and moves the README.
  script <- file.path(site, "pkgdown.js")
  js <- readLines(script, encoding = "UTF-8", warn = FALSE)
  js <- sub('$("nav.navbar").outerHeight()', '($("header.mast").outerHeight() || 0)', js, fixed = TRUE)
  js <- sub("if (event.key === '/') {",
            paste0("const finder = document.getElementById('lookup');\n",
                   "  if (finder && event.key === '/' && !event.ctrlKey && !event.metaKey && !event.altKey &&\n",
                   "      !event.target.isContentEditable && !event.target.matches('input,textarea,select')) {"),
            js, fixed = TRUE)
  js <- sub("document.getElementById('search-input').focus()", "finder.focus()", js, fixed = TRUE)
  writeLines(enc2utf8(js), script, useBytes = TRUE)

  search <- file.path(site, "search.json")
  rows <- jsonlite::read_json(search)
  rows <- Filter(function(x) is.character(x$path) && length(x$path) == 1L, rows)
  # Some pkgdown versions emit empty records for image-only fragments.
  ids <- list()
  for (i in seq_along(rows)) {
    page <- rows[[i]]$path
    if (page == "/index.html") page <- "/technical.html"
    if (!page %in% names(ids)) {
      doc <- xml2::read_html(file.path(site, substring(page, 2L)), options = "NONET")
      ids[[page]] <- xml2::xml_attr(xml2::xml_find_all(doc, "//*[@id]"), "id")
    }
    rows[[i]]$path <- page
    if (!isTRUE(rows[[i]]$id %in% ids[[page]])) rows[[i]]$id <- ""
  }
  jsonlite::write_json(rows, search, auto_unbox = TRUE, na = "null")

  metadata <- file.path(site, "pkgdown.yml")
  info <- yaml::read_yaml(metadata)
  guides <- unique(vapply(examples, function(x) x$guide, ""))
  info$articles[guides] <- paste0(guides, ".html")
  yaml::write_yaml(info, metadata)
  pages <- list.files(site, pattern = "[.]html$", recursive = TRUE)
  pages <- pages[!grepl("(^|/)404[.]html$|^deps/", pages)]
  root <- "https://shanlong-who.github.io/ggforma/"
  writeLines(c('<?xml version="1.0" encoding="UTF-8"?>',
               '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
               paste0("  <url><loc>", root, html_escape(pages), "</loc></url>"),
               "</urlset>"), file.path(site, "sitemap.xml"), useBytes = TRUE)
}
