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
    paste0("ggforma requires R 4.3.0 or later. See [GitHub Release v", version, "](", url, ")."),
    "", "```r", 'install.packages("remotes")',
    paste0('remotes::install_github("shanlong-who/ggforma@v', version, '")'), "```", "",
    paste0("With the dependencies installed, download the [source archive](",
           sub("/tag/", "/download/", url, fixed = TRUE), "/", archive, ")."),
    "", "```r", paste0('install.packages("', archive, '", repos = NULL, type = "source")'),
    "```", "")
  for (name in c("index.md", "llms.txt")) {
    path <- file.path(site, name)
    text <- readLines(path, encoding = "UTF-8", warn = FALSE)
    start <- match("## Installation", text)
    end <- which(seq_along(text) > start & startsWith(text, "## "))[1L]
    stopifnot(!anyNA(c(start, end)))
    text <- c(text[seq_len(start - 1L)], install, text[seq.int(end, length(text))])
    writeLines(enc2utf8(text), path, useBytes = TRUE)
  }
  path <- file.path(site, "authors.md")
  text <- readLines(path, encoding = "UTF-8", warn = FALSE)
  text <- gsub("R package version [[:digit:].]+[[:digit:]]", paste("R package version", version), text)
  writeLines(enc2utf8(text), path, useBytes = TRUE)
  news <- readLines("NEWS.md", encoding = "UTF-8", warn = FALSE)
  news <- sub("^# ggforma ", "## ggforma ", news)
  writeLines(enc2utf8(c("# Changelog", "", news)), file.path(site, "news/index.md"), useBytes = TRUE)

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
