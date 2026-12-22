# Run from the package root with the public site, or a preview and its archive.
library(xml2)

args <- commandArgs(TRUE)
stopifnot(length(args) %in% 1:2)
resolve <- function(path) normalizePath(path, winslash = "/", mustWork = TRUE)
site <- resolve(args[1L])
version <- read.dcf("DESCRIPTION", fields = "Version")[[1L]]
if (length(args) == 2L) {
  archive <- resolve(args[2L])
  stopifnot(basename(archive) == paste0("ggforma_", version, ".tar.gz"))
  copies <- c(archive, file.path(site, "downloads", basename(archive)))
  stopifnot(all(file.exists(copies)), length(unique(tools::md5sum(copies))) == 1L)
} else {
  tag <- paste0("v", version)
  install <- paste0("shanlong-who/ggforma@", tag)
  release <- "https://github.com/shanlong-who/ggforma/releases/"
  download <- paste0(release, "download/", tag, "/")
  cran <- "https://CRAN.R-project.org/package=ggforma"
  command <- 'install.packages("ggforma")'
  links <- c(cran, paste0(release, "tag/", tag), paste0(download, "ggforma_", version, ".tar.gz"),
             paste0(download, "SHA256SUMS.txt"))
  for (path in c("technical.html", "zh/technical.html", "llms.txt", "index.md", "search.json", "README.md")) {
    file <- if (path == "README.md") path else file.path(site, path)
    content <- readLines(file, encoding = "UTF-8", warn = FALSE)
    stopifnot(any(grepl(install, content, fixed = TRUE)),
              !any(grepl("shanlong-who/ggforma@main", content, fixed = TRUE)))
    if (path != "search.json") {
      stopifnot(any(grepl(command, content, fixed = TRUE)),
                any(grepl("CRAN 0.1.0", content, fixed = TRUE)))
      for (url in links) stopifnot(any(grepl(url, content, fixed = TRUE)))
    }
  }
}
pages <- list.files(site, recursive = TRUE, pattern = "[.]html$")
english <- pages[!startsWith(pages, "zh/")]
stopifnot(setequal(pages, c(english, paste0("zh/", english))))
docs <- lapply(file.path(site, pages), read_html, encoding = "UTF-8")
names(docs) <- pages
targets <- lapply(docs, function(d) {
  c(xml_attr(xml_find_all(d, "//*[@id]"), "id"), xml_attr(xml_find_all(d, "//a[@name]"), "name"))
})
search <- jsonlite::read_json(file.path(site, "search.json"), simplifyVector = TRUE)
for (i in seq_len(nrow(search))) {
  relative <- substring(search$path[i], 2L)
  stopifnot(relative %in% pages, !nzchar(search$id[i]) || search$id[i] %in% targets[[relative]])
}
lines <- readLines(file.path(site, "llms.txt"), encoding = "UTF-8")
local <- unlist(regmatches(lines, gregexpr("\\]\\([^):# ]+[.]md\\)", lines)))
stopifnot(length(local) > 0L, all(file.exists(file.path(site, substring(local, 3L, nchar(local) - 1L)))))
for (script in c("home-figure.R", "alignment-demo.R")) {
  invisible(parse(file.path(site, "home-figures", script), encoding = "UTF-8"))
}
links <- anchors <- 0L
for (page in pages) {
  d <- docs[[page]]
  zh <- startsWith(page, "zh/")
  other <- if (zh) sub("^zh/", "", page) else paste0("zh/", page)
  switch <- xml_find_all(d, "//*[@data-language-switch]")
  badge <- xml_find_all(d, "//header//a[@class='version']")
  dir <- file.path(site, dirname(page))
  stopifnot(length(switch) == 1L, length(badge) == 1L, startsWith(xml_text(badge), version),
            resolve(file.path(dir, xml_attr(switch, "href"))) == resolve(file.path(site, other)),
            length(xml_find_all(d, "//img[not(@alt)]")) == 0L,
            length(xml_find_all(d, "//h1")) == 1L)
  if (length(args) == 1L) {
    footer <- xml_find_all(d, "//footer[@class='sitefoot']//small/a")
    if (length(footer)) stopifnot(identical(xml_attr(footer, "href"), paste0(release, "tag/", tag)))
  }
  refs <- c(xml_attr(xml_find_all(d, "//a[@href] | //link[@href]"), "href"),
            xml_attr(xml_find_all(d, "//*[@src]"), "src"))
  for (ref in refs[!grepl("^([a-zA-Z]+:|//)", refs)]) {
    link <- URLdecode(sub("[?#].*$", "", ref))
    path <- if (!nzchar(link)) file.path(site, page) else file.path(dir, link)
    if (dir.exists(path)) path <- file.path(path, "index.html")
    if (!file.exists(path)) stop(page, " has a missing file at ", ref)
    links <- links + 1L
    id <- sub("^[^#]*#", "", ref)
    if (id != ref && nzchar(id) && endsWith(path, ".html")) {
      target <- substring(resolve(path), nchar(site) + 2L)
      if (!URLdecode(id) %in% targets[[target]]) stop(page, " has a broken fragment at ", ref)
      anchors <- anchors + 1L
    }
  }
}
topics <- sub("[.]Rd$", ".html", list.files("man", pattern = "[.]Rd$"))
plot_files <- function(page) {
  images <- xml_find_all(docs[[page]], "//main//img[contains(@src, '.png')]")
  files <- xml_attr(images, "src")
  stopifnot(all(nzchar(trimws(xml_attr(images, "alt")), keepNA = TRUE)),
            identical(xml_attr(xml_parent(images), "href"), files))
  vapply(files, function(file) resolve(file.path(site, dirname(page), file)), "", USE.NAMES = FALSE)
}
for (page in grep("^(articles|reference)/", english, value = TRUE)) {
  if (!identical(plot_files(page), plot_files(paste0("zh/", page)))) {
    stop("English and Chinese examples differ: ", page)
  }
}
for (type in c("articles", "reference")) {
  pages_in_type <- grep(paste0("^", type, "/"), english, value = TRUE)
  count <- sum(vapply(pages_in_type, function(page) length(plot_files(page)), 0L))
  stopifnot(count >= if (type == "articles") 23L else 26L)
}
for (prefix in c("", "zh/")) {
  table <- xml_find_all(docs[[paste0(prefix, "languages.html")]],
                        "//table[@class='language-table' and @tabindex='0' and @aria-label]")
  stopifnot(length(table) == 1L, length(xml_find_all(table, ".//thead/tr/th")) == 11L)
  home <- docs[[paste0(prefix, "index.html")]]
  comparison <- xml_find_all(home, "//fieldset[@class='comparison']")
  modes <- xml_find_all(comparison, "./input[@type='radio' and @name='comparison']")
  figures <- xml_find_all(comparison, "./a[@class='mode-figure']/img")
  stopifnot(length(comparison) == 1L,
            length(xml_find_all(comparison, "./*[@class='show-title']")) == 1L,
            identical(xml_attr(modes, "id"), c("mode-cell", "mode-panel")),
            identical(xml_attr(modes, "id"), xml_attr(xml_find_all(comparison, "./label"), "for")),
            identical(basename(xml_attr(figures, "src")), c("cell.svg", "panel.svg")),
            identical(xml_text(xml_find_all(home, "//div[@class='engine-labels']/span")),
                      c("Base R", "lattice", "ggplot2")))
  if (length(args) == 1L) {
    pair <- xml_find_all(home, "//div[@class='release-pair']/a")
    badges <- xml_find_all(pair, "./img")
    stopifnot(identical(xml_attr(pair, "href"), c(cran, paste0(release, "latest"), "https://cranlogs.r-pkg.org/")),
              length(badges) == 3L, all(nzchar(xml_attr(badges, "alt"))),
              all(mapply(function(what, src) grepl(what, URLdecode(src), fixed = TRUE),
                         c("cran/v/ggforma", "github/v/release/shanlong-who/ggforma",
                           "cranlogs.r-pkg.org/badges/grand-total/ggforma"), xml_attr(badges, "src"))))
    tech <- docs[[paste0(prefix, "technical.html")]]
    first <- xml_find_first(tech, "//*[@id='cran-install']/following-sibling::pre[1]")
    second <- xml_find_first(tech, "//*[@id='github-install']/following-sibling::pre[1]")
    github_command <- paste0('remotes::install_github("', install, '", upgrade = "never")')
    stopifnot(identical(xml_text(first), command), identical(xml_text(second), github_command))
    for (guide in c("composition", "radar-plots")) {
      page <- docs[[paste0(prefix, "articles/", guide, ".html")]]
      note <- xml_find_all(page, "//aside[@class='version-note']/a")
      stopifnot(length(note) == 2L, xml_attr(note[1], "href") == cran,
                endsWith(xml_attr(note[2], "href"), "technical.html#github-install"))
    }
  }
  ref <- paste0(prefix, "reference/")
  stopifnot(setequal(list.files(file.path(site, ref), pattern = "[.]html$"), c(topics, "index.html")))
  finder <- xml_find_all(docs[[paste0(ref, "index.html")]], "//li[@data-key]")
  stopifnot(setequal(xml_attr(xml_find_first(finder, "./a"), "href"), topics),
            any(grepl("check_forma()", xml_attr(finder, "data-key"), fixed = TRUE)))
  gallery <- docs[[paste0(prefix, "gallery/index.html")]]
  ids <- xml_attr(xml_find_all(gallery, "//article[@class='gallery-example']"), "id")
  stopifnot(length(ids) == 22L, !anyDuplicated(ids),
            length(xml_find_all(gallery, "//button[@class='copy-code']")) == length(ids))
  for (id in ids) {
    files <- file.path(site, "gallery/figures", paste(id, c("png", "svg", "pdf"), sep = "."))
    stopifnot(all(file.size(files) > 0))
    invisible(parse(file.path(site, "gallery/code", paste0(id, ".R")), encoding = "UTF-8"))
  }
}
cat(length(pages), "pages,", links, "links,", anchors, "fragments,", length(topics),
    "topics and", length(ids), "examples per language passed.\n")
