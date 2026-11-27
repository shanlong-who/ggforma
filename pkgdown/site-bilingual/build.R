# Build the public-facing site from the local pkgdown output and reviewed figures.
# From the project root: Rscript --vanilla pkgdown/site-bilingual/build.R
# For local review, pass the site directory and the checked source archive.
library(xml2)

site_version <- function() read.dcf("DESCRIPTION", fields = "Version")[[1L]]
release_url <- function() paste0("https://github.com/shanlong-who/ggforma/releases/tag/v", site_version())
archive_name <- function() paste0("ggforma_", site_version(), ".tar.gz")

html_escape <- function(text) {
  text <- gsub("&", "&amp;", text, fixed = TRUE)
  text <- gsub("<", "&lt;", text, fixed = TRUE)
  text <- gsub(">", "&gt;", text, fixed = TRUE)
  gsub('"', "&quot;", text, fixed = TRUE)
}
root_prefix <- function(target) {
  paste(rep("../", length(strsplit(target, "/", fixed = TRUE)[[1L]]) - 1L), collapse = "")
}
other_target <- function(target, lang) {
  if (lang == "zh") sub("^zh/", "", target) else paste0("zh/", target)
}
render_shell <- function(site, target, lang, title, body, active = "", candidate = FALSE) {
  other <- other_target(target, lang)
  root <- root_prefix(target)
  zh <- lang == "zh"
  local <- paste0(root, if (zh) "zh/" else "")
  pick <- function(en, cn) if (zh) cn else en
  keys <- c("home", "gallery", "articles", "reference", "languages")
  pages <- c("index.html", "gallery/index.html", "articles/index.html", "reference/index.html", "languages.html")
  labels <- if (zh) c("首页", "相册", "教程", "函数手册", "语言支持") else c("Home", "Gallery", "Guides", "Reference", "Languages")
  items <- paste0('<a href="', local, pages, '"',
                  ifelse(keys == active, ' aria-current="page"', ''), '>', labels, '</a>', collapse = "")
  en.url <- paste0(root, sub("^zh/", "", target))
  zh.url <- paste0(root, "zh/", sub("^zh/", "", target))
  badge.url <- if (candidate) paste0(local, "technical.html#installation") else release_url()
  badge.label <- if (candidate) pick("local candidate", "本地候选版") else pick("GitHub release", "GitHub 发布版")
  text <- paste0('<!doctype html><html lang="', pick("en", "zh-CN"), '"><head><meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width,initial-scale=1"><title>', html_escape(title), ' · ggforma</title>',
    '<link rel="alternate" hreflang="en" href="', en.url, '"><link rel="alternate" hreflang="zh-CN" href="', zh.url, '">',
    '<link rel="icon" href="', root, 'favicon.ico"><link rel="stylesheet" href="', root, 'forma-site.css">',
    if (active == "home") paste0('<link rel="stylesheet" href="', root, 'forma-title.css">'),
    '</head><body><a class="skip" href="#main">', pick("Skip to content", "跳到正文"), '</a>',
    '<header class="mast"><div class="mast-inner"><a class="brand" href="', local, 'index.html">ggforma</a><nav aria-label="', pick("Site navigation", "网站导航"), '">', items,
    '</nav><a class="switch" data-language-switch href="', root, other, '" hreflang="', pick("zh-CN", "en"),
    '" lang="', pick("zh-CN", "en"), '">', pick("简体中文", "English"), '</a></div></header>',
    '<main id="main" class="', if (active == "home") "landing" else "reading", '">', paste(body, collapse = "\n"), '</main>',
    '<footer class="sitefoot"><div><strong>ggforma</strong><small><a href="', badge.url, '">',
    paste(site_version(), badge.label),
    '</a></small></div><nav aria-label="', pick("More information", "相关信息"), '"><a href="', local,
    'technical.html">', pick("Technical overview", "技术概览"), '</a><a href="', local, 'news/index.html">',
    pick("News", "版本动态"), '</a><a href="', local, 'authors.html">', pick("Author and citation", "作者与引用"),
    '</a><a href="', local, 'LICENSE-text.html">', pick("Licence", "许可证"), '</a></nav></footer></body></html>')
  path <- file.path(site, target)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(enc2utf8(text), path, useBytes = TRUE)
}

brand_page_title <- function(site, page) {
  path <- file.path(site, page)
  text <- paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  if (grepl('class="forma-title-row"', text, fixed = TRUE)) return(invisible())
  heading <- regexpr("(?s)(?:<img [^>]*class=\"logo\"[^>]*>\\s*)?(<h1\\b[^>]*>.*?</h1>)", text, perl = TRUE)
  if (heading < 0L) stop("Page has no title: ", page)
  title <- sub("(?s)^.*?(<h1\\b.*)$", "\\1", regmatches(text, heading), perl = TRUE)
  root <- root_prefix(page)
  regmatches(text, heading) <- paste0('<div class="forma-title-row">', title,
    '<img class="forma-title-logo" src="', root, 'logo.png" width="104" height="104" alt=""></div>')
  text <- sub("</head>", paste0('<link rel="stylesheet" href="', root,
    'forma-title.css"></head>'), text, fixed = TRUE)
  writeLines(enc2utf8(trimws(text, which = "right")), path, useBytes = TRUE)
}

add_english_switch <- function(site, page, candidate = FALSE) {
  path <- file.path(site, page)
  text <- paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  badge <- '<small class="nav-text text-muted me-auto"[^>]*>(?:<a [^>]+>)?[0-9.]+(?: local candidate)?(?:</a>)?</small>'
  badge.url <- if (candidate) paste0(root_prefix(page), "technical.html#installation") else release_url()
  badge.title <- if (candidate) paste(site_version(), "local candidate") else site_version()
  text <- sub(badge, paste0('<small class="nav-text text-muted me-auto"><a href="',
                          badge.url, '">', badge.title, '</a></small>'), text, perl = TRUE)
  text <- trimws(text, which = "right")
  if (grepl("data-language-switch", text, fixed = TRUE)) {
    writeLines(enc2utf8(text), path, useBytes = TRUE)
    return(invisible())
  }
  target <- paste0(root_prefix(page), "zh/", page)
  link <- paste0('<ul class="navbar-nav"><li class="nav-item"><a class="nav-link fw-bold" ',
                 'data-language-switch lang="zh-CN" hreflang="zh-CN" href="', target, '">简体中文</a></li>')
  marker <- '<ul class="navbar-nav">'
  if (!grepl(marker, text, fixed = TRUE)) stop("Cannot find pkgdown navigation in ", page)
  text <- sub(marker, link, text, fixed = TRUE)
  text <- sub("</head>", paste0('<link rel="alternate" hreflang="en" href="', basename(page),
                               '"><link rel="alternate" hreflang="zh-CN" href="', target, '"></head>'), text, fixed = TRUE)
  writeLines(enc2utf8(text), path, useBytes = TRUE)
}
build_public_site <- function(site = "review/release-candidate/site", candidate_archive = NULL) {
  site <- normalizePath(site, winslash = "/")
  candidate <- !is.null(candidate_archive)
  if (candidate) {
    stopifnot(basename(candidate_archive) == archive_name(), file.exists(candidate_archive))
    downloads <- file.path(site, "downloads")
    dir.create(downloads, showWarnings = FALSE)
    stopifnot(file.copy(candidate_archive, downloads, overwrite = TRUE))
  }
  write_shell <- function(...) render_shell(..., candidate = candidate)
  assets <- "pkgdown/site-bilingual"
  for (file in c("home.R", "support.R", "articles.R", "gallery.R", "reference.R", "features.R", "metadata.R")) {
    source(file.path(assets, file), local = environment(), encoding = "UTF-8")
  }
  old <- readLines(file.path(site, "index.html"), n = 4L, encoding = "UTF-8")
  if (any(grepl("Generated by pkgdown", old, fixed = TRUE))) {
    stopifnot(file.copy(file.path(site, "index.html"), file.path(site, "technical.html"), overwrite = TRUE))
  }
  stopifnot(file.exists(file.path(site, "technical.html")),
            file.copy(file.path(assets, "site.css"), file.path(site, "forma-site.css"), overwrite = TRUE))
  build_home_pages(site)
  build_support_pages(site)
  examples <- release_examples()
  rows <- build_release_examples(site, examples)
  build_articles(site, examples)
  build_gallery(site, examples, rows)
  build_reference_zh(site)
  originals <- c("technical.html", "authors.html", "LICENSE-text.html", "404.html", "news/index.html",
    unlist(lapply(c("articles", "reference"), function(dir)
      file.path(dir, list.files(file.path(site, dir), pattern = "[.]html$")))))
  for (page in originals) add_english_switch(site, page, candidate)
  stopifnot(file.copy(file.path(assets, "title.css"), file.path(site, "forma-title.css"), overwrite = TRUE))
  pages <- list.files(site, pattern = "[.]html$", recursive = TRUE)
  for (page in setdiff(pages, c("index.html", "zh/index.html"))) brand_page_title(site, page)
  update_site_metadata(site, examples)
}
if (sys.nframe() == 0L) {
  args <- commandArgs(TRUE)
  if (length(args)) build_public_site(args[1L], if (length(args) == 2L) args[2L]) else build_public_site()
}
