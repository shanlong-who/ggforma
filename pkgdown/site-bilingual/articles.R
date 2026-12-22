# Keep the original resolution available on touch screens and with a keyboard.
link_plot <- function(img) {
  if (xml2::xml_name(xml2::xml_parent(img)) == "a") return(invisible())
  link <- xml2::xml_add_sibling(img, "a", href = xml2::xml_attr(img, "src"),
                                class = "plot-link", .where = "before")
  xml2::xml_add_child(link, img)
  xml2::xml_remove(img)
  invisible()
}

# Match English and Chinese descriptions to the same reviewed figure files.
describe_english_figures <- function(site, slug, captions) {
  path <- file.path(site, "articles", paste0(slug, ".html"))
  page <- xml2::read_html(path, encoding = "UTF-8", options = "NONET")
  plots <- xml2::xml_find_all(page, "//img[contains(@src, '/figure-html/')]")
  files <- basename(xml2::xml_attr(plots, "src"))
  if (!identical(files, captions$file) || anyNA(captions$alt_en) ||
      any(!nzchar(trimws(captions$alt_en)))) {
    stop("English figure descriptions need a source review: ", slug, call. = FALSE)
  }
  if (length(plots)) {
    xml2::xml_set_attr(plots, "alt", captions$alt_en)
    for (img in plots) link_plot(img)
    writeLines(enc2utf8(as.character(page)), path, useBytes = TRUE)
  }
}

# Build the Chinese tutorials from the published English Markdown. Code,
# console output and rendered figures use the same source as the English edition.
build_articles <- function(site, examples) {
  translations <- utils::read.delim(file.path("pkgdown", "site-bilingual", "articles-zh.tsv"),
    fileEncoding = "UTF-8", quote = "", comment.char = "", stringsAsFactors = FALSE)
  figures <- utils::read.delim(file.path("pkgdown", "site-bilingual", "articles-figures.tsv"),
    fileEncoding = "UTF-8", quote = "", comment.char = "", stringsAsFactors = FALSE)
  guides <- c("ggforma", "mosaic-plots", "pie-and-donut", "typography", "multilingual",
              "themes-and-palettes", "devices")
  titles <- character(length(guides))
  titles.en <- character(length(guides))
  for (i in seq_along(guides)) {
    slug <- guides[i]
    src <- file.path(site, "articles", paste0(slug, ".md"))
    source <- paste(readLines(src, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    document <- xml2::read_html(commonmark::markdown_html(source), encoding = "UTF-8")
    body <- xml2::xml_find_first(document, "//body")
    prose <- xml2::xml_find_all(body, "./h1 | ./h2 | ./h3 | ./p[not(img)]")
    rows <- translations[translations$slug == slug, ]
    original <- trimws(gsub("[[:space:]]+", " ", xml2::xml_text(prose)))
    if (length(prose) != nrow(rows) || !all(startsWith(original, rows$anchor))) {
      stop("Chinese tutorial needs a source review: ", slug, call. = FALSE)
    }
    titles[i] <- rows$zh[1L]
    titles.en[i] <- original[1L]
    for (j in seq_along(prose)) {
      tag <- xml2::xml_name(prose[[j]])
      inline <- commonmark::markdown_html(rows$zh[j])
      translated <- xml2::xml_find_first(xml2::read_html(inline, encoding = "UTF-8"), "//body/p")
      xml2::xml_name(translated) <- tag
      xml2::xml_replace(prose[[j]], translated)
    }
    images <- xml2::xml_find_all(body, ".//img")
    captions <- figures[figures$slug == slug, ]
    if (!identical(basename(xml2::xml_attr(images, "src")), captions$file) ||
        anyNA(captions$alt) || any(!nzchar(trimws(captions$alt)))) {
      stop("Chinese image descriptions need a source review: ", slug, call. = FALSE)
    }
    describe_english_figures(site, slug, captions)
    for (k in seq_along(images)) {
      img <- images[[k]]
      relative <- xml2::xml_attr(img, "src")
      if (!file.exists(file.path(site, "articles", relative))) stop("Missing image: ", relative)
      xml2::xml_set_attr(img, "src", paste0("../../articles/", relative))
      xml2::xml_set_attr(img, "alt", captions$alt[k])
      link_plot(img)
    }
    markup <- paste(as.character(xml2::xml_children(body)), collapse = "\n")
    write_shell(site, paste0("zh/articles/", slug, ".html"), "zh", titles[i], markup, "articles")
  }
  descriptions <- c("从已有的 ggplot 图形开始，绘制环形图和马赛克图，切换标签语言并导出图片。",
    "从图块大小看人数，从残差颜色看哪些组合比预期更常见。",
    "使用原始观测或汇总频数，绘制环形图和同一面板中的多个饼图。",
    "在标题、标注和文本框中使用富文本与行内公式。",
    "创建本地词典，保留类别标识，检查字形、双向文本与地区格式。",
    "选择适合报告、期刊或演示的主题，让同一类别在不同图中使用同一种颜色。",
    "检查设备、字体和导出的 PNG、SVG、PDF，排查屏幕与文件的差异。")
  build_feature_guides(site, examples)
  feature.slugs <- vapply(examples, function(x) x$guide, "")
  primary <- examples[!duplicated(feature.slugs)]
  slugs <- c(guides, unique(feature.slugs))
  descriptions.en <- c(
    "Start from a ggplot, make your first Mosaic or donut, and export it.",
    "Compare categorical counts and inspect departures from a fitted model.",
    "Plot observed or aggregated counts in pies, donuts and multi-centre charts.",
    "Set rich text and inline mathematics in titles, labels and annotations.",
    "Use local dictionaries, fonts, bidirectional text and regional formats.",
    "Choose a report, journal or presentation theme and a consistent palette.",
    "Inspect font coverage and export PNG, SVG and PDF."
  )
  for (i in seq_along(c("en", "zh"))) {
    lang <- c("en", "zh")[i]
    title <- c("User guides", "使用教程")[i]
    names <- c(if (i == 1L) titles.en else titles, vapply(primary, feature_guide_title, "", i = i))
    descriptions.all <- c(if (i == 1L) descriptions.en else descriptions,
                          vapply(primary, function(x) x$description.short[i], ""))
    items <- sprintf('<li><a href="%s.html">%s</a><p>%s</p></li>',
                     slugs, html_escape(names), html_escape(descriptions.all))
    body <- paste(c(paste0("<h1>", title, "</h1><ol>"), items, "</ol>"), collapse = "\n")
    write_shell(site, paste0(c("", "zh/")[i], "articles/index.html"),
                lang, title, body, "articles")
    if (i == 1L) {
      list.md <- paste0("- [", names, "](", slugs, ".html) · ", descriptions.all)
      writeLines(enc2utf8(c("# User guides", "", list.md)), file.path(site, "articles/index.md"),
                 useBytes = TRUE)
    }
  }
  invisible(slugs)
}
