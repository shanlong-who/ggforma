# Build the Chinese tutorials from the published English Markdown. Code,
# console output and rendered figures use the same source as the English edition.
build_articles <- function(site) {
  translations <- utils::read.delim(file.path("pkgdown", "site-bilingual", "articles-zh.tsv"),
    fileEncoding = "UTF-8", quote = "", comment.char = "", stringsAsFactors = FALSE)
  figures <- utils::read.delim(file.path("pkgdown", "site-bilingual", "articles-figures.tsv"),
    fileEncoding = "UTF-8", quote = "", comment.char = "", stringsAsFactors = FALSE)
  guides <- c("ggforma", "mosaic-plots", "pie-and-donut", "typography", "multilingual",
              "themes-and-palettes", "devices")
  titles <- character(length(guides))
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
    for (j in seq_along(prose)) {
      tag <- xml2::xml_name(prose[[j]])
      inline <- commonmark::markdown_html(rows$zh[j])
      translated <- xml2::xml_find_first(xml2::read_html(inline, encoding = "UTF-8"), "//body/p")
      xml2::xml_name(translated) <- tag
      xml2::xml_replace(prose[[j]], translated)
    }
    images <- xml2::xml_find_all(body, ".//img")
    captions <- figures[figures$slug == slug, ]
    if (!identical(basename(xml2::xml_attr(images, "src")), captions$file)) {
      stop("Chinese image descriptions need a source review: ", slug, call. = FALSE)
    }
    for (k in seq_along(images)) {
      img <- images[[k]]
      relative <- xml2::xml_attr(img, "src")
      if (!file.exists(file.path(site, "articles", relative))) stop("Missing image: ", relative)
      xml2::xml_set_attr(img, "src", paste0("../../articles/", relative))
      xml2::xml_set_attr(img, "alt", captions$alt[k])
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
  items <- sprintf('<li><a href="%s.html">%s</a><p>%s</p></li>', guides, titles, descriptions)
  body <- paste(c("<h1>使用教程</h1><ol>", items, "</ol>"), collapse = "\n")
  write_shell(site, "zh/articles/index.html", "zh", "使用教程", body, "articles")
  invisible(guides)
}
