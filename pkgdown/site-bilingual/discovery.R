# Build a bilingual, offline finder from the actual function aliases and titles.
# Keep the ordinary reference lists usable without any browser scripting.
build_function_finder <- function(site) {
  paths <- file.path(site, c("reference", "zh/reference"), "index.html")
  pages <- lapply(paths, xml2::read_html, encoding = "UTF-8")
  anchors <- xml2::xml_find_all(pages[[1]], "//main//dt//a[@href]")
  links <- xml2::xml_attr(anchors, "href")
  aliases <- split(xml2::xml_text(anchors), links)
  en <- xml2::xml_text(xml2::xml_find_first(anchors, "./ancestor::dt/following-sibling::dd[1]"), trim = TRUE)
  zh <- xml2::xml_find_all(pages[[2]], "//main//li/a[@href]")
  titles <- stats::setNames(xml2::xml_text(zh), xml2::xml_attr(zh, "href"))
  stopifnot(setequal(links, names(titles)), all(c("check_forma()", "save_forma()") %in% aliases[["save_forma.html"]]))
  extra <- c("save_forma.html" = "export check save png pdf svg 检查 验证 保存 导出",
             "forma_layout.html" = "inspect measurement geometry measure 面板 坐标 查看 测量",
             "ggplus.html" = "compose combine align panel 拼图 对齐 组合",
             "align_forma.html" = "fixed slots margins 拼图 对齐 固定",
             "font_check.html" = "missing glyph font 缺字 字体",
             "markup_grob.html" = "math equation formula text 文字 排版 公式",
             "forma_translate.html" = "localization translate dictionary 翻译 词典")
  # Browser-native input filtering uses the precomputed index, without a server.
  filter <- paste(
    "const q = this.value.trim().toLowerCase();",
    "const list = this.parentElement.querySelector('ul'); let n = 0;",
    "for (const item of list.children) {item.hidden = !item.dataset.key.includes(q); if (!item.hidden) n++;}",
    "list.hidden = !q; this.parentElement.querySelector('output').textContent = q ? n + this.dataset.unit : '';"
  )
  for (i in 1:2) {
    pick <- function(en, cn) if (i == 1L) en else cn
    results <- vapply(names(aliases), function(href) {
      names <- paste(aliases[[href]], collapse = " · ")
      title <- en[match(href, links)]
      keywords <- if (href %in% names(extra)) extra[[href]] else ""
      key <- tolower(paste(names, title, titles[[href]], keywords))
      paste0('<li data-key="', htmltools::htmlEscape(key, attribute = TRUE), '"><a href="', href,
             '"><code>', html_escape(names), '</code> ', html_escape(pick(title, titles[[href]])), '</a></li>')
    }, "")
    panel <- paste0('<div role="search" class="finder"><label for="lookup">',
      pick("Find a function or task", "按函数名或用途查找"), '</label>',
      '<input id="lookup" type="search" autocomplete="off" placeholder="',
      pick("Try align, export or check_forma", "试试对齐、导出或 check_forma"), '" data-unit="',
      pick(" topics found", " 个相关主题"), '" oninput="',
      htmltools::htmlEscape(filter, attribute = TRUE),
      '"><output for="lookup" aria-live="polite"></output><ul hidden>',
      paste(results, collapse = ""), '</ul></div>')
    text <- paste(readLines(paths[i], encoding = "UTF-8"), collapse = "\n")
    where <- regexpr('(?s)<div class="forma-title-row">.*?</div>', text, perl = TRUE)
    stopifnot(where > 0)
    regmatches(text, where) <- paste0(regmatches(text, where), panel)
    writeLines(enc2utf8(text), paths[i], useBytes = TRUE)
  }
}
