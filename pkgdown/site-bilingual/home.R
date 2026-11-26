# A chart-led introduction, with a separate entry point for package users.
build_home_pages <- function(site) {
  figures <- "pkgdown/site-bilingual/figures"
  output <- file.path(site, "home-figures")
  dir.create(output, showWarnings = FALSE)
  stopifnot(all(file.copy(file.path(figures, paste0("hair-eye-", c("en", "zh"), ".png")),
                          output, overwrite = TRUE)),
            file.copy("pkgdown/site-bilingual/home-figure.R", output, overwrite = TRUE))
  for (lang in c("en", "zh")) {
    zh <- lang == "zh"
    pick <- function(en, cn) if (zh) cn else en
    root <- pick("", "../")
    title <- pick("See what a table holds", "读懂一张统计图")
    heading <- pick("What can a table tell you?", "请回答：")
    intro <- pick("ggforma turns counts into charts you can read in different languages. Here are 592 students, grouped by hair and eye colour. Which hair-colour group has the highest share of blue eyes?",
                  "ggforma 用统计图呈现人数和比例，还能用不同语言标注同一组数据。看看这 592 名学生：每一列代表一种发色，哪一组蓝眼睛的比例最高？")
    explain <- pick("Blond hair. Of 127 blond students, 94 had blue eyes (74%). The height of the blue tile gives the share within that column. The column width tells you how many students had that hair colour.",
                    "金发组。127 名金发学生中有 94 人是蓝眼睛，约占 74%。蓝块在一列中占得越高，这组蓝眼睛的比例越大。列宽则反映该发色组的总人数。")
    caption <- pick("Hair and eye colour in 592 students. Tile area represents the number of students.",
                    "592 名学生的发色与眼睛颜色。每个方块的面积代表相应的人数。")
    ids <- c("donut", "mixed", "locale-switch")
    card.titles <- if (zh) c("看清一个整体的构成", "把公式写进一句话", "让同一张图说两种语言") else
      c("Read parts of a whole", "Put an equation in a sentence", "Read one chart in two languages")
    card.text <- if (zh) c("从圆环中的标签读出比例，从圆心读出总量。", "让文字、强调色和公式共用同一条基线。", "切换分类名称，人数、比例和颜色一一对应。") else
      c("Read each share on the ring and the total at its centre.", "Set words, emphasis and a mathematical expression on one line.",
        "Switch the labels while keeping the counts, proportions and colours aligned.")
    cards <- vapply(seq_along(ids), function(i) {
      paste0('<a class="example" href="gallery/index.html#', ids[i], '"><img loading="lazy" src="',
             root, 'gallery/figures/', ids[i], '.png" alt=""><h3>', card.titles[i], '</h3><p>', card.text[i], '</p></a>')
    }, "")
    body <- paste0('<section class="hero"><div><h1>', heading, '</h1><p>', intro,
      '</p><details><summary>', pick("Read the answer", "查看答案与读图方法"), '</summary><p>', explain,
      '</p></details><div class="actions"><a class="primary" href="gallery/index.html">', pick("Explore the gallery", "浏览相册"),
      '</a><a class="secondary" href="technical.html">', pick("Use ggforma in R", "在 R 中使用 ggforma"),
      ' →</a></div></div><figure><img width="896" height="560" src="', root, 'home-figures/hair-eye-', lang,
      '.png" alt="', pick("Four columns split by eye colour. Blue covers about three quarters of the blond column.",
      "四列分别展示四种发色。金发组的蓝色方块约占该列四分之三。"), '"><figcaption>', caption,
      ' <a href="', root, 'home-figures/home-figure.R">', pick("R code", "绘图代码"), '</a></figcaption></figure></section>',
      '<section class="examples"><h2>', pick("More ways to read a chart", "换一种方式读图"), '</h2><div class="examples-grid">',
      paste(cards, collapse = ""), '</div></section><section class="paths"><h2>', pick("Make your own chart", "绘制自己的统计图"),
      '</h2><nav><a href="articles/ggforma.html">', pick("Getting started", "从第一个例子开始"), '</a><a href="articles/themes-and-palettes.html">',
      pick("Choose a theme", "选择主题与配色"), '</a><a href="articles/devices.html">', pick("Export a figure", "导出图形"),
      '</a><a href="languages.html">', pick("Check a writing system", "查看文字系统的支持范围"), '</a></nav></section>')
    write_shell(site, pick("index.html", "zh/index.html"), lang, title, body, "home")
  }
}
