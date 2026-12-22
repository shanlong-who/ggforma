# The CRAN logs service can return "null" before its first daily import.
home_badges <- function(zh) {
  pick <- function(en, cn) if (zh) cn else en
  badge <- function(href, src, label) {
    paste0('<a href="', href, '" aria-label="', label, '"><img src="',
           html_escape(paste0("https://img.shields.io/", src)),
           '" alt="', label, '" referrerpolicy="no-referrer"></a>')
  }
  total <- "https://cranlogs.r-pkg.org/badges/grand-total/ggforma"
  query <- paste0("concat(substring('", pick("pending", "待统计"), "',1,7*contains(/*/@aria-label,'null')),",
                  "substring-after(/*[not(contains(@aria-label,'null'))]/@aria-label,'downloads '))")
  encode <- function(x) utils::URLencode(enc2utf8(x), reserved = TRUE)
  downloads <- paste0("badge/dynamic/xml?url=", encode(total), "&query=", encode(query),
                      "&label=", encode(pick("downloads", "累计下载")), "&color=27649B")
  paste0('<div class="release-pair">',
         badge(cran_url(), "cran/v/ggforma?color=087F83&label=CRAN", cran_label()),
         badge("https://github.com/shanlong-who/ggforma/releases/latest",
               "github/v/release/shanlong-who/ggforma?color=475569&label=GitHub",
               paste("GitHub", site_version())),
         badge("https://cranlogs.r-pkg.org/", downloads, pick("Total CRAN downloads", "CRAN 累计下载量")),
         '</div>')
}

# A chart-led introduction, with a separate entry point for package users.
build_home_pages <- function(site) {
  figures <- "pkgdown/site-bilingual/figures"
  output <- file.path(site, "home-figures")
  dir.create(output, showWarnings = FALSE)
  stopifnot(all(file.copy(file.path(figures, paste0("hair-eye-", c("en", "zh"), ".png")),
                          output, overwrite = TRUE)),
            file.copy("pkgdown/site-bilingual/home-figure.R", output, overwrite = TRUE))
  demo <- file.path("pkgdown", "site-bilingual", "alignment-demo.R")
  stopifnot(file.copy(demo, output, overwrite = TRUE))
  example <- new.env()
  source(demo, local = example, encoding = "UTF-8")
  example$draw_comparison(output)
  for (lang in c("en", "zh")) {
    zh <- lang == "zh"
    pick <- function(en, cn) if (zh) cn else en
    root <- pick("", "../")
    title <- pick("Statistical graphics and multilingual typography for R", "R 统计图形与多语言排版")
    heading <- pick("Statistical graphics<br><em>across languages</em>", "统计图形与<br><em>多语言排版</em>")
    intro <- pick("Draw mosaic and donut charts with multilingual labels and equations. The GitHub release also aligns plots from Base R, lattice and ggplot2.",
                  "绘制马赛克图和环形图，排版多语言标签与公式。GitHub 版还可以对齐 Base R、lattice 和 ggplot2 的绘图区。")
    question <- pick("Here are 592 students, grouped by hair and eye colour. Which hair-colour group has the highest share of blue eyes?",
                  "图中有 592 名学生，每一列代表一种发色。哪种发色的学生中，蓝眼睛所占的比例最高？")
    explain <- pick("Blond hair. Of 127 blond students, 94 had blue eyes (74%). The height of the blue tile gives the share within that column. The column width tells you how many students had that hair colour.",
                    "金发组。127 名金发学生里，94 人是蓝眼睛，约占 74%。看比例，比较蓝色部分在各列中占多高；看人数，比较各列有多宽。")
    caption <- pick("Hair and eye colour in 592 students. Tile area represents the number of students.",
                    "592 名学生的发色与眼睛颜色。每个方块的面积代表相应的人数。")
    ids <- c("donut", "mixed", "locale-switch")
    card.titles <- if (zh) c("用环形图看出行方式", "把公式写进一句话", "给同一张图换上中文标签") else
      c("Read parts of a whole", "Put an equation in a sentence", "Read one chart in two languages")
    card.text <- if (zh) c("步行、骑车、乘火车各占多少？环上标比例，圆心给出总次数。", "在一句话里写出均值和标准误，公式跟着文字一起排。", "对照中英文两版，看看同一组数据怎样标注。") else
      c("Read each share on the ring and the total at its centre.", "Set words, emphasis and a mathematical expression on one line.",
        "Switch the labels while keeping the counts, proportions and colours aligned.")
    cards <- vapply(seq_along(ids), function(i) {
      paste0('<a class="example" href="gallery/index.html#', ids[i], '"><img loading="lazy" src="',
             root, 'gallery/figures/', ids[i], '.png" alt=""><h3>', card.titles[i], '</h3><p>', card.text[i], '</p></a>')
    }, "")
    compare <- function(mode, label, alt) {
      path <- paste0(root, "home-figures/", mode, ".svg")
      paste0('<input type="radio" name="comparison" id="mode-', mode, '"',
        if (mode == "panel") ' checked', '><label for="mode-', mode, '">', label, '</label>',
        '<a class="mode-figure" href="', path, '"><img src="', path, '" width="720" height="336" alt="',
        alt, '"></a>')
    }
    body <- paste0(
      '<section class="hero"><div class="intro"><span class="kicker">',
      pick("An R package for ggplot2", "面向 ggplot2 的 R 扩展包"),
      '</span><h1>', heading, '</h1><p>', intro, '</p>',
      '<div class="actions"><a href="articles/ggforma.html" class="primary">',
      pick("Get started", "快速上手"), ' →</a><a class="secondary" href="technical.html#installation">',
      pick("Install ggforma", "安装 ggforma"), '</a></div>',
      if (!candidate) home_badges(zh),
      '</div>',
      '<figure class="showcase"><fieldset class="comparison"><legend class="sr-only">',
      pick("Compare the layouts", "比较对齐方式"), '</legend>',
      '<strong class="show-title">', pick("Three engines, one scale", "三种绘图系统，同一把标尺"), '</strong>',
      compare("cell", pick("Before", "对齐前"), pick("Three plots with uneven panel edges", "三张图的绘图区上下边缘不齐")),
      compare("panel", pick("Aligned", "对齐后"), pick("Monthly peaks rise from 1958 to 1960. All three panel edges align.",
                                                   "1958 至 1960 年的月客运量峰值逐年升高，三张图的绘图区上下边缘对齐。")),
      '</fieldset><div class="engine-labels"><span>Base R</span><span>lattice</span><span>ggplot2</span></div>',
      '<figcaption>', pick("Monthly air passengers, thousands", "每月航空客运量，单位为千人"),
      ' · <a href="', root, 'home-figures/alignment-demo.R" download>', pick("R script", "下载代码"),
      '</a></figcaption></figure></section>',
      '<nav class="shortcuts"><a href="articles/composition.html">', pick("Align plots", "跨系统拼图"),
      ' ↗</a><a href="articles/composition.html#checked-export">', pick("Check and export", "检查与导出"),
      ' ↗</a><a href="gallery/index.html">', pick("Explore the gallery", "浏览图例"),
      ' ↗</a><a href="reference/index.html">', pick("Find a function", "查找函数"), ' ↗</a></nav>',
      '<section class="exercise"><div><span class="kicker">', pick("Read a mosaic plot", "读懂马赛克图"),
      '</span><h2>', pick("What can a table tell you?", "一张表能告诉你什么？"), '</h2><p>', question,
      '</p><details><summary>', pick("Read the answer", "看答案"), '</summary><p>', explain,
      '</p></details></div><figure><a href="', root, 'home-figures/hair-eye-', lang, '.png">',
      '<img width="896" height="560" src="', root, 'home-figures/hair-eye-', lang,
      '.png" alt="', pick("Blue covers about three quarters of the blond column.", "金发组的蓝色方块约占该列四分之三。"),
      '"></a><figcaption>', caption,
      ' <a href="', root, 'home-figures/home-figure.R" download>', pick("R code", "绘图代码"), '</a></figcaption></figure></section>',
      '<section class="examples"><h2>', pick("More ways to read a chart", "再看三个例子"), '</h2><div class="examples-grid">',
      paste(cards, collapse = ""), '</div></section>',
      '<section class="paths"><h2>', pick("Prepare a figure", "制作出版图形"),
      '</h2><nav><a href="articles/radar-plots.html">', pick("Draw a radar chart", "画雷达图"),
      '</a><a href="articles/themes-and-palettes.html">', pick("Choose a theme", "选择主题与配色"),
      '</a><a href="articles/typography.html">', pick("Typeset an equation", "排版数学公式"),
      '</a><a href="articles/devices.html">', pick("Choose a device", "选择导出设备"),
      '</a><a href="languages.html">', pick("Check a writing system", "查看文字支持"), '</a></nav></section>')
    write_shell(site, pick("index.html", "zh/index.html"), lang, title, body, "home")
  }
}
