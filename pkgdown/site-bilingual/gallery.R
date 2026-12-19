# Build from the repository root. Both languages share the reviewed images and R scripts.
build_gallery <- function(site, examples, release.rows) {
  source.dir <- file.path("review", "release-candidate", "gallery")
  manifest <- utils::read.csv(file.path(source.dir, "manifest.csv"), fileEncoding = "UTF-8")
  rows <- manifest[manifest$device == "png", ]
  charts <- c("mosaic-2d", "mosaic-3d", "mosaic-4d", "residuals", "calibration", "conditional",
              "matrix", "pie", "donut", "multi-centre", "styles", "math", "mixed",
              "locale-switch", "bidi", "cjk", "wrap", "design-comparison")
  stopifnot(identical(as.character(rows$id), charts), nrow(manifest) == 3L * length(charts))
  en.title <- c("Hair colour and eye colour", "Adding sex to a two-way table",
                "Four dimensions aboard the Titanic", "Which cells depart from independence?",
                "Calibrating a residual scale by simulation", "Admissions within departments",
                "Pairwise and conditional independence", "A share of 100 trips", "A total inside the ring",
                "Two sites with different denominators", "Type, emphasis and corrections in one label",
                "Mean, standard deviation and distribution", "A formula within a paragraph",
                "One chart in English and Chinese", "Numbers and formulas in right-to-left text",
                "Chinese, Japanese and Korean labels", "Line breaks in Lao and Thai",
                "A design for light and dark backgrounds")
  zh.title <- c("发色与眼睛颜色", "在二维列联表中加入性别", "泰坦尼克号上的四个分类维度",
                "哪些单元格偏离独立模型？", "用模拟校准残差色阶", "在各院系内比较录取情况",
                "成对独立与条件独立", "100 次出行的方式构成", "在环形中央标出总数",
                "两个地点，各用各的分母", "在同一标签内混排字体、强调和修订",
                "均值、标准差与分布函数", "在段落中穿插公式", "同一张图的中英文版本",
                "在从右向左的文字中排入数字和公式", "中文、日文和韩文标签",
                "老挝语与泰语的自动换行", "浅色与深色背景上的图形设计")
  en.text <- c(
    "Column widths show the shares of hair colours. Within each column, compare the eye-colour shares by height. With zero gaps, tile area equals the cell's share of the whole table.",
    "The same 592 observations are split by hair colour, eye colour and sex. Follow the edge labels to locate a group before comparing its area with another group.",
    "Read the successive labels for passenger class, sex, age and survival. Fill identifies survival and area represents the number of people. The smallest labels depend on the available drawing space.",
    "A Pearson residual compares the observed and expected counts for one hair-and-eye-colour combination. The sign gives the direction of departure. The cutoffs at 2 and 4 describe its magnitude.",
    "A fixed seed generates 999 tables with the observed row and column totals. The largest absolute residual in each simulated table calibrates the shade thresholds for the set of cells.",
    "Each panel contains one department. Compare admission outcomes for women and men within that department. The conditional view keeps differences between departments visible.",
    "The upper triangle compares each pair of variables marginally. The lower triangle assesses their independence conditional on the remaining variable. The two triangles answer different questions about the same table.",
    "Walking accounts for 24 trips, cycling for 36 and rail for 40. A named fill scale keeps each travel mode identifiable across figures.",
    "The three shares use the same denominator of 100 trips. The centre label lets readers recover the total when the ring is read as percentages.",
    "The first site records 100 trips and the second records 20. Each circle totals 100% independently. Its percentage labels come from after_stat(percent_label).",
    "A serif phrase draws attention to the observed count. Strikeout marks the original value of 18, bold marks the correction to 21 and a superscript sets the density unit.",
    "Three plotmath expressions show a mean, the sample standard deviation and an integral for a distribution function. The document remains scalable in the SVG and PDF exports.",
    "The mean and its estimated standard error sit on the text baseline. A separate display line shows a normal-approximation interval using 1.96 standard errors.",
    "Compare each English label with its Chinese counterpart. The two drawings use the same counts, sector angles, category IDs and fill values.",
    "Arabic and Hebrew paragraphs contain Latin series IDs, digits, punctuation and an inline mean. A local colour change highlights a word inside each right-to-left run.",
    "Three labels describe monthly library use. The original code selects a separate installed face for each language so readers can inspect regional letterforms.",
    "Two sentences wrap in boxes of equal physical width. The original code sets the language of each paragraph so ICU can find line breaks without spaces.",
    "Compare the same observations and category shapes on two backgrounds. The theme controls the grid, text and margins, while the matching scale supplies the palette.")
  zh.text <- c(
    "列越宽，这种发色的人越多。同一列里，哪种眼睛颜色占得高，哪种就更常见。图块之间没有留白，每块的面积占比就是这组人占总人数的比例。",
    "把同一批 592 人依次按发色、眼睛颜色和性别划分。先沿边缘标签找到一个群体，再用图块面积比较人数。",
    "依次读出舱位、性别、年龄和生还状态。填色标示是否生还，图块面积表示人数。图块太小时，标签会自动隐藏。",
    "Pearson 残差比较每一种发色和眼睛颜色组合的观测人数与独立模型下的期望人数。正负号给出偏离方向，绝对值 2 和 4 是描述偏离程度的着色分界。",
    "固定随机种子，在行合计和列合计不变的条件下模拟 999 张列联表。每张表中最大的绝对残差用于校准整组单元格的着色分界。",
    "每个面板代表一个院系。可以在同一院系内比较女性与男性申请者的录取情况，同时看到院系之间的差异。",
    "看右上半边，可以比较两个变量的总体关系。看左下半边，可以判断按其余变量分组后，这两个变量是否仍有关联。",
    "100 次出行中，步行 24 次、骑车 36 次、乘火车 40 次。不同出行方式使用不同颜色，配色方案在各个图形中一致。",
    "圆心的 100 是总出行次数。每个扇区标出了这种出行方式占全部出行的百分比。",
    "第一个地点记录了 100 次出行，第二个地点有 20 次。每个圆分别计算自己的百分比，标签直接读取 after_stat(percent_label) 的统计结果。",
    "衬线字体突出观测频数，删除线标出原数值 18，粗体标出修正后的 21。密度单位以负二次方上标排印。",
    "三个 plotmath 表达式依次展示均值、样本标准差及以积分表示的分布函数。SVG 和 PDF 中的公式可以放大查看。",
    "均值与估计标准误沿正文基线排版。段落后单列公式，给出使用 1.96 倍标准误的正态近似区间。",
    "左图用英文，右图用中文。对照两图，类别名称换了语言，各扇区的大小和颜色都相同。",
    "阿拉伯语和希伯来语段落中穿插拉丁字母编号、数字、标点及行内均值公式。局部颜色用于突出从右向左排版的一个词。",
    "三个标签都描述图书馆的月度使用情况。代码分别选择本地的中文、日文和韩文字体，便于查看地区字形。",
    "两个文本框一样宽。指定泰语或老挝语后，即使词与词之间没有空格，ICU 也能按该语言的规则换行。",
    "两幅图使用相同的观测值和类别形状。主题控制网格线、文字和留白，配色标度则根据浅色或深色背景选择颜色。")
  groups <- c(rep(1L, 7), rep(2L, 3), rep(3L, 3), rep(4L, 4), 5L)
  tags <- c("mosaic", "pie-charts", "typography", "languages", "design")
  en.group <- c("Mosaic plots", "Pie and donut charts", "Typography and formulas", "Multilingual figures", "Themes and palettes")
  zh.group <- c("马赛克图", "饼图与环形图", "文字与数学排版", "多语言图形", "主题与配色")
  zh.lang <- c(rep("英语", 13), "英语、简体中文", "阿拉伯语、希伯来语、英语", "中文、日语、韩语、英语", "老挝语、泰语、英语", "英语")

  # Use one physical copy of every artifact for both language pages.
  files <- c(file.path("figures", paste(manifest$id, manifest$device, sep = ".")),
             file.path("code", paste0(charts, ".R")), "manifest.csv", "versions.txt", "session.txt")
  assets <- file.path(site, "gallery")
  for (d in c("figures", "code")) dir.create(file.path(assets, d), recursive = TRUE, showWarnings = FALSE)
  origin <- file.path(source.dir, files)
  dest <- file.path(assets, files)
  stopifnot(all(file.exists(origin)))
  copy <- !file.exists(dest) | unname(tools::md5sum(origin)) != unname(tools::md5sum(dest))
  if (any(copy)) stopifnot(all(file.copy(origin[copy], dest[copy], overwrite = TRUE)))
  original <- xml2::read_html(file.path(source.dir, "index.html"), encoding = "UTF-8", options = "NONET")
  esc <- function(x) as.character(htmltools::htmlEscape(x))
  ht <- function(...) paste0(..., collapse = "")
  a <- function(path, title) ht('<a href="', path, '"', if (endsWith(path, ".R")) " download", '>', esc(title), '</a>')
  feature.ids <- names(examples)
  charts <- c(charts, feature.ids)
  rows <- rbind(rows, release.rows[release.rows$device == "png", ])
  utils::write.csv(rbind(manifest, release.rows), file.path(assets, "manifest.csv"), row.names = FALSE)
  feature_text <- function(field, lang) vapply(examples, function(x) x[[field]][lang], "")
  en.title <- c(en.title, feature_text("title", 1L))
  zh.title <- c(zh.title, feature_text("title", 2L))
  en.text <- c(en.text, feature_text("description", 1L))
  zh.text <- c(zh.text, feature_text("description", 2L))
  groups <- c(groups, ifelse(vapply(examples, function(x) x$guide, "") == "composition", 6L, 7L))
  tags <- c(tags, "composition", "radar")
  en.group <- c(en.group, "Composition and alignment", "Radar charts")
  zh.group <- c(zh.group, "拼图与绘图区对齐", "雷达图")
  zh.lang <- c(zh.lang, rep("英语", length(feature.ids)))

  for (lang in c("en", "zh")) {
    zh <- lang == "zh"
    pick <- function(en, cn) if (zh) cn else en
    title <- pick("Gallery", "相册")
    copy.action <- paste(
      "const code = this.nextElementSibling.querySelector('code');",
      "const select = () => {const s = window.getSelection();",
      "s.selectAllChildren(code); this.textContent = this.dataset.selected;};",
      "if (navigator.clipboard && navigator.clipboard.writeText) {",
      "navigator.clipboard.writeText(code.textContent).then(() => {",
      "this.textContent = this.dataset.copied;}, select);",
      "} else {select();}"
    )
    copy.button <- ht('<button type="button" class="copy-code" data-copied="', pick("Copied", "已复制"),
      '" data-selected="', pick("Selected. Press Ctrl+C or ⌘C", "已选中，请按 Ctrl+C 或 ⌘C"), '" onclick="',
      htmltools::htmlEscape(copy.action, attribute = TRUE), '">', pick("Copy R code", "复制 R 代码"), '</button>')
    name <- pick(en.title, zh.title)
    text <- pick(en.text, zh.text)
    heading <- pick(en.group, zh.group)
    prefix <- if (zh) "../../gallery/" else ""
    target <- if (zh) "zh/gallery/index.html" else "gallery/index.html"
    categories <- c(pick("All", "全部"), heading)
    filters <- vapply(seq_along(categories), function(j) {
      id <- paste0("filter-", j - 1L)
      ht('<input type="radio" name="group" id="', id, '"', if (j == 1L) " checked",
         '><label for="', id, '">', categories[j], '</label>')
    }, "")
    thumbs <- vapply(seq_along(charts), function(i) {
      ht('<a class="thumb group-', groups[i], '" href="#', charts[i], '">',
         '<img loading="lazy" src="', prefix, 'figures/', charts[i], '.png" alt=""><span>',
         esc(name[i]), '</span><small>', esc(pick(rows$language[i], zh.lang[i])), '</small></a>')
    }, "")
    quick <- ht('<fieldset class="gallery-index" id="browse"><legend>',
                pick("Browse by topic", "按主题浏览"), '</legend>', ht(filters),
                '<div class="thumbs">', ht(thumbs), '</div></fieldset>')
    intro <- pick(sprintf("%d examples with R scripts and PNG, SVG and PDF downloads.", length(charts)),
                  sprintf("%d 个图例，均提供 R 脚本及 PNG、SVG 和 PDF 文件。", length(charts)))
    body <- ht('<header><h1>', title, '</h1><p>', intro, '</p></header>', quick)
    for (g in seq_along(tags)) {
      cards <- vapply(which(groups == g), function(i) {
        id <- charts[i]
        path <- paste0(prefix, "figures/", id, ".")
        script <- paste0(prefix, "code/", id, ".R")
        code <- paste(readLines(file.path(assets, "code", paste0(id, ".R")), encoding = "UTF-8"), collapse = "\n")
        if (id %in% feature.ids) {
          exports <- example_exports(id, examples[[id]])
          versions <- "release-versions.txt"
          guide <- a(paste0("../articles/", examples[[id]]$guide, ".html#", id),
                     pick("Read the guide", "阅读教程"))
        } else {
          original.code <- xml2::xml_find_first(original, sprintf("//article[@id='%s']/details[2]//code", id))
          stopifnot(!inherits(original.code, "xml_missing"))
          exports <- xml2::xml_text(original.code)
          versions <- "versions.txt"
          guide <- character()
        }
        caption <- paste0(pick(rows$language[i], zh.lang[i]), " · ", rows$font_families[i], " · ",
                          round(rows$width_in[i], 2), " × ", round(rows$height_in[i], 2), pick(" inches", " 英寸"))
        links <- c(a(paste0(path, "png"), "PNG"), a(paste0(path, "svg"), "SVG"), a(paste0(path, "pdf"), "PDF"),
                   a(script, pick("Download R script", "下载 R 脚本")),
                   a(paste0(prefix, versions), pick("Software versions", "软件版本")), guide)
        ht('<article class="gallery-example" id="', id, '"><h3>', esc(name[i]), '</h3><p>', esc(text[i]), '</p>',
           '<a href="', path, 'png"><img loading="lazy" style="display:block;max-width:100%;height:auto" width="',
           round(144 * rows$width_in[i]), '" height="', round(144 * rows$height_in[i]),
           '" src="', path, 'png" alt="', htmltools::htmlEscape(text[i], attribute = TRUE), '"></a>',
           '<p class="gallery-meta">', esc(caption), ' · ',
           esc(paste(unique(sub('^library\\(([^)]+)\\).*', '\\1',
             grep('^library\\(', strsplit(code, "\\n")[[1]], value = TRUE))), collapse = ", ")), '</p><p class="gallery-downloads">', paste(links, collapse = " · "), '</p>',
           '<a class="back" href="#browse">↑ ', pick("Back to examples", "返回图例目录"), '</a>',
           '<details><summary>', pick("View R code", "查看 R 代码"), '</summary>', copy.button,
           '<pre><code>', esc(code), '</code></pre></details>',
           '<details><summary>', pick("Reproduce all three exports", "查看三种格式的导出代码"),
           '</summary><pre><code>', esc(exports), '</code></pre></details></article>')
      }, "")
      body <- ht(body, '<section class="gallery-section" id="', tags[g], '"><h2>', heading[g], '</h2>', ht(cards), '</section>')
    }
    write_shell(site, target, lang, title, body, active = "gallery")
  }
  invisible(site)
}
