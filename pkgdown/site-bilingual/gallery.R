# Build from the repository root. Both languages share the reviewed images and R scripts.
build_gallery <- function(site) {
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
    "每列的宽度表示一种发色所占的比例。在同一列内，可以沿高度比较不同眼睛颜色的构成。本图的图块间距为零，因此每块面积等于该组合在整张表中所占的比例。",
    "把同一批 592 人依次按发色、眼睛颜色和性别划分。先沿边缘标签找到一个群体，再用图块面积比较人数。",
    "依次读出舱位、性别、年龄和生还状态。填色标示是否生还，图块面积表示人数。可显示的细小标签取决于实际绘图尺寸。",
    "Pearson 残差比较每一种发色和眼睛颜色组合的观测人数与独立模型下的期望人数。正负号给出偏离方向，绝对值 2 和 4 是描述偏离程度的着色分界。",
    "固定随机种子，在行合计和列合计不变的条件下模拟 999 张列联表。每张表中最大的绝对残差用于校准整组单元格的着色分界。",
    "每个面板代表一个院系。可以在同一院系内比较女性与男性申请者的录取情况，同时看到院系之间的差异。",
    "上三角考察各对变量的边际关系，下三角考察给定其余变量后的条件独立性。读图时要根据所在三角形选择相应的假设。",
    "100 次出行中，步行占 24 次、骑车占 36 次、乘火车占 40 次。不同出行方式使用不同颜色，配色方案在各个图形中一致。",
    "三个扇区均以 100 次出行为分母。读者可以从环中央读出总数，同时在扇区中查看各类别的百分比。",
    "第一个地点记录了 100 次出行，第二个地点有 20 次。每个圆分别计算自己的百分比，标签直接读取 after_stat(percent_label) 的统计结果。",
    "衬线字体突出观测频数，删除线标出原数值 18，粗体标出修正后的 21。密度单位以负二次方上标排印。",
    "三个 plotmath 表达式依次展示均值、样本标准差及以积分表示的分布函数。SVG 和 PDF 中的公式可以放大查看。",
    "均值与估计标准误沿正文基线排版。段落后单列公式，给出使用 1.96 倍标准误的正态近似区间。",
    "逐一比较中文和英文标签。两幅图采用相同的频数、扇区角度、分类标识和填色。",
    "阿拉伯语和希伯来语段落中穿插拉丁字母编号、数字、标点及行内均值公式。局部颜色用于突出从右向左排版的一个词。",
    "三个标签都描述图书馆的月度使用情况。代码分别选择本地的中文、日文和韩文字体，便于查看地区字形。",
    "两个句子使用相同的文字框宽度。代码为每段指定语言，使 ICU 能够在没有空格的文本中确定换行位置。",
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
  a <- function(path, title) ht('<a href="', path, '">', esc(title), '</a>')

  for (lang in c("en", "zh")) {
    zh <- lang == "zh"
    pick <- function(en, cn) if (zh) cn else en
    title <- pick("Gallery", "相册")
    name <- pick(en.title, zh.title)
    text <- pick(en.text, zh.text)
    heading <- pick(en.group, zh.group)
    prefix <- if (zh) "../../gallery/" else ""
    target <- if (zh) "zh/gallery/index.html" else "gallery/index.html"
    contents <- vapply(seq_along(tags), function(g) a(paste0("#", tags[g]), heading[g]), "")
    intro <- pick("Explore 18 figures. Each example includes the R script and its PNG, SVG and PDF outputs. PNG was drawn with ragg at 144 dpi. SVG and PDF were drawn with Cairo. The figures use local fonts. Plotmath also uses the graphics device’s symbol font.",
                  "这里收录了 18 个可复现的示例。每幅图均提供 R 脚本及 PNG、SVG 和 PDF 文件。PNG 由 ragg 以 144 dpi 绘制，SVG 和 PDF 使用 Cairo。示例使用本地字体，plotmath 公式还会使用图形设备的符号字体。")
    body <- ht('<header><h1>', title, '</h1><p>', intro, '</p></header>',
               '<nav class="gallery-index" aria-label="', pick("Gallery sections", "相册分类"), '">',
               paste(contents, collapse = " · "), '</nav>')
    for (g in seq_along(tags)) {
      cards <- vapply(which(groups == g), function(i) {
        id <- charts[i]
        path <- paste0(prefix, "figures/", id, ".")
        script <- paste0(prefix, "code/", id, ".R")
        code <- paste(readLines(file.path(source.dir, "code", paste0(id, ".R")), encoding = "UTF-8"), collapse = "\n")
        exports <- xml2::xml_find_first(original, sprintf("//article[@id='%s']/details[2]//code", id))
        stopifnot(!inherits(exports, "xml_missing"))
        caption <- paste0(pick(rows$language[i], zh.lang[i]), " · ", rows$font_families[i], " · ",
                          rows$width_in[i], " × ", rows$height_in[i], pick(" inches", " 英寸"))
        links <- c(a(paste0(path, "png"), "PNG"), a(paste0(path, "svg"), "SVG"), a(paste0(path, "pdf"), "PDF"),
                   a(script, pick("Download R script", "下载 R 脚本")), a(paste0(prefix, "versions.txt"), pick("Software versions", "软件版本")))
        ht('<article class="gallery-example" id="', id, '"><h3>', esc(name[i]), '</h3><p>', esc(text[i]), '</p>',
           '<a href="', path, 'png"><img loading="lazy" style="display:block;max-width:100%;height:auto" width="',
           round(144 * rows$width_in[i]), '" height="', round(144 * rows$height_in[i]),
           '" src="', path, 'png" alt="', htmltools::htmlEscape(text[i], attribute = TRUE), '"></a>',
           '<p class="gallery-meta">', esc(caption), '</p><p class="gallery-downloads">', paste(links, collapse = " · "), '</p>',
           '<details><summary>', pick("View R code", "查看 R 代码"), '</summary><pre><code>', esc(code), '</code></pre></details>',
           '<details><summary>', pick("Reproduce all three exports", "复现三种格式的输出"),
           '</summary><pre><code>', esc(xml2::xml_text(exports)), '</code></pre></details></article>')
      }, "")
      body <- ht(body, '<section class="gallery-section" id="', tags[g], '"><h2>', heading[g], '</h2>', ht(cards), '</section>')
    }
    write_shell(site, target, lang, title, body, active = "gallery")
  }
  invisible(site)
}
