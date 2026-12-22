installation_section <- function(lang) {
  zh <- lang == "zh"
  pick <- function(en, cn) if (zh) cn else en
  version <- site_version()
  archive <- archive_name()
  command <- archive_install()
  if (candidate) {
    path <- paste0(pick("", "../"), "downloads/", archive)
    return(paste0('<div class="section level2"><h2 id="installation">', pick("Installation", "安装"),
      '</h2><p>', paste("ggforma", version), ' ',
      pick("is a local candidate. The layout reports in these guides require this build and R 4.3.0 or later. The public release may have different functions.",
           "为本地候选版。要使用本站介绍的布局报告，请安装此版本，并使用 R 4.3.0 或更高版本。已发布的版本可能缺少部分功能。"),
      '</p><p><a href="', path, '">', pick("Download the checked source package", "下载已通过检查的源码包"),
      '</a>', pick(". With the dependencies installed, run this command in the download folder.",
                    "。安装好依赖包后，在下载目录中运行下面的代码。"),
      '</p><pre><code>', html_escape(command), '\npackageVersion("ggforma")</code></pre><p>',
      '<a href="https://github.com/shanlong-who/ggforma/releases/latest">',
      pick("Latest public GitHub release", "查看已发布的 GitHub 版本"), '</a></p></div>'))
  }
  paste0('<div class="section level2"><h2 id="installation">', pick("Installation", "安装"),
    '</h2><p>', pick("Use R 4.3.0 or later. Choose one version.",
                     "需要 R 4.3.0 或更高版本。请选择一个版本安装。"),
    '</p><h3 id="cran-install"><a href="', cran_url(), '">', cran_label(), '</a></h3><p>',
    pick("Start here for mosaic, pie and donut charts, themes, translations and mathematical annotations.",
         "如需绘制马赛克图、饼图和环形图，设置主题、翻译标签或添加数学公式，可直接从 CRAN 安装。"),
    '</p><pre><code>install.packages("ggforma")</code></pre>',
    '<h3 id="github-install"><a href="', release_url(), '">GitHub ', version, '</a></h3><p>',
    pick("This site covers the GitHub release. Use it for radar charts, cross-system alignment, layout reports and checked exports. On macOS, choose this version for date labels to avoid a crash on Apple silicon.",
         "本站文档对应 GitHub 版。要绘制雷达图、跨系统对齐绘图区、查看布局报告或在导出前检查图形，请安装此版本。在 macOS 上使用日期标签时也推荐此版本，可避免 Apple 芯片机型上的日期格式化崩溃。"),
    '</p><pre><code>', html_escape(paste(source_install(), collapse = "\n")), '</code></pre><p>',
    pick("For the Base R, lattice, PNG and SVG examples, install these optional packages.",
         "如需运行 Base R、lattice 拼图和 PNG、SVG 导出示例，请安装以下可选依赖包。"),
    '</p><pre><code>', example_install(), '</code></pre><h3>',
    pick("Alternative installation from source", "也可从源码包安装"), ' · GitHub ', version, '</h3><p>',
    pick("For the prebuilt vignettes, download ", "如需随包附带的完整教程，请下载 "),
    '<a href="', asset_url(archive), '">', archive, '</a>',
    pick(" and compare its SHA-256 with ", "，并将文件的 SHA-256 与 "),
    '<a href="', asset_url("SHA256SUMS.txt"), '">SHA256SUMS.txt</a>',
    pick(". With the dependencies installed, run this in the download directory.",
         " 中的值核对。安装好依赖包后，在下载目录中运行以下命令。"),
    '</p><pre><code>', html_escape(command), '</code></pre></div>')
}

update_english_support <- function(site) {
  path <- file.path(site, "technical.html")
  page <- xml2::read_html(path, encoding = "UTF-8", options = "NONET")
  old <- xml2::xml_find_first(page, "//h2[@id='installation']/parent::div")
  stopifnot(!inherits(old, "xml_missing"))
  new <- xml2::read_html(installation_section("en"), encoding = "UTF-8")
  xml2::xml_replace(old, xml2::xml_find_first(new, "//body/div"))
  for (img in xml2::xml_find_all(page, "//img[starts-with(@src,'reference/figures/')]")) {
    link_plot(img)
  }
  text <- as.character(page)
  writeLines(enc2utf8(text), path, useBytes = TRUE)

  path <- file.path(site, "news/index.html")
  page <- xml2::read_html(path, encoding = "UTF-8", options = "NONET")
  heading <- xml2::xml_find_first(page, "//h2[contains(@class, 'pkg-version')]")
  if (inherits(heading, "xml_missing") || !grepl(site_version(), xml_text(heading), fixed = TRUE)) {
    stop("Rebuild the English changelog for ggforma ", site_version(), ".", call. = FALSE)
  }
  destination <- "../technical.html#installation"
  label <- if (candidate) "Install the local candidate" else paste("Install ggforma", site_version())
  links <- paste0('<p class="release-links"><a href="', destination, '">', label,
                  '</a> · <a href="../reference/forma_format.html">',
                  'Format date labels</a></p>')
  old <- xml_find_first(page, "//p[@class='release-links']")
  if (!inherits(old, "xml_missing")) xml_remove(old)
  xml_add_sibling(heading, xml_find_first(read_html(links), "//body/p"), .where = "after")
  writeLines(enc2utf8(as.character(page)), path, useBytes = TRUE)

  path <- file.path(site, "authors.html")
  text <- readLines(path, encoding = "UTF-8", warn = FALSE)
  text <- gsub("R package version [[:digit:].]+[[:digit:]]",
               paste("R package version", site_version()), text)
  writeLines(enc2utf8(text), path, useBytes = TRUE)
}

# Translate navigation, supporting material and the reviewed writing-system matrix.
build_support_pages <- function(site) {
  update_english_support(site)
  rows <- readLines("LANGUAGE_SUPPORT.md", encoding = "UTF-8")
  rows <- head(rows[startsWith(rows, "|")], 18)
  stopifnot(length(rows) == 18L, grepl("Mongolian", tail(rows, 1L)))
  for (lang in c("en", "zh")) {
    zh <- lang == "zh"
    pick <- function(en, cn) if (zh) cn else en
    root <- pick("", "../")
    doc <- xml2::read_html(commonmark::markdown_html(paste(rows, collapse = "\n"), extensions = "table"))
    table <- xml2::xml_find_first(doc, "//table")
    if (zh) {
      headers <- c("文字系统 / 样例", "字符显示", "实际字体覆盖", "字体回退", "塑形", "双向文字", "换行",
                   "富文本", "行内公式", "PNG / SVG / PDF", "母语审核")
      scripts <- c("英语（拉丁字母）", "越南语（拉丁字母）", "简体中文", "繁体中文", "日语", "韩语",
                   "阿拉伯语", "希伯来语", "印地语（天城文）", "泰语", "老挝语", "高棉语", "缅甸语",
                   "俄语（西里尔字母）", "希腊语", "传统蒙古文（竖排）")
      heads <- xml_find_all(table, ".//th")
      first <- xml_find_all(table, ".//tbody/tr/td[1]")
      stopifnot(length(heads) == length(headers), length(first) == length(scripts))
      xml_text(heads) <- headers
      xml_text(first) <- scripts
      for (cell in xml_find_all(table, ".//td[text()='No']")) xml_text(cell) <- "不支持"
    }
    title <- pick("Language support", "文字系统与语言支持")
    xml_attr(table, "class") <- "language-table"
    xml_attr(table, "tabindex") <- "0"
    xml_attr(table, "aria-label") <- title
    body <- paste0('<h1>', title, '</h1><p>',
      pick("These tests cover specific Windows fonts and short samples on R 4.6.2. V indicates verified for the sample, P partial evidence and U unverified. A dash means the feature was outside the sample. Fluent-reader review is pending for every row.",
        "我们在 Windows 上用 R 4.6.2 测试了下表中的短句和字体。V 表示样例通过，P 表示只验证了一部分，U 表示尚未验证，横线表示该样例未涉及这一项。这些样例都还没有经过母语读者校读。"),
      '</p><p class="table-hint">', pick("Scroll the table sideways to compare columns.", "左右滑动表格可查看更多列。"),
      '</p>', as.character(table), '<h2>', pick("Reading the evidence", "怎样理解这些结果"), '</h2><p>',
      pick("Font fallback, joining, bidirectional order and line breaking are tested separately. For CJK text, choose a regional font and inspect the final export. The five-language terminology dictionary and the ability to draw a writing system have different coverage. The package does not lay out vertical Mongolian.",
           "字体回退、连写、双向顺序和换行分别验证。中日韩文出版物还需选择适合地区的字体，检查最终导出文件。内置术语字典包含五种语言；绘图能呈现哪些文字则取决于本地字体和设备。当前不支持传统蒙古文竖排。"),
      '</p><p><a href="articles/multilingual.html">', pick("Multilingual tutorial", "多语言绘图教程"),
      '</a> · <a href="gallery/index.html#bidi">', pick("Bidirectional example", "双向文字样例"), '</a></p><p>',
      '<a href="', root, 'language-evidence/script-measurements.csv">', pick("Measurements", "测量记录"), '</a> · <a href="',
      root, 'language-evidence/fallback.csv">', pick("Fallback records", "字体回退记录"), '</a> · <a href="',
      root, 'language-evidence/device-regions.csv">', pick("Device records", "设备记录"), '</a> · <a href="',
      root, 'language-evidence/language-sheet-1.png">', pick("Sample sheet 1", "样张一"), '</a> · <a href="',
      root, 'language-evidence/language-sheet-2.png">', pick("Sample sheet 2", "样张二"), '</a></p>')
    write_shell(site, pick("languages.html", "zh/languages.html"), lang, title, body, "languages")
  }
  body <- paste0('<h1>在 R 中使用 ggforma</h1><p>用 ggforma 可以画马赛克图、饼图和雷达图，也可以对齐不同绘图系统的绘图区，给图形加上富文本和数学公式。',
    '做中英文两版时，只需换掉标签，人数、比例和配色都能沿用。</p>', installation_section("zh"),
    '<h2>画第一张图</h2><pre><code>library(ggforma)\neyes &lt;- marginSums(HairEyeColor, c("Hair", "Eye"))\n',
    'ggmosaic(eyes, shade = "hcl", cuts = c(2, 4), labeling = "border", label = NULL)</code></pre>',
    '<p>如果发色与眼睛颜色无关，各种组合应该有多少人？图块面积表示实际人数，颜色表示这个人数比模型预期的多还是少。</p>',
    '<ul><li><a href="articles/ggforma.html">入门与基本用法</a></li><li><a href="articles/typography.html">文字与行内公式</a></li>',
    '<li><a href="articles/multilingual.html">翻译字典与本地字体</a></li><li><a href="articles/devices.html">导出 PNG、SVG 与 PDF</a></li>',
    '<li><a href="articles/composition.html">拼图与绘图区对齐</a></li>',
    '<li><a href="articles/composition.html#checked-export">检查布局并导出</a></li>',
    '<li><a href="articles/radar-plots.html">画雷达图</a></li>',
    '<li><a href="reference/index.html">按用途查找函数</a></li></ul>')
  write_shell(site, "zh/technical.html", "zh", "技术概览", body)
  write_shell(site, "zh/news/index.html", "zh", "版本动态", paste0('<h1>版本动态</h1><h2>ggforma ', site_version(),
    if (candidate) " 本地候选版", '</h2>',
    '<p><a href="', "../technical.html#installation", '">',
    if (candidate) "安装本地候选版" else paste("安装 ggforma", site_version()),
    '</a> · <a href="../reference/forma_format.html">日期格式化</a></p>',
    '<p>在 macOS 上，forma_format() 直接使用系统提供的日期格式化功能，避免预先调用 ICU 日期函数时导致 R 意外退出。其他平台仍使用 stringi。</p>',
    '<h2>ggforma 0.3.0</h2><p><a href="../articles/composition.html#checked-export">检查布局并导出</a></p>',
    '<ul><li>用 <a href="../reference/forma_layout.html">forma_layout()</a> 查看对齐前后的位置，或查看最终页面上各个绘图区的边界和尺寸。</li>',
    '<li><a href="../reference/save_forma.html">check_forma() 和 save_forma()</a> 支持 details = TRUE，可生成包含图形设备、求解结果和诊断信息的报告。绘制失败时可查看已完成部分的测量结果。</li>',
    '<li>检查绘图区是否能放入指定区域。遇到旧版布局对象时，建议用原始图形重新生成方案。</li></ul>',
    '<h2>ggforma 0.2.3 开发版</h2><ul>',
    '<li>用 check_forma() 试画最终尺寸，用 save_forma() 保存。只有在绘制成功且设备正常关闭后，才会将文件移到目标位置。</li>',
    '<li>未能画完整张图时发出警告。若固定区域太小，会给出所需尺寸和可用尺寸。</li></ul>',
    '<h2>ggforma 0.2.2</h2>',
    '<ul><li>ggplus() 可用 nrow 指定行数，用 gap 按毫米设定行间和列间留白。</li>',
    '<li>单面板雷达图可与 Base R 或 Lattice 散点图并排，保持圆形并对齐绘图区。</li></ul>',
    '<p><a href="../articles/composition.html">查看拼图教程</a> · <a href="',
    'https://github.com/shanlong-who/ggforma/releases/tag/v0.2.2">查看 GitHub 发布说明</a></p><h2>ggforma 0.2.1</h2>',
    '<ul><li>用 ggplus() 对齐不同绘图系统的绘图区，预览时随窗口调整，导出时只需指定整张图的宽高。</li>',
    '<li>对齐 Base R 图形时默认收紧边距，保留显式 par() 设置。绘图区太小时会给出提示。</li></ul>',
    '<p><a href="../articles/composition.html">查看 2×2 拼图示例</a></p><h2>ggforma 0.2.0</h2>',
    '<ul><li>可拼接和对齐 Base R、Lattice 与 ggplot2 图形，并添加带公式的标题、编号和图注。</li>',
    '<li>新增雷达图，支持长表、宽表、逐轴量程、分面、目标值和参考范围。</li></ul>',
    '<p><a href="https://github.com/shanlong-who/ggforma/releases/tag/v0.2.0">查看 GitHub 发布说明</a></p><h2>ggforma 0.1.0</h2>',
    '<ul><li>用马赛克图比较多个分类变量，也可以分组作图或逐对比较。用饼图和环形图展示各类所占的比例。</li>',
    '<li>在标题、图例和标注中使用富文本，也可以把公式放进正文。</li>',
    '<li>用自己的翻译词典切换标签，按地区习惯显示数字和日期。可选择报告或期刊配色，也能检查导出时实际使用的字体。</li>',
    '<li>网站提供七篇教程，相册中的每幅图都附有 R 代码。</li></ul>'))
  write_shell(site, "zh/authors.html", "zh", "作者与引用", paste0('<h1>作者与引用</h1><p>作者与维护者：Shanlong Ding。</p>',
    '<p><a href="https://orcid.org/0000-0001-9048-6670">ORCID 0000-0001-9048-6670</a></p><h2>引用方式</h2>',
    '<p lang="en">Ding S (2026). <em>ggforma: Professional Graphics and Typography for ggplot2.</em> R package version ', site_version(), '.</p>',
    '<pre><code>citation("ggforma")</code></pre>'))
  write_shell(site, "zh/LICENSE-text.html", "zh", "许可证", paste0('<h1>许可证</h1><p>ggforma 的 R 实现使用 MIT 许可证。',
    '版权持有人为 Shanlong Ding，年份为 2026。包内部分 Unicode CLDR 数据适用 Unicode License v3。</p>',
    '<p>安装后可读取随包分发的原文。</p><pre><code>file.show(system.file("COPYRIGHTS", package = "ggforma"))\n',
    'file.show(system.file("UNICODE-LICENSE", package = "ggforma"))</code></pre>'))
  write_shell(site, "zh/404.html", "zh", "页面未找到", '<h1>页面未找到</h1><p>可以返回<a href="index.html">首页</a>，或从<a href="articles/index.html">教程目录</a>继续浏览。</p>')
}
