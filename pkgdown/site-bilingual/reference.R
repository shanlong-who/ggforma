# Chinese editorial descriptions for the topics in the English reference.
# Signatures, argument names and example code are read from the built pkgdown pages.
build_reference_zh <- function(site) {
  group <- c("马赛克图", "饼图与环形图", "文字与数学排版", "语言与字典", "视觉设计与诊断", "软件包", "拼图", "雷达图")
  topic <- function(group, title, purpose, use, value) {
    list(group = group, title = title, purpose = purpose, use = use, value = value)
  }
  topics <- list(
    ggradar = topic(8, "画雷达图比较多项指标",
      "沿各条轴展示不同组的指标值，可在各分面之间比较同一项指标。",
      "长表用 axis 和 value，宽表用 vars。需要不同单位时，用 limits 表分别设置各轴的上下限。reference 和 intervals 可加目标值与参考范围。",
      "返回标准 ggplot，可以继续添加标题、图层和主题。"),
    geom_radar = topic(8, "在已有图形中添加雷达轮廓",
      "给现有 ggplot 添加雷达图的线段、可选填色和数据点。",
      "将轴标识与数值映射到图层。同一幅图的网格、轮廓和标签应共用 radar_spec() 生成的设置。",
      "返回 ggplot2 图层。stat_radar() 可单独计算图形位置。"),
    geom_radar_band = topic(8, "在雷达图上标出范围",
      "用色带展示相邻指标的上下限。",
      "映射各轴的 lower 和 upper，采用与观测值相同的量程。区间描述各项指标的范围，不代表一个联合置信区域。",
      "返回可与雷达轮廓和网格叠加的 ggplot2 图层。"),
    geom_radar_grid = topic(8, "添加雷达图网格和标签",
      "绘制同心参照线、各轴及刻度标签。",
      "传入与数据图层相同的 radar_spec() 设置。可选择圆形或多边形网格。用 geom_radar_label() 给观测点标原始数值。",
      "返回可直接添加到 ggplot 的图层或图层列表。"),
    radar_spec = topic(8, "为雷达图设置量程和轴顺序",
      "让多个雷达图层采用同一组轴、顺序和量程。",
      "同单位可直接给统一的上下限。单位不同时用 axis、lower、upper 表逐轴设置，也可以指定各轴的刻度。",
      "返回供雷达图层使用的设置对象。"),
    annotation_forma = topic(7, "给整张拼图加标题、编号和脚注",
      "可在同一张拼图中使用中英文总标题、数学公式和带格式的脚注。",
      "先完成排版，再用 + 加到整张拼图上。选 format = 'mixed' 后可在美元符号内写 plotmath。用 tag_levels = 'A' 生成字母编号。",
      "返回可加到拼图上的 patchwork 注释对象。"),
    align_forma = topic(7, "对齐实际绘图区",
      "按毫米测量并对齐 Base R、Lattice 和 ggplot2 的单个绘图区。",
      "输入原图。上下排列选 axis = 'x'，左右并排选 axis = 'y'。slot 指定每个子图的宽和高。导出时采用同一图形设备，并为每张图留足空间。",
      "返回可用 +、| 和 / 组合的图块，以及对齐前后的边界坐标。"),
    forma_layout = topic(7, "查看绘图区的位置和尺寸",
      "读取对齐方案或详细绘制报告，不会重新绘图。坐标以毫米为单位。",
      "给 align_forma() 的结果指定 stage = 'original' 或 'planned'，查看相对各个子图左下角的边界。给 check_forma() 或 save_forma() 的详细报告指定 stage = 'rendered'，查看相对页面左下角的位置。",
      "返回数据框。同一张图每次出现都单独占一行。用 occurrence_id 在同一份报告中关联设备和求解结果。未由 ggforma 管理的图形可以不占行。"),
    save_forma = topic(7, "按最终尺寸检查和保存拼图",
      "check_forma() 试画后不保留文件。save_forma() 导出时会自行检查，无需预先调用 check_forma()。",
      "宽高用毫米表示。测量和导出时请保持设备和分辨率一致。默认保留已有文件。需要替换时明确写 overwrite = TRUE。试画或保存时加 details = TRUE，可查看绘图区位置、设备和诊断信息。",
      "默认隐式返回 TRUE 或保存路径。详细模式返回布局报告。若绘制失败，捕获错误后可查看其 report 字段中的诊断信息。"),
    ggplus = topic(7, "拼图并自动对齐绘图区",
      "在同一张拼图中排放 Base R、Lattice 和 ggplot2 图形，预览和导出可以使用同一个对象。",
      "用 nrow 指定行数，或用 ncol 指定列数。gap 以毫米为单位，可分别设列间和行间留白。选 align = 'panel' 后，同一行对齐绘图区的上下边缘，同一列对齐左右边缘。一行两张单面板图时，也可以把固定宽高比的雷达图与普通图对齐。",
      "返回可用 +、| 和 / 参与外层排版的图形。各子图的主题、坐标轴和标签可在拼图前设置。"),
    as_forma = topic(7, "把不同系统的图放进同一张拼图",
      "将 Base、Lattice 或 Grid 图形转换为 patchwork 可以排版的图块。",
      "Base 图可用 ~plot(x, y) 这样的公式传入，需要 gridGraphics。Lattice 图直接传入 trellis 对象。用 | 左右并排，用 / 上下排列。",
      "返回可参与 patchwork 排版的图形。传入 ggplot 或 patchwork 时，直接返回原对象。"),
    ggassemble = topic(7, "按行列组合图形",
      "一次传入多种图形，也可以传入一个图形列表。",
      "用 ncol 指定列数，或用 design 指定排版区域。不同图形各自保留原有坐标轴和样式。",
      "返回 patchwork 对象，可以继续添加总标题或调整布局。"),
    ggmosaic = topic(1, "绘制多维马赛克图",
      "把多个分类变量的组合画成矩形，可用面积展示频数，用颜色观察哪些组合偏离统计模型。",
      "可以直接传入列联表。使用数据框时，指定要比较的分类变量；如果数据已汇总，再指定频数列。按条件分面时，每个面板独立计算。残差颜色的分界用于描述偏离程度。",
      "返回标准 ggplot 图形，可继续添加标题、主题或图层。首个图层的数据含观测频数、期望频数、残差和矩形边界。"),
    mosaic_layout = topic(1, "获取马赛克图的布局与统计量",
      "想知道某个图块代表多少人、模型预期有多少人，可以用这个函数取出数据和图块坐标。",
      "用命名的多维频数表设置方向、层间距和模型。间距为零时，矩形面积等于所选频数的占比。零期望单元的残差记为缺失。",
      "返回列表。cells 保存单元格，nodes 保存分割层级，diagnostics 记录可计算的拟合诊断。"),
    mosaic_max_test = topic(1, "用模拟校准马赛克图的残差着色",
      "对二维列联表固定边际频数，在独立性假设下模拟最大绝对 Pearson 残差，也可按指定维度分层。",
      "先调用 set.seed() 以便复现。用同一份列联表、模型和条件维度，把结果交给 ggmosaic() 的 shade 参数。",
      "返回模拟次数、最大残差的模拟分布、临界值和全局 Monte Carlo p 值。重复绘图直接使用已保存的模拟结果。"),
    ggmosaic_pairs = topic(1, "比较多个分类变量的两两关系",
      "把分类变量排在矩阵的行列上，一次比较多个变量组合。对角线显示边际分布或变量名。",
      "用 upper 和 lower 分别指定两侧采用的独立性假设。每个非对角面板单独拟合，所有面板共用一套残差色阶。",
      "返回标准 ggplot；图形数据包含各面板的频数、期望值、残差、矩形边界和原始分类标识。"),
    geom_mosaic = topic(1, "把马赛克布局添加为图层",
      "geom_mosaic() 绘制矩形，stat_mosaic() 为每个面板计算一份完整的列联表。",
      "把分类和频数映射给图层；用 after_stat(residual) 读取模型残差。呈现面积时使用线性笛卡尔坐标。层级标签和零值标记可用 ggmosaic()。",
      "返回 ggplot2 图层，提供 observed、expected、residual、proportion、矩形坐标及原始分类键。"),
    ggpie = topic(2, "绘制饼图或环形图",
      "比较各类别占总量的比例。可以直接用每行一条的观测，也可以提供已经汇总的权重。",
      "指定分类列，汇总表再提供非负权重列。用 hole 调整圆心留白，用 label_position 把标签放在扇区内或圆环外。每个分面单独计算总量。",
      "返回标准 ggplot，默认使用等比例坐标。图例和标签的翻译在统计汇总之后进行。"),
    geom_pie = topic(2, "在同一面板绘制一个或多个饼图",
      "geom_pie() 绘制扇区，stat_pie() 在每个面板内按饼图标识或圆心计算各自的比例和角度。",
      "把类别映射给 slice，汇总数据映射 weight。x0、y0 指定圆心，r 和 r0 控制外、内半径；添加 coord_fixed() 得到圆形。",
      "返回 ggplot2 图层。可通过 after_stat() 使用 count、total、prop、扇区起止角和标签位置等计算结果。"),
    geom_pie_label = topic(2, "标注扇区或圆心",
      "对扇区显示比例，也能在环形图的圆心标示总量。与扇区图层共用统计计算。",
      "为两个图层传入相同的类别、圆心、半径及角度设置。可用回调为每个圆心生成一条文字。",
      "返回 ggplot2 图层。圆心行提供位置、总量及其显示文字，扇区行还包括比例和角度。"),
    markup_grob = topic(3, "绘制富文本与行内公式",
      "在 grid 画布上绘制带样式的文本段落，支持指定范围内的 Markdown 和行内 HTML 样式。",
      "用 width 指定换行宽度，family 选择本地字体。显式设置 format = \"mixed\" 后可在正文中用美元符号包围公式。用 grid.draw() 绘制。",
      "返回 grid 图形对象，可查询宽高。尺寸包含内边距及旋转的影响。"),
    formula_grob = topic(3, "绘制基础数学公式",
      "用 R 的 plotmath 绘制希腊字母、上下标、分式、根号、求和、积分、极限及常用统计表达式。",
      "传入支持范围内的公式，例如 frac(a, b) 的字符串形式。正文夹公式可用 markup_grob() 的 mixed 模式。矩阵、分段或对齐公式超出当前语法。",
      "返回包含 plotmath 表达式的 grid 文本对象，可放入已有的 grid 布局。"),
    geom_markup = topic(3, "在绘图区添加文字、标签框和公式",
      "把每条观测的文字或公式显示在给定坐标，也可以在固定位置加入一条注释。",
      "为数据图层映射 x、y、label。geom_markup_label() 提供带内边距的标签框；固定注释可用 annotate_markup() 或 annotate_formula()。图层文字大小以毫米计。",
      "返回 ggplot2 图层。阅读方向作用于文字段落，数值坐标仍遵循原图的坐标系。"),
    element_markup = topic(3, "设置标题、坐标轴和图例文字",
      "让普通 ggplot2 图中的标题、刻度、图例或分面条显示富文本和数学公式。",
      "在 theme() 中把相应槽位设为 element_markup() 或 element_formula()。各个标签分别测量，字体属性和边距可继承主题设置。",
      "返回 ggplot2 文本主题元素；坐标轴文字的显示方式不会改变刻度的数值位置。"),
    locale_info = topic(4, "设置图形的语言和地区格式",
      "分别选择显示语言、数字和百分比格式、日期格式，以及换行与阅读方向。",
      "使用 BCP 47 标签，例如 zh-Hans、de-DE、en-GB。可让中文标题同时配用德式数字和英式日期，设置只对当前图表生效。",
      "返回包含已解析语言、文字系统、地区、数字和日期资源、字体请求及段落方向的列表。"),
    locale_forma = topic(4, "切换图表显示语言",
      "给已有图形添加语言组件，翻译已登记的标签、分类及 ggforma 管理的分面文字。",
      "使用 p + locale_forma(...)，按需提供自定义字典。对象保留原始分类键、颜色映射、统计结果和坐标。作者自行设置的标度及分面标签保持其原有设置。",
      "返回可加入 ggplot2 图形的组件。添加组件后仍然得到标准 ggplot。"),
    forma_dictionary = topic(4, "整理可复用的翻译字典",
      "按使用语境、稳定标识和语言组织译文，保留来源和审核状态。",
      "可使用命名字符向量或数据框。数据框中的 variable（也可输入 context）区分语境。不同标识允许使用相同的译名。",
      "返回含 variable、id、lang、label、source 和 review_status 的数据框。"),
    forma_translate = topic(4, "按语境查找译文",
      "在用户字典及内置字典中查找一个完整标识的译文。公式、标记文本及代码可作为受保护的内容。",
      "指定语言和语境，精确的语言标签先于父标签。同一语言和键下，用户提供的译文优先。需要追查匹配来源时可开启诊断。",
      "返回与输入对应的字符向量、原受保护对象或诊断表，可区分精确匹配、回退、缺失及受保护等状态。"),
    forma_labels = topic(4, "为分类标识生成显示文字",
      "为给定变量的一组稳定标识选择显示名称，保留原来的类别和次序。",
      "把标签交给图例或文字层。数据连接、排序及填色继续使用原标识。语言未设置或缺少译文时，保留来源文字。",
      "返回与输入等长、顺序相同的字符向量；重复译名仍对应独立的类别。"),
    forma_format = topic(4, "按地区习惯显示数字、百分比和日期",
      "让千位分隔符、小数点、百分号位置、数字字符和日期显示符合所选地区的习惯。",
      "先用 locale_info() 组合语言与地区设置，再传给格式化函数。保留数值列供统计分析，把格式化文字用于图表显示。",
      "返回字符向量，输入中的缺失值在结果中保持缺失。"),
    extract_plot_text = topic(4, "列出图中可识别的文字",
      "提取标题、坐标轴、图例、常规分面和有登记的标注，供审阅及编制字典。",
      "传入已经组装好的图形。构建图时会执行其统计变换和回调。结果可包含实际隐藏的标签，以及马赛克图经过尺寸筛选前的候选标签。",
      "返回文字清单，含角色、语境、可识别的稳定标识、文字、类型、面板、图层和状态。任意第三方图形对象的文字覆盖有限。"),
    theme_forma = topic(5, "设置报告、期刊或演示图的主题",
      "统一标题、字体、面板、网格及图例的外观，为普通 ggplot2 图和 ggforma 图提供一致的视觉设计。",
      "用 preset 选择用途，mode 选择浅色或深色，base_size 和 base_family 设置文字。可分别调整网格、面板边框及图例位置。",
      "返回完整的 ggplot2 主题，可在其后用 theme() 覆盖个别元素。"),
    forma_palette = topic(5, "选择分类、连续或发散色板",
      "给类别、数值强度或正负偏差选择对应的色阶，也可选择适合灰度输出的模式。",
      "forma_palette() 返回颜色；scale_colour_forma() 与 scale_fill_forma() 用于图层标度。主题和标度选相同的 mode。跨图保持分类配色时，应按原标识固定 limits。",
      "返回颜色字符向量，或可直接添加到图形的 ggplot2 标度。"),
    font_check = topic(5, "诊断缺字及实际使用的字体",
      "让本机排版后端塑形整段文字，检查每个字形实际取自哪个字体文件，以及是否发生回退或缺字。",
      "输入准备绘制的字符串与首选 family，检查 resolved_family、字体文件、fallback 和 missing。字形编号为零表示仍有缺字。",
      "返回逐字形诊断表，含来源字符簇、实际字体文件和字面索引。阅读顺序、设备效果仍需查看输出样张。"),
    forma_device_info = topic(5, "检查当前绘图设备的字形能力",
      "查询活动设备是否支持按指定坐标绘制字形，帮助判断能否呈现复杂文字。",
      "先打开要使用的 PNG、SVG、PDF 或交互设备，再调用函数。没有打开设备时，能力记为未知。字体嵌入与可搜索性需另行检查。",
      "返回一行数据，记录设备名、设备号、活动状态、定位字形支持情况及建议。"),
    `ggforma-package` = topic(6, "ggforma 软件包概览",
      "ggforma 为 ggplot2 提供分类统计图形、文字与数学排版、多语言显示及视觉设计。",
      "第一次使用可先读入门教程，再根据需要选择马赛克图、饼图、排版、语言设置和主题。",
      "维护者为 Shanlong Ding。软件包版本、作者信息及完整英文帮助可在对应参考页中查看。")
  )
  esc <- function(text) as.character(htmltools::htmlEscape(text))
  block <- function(text) paste0("<pre><code>", esc(text), "</code></pre>")
  captions <- utils::read.delim("pkgdown/site-bilingual/reference-figures.tsv",
    fileEncoding = "UTF-8", quote = "", comment.char = "", stringsAsFactors = FALSE)
  stopifnot(!anyDuplicated(captions$file))
  english <- file.path(site, "reference")
  ids <- names(topics)
  sources <- setdiff(tools::file_path_sans_ext(list.files(english, pattern = "\\.html$")), "index")
  if (!setequal(sources, ids) || anyDuplicated(ids)) {
    describe <- function(x) if (length(x)) paste(x, collapse = ", ") else "none"
    stop("Chinese reference topics do not match the English pages.\n",
         "Missing translations: ", describe(setdiff(sources, ids)), "\n",
         "Obsolete translations: ", describe(setdiff(ids, sources)), "\n",
         "Duplicate entries: ", describe(ids[duplicated(ids)]), call. = FALSE)
  }
  entries <- list()
  for (id in ids) {
    t <- topics[[id]]
    doc <- xml2::read_html(file.path(english, paste0(id, ".html")), encoding = "UTF-8")
    extract <- function(xpath) {
      gsub("\r", "", xml2::xml_text(xml2::xml_find_all(doc, xpath)), fixed = TRUE)
    }
    usage <- extract("//h2[@id='ref-usage']/following-sibling::*[1]//pre/code")
    # Place each figure immediately after its input, including multi-plot examples.
    parts <- xml2::xml_find_all(doc, paste0("//h2[@id='ref-examples']/following-sibling::*",
      "//span[@class='r-in' or contains(@class, 'r-plt')]"))
    lines <- examples <- character()
    for (part in parts) {
      if (xml2::xml_attr(part, "class") == "r-in") {
        lines <- c(lines, gsub("\r", "", xml2::xml_text(part), fixed = TRUE))
        next
      }
      img <- xml2::xml_find_first(part, ".//img")
      file <- xml2::xml_attr(img, "src")
      i <- match(file, captions$file)
      if (is.na(i)) stop("Missing reference figure description: ", file)
      xml2::xml_set_attr(img, "alt", captions$en[i])
      link_plot(img)
      if (length(lines)) examples <- c(examples, block(paste(lines, collapse = "\n")))
      lines <- character()
      src <- paste0("../../reference/", file)
      examples <- c(examples, paste0('<a class="plot-link" href="', src, '"><img src="',
        src, '" width="700" loading="lazy" alt="',
        htmltools::htmlEscape(captions$zh[i], attribute = TRUE), '"></a>'))
    }
    # Without evaluated examples pkgdown emits a plain code block.
    if (!length(parts)) lines <- extract("//h2[@id='ref-examples']/following-sibling::*[1]//pre/code")
    if (any(nzchar(trimws(lines)))) examples <- c(examples, block(paste(lines, collapse = "\n")))
    if (length(xml2::xml_find_all(doc, "//span[contains(@class, 'r-plt')]//img"))) {
      writeLines(enc2utf8(as.character(doc)), file.path(english, paste0(id, ".html")), useBytes = TRUE)
    }
    symbols <- sub("\\(.*", "", grep("^[a-zA-Z][a-zA-Z_0-9.]*\\(", unlist(strsplit(usage, "\n")), value = TRUE))
    if (id == "save_forma" && !all(c("save_forma", "check_forma") %in% symbols)) {
      stop("The save_forma reference must include both check_forma() and save_forma().")
    }
    identifier <- if (length(symbols)) paste0(esc(symbols), "()", collapse = " · ") else "ggforma"
    pairs <- xml2::xml_find_all(doc, "//h2[@id='arguments']/following-sibling::dl[1]/dt")
    if (!length(pairs)) pairs <- xml2::xml_find_all(doc, "//h2[@id='arguments']/following-sibling::*//dt")
    params <- xml2::xml_text(pairs, trim = TRUE)
    href <- paste0("../../reference/", id, ".html")
    nav <- paste0('<p><a href="index.html">函数索引</a> / ', group[t$group], '</p>')
    if (t$group == 7L) {
      nav <- paste0(nav, '<p><a href="../articles/composition.html#checked-export">按页面尺寸检查布局并导出</a></p>')
    }
    body <- paste0("<h1>", t$title, "</h1>", nav, "<p><code>", identifier, "</code></p><p>",
                   t$purpose, "</p><h2>怎么用</h2><p>", t$use, "</p><h2>返回结果</h2><p>", t$value, "</p>",
                   if (length(usage)) paste0("<h2>调用方式</h2>", block(paste(usage, collapse = "\n"))) else "",
                   if (length(params)) paste0('<h2>参数</h2><p><code>', paste(esc(params), collapse = "</code>、<code>"),
                           '</code></p><p><a href="', href, '#arguments">逐项参数说明（英文）</a></p>') else "",
                   if (length(examples)) paste0("<h2>R 示例</h2>", paste(examples, collapse = "\n")) else "",
                   '<p><a href="', href, '">查看完整英文文档</a></p>')
    write_shell(site, paste0("zh/reference/", id, ".html"), "zh", t$title, body, active = "reference")
    entries[[id]] <- paste0('<li><a href="', id, '.html">', t$title, '</a> <code>', identifier, '</code></li>')
  }
  groups <- vapply(seq_along(group), function(i) {
    selected <- vapply(topics, function(x) x$group == i, FALSE)
    paste0('<section><h2>', group[i], '</h2><ul>', paste(unlist(entries[selected]), collapse = "\n"), '</ul></section>')
  }, "")
  body <- paste0('<h1>函数参考</h1><p>按任务查找函数。每篇列出调用方式、返回结果和原始 R 示例，可继续查阅英文参数详解。</p>',
                 paste(groups, collapse = "\n"))
  write_shell(site, "zh/reference/index.html", "zh", "函数参考", body, active = "reference")
  invisible(ids)
}
