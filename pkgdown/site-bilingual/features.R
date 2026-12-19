release_examples <- function() {
  list(
    "composition-alignment" = list(
      guide = "composition", width = 190 / 25.4, height = 150 / 25.4, svglite = TRUE,
      guide.title = c("Compose and align plots with ggplus()", "用 ggplus() 拼图并对齐绘图区"),
      title = c("Align a 2 × 2 grid with ggplus()", "用 ggplus() 对齐四张图"),
      description = c(
        "Base R, Lattice and two ggplot2 styles show the same height and weight data. Set nrow to 2 and use gap to add 4 mm between columns and 6 mm between rows. The data panels align in both directions.",
        "这四张图用 Base R、Lattice 和两种 ggplot2 样式展示同一组身高体重数据。用 nrow 排成两行，再用 gap 在列间增加 4 毫米留白、行间增加 6 毫米。各图的绘图区按行列对齐。"
      ),
      instructions = c(
        "Install gridGraphics for Base R capture. Pass the four original plots to ggplus(). With nrow = 2, ggplus() works out the number of columns. Set gap = c(x = 4, y = 6) for 4 mm between columns and 6 mm between rows.",
        "先安装 gridGraphics，以便捕获 Base R 图形。把四张原图交给 ggplus()，用 nrow = 2 指定两行，列数会自动算出。gap = c(x = 4, y = 6) 表示列间增加 4 毫米留白，行间增加 6 毫米。"
      ),
      detail = c(
        "Base R drawings start with compact margins. Any par() settings in your drawing code take precedence. A panel narrower or shorter than 15 mm triggers a warning with its size and the limiting plots.",
        "Base R 图默认使用紧凑边距。绘图代码里自己设的 par() 优先。绘图区的宽或高低于 15 mm 时，提示会给出实际尺寸，并指出哪张图占用了空间。"
      ),
      description.short = c("Align mixed plots, inspect panel dimensions and check the final export.",
                            "对齐不同绘图系统的绘图区，查看边界和尺寸，检查拼图并导出。"),
      extra = composition_supplement()
    ),
    "composition-radar-base" = mixed_radar_example(
      "Base R", "Use a one-sided formula for the Base R scatter plot. Install gridGraphics for Base R capture.",
      "Base R 散点图用单侧公式传入。先安装 gridGraphics，ggplus() 才能捕获 Base R 图形。"
    ),
    "composition-radar-lattice" = mixed_radar_example(
      "Lattice", "Pass the original xyplot() object and set aspect = \"fill\" so the scatter panel can adjust its height.",
      "直接传入 xyplot() 绘制的 Lattice 图，并设 aspect = \"fill\"，让散点图的绘图区高度可以调整。"
    ),
    "radar-profiles" = list(
      guide = "radar-plots", width = 9.1, height = 4.35,
      title = c("Compare service profiles with a radar chart", "用雷达图比较服务指标"),
      description = c(
        "Two sites have four indicators in two reporting periods. Each spoke uses its own units and keeps the same scale in both panels.",
        "这张图比较两个地点在两个报告期的四项指标。每条轴使用自己的单位，在前后两期保持同一量程。"
      ),
      instructions = c(
        "Give ggradar() one row per site and period. The table passed to limits sets the lower and upper bounds in each indicator's original units. Use facet to compare periods. The dashed outline and diamonds mark targets, and the band shows benchmark ranges.",
        "每个地点在每个报告期各占一行。把各项指标的上下限按原单位写入 limits 表，再用 facet 分面比较两个报告期。虚线和菱形标出目标值，色带表示各项指标的参考范围。"
      ),
      detail = c(
        "Compare each indicator along its own spoke. The area changes with the order and scale of the spokes. The shaded band summarizes separate indicator ranges.",
        "比较时，沿同一条轴读数。多边形的面积会随轴的顺序和量程改变。色带汇集的是各项指标各自的参考范围。"
      ),
      description.short = c("Compare sites and periods with a separate scale for each indicator.",
                            "用各项指标自己的量程，对比不同地点和报告期。")
    )
  )
}

mixed_radar_example <- function(system, instructions, instructions.zh) {
  list(
    guide = "composition", width = 150 / 25.4, height = 110 / 25.4, svglite = TRUE,
    title = c(paste("Align a radar chart with a", system, "scatter plot"),
              paste0("对齐雷达图与 ", system, " 散点图")),
    description = c(
      paste("The radar compares average scores for two clinic networks. The", system,
            "scatter plot shows scores by clinic. The radar stays circular,",
            "and the shaded data panels line up at the top and bottom."),
      paste0("左图用雷达图比较两组诊所的平均得分，右图用 ", system,
             " 散点图展示各家诊所的得分。雷达网格保持圆形，两张图的浅色绘图区上下对齐。")
    ),
    instructions = c(instructions, instructions.zh),
    detail = c(
      "Use nrow = 1, align = \"panel\" and gap = 4. This layout pairs one single-panel fixed-aspect ggplot with one flexible plot. The two plots can swap places. The 4 mm gap adds space between the cells, alongside room for axes and margins.",
      "用 nrow = 1 把两张图排成一行，设 align = \"panel\" 对齐绘图区，gap = 4 增加 4 毫米留白。两张图都应只有一个面板，其中一张保持固定宽高比。左右可以互换，坐标轴和图形边距仍占各自的空间。"
    ),
    description.short = c("Align the panel edges while keeping the radar grid circular.",
                          "保留圆形雷达网格，同时对齐两张图的绘图区。")
  )
}

composition_supplement <- function() {
  preview <- c("```r", "check <- check_forma(figure, width = 190, height = 150,",
               "                     device = grDevices::cairo_pdf, details = TRUE)",
               'positions <- forma_layout(check)',
               'positions[c("occurrence_id", "engine", "row", "col", "width_mm", "height_mm")]',
               "check$diagnostics", "```", "")
  exports <- c("```r",
    'saved <- save_forma("women-aligned.pdf", figure, width = 190, height = 150,',
    '                    device = grDevices::cairo_pdf, details = TRUE)',
    'saved$summary',
    'saved$devices',
    'save_forma("women-aligned.png", figure, width = 190, height = 150, dpi = 144)',
    'save_forma("women-aligned.svg", figure, width = 190, height = 150)',
    "```", "")
  fixed <- c("```r",
    'plan <- align_forma(p1, p2, p3, p4, axis = "both", slot = c(80, 65))',
    'forma_layout(plan, "original")',
    'forma_layout(plan, "planned")',
    'p <- plan$plots',
    'fixed <- ((p[[1]] | p[[2]]) / (p[[3]] | p[[4]])) +',
    '  plot_annotation(title = "Height and weight")',
    'save_forma("women-fixed.pdf", fixed, width = 220, height = 200)',
    "```", "")
  failure <- c("```r",
    'result <- tryCatch(',
    '  check_forma(fixed, width = 120, height = 200, details = TRUE),',
    '  ggforma_insufficient_space = function(e) e$report',
    ')',
    'result$diagnostics[c("message", "required_width_mm", "available_width_mm")]',
    "```", "")
  list(
    c("## Check a layout at its final size", "",
      "Run the four-plot example above. Enter `figure` in the R console to preview it. The panel grid measures again when you resize the Plots pane. Try [check_forma()](../reference/save_forma.html) to test a 190 × 150 mm PDF page without keeping a file.", "",
      preview,
      "Read [forma_layout()](../reference/forma_layout.html) in millimetres from the lower left of the page. Each managed placement has its own `occurrence_id`. Use that ID to join the device and solver tables within this report. Captured panels use projected edges. Ordinary plots outside the managed grid can draw without appearing in the table.", "",
      "## Save the figure", "",
      "[save_forma()](../reference/save_forma.html) checks the drawing during export, so a separate check is optional. The PDF example uses the same device as the check. PNG uses ragg and SVG uses svglite.", "",
      exports,
      "Choose new filenames when repeating this example. Set `overwrite = TRUE` only if you intend to replace a file. Open each export and check the labels, glyphs and any clipping.", "",
      "## Give each plot a fixed slot", "",
      "Use [align_forma()](../reference/align_forma.html) for fixed physical dimensions. Its original and planned edges start at each slot’s lower left. Leave room for the outer title and margins. Use the same device for measurement and export. This example uses the default PDF device for both.", "",
      fixed,
      "### Diagnose a page that is too narrow", "",
      "Here the page is too narrow for two 80 mm slots. Catch the size error and compare the requested and available cell widths. Increase the page width or rebuild the plan with smaller slots.", "",
      failure,
      "When upgrading from an earlier version, rebuild saved plans and grids from their original inputs. Keep Base recordings in the same R session."),
    c("## 按最终尺寸检查布局", "",
      "先运行上方的四图示例。在 R 控制台输入 `figure` 即可预览。改变绘图窗格的尺寸时，程序会重新测量绘图区。用 [check_forma()](../reference/save_forma.html) 试画一页 190 × 150 毫米的 PDF，不保留文件。", "",
      preview,
      "[forma_layout()](../reference/forma_layout.html) 返回以页面左下角为原点的毫米坐标。同一张图出现多次时，每次都有独立的 `occurrence_id`。用它可以关联本次报告的设备表和求解结果。捕获的图形用测量结果推算边界。网格外的普通图形可以正常显示，但不一定出现在表中。", "",
      "## 保存图形", "",
      "[save_forma()](../reference/save_forma.html) 会在导出时自行检查，因此可以跳过上一步试画。下面的 PDF 和试画使用相同设备，PNG 用 ragg，SVG 用 svglite。", "",
      exports,
      "再次运行时请换用新文件名。确认要替换已有文件时才设 `overwrite = TRUE`。打开每个导出文件，检查标签、缺字和裁剪情况。", "",
      "## 固定每张子图的尺寸", "",
      "用 [align_forma()](../reference/align_forma.html) 指定每张子图的宽高。对齐前后的坐标都从各自区域的左下角算起。整页还要为总标题和边距预留空间。测量和导出时应使用同一设备，下面两步都用默认 PDF 设备。", "",
      fixed,
      "### 找出页面太窄的原因", "",
      "本例页面放不下两张各宽 80 毫米的子图。捕获尺寸错误，对比所需宽度与可用宽度。可以加宽页面，也可以缩小子图尺寸后重新对齐。", "",
      failure,
      "从旧版本升级时，请用原始图形重新创建对齐方案和网格。Base 图形的录制和重放应在同一个 R 会话中完成。")
  )
}

example_exports <- function(id, feature) {
  svg <- if (isTRUE(feature$svglite)) "svglite::svglite" else "grDevices::svg"
  paste0('source("', id, '.R", encoding = "UTF-8")\n',
         'render_example("', id, '.png")\n',
         'render_example("', id, '.svg", ', svg, ')\n',
         'render_example("', id, '.pdf", grDevices::cairo_pdf)')
}

build_release_examples <- function(site, examples) {
  stopifnot(as.character(utils::packageVersion("ggforma")) == site_version())
  assets <- file.path(site, "gallery")
  dir.create(file.path(assets, "figures"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(assets, "code"), recursive = TRUE, showWarnings = FALSE)
  rows <- lapply(names(examples), function(id) {
    script <- file.path("pkgdown", "site-bilingual", "examples", paste0(id, ".R"))
    env <- new.env()
    source(script, local = env, encoding = "UTF-8")
    targets <- file.path(assets, "figures", paste(id, c("png", "svg", "pdf"), sep = "."))
    stopifnot(file.copy(script, file.path(assets, "code"), overwrite = TRUE),
              file.copy(env$png.file, targets[1L], overwrite = TRUE))
    dimensions <- examples[[id]]
    svg <- if (isTRUE(dimensions$svglite)) svglite::svglite else grDevices::svg
    env$render_example(targets[2L], svg, overwrite = TRUE)
    env$render_example(targets[3L], grDevices::cairo_pdf, overwrite = TRUE)
    data.frame(id = id, device = c("png", "svg", "pdf"),
               width_in = dimensions$width, height_in = dimensions$height,
               dpi = c(144, NA, NA), font_families = "Local sans serif",
               language = "English", bytes = file.size(targets))
  })
  versions <- c("ggforma", "ggplot2", "gridGraphics", "lattice", "patchwork", "ragg", "svglite")
  writeLines(c(R.version.string, vapply(versions, function(p) {
    paste(p, utils::packageVersion(p))
  }, ""), paste("Cairo", grSoftVersion()[["cairo"]])),
  file.path(assets, "release-versions.txt"))
  do.call(rbind, rows)
}

feature_guide_title <- function(feature, i) {
  if (is.null(feature$guide.title)) feature$title[i] else feature$guide.title[i]
}

build_feature_guides <- function(site, examples) {
  slugs <- vapply(examples, function(x) x$guide, "")
  for (guide in unique(slugs)) {
    ids <- names(examples)[slugs == guide]
    for (i in seq_along(c("en", "zh"))) {
      lang <- c("en", "zh")[i]
      folder <- c("", "zh/")[i]
      target <- paste0(folder, "articles/", guide, ".html")
      root <- root_prefix(target)
      title <- feature_guide_title(examples[[ids[1L]]], i)
      sections <- lapply(ids, function(id) {
        feature <- examples[[id]]
        code.path <- paste0("gallery/code/", id, ".R")
        code <- paste(readLines(file.path(site, code.path), encoding = "UTF-8"), collapse = "\n")
        image <- paste0(root, "gallery/figures/", id)
        extra <- feature$extra[[i]]
        heading <- if (length(ids) > 1L) paste0("<h2>", html_escape(feature$title[i]), "</h2>")
        view <- c("Open full-size PNG", "查看 PNG 原图")[i]
        html <- paste0('<section id="', id, '">', heading, '<p>',
                       html_escape(feature$description[i]), '</p><figure class="feature-figure">',
                       '<a href="', image, '.png"><img src="', image,
                       '.png" alt="', html_escape(feature$description[i]), '"></a>',
                       '<figcaption><a href="', image, '.png">', view, '</a> · <a href="', image,
                       '.svg">SVG</a> · <a href="', image, '.pdf">PDF</a> · <a href="',
                       '../gallery/index.html#', id, '">', c("Open in the gallery", "在相册中查看")[i],
                       '</a></figcaption></figure><p>', html_escape(feature$instructions[i]),
                       '</p><pre><code>', html_escape(code), '</code></pre><p><a href="', root, code.path,
                       '" download>', c("Download R script", "下载 R 脚本")[i], '</a></p><p>',
                       html_escape(feature$detail[i]), '</p>',
                       if (id == "composition-alignment") paste0('<div id="checked-export">',
                         commonmark::markdown_html(paste(extra, collapse = "\n")), '</div>'),
                       '</section>')
        markdown <- c(if (length(ids) > 1L) c(paste("##", feature$title[i]), ""),
                      feature$description[i], "",
                      paste0("![", feature$title[i], "](../gallery/figures/", id, ".png)"), "",
                      feature$instructions[i], "", "```r", code, "```", "", feature$detail[i], "", extra, "")
        list(html = html, markdown = markdown)
      })
      body <- c(paste0("<h1>", html_escape(title), "</h1>"),
                if (guide == "composition") paste0('<p><a href="#checked-export">',
                  c("Jump to layout checks and export", "跳到布局检查和导出示例")[i], '</a></p>'),
                vapply(sections, function(x) x$html, ""))
      write_shell(site, target, lang, title, body, active = "articles")
      if (i == 1L) {
        markdown <- c(paste("#", title), "", unlist(lapply(sections, function(x) x$markdown)))
        writeLines(enc2utf8(markdown), file.path(site, "articles", paste0(guide, ".md")),
                   useBytes = TRUE)
      }
    }
  }
}
