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
      description.short = c("Set rows and spacing, then align ordinary and fixed-aspect plots.",
                            "指定行数和留白，练习对齐普通图和固定宽高比的雷达图。"),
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
  preview <- c("```r", "figure", "```", "")
  exports <- c("```r",
    'ggsave("women-aligned.png", figure, width = 190, height = 150,',
    '       units = "mm", dpi = 144, device = ragg::agg_png)',
    'ggsave("women-aligned.svg", figure, width = 190, height = 150,',
    '       units = "mm", device = svglite::svglite)',
    'ggsave("women-aligned.pdf", figure, width = 190, height = 150,',
    '       units = "mm", device = grDevices::cairo_pdf)',
    "```", "")
  fixed <- c("```r",
    'plan <- align_forma(p1, p2, p3, p4, axis = "both", slot = c(80, 65))',
    'p <- plan$plots',
    'fixed <- ((p[[1]] | p[[2]]) / (p[[3]] | p[[4]])) +',
    '  plot_annotation(title = "Height and weight")',
    'ggsave("women-fixed.pdf", fixed, width = 174, height = 148,',
    '       units = "mm", device = grDevices::pdf)',
    "```", "")
  list(
    c("## Preview and export the same figure", "",
      "Enter this line in the R console. The panels are measured again when the Plots pane changes size.", "",
      preview, "Export the same object with the overall figure dimensions. No per-panel slot is needed.", "",
      exports, "## Keep a fixed size or use patchwork operators", "",
      "Use `align_forma()` when each child needs a fixed physical width and height or when you want to inspect the measured edges. Use `|` for a row, `/` for a stack and `+` to add an annotation. You can also combine an entire `ggplus()` grid with another plot.", "",
      fixed),
    c("## 用同一个对象预览和导出", "",
      "在 R 控制台运行下面这行。改变 Plots 窗格大小时，会按可用空间重新计算绘图区。", "",
      preview, "导出时沿用这个对象，只需指定整张图的宽高，无需填写每张子图的 slot。", "",
      exports, "## 固定子图尺寸与 patchwork 拼法", "",
      "如果每张子图需要固定的物理尺寸，或想查看对齐前后的边界坐标，可以用 `align_forma()`。`|` 把两张图并排，`/` 把两排图上下放在一起，`+` 可以加总标题。也可以把 `ggplus()` 生成的整组图继续与其他图拼接。", "",
      fixed)
  )
}

example_exports <- function(id, feature) {
  svg <- if (isTRUE(feature$svglite)) "svglite::svglite" else "grDevices::svg"
  paste0('source("', id, '.R")\n',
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
    env$render_example(targets[2L], if (isTRUE(dimensions$svglite)) svglite::svglite else grDevices::svg)
    env$render_example(targets[3L], grDevices::cairo_pdf)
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
        html <- paste0('<section id="', id, '">', heading, '<p>',
                       html_escape(feature$description[i]), '</p><figure class="feature-figure"><img src="', image,
                       '.png" alt="', html_escape(feature$description[i]), '">',
                       '<figcaption><a href="', image, '.png">PNG</a> · <a href="', image,
                       '.svg">SVG</a> · <a href="', image, '.pdf">PDF</a> · <a href="',
                       '../gallery/index.html#', id, '">', c("Open in the gallery", "在相册中查看")[i],
                       '</a></figcaption></figure><p>', html_escape(feature$instructions[i]),
                       '</p><pre><code>', html_escape(code), '</code></pre><p><a href="', root, code.path,
                       '">', c("Download R script", "下载 R 脚本")[i], '</a></p><p>',
                       html_escape(feature$detail[i]), '</p>',
                       commonmark::markdown_html(paste(extra, collapse = "\n")), '</section>')
        markdown <- c(if (length(ids) > 1L) c(paste("##", feature$title[i]), ""),
                      feature$description[i], "",
                      paste0("![", feature$title[i], "](../gallery/figures/", id, ".png)"), "",
                      feature$instructions[i], "", "```r", code, "```", "", feature$detail[i], "", extra, "")
        list(html = html, markdown = markdown)
      })
      body <- c(paste0("<h1>", html_escape(title), "</h1>"),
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
