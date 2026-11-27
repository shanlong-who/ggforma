release_examples <- function() {
  list(
    "composition-alignment" = list(
      guide = "composition", width = 11.4, height = 3.65,
      title = c("Align plots from three graphics systems", "对齐三种绘图系统的绘图区"),
      description = c(
        "Base R, Lattice and ggplot2 show the same road-test data. The three shaded plotting regions share their top and bottom edges.",
        "用 Base R、Lattice 和 ggplot2 绘制同一组汽车数据。三块底色标出了绘图区，它们的上下边缘已对齐。"
      ),
      instructions = c(
        "Install gridGraphics for Base R capture. Pass the original plots to align_forma() and use axis = \"y\" for a row. The slot argument is in millimetres. The returned plots can be combined with patchwork's | operator. Give the exported figure enough room for all three slots and remeasure on the output device.",
        "捕获 Base R 图形需要安装 gridGraphics。把原始图形交给 align_forma()，横排时用 axis = \"y\" 对齐上下边缘。slot 的单位是毫米。拿到对齐后的图形后，仍可用 patchwork 的 | 横向拼接。导出时要为三幅图留出足够空间，并用导出设备重新测量。"
      ),
      detail = c(
        "For a vertical stack use axis = \"x\" and patchwork's / operator. This aligns the left and right edges. The individual axes retain their own labels and breaks.",
        "竖排时，用 axis = \"x\" 对齐左右边缘，再用 patchwork 的 / 叠放。各图仍使用自己的坐标轴标签和刻度。"
      ),
      description.short = c("Match the plotting region across Base R, Lattice and ggplot2.",
                            "让 Base R、Lattice 和 ggplot2 的绘图区对齐。")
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

example_exports <- function(id) {
  paste0('source("', id, '.R")\n',
         'render_example("', id, '.svg", grDevices::svg)\n',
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
    env$render_example(targets[2L], grDevices::svg)
    env$render_example(targets[3L], grDevices::cairo_pdf)
    dimensions <- examples[[id]]
    data.frame(id = id, device = c("png", "svg", "pdf"),
               width_in = dimensions$width, height_in = dimensions$height,
               dpi = c(144, NA, NA), font_families = "Local sans serif",
               language = "English", bytes = file.size(targets))
  })
  versions <- c("ggforma", "ggplot2", "gridGraphics", "lattice", "patchwork", "ragg")
  writeLines(c(R.version.string, vapply(versions, function(p) {
    paste(p, utils::packageVersion(p))
  }, ""), paste("Cairo", grSoftVersion()[["cairo"]])),
  file.path(assets, "release-versions.txt"))
  do.call(rbind, rows)
}

build_feature_guides <- function(site, examples) {
  for (id in names(examples)) {
    feature <- examples[[id]]
    for (i in seq_along(c("en", "zh"))) {
      lang <- c("en", "zh")[i]
      folder <- c("", "zh/")[i]
      target <- paste0(folder, "articles/", feature$guide, ".html")
      root <- root_prefix(target)
      code.path <- paste0("gallery/code/", id, ".R")
      code <- paste(readLines(file.path(site, code.path), encoding = "UTF-8"), collapse = "\n")
      image <- paste0(root, "gallery/figures/", id)
      title <- feature$title[i]
      body <- paste0('<h1>', html_escape(title), '</h1><p>',
                     html_escape(feature$description[i]), '</p><figure class="feature-figure"><img src="', image,
                     '.png" alt="', html_escape(feature$description[i]), '">',
                     '<figcaption><a href="', image, '.png">PNG</a> · <a href="', image,
                     '.svg">SVG</a> · <a href="', image, '.pdf">PDF</a> · <a href="',
                     '../gallery/index.html#', id, '">', c("Open in the gallery", "在相册中查看")[i],
                     '</a></figcaption></figure><h2>', c("Try the example", "运行示例")[i], '</h2><p>',
                     html_escape(feature$instructions[i]), '</p><pre><code>', html_escape(code),
                     '</code></pre><p><a href="', root, code.path, '">',
                     c("Download R script", "下载 R 脚本")[i], '</a></p><p>',
                     html_escape(feature$detail[i]), '</p>')
      write_shell(site, target, lang, title, body, active = "articles")
      if (i == 1L) {
        markdown <- c(paste("#", title), "", feature$description[i], "",
                      paste0("![", title, "](../gallery/figures/", id, ".png)"), "",
                      "## Try the example", "", feature$instructions[i], "",
                      "```r", code, "```", "", feature$detail[i])
        writeLines(enc2utf8(markdown), file.path(site, "articles", paste0(feature$guide, ".md")),
                   useBytes = TRUE)
      }
    }
  }
}
