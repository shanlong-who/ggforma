release_examples <- function() {
  list(
    "composition-alignment" = list(
      guide = "composition", width = 190 / 25.4, height = 150 / 25.4, svglite = TRUE,
      title = c("Align a 2 × 2 grid with ggplus()", "用 ggplus() 对齐四张图"),
      description = c(
        "Base R, Lattice and two ggplot2 styles show the same height and weight data. In each row the top and bottom edges line up. In each column the left and right edges line up.",
        "这四张图用 Base R、Lattice 和两种 ggplot2 样式展示同一组身高体重数据。同一行的绘图区上下对齐，同一列的绘图区左右对齐。"
      ),
      instructions = c(
        "Install gridGraphics to capture Base R plots. Pass the four original plots to ggplus() and set ncol = 2 and align = \"panel\". The script saves a PNG and leaves the figure available for preview and export.",
        "先安装 gridGraphics，以便捕获 Base R 图形。把四张原图交给 ggplus()，设 ncol = 2 和 align = \"panel\"。脚本会生成一张 PNG，同时留下 figure 对象，可用它预览或继续导出。"
      ),
      detail = c(
        "Base R drawings start with compact margins. Any par() settings in your drawing code take precedence. A panel narrower or shorter than 15 mm triggers a warning with its size and the limiting plots.",
        "Base R 图默认使用紧凑边距。绘图代码里自己设的 par() 优先。绘图区的宽或高低于 15 mm 时，提示会给出实际尺寸，并指出哪张图占用了空间。"
      ),
      description.short = c("Preview and export one aligned grid without specifying a slot.",
                            "同一个对象即可预览和导出，无需手填子图尺寸。"),
      extra = composition_supplement()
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
      extra <- feature$extra[[i]]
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
                     html_escape(feature$detail[i]), '</p>',
                     commonmark::markdown_html(paste(extra, collapse = "\n")))
      write_shell(site, target, lang, title, body, active = "articles")
      if (i == 1L) {
        markdown <- c(paste("#", title), "", feature$description[i], "",
                      paste0("![", title, "](../gallery/figures/", id, ".png)"), "",
                      "## Try the example", "", feature$instructions[i], "",
                      "```r", code, "```", "", feature$detail[i], "", extra)
        markdown <- trimws(paste(markdown, collapse = "\n"), which = "right")
        writeLines(enc2utf8(markdown), file.path(site, "articles", paste0(feature$guide, ".md")),
                   useBytes = TRUE)
      }
    }
  }
}
