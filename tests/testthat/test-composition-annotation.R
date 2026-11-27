test_that("composition annotations preserve native patchwork fields and text styles", {
  annotation <- annotation_forma("**Report**", format = "mixed", lang = "zh-CN",
    theme = ggplot2::theme(plot.title = ggplot2::element_text(size = 20, colour = "#135A52")))
  expect_s3_class(annotation, "plot_annotation")
  expect_identical(annotation$title, "**Report**")
  expect_s3_class(annotation$caption, "waiver")
  expect_s3_class(annotation$tag_levels, "waiver")
  text <- annotation$theme$plot.title
  expect_identical(text$size, 20)
  expect_identical(text$colour, "#135A52")
  expect_identical(text$forma_options$format, "mixed")
  expect_identical(text$forma_options$lang, "zh-CN")
  plain <- annotation_forma("**Report**", subtitle = "$frac(x, y)$", format = "mixed")
  expect_s3_class(plain$theme$plot.title, "ggforma::forma_text_element")
  expect_identical(plain$theme$plot.subtitle$forma_options$format, "mixed")
  expect_null(annotation_forma(caption = NULL)$caption)
  expect_error(annotation_forma("Report", width = 15), "single Grid unit")
})

test_that("mixed annotations and native tags survive an aligned SVG export", {
  skip_if_not_installed("svglite")
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path))
  plot <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  compose <- function(device) {
    plan <- align_forma(plot, plot, slot = c(82, 60), axis = "y", device = device)
    (plan$plots[[1]] | plan$plots[[2]]) + patchwork::plot_annotation(tag_levels = "A")
  }
  colours <- c("#135A52", "#3C51A0", "#984621")
  annotation <- annotation_forma(
    title = "**Report**", subtitle = "Mean: $frac(x, y)$",
    caption = "<u>Source</u>: mtcars", format = "mixed",
    tag_prefix = "(", tag_suffix = ")",
    theme = ggplot2::theme(plot.title = ggplot2::element_text(colour = colours[1]),
                           plot.subtitle = ggplot2::element_text(colour = colours[2]),
                           plot.caption = ggplot2::element_text(colour = colours[3]))
  )
  p <- compose(svglite::svglite)
  svg.glyphs <- utils::packageVersion("svglite") >= "2.2.0"
  svg.figure <- if (svg.glyphs) p + annotation else {
    p + patchwork::plot_annotation(tag_prefix = "(", tag_suffix = ")")
  }
  ggplot2::ggsave(path, svg.figure, width = 178, height = 102, units = "mm",
                  device = svglite::svglite)
  doc <- xml2::read_xml(path)
  labels <- xml2::xml_text(xml2::xml_find_all(doc, "//*[local-name()='text']"))
  expect_true(all(c("(A)", "(B)") %in% labels))
  expect_length(xml2::xml_find_all(doc, "//*[local-name()='image']"), 0L)

  if (svg.glyphs) {
    styles <- xml2::xml_attr(xml2::xml_find_all(doc, "//*[@style]"), "style")
    for (colour in colours) expect_true(any(grepl(colour, styles, fixed = TRUE)))
  } else {
    skip_if_not_installed("ragg")
    skip_if_not_installed("png")
    png.path <- tempfile(fileext = ".png")
    on.exit(unlink(png.path), add = TRUE)
    device <- function(file, width, height, bg = "white") {
      ragg::agg_png(file, width, height, units = "in", res = 144, background = bg)
    }
    # The older SVG device still verifies tags and vectors. Use a glyph-aware
    # PNG device to assert that each rich annotation produces visible ink.
    png.figure <- compose(device) + annotation
    ggplot2::ggsave(png.path, png.figure, width = 178, height = 102, units = "mm",
                    device = device, bg = "white")
    pixels <- png::readPNG(png.path)
    for (colour in colours) {
      rgb <- grDevices::col2rgb(colour)[, 1] / 255
      mask <- abs(pixels[, , 1] - rgb[1]) < 0.01 & abs(pixels[, , 2] - rgb[2]) < 0.01 &
        abs(pixels[, , 3] - rgb[3]) < 0.01
      expect_gt(sum(mask), 4L)
    }
  }
})
