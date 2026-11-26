test_that("pie sectors retain coloured ink in PNG and vector paths in SVG and PDF", {
  sectors <- data.frame(side = factor(c("blue", "orange"), levels = c("blue", "orange")))
  plot <- ggplot2::ggplot(sectors, ggplot2::aes(slice = side, fill = side)) +
    geom_pie(resolution = 60) +
    ggplot2::scale_fill_manual(values = c(blue = "#0072B2", orange = "#D55E00")) +
    ggplot2::coord_fixed(xlim = c(-1.1, 1.1), ylim = c(-1.1, 1.1), expand = FALSE) +
    ggplot2::theme_void() + ggplot2::theme(legend.position = "none")
  draw <- function(open_device) {
    open_device()
    on.exit(grDevices::dev.off())
    print(plot)
  }

  raster.file <- tempfile(fileext = ".png")
  draw(function() grDevices::png(raster.file, width = 240, height = 240, bg = "white"))
  rgb <- png::readPNG(raster.file)
  expect_equal(dim(rgb)[1:2], c(240L, 240L))
  blue <- rgb[, , 3] > 0.55 & rgb[, , 1] < 0.22
  orange <- rgb[, , 1] > 0.65 & rgb[, , 3] < 0.25
  expect_gt(mean(blue), 0.15)
  expect_gt(mean(orange), 0.15)
  expect_gt(mean(col(blue)[blue]), 120)
  expect_lt(mean(col(orange)[orange]), 120)

  svg.file <- tempfile(fileext = ".svg")
  draw(function() grDevices::svg(svg.file, width = 3, height = 3, bg = "white"))
  svg <- xml2::read_xml(svg.file, options = "NONET")
  paths <- xml2::xml_find_all(svg, "//*[local-name()='path']")
  descriptions <- xml2::xml_attr(paths, "d")
  # Both sampled semicircles have many line segments. Embedded bitmaps would
  # bypass this native path check and fail the additional image-node check.
  expect_gte(sum(grepl("[Mm]", descriptions) & nchar(descriptions) > 150), 2)
  expect_length(xml2::xml_find_all(svg, "//*[local-name()='image']"), 0L)

  pdf.file <- tempfile(fileext = ".pdf")
  draw(function() grDevices::pdf(pdf.file, width = 3, height = 3, bg = "white",
                                 compress = FALSE, useDingbats = FALSE))
  bytes <- readBin(pdf.file, what = "raw", n = file.info(pdf.file)$size)
  # The drawing stream is uncompressed, so check actual PDF move/line/fill
  # operators without adding a PDF interpreter to the package's test stack.
  bytes[as.integer(bytes) > 127L | bytes == as.raw(0L)] <- charToRaw(" ")
  program <- rawToChar(bytes)
  expect_match(program, "^%PDF-")
  expect_match(program, "%%EOF")
  expect_gt(length(regmatches(program, gregexpr("[0-9] l\\b", program, perl = TRUE))[[1L]]), 40L)
  expect_match(program, "\\bh\\s+(?:f\\*?|B\\*?)\\b", perl = TRUE)
  expect_false(grepl("/Subtype /Image", program, fixed = TRUE))
})
