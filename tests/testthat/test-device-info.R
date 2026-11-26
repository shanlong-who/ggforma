test_that("the diagnostic reports the current device without opening one", {
  before <- grDevices::dev.cur()
  info <- forma_device_info()
  expect_identical(grDevices::dev.cur(), before)
  expect_identical(info$device, names(before))
  expect_identical(info$number, as.integer(before))
  expect_identical(info$active, as.integer(before) != 1L)
  if (!info$active) expect_true(is.na(info$positioned_glyphs))

  path <- tempfile(fileext = ".png")
  ragg::agg_png(path, width = 300, height = 140, res = 96)
  tryCatch({
    expect_true(forma_device_info()$positioned_glyphs)
    grid::grid.draw(markup_grob("Estimate $frac(x, n)$", "mixed"))
  }, finally = grDevices::dev.off())
  expect_gt(sum(png::readPNG(path)[, , 1] < 0.5), 40L)
  expect_identical(grDevices::dev.cur(), before)
})

test_that("a device without glyph support can still draw native formulas", {
  path <- tempfile(fileext = ".ps")
  grDevices::postscript(path, width = 4, height = 3, horizontal = FALSE)
  tryCatch({
    info <- forma_device_info()
    expect_identical(info$positioned_glyphs, grDevices::dev.capabilities("glyphs")$glyphs)
    grid::grid.draw(formula_grob("sum(x[i],i==1,n)"))
    grid::grid.draw(markup_grob("$frac(x,n)$", format = "mixed", family = ""))
    if (!isTRUE(info$positioned_glyphs)) {
      expect_match(info$advice, "postscript.*positioned glyph")
      expect_match(info$advice, "agg_png")
      expect_error(grid::makeContent(markup_grob("**Estimate**")), "postscript.*positioned glyph")
    }
  }, finally = grDevices::dev.off())
  expect_true(any(grepl("showpage", readLines(path, warn = FALSE), fixed = TRUE, useBytes = TRUE)))
})
