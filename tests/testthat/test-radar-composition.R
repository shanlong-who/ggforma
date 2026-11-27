test_that("native Radar plots can be composed without changing their data or coordinates", {
  scores <- data.frame(period = c("Before", "After"), Tests = c(540, 820),
                       Coverage = c(64, 82), Wait = c(10, 6))
  axes <- names(scores)[-1L]
  limits <- data.frame(axis = axes, lower = c(0, 0, 2), upper = c(1200, 100, 14))
  bounds <- data.frame(axis = axes, lower = c(360, 45, 4), upper = c(960, 90, 12))
  radar <- ggradar(scores, vars = all_of(axes), facet = period, limits = limits, grid = "circle",
                  reference = c(Tests = 720, Coverage = 75, Wait = 8), intervals = bounds)
  counts <- ggplot2::ggplot(scores, ggplot2::aes(period, Tests)) + ggplot2::geom_col()
  table <- as_forma(grid::textGrob("Service indicators"))
  before <- ggplot2::ggplot_build(radar)$data

  expect_identical(as_forma(radar), radar)
  native <- (as_forma(radar) / (counts | table)) + patchwork::plot_annotation(tag_levels = "A")
  assembled <- ggassemble(plots = list(radar, counts), ncol = 1L, heights = c(NA, 0.6))
  expect_s3_class(native, "patchwork")
  expect_s3_class(assembled, "patchwork")
  expect_s3_class(patchwork::patchworkGrob(native), "gtable")
  expect_s3_class(patchwork::patchworkGrob(assembled), "gtable")
  expect_identical(ggplot2::ggplot_build(radar)$data, before)
  expect_error(align_forma(radar, counts, slot = c(100, 80)), "one unconstrained ggplot panel")
})
