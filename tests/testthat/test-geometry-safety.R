geometry_table <- function(widths, heights, respect = FALSE) {
  table <- gtable::gtable(widths = widths, heights = heights, respect = respect)
  gtable::gtable_add_grob(table, grid::rectGrob(), t = 1L, l = 1L, name = "panel")
}

test_that("every panel must fit its slot on both axes", {
  wide <- geometry_table(grid::unit(120, "mm"), grid::unit(60, "mm"))
  tall <- geometry_table(grid::unit(60, "mm"), grid::unit(120, "mm"))
  for (axis in c("x", "y", "both")) {
    for (panel in list(wide, tall)) {
      error <- tryCatch(align_forma(panel, slot = c(70, 70), axis = axis),
                        ggforma_insufficient_space = identity)
      expect_s3_class(error, "ggforma_insufficient_space")
      expect_identical(error$index, 1L)
      expect_equal(error$available, c(70, 70))
      expect_equal(max(error$required), 120)
    }
  }
  plan <- align_forma(wide, slot = c(125, 70))
  expect_equal(forma_layout(plan)$width_mm, 120)
  stacked <- ggplus(tall, tall, ncol = 1, align = "panel")
  expect_error(check_forma(stacked, 100, 160), class = "ggforma_insufficient_space")
  positions <- forma_layout(check_forma(stacked, 100, 280, details = TRUE))
  expect_true(all(positions$bottom_mm >= 0 & positions$top_mm <= 280))
  expect_gte(positions$bottom_mm[1], positions$top_mm[2])
})

test_that("oversized ggplot panels cannot replace a complete export", {
  p <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
  q <- p + ggplot2::theme(panel.widths = grid::unit(120, "mm"))
  too_high <- p + ggplot2::theme(panel.heights = grid::unit(120, "mm"))
  expect_error(align_forma(q, slot = c(70, 80), axis = "y"),
               class = "ggforma_insufficient_space")
  expect_error(align_forma(too_high, slot = c(90, 80), axis = "x"),
               class = "ggforma_insufficient_space")
  figure <- ggplus(q, q, nrow = 1, align = "panel")
  path <- tempfile(fileext = ".pdf")
  on.exit(unlink(path))
  before <- grDevices::dev.list()
  save_forma(path, p, 160, 100)
  bytes <- readBin(path, "raw", file.size(path))
  for (details in c(FALSE, TRUE)) {
    error <- tryCatch(save_forma(path, figure, 160, 100, details = details, overwrite = TRUE),
                      ggforma_insufficient_space = identity)
    expect_s3_class(error, "ggforma_insufficient_space")
    expect_identical(readBin(path, "raw", file.size(path)), bytes)
    expect_identical(grDevices::dev.list(), before)
    if (details) {
      expect_false(error$report$summary$success)
      expect_gt(error$report$diagnostics$width_shortage_mm[1], 0)
    }
  }
  ok <- forma_layout(check_forma(figure, 320, 100, details = TRUE))
  expect_equal(ok$width_mm, c(120, 120))
  expect_true(all(ok$left_mm >= 0 & ok$right_mm <= 320))
  expect_lte(ok$right_mm[1], ok$left_mm[2])
})

test_that("unsupported fixed tracks fail in either position of a pair", {
  p <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
  flexible <- grid::unit(1, "null")
  extra <- grid::unit(c(1, 1), "null")
  mixed <- grid::unit.c(flexible, grid::unit(5, "mm"))
  columns <- geometry_table(extra, flexible, TRUE)
  rows <- geometry_table(flexible, extra, TRUE)
  partial <- geometry_table(mixed, flexible, TRUE)
  partial$respect <- matrix(c(1, 0), nrow = 1L)
  for (table in list(columns, rows, partial)) {
    for (i in 1:2) {
      pair <- list(p, p)
      pair[[i]] <- table
      error <- tryCatch(check_forma(ggplus(pair, nrow = 1, align = "panel"),
                                    200, 150, details = TRUE),
                        ggforma_aspect_conflict = identity)
      expect_s3_class(error, "ggforma_aspect_conflict")
      expect_identical(error$index, i)
      expect_false(error$report$summary$success)
    }
  }
  simple <- geometry_table(mixed, flexible, TRUE)
  good <- ggplus(simple, p, nrow = 1, align = "panel")
  layout <- forma_layout(check_forma(good, 200, 150, details = TRUE))
  expect_equal(layout$width_mm[1], layout$height_mm[1])
  expect_lte(diff(range(layout$bottom_mm)), 0.02)
  expect_lte(diff(range(layout$top_mm)), 0.02)
  # A relative inset can change when the fixed table is resized to fit.
  relative <- geometry_table(grid::unit.c(flexible, grid::unit(0.3, "npc")),
                             flexible, TRUE)
  expect_error(check_forma(ggplus(relative, p, nrow = 1, align = "panel"), 260, 80),
               class = "ggforma_aspect_conflict")
  wide <- p + ggplot2::theme(panel.widths = grid::unit(120, "mm"))
  for (pair in list(list(wide, simple), list(simple, wide))) {
    expect_error(check_forma(ggplus(pair, nrow = 1, align = "panel"), 180, 150),
                 class = "ggforma_insufficient_space")
  }
})

test_that("alignment tolerance cannot override physical cell dimensions", {
  plan <- align_forma(grid::rectGrob(), slot = c(100, 60), tolerance = 100,
                      insets = list(rep(0, 4)))
  part <- plan$plots[[1]]
  expect_error(check_forma(part, 40, 40), class = "ggforma_insufficient_space")
  expect_error(check_forma(part, 96, 60, details = TRUE), class = "ggforma_insufficient_space")
  expect_error(check_forma(part, 100, 58), class = "ggforma_insufficient_space")
  expect_true(check_forma(part, 100, 60))
  expect_true(check_forma(part, 99.99999, 60))
})
