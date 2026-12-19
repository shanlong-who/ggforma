test_that("custom fixed table contexts cannot silently rescale a panel", {
  panel <- grid::unit(1, "null")
  p <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
  table <- gtable::gtable(panel, panel, respect = TRUE)
  table <- gtable::gtable_add_grob(table, grid::rectGrob(), 1, 1, name = "panel")
  custom <- table
  custom$vp <- grid::viewport(width = 0.5, height = 0.5)
  styled <- table
  styled$gp <- grid::gpar(fontsize = 30)
  styled$widths <- grid::unit.c(panel, grid::unit(1, "lines"))
  for (obj in list(custom, styled)) {
    pair <- ggplus(obj, p, nrow = 1, align = "panel")
    for (details in c(FALSE, TRUE)) {
      expect_error(check_forma(pair, 220, 110, details = details), class = "ggforma_aspect_conflict")
    }
  }
  custom$respect <- FALSE
  pair <- ggplus(custom, p, nrow = 1, align = "panel")
  actual <- forma_layout(check_forma(pair, 220, 110, details = TRUE))
  expect_equal(actual$height_mm[1], actual$height_mm[2], tolerance = 0.001)
})

test_that("a failed measurement preserves its error and restores the active device", {
  before <- grDevices::dev.list()
  original <- options(warn = 2)
  on.exit({
    options(original)
    for (id in setdiff(grDevices::dev.list(), before)) suppressWarnings(grDevices::dev.off(id))
  })
  grDevices::pdf(NULL)
  previous <- grDevices::dev.cur()
  panel <- grid::unit(1, "null")
  table <- gtable::gtable(panel, panel)
  failure <- grid::recordGrob(stop("primary scratch failure"), list())
  table <- gtable::gtable_add_grob(table, failure, 1, 1, name = "panel")
  devices <- grDevices::dev.list()
  expect_error(align_forma(table, slot = c(100, 100)), "primary scratch failure")
  expect_identical(grDevices::dev.cur(), previous)
  expect_identical(grDevices::dev.list(), devices)
})

test_that("row and column slots retain their shape and report shortages", {
  for (n in 1:2) {
    slot <- matrix(c(100, 60), nrow = n)
    plan <- align_forma(grid::rectGrob(), slot = slot, insets = list(rep(0, 4)))
    expect_identical(plan$slot, slot)
    failure <- tryCatch(check_forma(plan$plots[[1]], 40, 40, details = TRUE),
                        ggforma_insufficient_space = identity)
    d <- failure$report$diagnostics
    expect_equal(d$required_width_mm, 100)
    expect_equal(d$required_height_mm, 60)
    expect_equal(d$width_shortage_mm, 100 - d$available_width_mm)
    expect_equal(d$height_shortage_mm, 60 - d$available_height_mm)
  }
})
