test_that("static managed children have the same coverage under native and Grid roots", {
  plan <- align_forma(grid::rectGrob(), slot = c(35, 25), insets = list(rep(0, 4)))
  annotation <- patchwork::patchGrob(plan$plots[[1L]])
  fig <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) +
    ggplot2::geom_point() + ggplot2::annotation_custom(annotation)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  table <- ggplot2::ggplotGrob(fig)
  for (x in list(fig, table, grid::grobTree(table))) {
    report <- check_forma(x, 180, 110, details = TRUE)
    expect_identical(report$summary$managed_panels, 1L)
    expect_equal(report$layout$width_mm, 35)
    expect_equal(report$layout$height_mm, 25)
    expect_identical(report$layout$measurement_source, "manual")
  }
})

test_that("a rotated placement reports the page bounds of all four corners", {
  grob <- align_forma(grid::rectGrob(), slot = c(70, 50),
                      insets = list(rep(2, 4)))$plots[[1L]]
  point <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
  tab <- align_forma(point, slot = c(72, 55))
  for (piece in list(grob, tab$plots[[1L]])) {
    original <- if (identical(piece, grob)) c(66, 46) else
      c(forma_layout(tab)$width_mm, forma_layout(tab)$height_mm)
    for (angle in c(0, 45, 90, 180)) {
      root <- grid::grobTree(patchwork::patchGrob(piece),
                             vp = grid::viewport(angle = angle))
      # Grid warns that clipping is unavailable in a rotated viewport.
      report <- suppressWarnings(check_forma(root, 150, 110, details = TRUE))
      rad <- angle * pi / 180
      bounds <- abs(cos(rad)) * original + abs(sin(rad)) * rev(original)
      expect_equal(report$layout$width_mm, bounds[1L], tolerance = 1e-6)
      expect_equal(report$layout$height_mm, bounds[2L], tolerance = 1e-6)
    }
  }
})

test_that("pre-0.3 numeric cell indices are normalized even for incomplete reports", {
  p <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
  old <- function(inputs) {
    grid <- patchwork::patchGrob(ggplus(inputs, ncol = 2, align = "panel"))
    i <- which(vapply(grid$grobs, inherits, logical(1), "forma_panel_grid"))
    stopifnot(length(i) == 1L)
    grid$grobs[[i]]$groups <- list(c(1, 2), c(1, 1))
    grid
  }
  valid <- check_forma(old(list(p, p)), 240, 100, details = TRUE)
  expect_identical(valid$layout$col, 1:2)
  failed <- tryCatch(check_forma(old(list(p, p + ggplot2::facet_wrap(~ height))),
                                 240, 100, details = TRUE), error = identity)
  expect_s3_class(failed, "ggforma_panel_ambiguous")
  expect_identical(failed$report$layout$row, c(1L, 1L))
})

test_that("a stored fixed slot gets a fresh bounds check or an explicit coverage warning", {
  plan <- align_forma(grid::rectGrob(), slot = c(70, 50), insets = list(rep(0, 4)))
  stored <- patchwork::patchGrob(plan$plots[[1L]])
  i <- which(vapply(stored$grobs, inherits, logical(1), "forma_panel_slot"))
  expect_length(i, 1L)
  stored$grobs[[i]]$info$planned[2L] <- 120
  expect_error(check_forma(stored, 120, 80), class = "ggforma_insufficient_space")
  stored$grobs[[i]]$info <- NULL
  expect_true(check_forma(stored, 120, 80))
  expect_warning(result <- check_forma(stored, 120, 80, details = TRUE),
                 class = "ggforma_untracked_slot")
  expect_equal(nrow(result$layout), 0)
  expect_identical(result$diagnostics$type, "ggforma_untracked_slot")
})
