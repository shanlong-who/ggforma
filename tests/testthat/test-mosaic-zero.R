test_that("unsplit missing branches have one marker and retain every original leaf", {
  tab <- array(c(0L, 2L, 0L, 3L, 0L, 4L, 0L, 5L), c(2L, 2L, 2L),
               list(branch = c("absent", "present"), arm = c("x", "y"), end = c("a", "b")))
  mask <- tab == 0
  mask[1L, 2L, 2L] <- FALSE
  p <- ggmosaic(tab, model = "none", structural = mask, zero_size = 3, labeling = "cells",
                zero_pch = 21, zero_gp = grid::gpar(col = "red", fill = "blue", lwd = 2))
  d <- ggplot2::layer_data(p)
  expect_equal(nrow(d), length(tab))
  expect_equal(sum(d$structural), 3)
  expect_length(unique(d$zero_node[d$observed == 0]), 1)
  show <- function(plot) {
    cells <- ggplot2::layer_data(plot)
    display <- attr(plot, "ggforma_chart")$recipe$display
    mosaic_zero_points(cells, display)
  }
  one <- show(p)
  expect_equal(nrow(one), 1L)
  expect_equal(c(one$x, one$y), c(0, .5))
  expect_identical(one$shape, 21L)
  expect_identical(one$colour, "red")
  expect_identical(one$fill, "blue")
  all <- ggmosaic(tab, zero_size = 2, labeling = "cells")
  expect_equal(nrow(show(all)), 1L)
  separate <- ggmosaic(tab, zero_size = 2, zero_split = TRUE, labeling = "cells")
  expect_equal(nrow(show(separate)), 4L)
  expect_equal(nrow(show(ggmosaic(tab, zero_size = 2, zero_shade = TRUE, labeling = "cells"))), 4L)
  # Positive expected geometry preserves distinct zero cells in the interior.
  obs <- array(c(0, 3, 4, 5), c(2,2), list(a = letters[1:2], b = letters[1:2]))
  fitted <- ggmosaic(obs, type = "expected", zero_size = 2, labeling = "cells")
  pt <- show(fitted)
  cell <- ggplot2::layer_data(fitted)[1L, ]
  expect_true(cell$xmax > cell$xmin && cell$ymax > cell$ymin)
  expect_equal(c(pt$x, pt$y), c(cell$label_x, cell$label_y))
  expect_error(ggmosaic(tab, zero_pch = 26), "zero_pch")
  expect_error(ggmosaic(tab, zero_gp = grid::gpar(fontsize = 10)), "zero_gp")
  grid::grid.force(ggplot2::ggplotGrob(p))
  if (requireNamespace("plotly", quietly = TRUE)) {
    traces <- plotly::ggplotly(all, width = 650, height = 440)$x$data
    marks <- Filter(function(tr) identical(tr$mode, "markers"), traces)
    expect_equal(length(marks[[1L]]$x), 1L)
    expect_equal(c(marks[[1L]]$x, marks[[1L]]$y), c(0, .5))
    expect_match(marks[[1L]]$text, "4 sampling-zero cells", fixed = TRUE)
    traces <- plotly::ggplotly(p, width = 650, height = 440)$x$data
    point <- Filter(function(tr) identical(tr$mode, "markers"), traces)[[1L]]
    expect_identical(point$marker$color, plotly::toRGB("blue"))
    expect_identical(point$marker$line$color, plotly::toRGB("red"))
  }
})
