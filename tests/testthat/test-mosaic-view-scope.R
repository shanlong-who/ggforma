test_that("spinogram ticks are positioned at cumulative bin shares in each panel", {
  d <- data.frame(value = c(0, 1, 1, 3, 4, 5, 5), class = factor(c("x", "y", "x", "y", "x", "x", "y")))
  p <- ggmosaic(class ~ value, data = d, view = "spine", breaks = 0:5)
  z <- ggplot2::layer_data(p)
  tab <- table(cut(d$value, breaks = 0:5, include.lowest = TRUE), d$class)
  expect_equal(z$observed, as.double(tab))
  expect_equal(z$xmax[seq_len(5)], cumsum(rowSums(tab)) / nrow(d), ignore_attr = TRUE)
  ticks <- z$.mosaic_margin[[1]]
  ticks <- ticks[ticks$depth == 1L, ]
  expect_equal(ticks$xmin, unique(c(0, cumsum(as.double(rowSums(tab))) / nrow(d))))
  expect_true(any(grepl("\u2026", ticks$label)))
  expect_error(ggmosaic(class ~ value, data = d, view = "spine", breaks = 0:5, gap = .1), "zero gap")
  bins <- ggplot2::layer_data(ggmosaic(Species ~ Sepal.Length, data = iris, view = "spine"))
  expect_equal(sum(bins$observed), 150)
})

test_that("equal-sized panels project shared models with a table-wide diagnostic", {
  tab <- as.table(array(c(8, 2, 3, 9, 6, 11, 4, 2, 3, 6, 2, 12, 23, 5, 9, 19), c(2,2,2,2),
                        dimnames = list(A = letters[1:2], B = LETTERS[1:2], C = c("X","Y"), D = c("I","II"))))
  p <- ggmosaic(~ A + B | C + D, data = tab, view = "conditional", fit_scope = "table",
                model = ~ A * B + C + D, label = NULL, shade = "residual", type = "expected")
  z <- ggplot2::layer_data(p)
  all_cells <- mosaic_layout(tab, model = ~ A * B + C + D)$cells
  seen_difference <- FALSE
  for (part in split(z, z$PANEL)) {
    diag <- part$.mosaic_diagnostics[[1]]
    ref <- all_cells[all_cells$C == diag$stratum$C & all_cells$D == diag$stratum$D, ]
    expect_identical(diag$scope, "table")
    expect_equal(part$observed, ref$observed)
    expect_equal(part$expected, ref$expected)
    expect_equal(part$residual, ref$residual)
    expect_equal(part$table_proportion, ref$proportion)
    expect_equal(part$proportion, ref$observed / sum(ref$observed))
    expect_equal((part$xmax - part$xmin) * (part$ymax - part$ymin), ref$expected / sum(ref$expected))
    seen_difference <- seen_difference || abs(sum(part$expected) - sum(part$observed)) > 1e-5
  }
  expect_true(seen_difference)
  zh <- ggplot2::layer_data(p + locale_forma("zh-CN"))
  expect_identical(z[c("expected","residual","xmin","ymin")], zh[c("expected","residual","xmin","ymin")])
  local <- ggplot2::layer_data(ggmosaic(~ A + B | C + D, data = tab, view = "conditional"))
  expect_false(isTRUE(all.equal(local$expected, z$expected)))
  expect_equal(vapply(split(local$proportion, local$PANEL), sum, numeric(1)), rep(1,4), ignore_attr = TRUE)
})

test_that("fixed physical gutters have the requested size on different devices", {
  tab <- as.table(matrix(c(2, 11, 10, 3, 8, 9), 3, dimnames = list(A = letters[1:3], B = c("N","Y"))))
  p <- ggmosaic(tab, gap = grid::unit(c(2,1), "mm"), layout_size = c(75, 50), labeling = "none")
  z <- ggplot2::layer_data(p)
  first <- z[z$.mosaic_keys$B == "N", ]
  expect_equal(first$xmin[-1] - head(first$xmax, -1), rep(2/75,2))
  for (width in c(6, 8)) {
    path <- tempfile(fileext = ".pdf")
    grDevices::pdf(path, width = width, height = 5)
    tryCatch({
      expect_no_warning(grid::grid.draw(ggplot2::ggplotGrob(p)))
      grid::grid.force()
      names <- grid::grid.ls(viewports = TRUE, grobs = FALSE, print = FALSE)$name
      grid::seekViewport(names[grepl("^panel[.]", names)][1])
      expect_equal(grid::convertWidth(grid::unit(1,"npc"), "mm", valueOnly = TRUE), 75)
      expect_equal(grid::convertHeight(grid::unit(1,"npc"), "mm", valueOnly = TRUE), 50)
      expect_equal(grid::convertWidth(grid::unit(first$xmin[2] - first$xmax[1],"npc"), "mm",
                                     valueOnly = TRUE), 2)
    }, finally = grDevices::dev.off())
  }
  custom <- function(split) if (split$depth == 1) c(.02, .03) else 0
  cells <- mosaic_layout(tab, gap = custom)$cells
  expect_equal(cells$xmin[2:3] - cells$xmax[1:2], c(.02,.03))
  expect_error(mosaic_layout(tab, gap = grid::unit(65,"mm"), layout_size = c(50,50)), "positive space")
  expect_error(mosaic_layout(tab, gap = grid::unit(1,"npc")), "absolute")
})
