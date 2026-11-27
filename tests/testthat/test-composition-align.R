test_that("panel alignment measures and renders the requested axis edges", {
  skip_if_not_installed("gridGraphics")
  skip_if_not_installed("lattice")
  skip_if_not_installed("svglite")

  calls <- 0L
  base <- function() {
    calls <<- calls + 1L
    graphics::par(mar = c(4, 7, 3, 2))
    graphics::plot(1:4, type = "n")
    usr <- graphics::par("usr")
    graphics::rect(usr[1], usr[3], usr[2], usr[4], col = "#E6F3EC", border = NA)
  }
  lattice <- lattice::xyplot(mpg ~ wt, data = mtcars, panel = function(...) {
    grid::grid.rect(gp = grid::gpar(fill = "#E7EDF8", col = NA))
    lattice::panel.xyplot(...)
  })
  gp <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() +
    ggplot2::labs(title = "Two lines\nabove the data") +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = "#FBF0DD", colour = NA))
  inputs <- list(base = base, lattice = lattice, ggplot = gp)
  initial_device <- grDevices::dev.cur()
  initial_devices <- grDevices::dev.list()
  for (axis in c("x", "y", "both")) {
    plan <- align_forma(plots = inputs, slot = c(115, 85), axis = axis,
                       device = svglite::svglite)
    expect_identical(names(plan$plots), names(inputs))
    expect_identical(rownames(plan$after), names(inputs))
    expect_identical(grDevices::dev.cur(), initial_device)
    expect_identical(grDevices::dev.list(), initial_devices)
    columns <- switch(axis, x = 1:2, y = 3:4, both = 1:4)
    expect_true(max(apply(plan$after[, columns, drop = FALSE], 2L,
                          function(x) diff(range(x)))) <= 0.1)
    items <- plan$plots
    stack <- identical(axis, "x")
    figure <- switch(axis, x = items[[1]] / items[[2]] / items[[3]],
      y = items[[1]] | items[[2]] | items[[3]],
      both = items[[1]] + items[[2]] + items[[3]] + patchwork::plot_layout(nrow = 1))
    size <- if (stack) c(123, 263) else c(353, 93)
    path <- tempfile(fileext = ".svg")
    ggplot2::ggsave(path, figure, device = svglite::svglite,
                    width = size[1], height = size[2], units = "mm")
    svg <- xml2::read_xml(path)
    unlink(path)
    nodes <- xml2::xml_find_all(svg,
      "//*[local-name()='rect'][contains(@style,'#E6F3EC') or contains(@style,'#E7EDF8') or contains(@style,'#FBF0DD')]")
    expect_length(nodes, 3L)
    first <- as.numeric(xml2::xml_attr(nodes, if (stack) "x" else "y"))
    last <- first + as.numeric(xml2::xml_attr(nodes, if (stack) "width" else "height"))
    spread <- max(diff(range(first)), diff(range(last))) * 25.4 / 72
    expect_lte(spread, 0.1)
  }
  expect_identical(calls, 3L)
})

test_that("panel alignment reports incompatible layouts and missing geometry", {
  gp <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  panel <- grid::rectGrob()
  expect_error(align_forma(gp, slot = c(100, 0)), "positive")
  expect_error(align_forma(gp, slot = c(100, 80), tolerance = NA), "tolerance")
  expect_error(align_forma(gp, slot = c(100, 80), device = "pdf"), "graphics opener")
  expect_error(align_forma(gp, slot = c(100, 80), device = function(...) NULL),
               "must open")
  expect_error(align_forma(panel, slot = c(100, 80)), "No panel recognized")
  expect_error(align_forma(as_forma(panel), slot = c(100, 80)), "original graphic")
  expect_error(align_forma(gp + ggplot2::facet_wrap(~ cyl), slot = c(100, 85)),
               "one unconstrained")
  expect_error(align_forma(gp + ggplot2::coord_fixed(), slot = c(100, 85)),
               "one unconstrained")
  expect_error(align_forma(panel, slot = c(100, 80), insets = list(c(50, 50, 0, 0))),
               "panel is empty")
  plan <- align_forma(panel, gp, slot = c(100, 80),
                      insets = list(c(9, 9, 9, 9), NULL))
  expect_true(max(abs(plan$after[1L, ] - plan$after[2L, ])) <= 0.1)
  frame <- grid::gTree(slot = c(100, 80), tolerance = 0.1, cl = "forma_panel_slot")
  grDevices::pdf(NULL, width = 90 / 25.4, height = 90 / 25.4)
  caller <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(caller))
  expect_error(grid::makeContent(frame), "needs a 100 x 80 mm cell")
})

test_that("failing Base measurements restore the caller's page and devices", {
  skip_if_not_installed("gridGraphics")
  grDevices::pdf(NULL)
  caller <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(caller))
  grDevices::dev.control(displaylist = "enable")
  graphics::plot(1:3)
  page <- grDevices::recordPlot()
  params <- graphics::par(no.readonly = TRUE)
  devices <- grDevices::dev.list()
  multi <- ~ {
    graphics::par(mfrow = c(1, 2))
    graphics::plot(1:4)
    graphics::plot(4:1)
  }
  expect_error(align_forma(multi, slot = c(120, 100)), "one Base data panel")
  expect_error(align_forma(function() stop("Fixture error"), slot = c(100, 85)),
               "Graphic 1: Fixture error")
  expect_identical(grDevices::dev.cur(), caller)
  expect_identical(grDevices::dev.list(), devices)
  expect_identical(grDevices::recordPlot(), page)
  expect_identical(graphics::par(no.readonly = TRUE), params)
})
