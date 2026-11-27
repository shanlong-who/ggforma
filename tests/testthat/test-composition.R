test_that("native inputs keep patchwork's own operators and layout", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  patch <- p | p
  expect_identical(as_forma(p), p)
  expect_identical(as_forma(patch), patch)
  grid_plot <- as_forma(grid::textGrob("Grid label"))
  table_plot <- as_forma(ggplot2::ggplotGrob(p))
  for (assembled in list(grid_plot + p, grid_plot | p, grid_plot / p,
                         (grid_plot | p) / (table_plot | patch),
                         (p | grid_plot) & ggplot2::theme_minimal())) {
    expect_s3_class(assembled, "patchwork")
    expect_s3_class(patchwork::patchworkGrob(assembled), "gtable")
  }
})

test_that("ggassemble accepts names, sizes, graphics and lists", {
  a <- grid::textGrob("A")
  b <- grid::textGrob("B")
  design <- "BA"
  pieces <- list(A = a, B = b)
  manual <- patchwork::wrap_plots(lapply(pieces, as_forma), design = design)
  expect_identical(ggassemble(A = a, B = b, design = design), manual)
  expect_identical(ggassemble(plots = pieces, design = design), manual)
  expect_identical(ggassemble(pieces, design = design), manual)
  result <- ggassemble(a, b, nrow = 1, widths = c(1, 2))
  expect_s3_class(patchwork::patchworkGrob(result), "gtable")
  expect_error(ggassemble(), "at least one")
  expect_error(ggassemble(a, plots = pieces), "Supply graphics")
  expect_error(ggassemble(plots = 1:3), "at least one")
  expect_error(as_forma(NULL), "Unsupported graphic")
  expect_error(as_forma(a, clip = NA), "clip must")
})

test_that("Base capture evaluates once and preserves the caller's graphics", {
  skip_if_not_installed("gridGraphics")
  grDevices::pdf(NULL, width = 7, height = 6)
  caller <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(caller))
  grDevices::dev.control(displaylist = "enable")
  graphics::plot(1:4)
  initial_page <- grDevices::recordPlot()
  initial_parameters <- graphics::par(no.readonly = TRUE)
  initial_devices <- grDevices::dev.list()
  times <- 0L
  callback <- function() {
    times <<- times + 1L
    graphics::par(mar = c(3, 3, 3, 3))
    graphics::plot(4:1)
  }

  captured <- as_forma(callback, width = 4.5, height = 3.5)
  formula <- local({
    values <- c(1, 2, 4, 4, 5)
    as_forma(~ graphics::hist(values))
  })
  recording <- as_forma(initial_page)
  expect_error(as_forma(function() stop("Drawing failed")), "Drawing failed")
  expect_error(as_forma(cyl ~ mpg), "one-sided")
  expect_error(as_forma(callback, width = Inf), "positive finite")
  expect_identical(grDevices::dev.cur(), caller)
  expect_identical(grDevices::dev.list(), initial_devices)
  expect_identical(graphics::par(no.readonly = TRUE), initial_parameters)
  expect_identical(grDevices::recordPlot(), initial_page)

  patch <- (captured | formula) / recording
  print(patch)
  print(patch)
  expect_identical(times, 1L)
})

test_that("capture restores the caller's Grid viewport", {
  skip_if_not_installed("lattice")
  grDevices::pdf(NULL)
  caller <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(caller))
  grid::pushViewport(grid::viewport(name = "caller"))
  path <- grid::current.vpPath()
  devices <- grDevices::dev.list()

  trellis <- lattice::xyplot(mpg ~ wt | factor(cyl), data = mtcars)
  expect_s3_class(as_forma(trellis), "wrapped_patch")
  expect_error(as_forma(lattice::xyplot(mpg ~ wt, data = mtcars,
    panel = function(...) stop("Panel failed"))), "Panel failed")
  expect_identical(grDevices::dev.list(), devices)
  expect_identical(grDevices::dev.cur(), caller)
  expect_identical(grid::current.vpPath(), path)
})

test_that("mixed graphics draw vectors on an SVG file", {
  skip_if_not_installed("gridGraphics")
  skip_if_not_installed("lattice")
  skip_if_not_installed("svglite")
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path))
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  mixed <- ggassemble(
    ~ graphics::hist(mtcars$mpg, main = "Base histogram"),
    lattice::xyplot(mpg ~ wt, data = mtcars, main = "Lattice scatter"),
    p, ggforma::ggmosaic(marginSums(HairEyeColor, c(1, 2))),
    ncol = 2
  )
  svglite::svglite(path, width = 11, height = 8)
  device <- grDevices::dev.cur()
  tryCatch(print(mixed), finally = grDevices::dev.off(device))
  svg <- xml2::read_xml(path)
  expect_length(xml2::xml_find_all(svg, "//*[local-name()='image']"), 0L)
  expect_true(length(xml2::xml_find_all(svg, "//*[local-name()='circle' or local-name()='rect']")) > 20L)
  text <- xml2::xml_text(xml2::xml_find_all(svg, "//*[local-name()='text']"))
  expect_true(all(c("Base histogram", "Lattice scatter") %in% text))
})
