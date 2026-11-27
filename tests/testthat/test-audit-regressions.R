test_that("an alignment opener failure closes the new device and removes its temporary file", {
  grDevices::pdf(NULL)
  caller <- grDevices::dev.cur()
  devices <- grDevices::dev.list()
  on.exit({
    for (id in setdiff(grDevices::dev.list(), devices)) grDevices::dev.off(id)
    grDevices::dev.off(caller)
  })
  output <- NULL
  faulty <- function(file, width, height) {
    output <<- file
    grDevices::pdf(file, width = width, height = height)
    stop("Intentional opener failure")
  }
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  expect_error(align_forma(p, p, slot = c(100, 80), device = faulty), "Intentional opener failure")
  expect_identical(grDevices::dev.cur(), caller)
  expect_identical(grDevices::dev.list(), devices)
  expect_false(file.exists(output))

  wrong_active <- function(file, width, height) {
    grDevices::pdf(file, width = width, height = height)
    grDevices::dev.set(caller)
  }
  expect_error(align_forma(p, p, slot = c(100, 80), device = wrong_active), "leave it active")
  expect_identical(grDevices::dev.list(), devices)
})

test_that("statistical and identity pies reject collapsed or overflowing diameters", {
  data <- data.frame(term = c("a", "b"), count = c(1, 2))
  p <- ggplot2::ggplot(data, ggplot2::aes(slice = term, weight = count))
  expect_error(ggplot2::ggplot_build(p + geom_pie(x0 = 1e20, r = 1)), "radii cannot be resolved")
  expect_error(ggplot2::ggplot_build(p + geom_pie(y0 = 1e308, r = 1e308)), "radii cannot be resolved")
  entries <- ggplot2::ggplot(data.frame(lo = 0, hi = 1), ggplot2::aes(start = lo, end = hi))
  expect_error(ggplot2::ggplot_build(entries + geom_pie(stat = "identity", y0 = 1e20)), "radii cannot be resolved")
  sectors <- ggplot2::get_layer_data(p + geom_pie(x0 = 1e6, r = 0.125))
  expect_equal(sectors$xmax - sectors$xmin, rep(0.25, 2L))
})
