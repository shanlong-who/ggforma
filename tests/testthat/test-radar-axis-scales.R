radar_axis_limits_fixture <- function() {
  limits <- data.frame(axis = c("c", "b", "a"), lower = c(-4, 0, 0), upper = c(12, 1200, 100))
  limits$breaks <- list(c(-4, 0, 4, 12), c(900, 300, 720), NULL)
  limits
}

test_that("keyed bounds align long, wide and native data across panels", {
  limits <- radar_axis_limits_fixture()
  wide <- data.frame(period = c("After", "Before"), a = c(55, 90), b = c(720L, 720L), c = c(12, -4))
  axes <- c("b", "c", "a")
  long <- data.frame(period = rep(wide$period, each = 3L), axis = factor(rep(axes, 2L), levels = axes),
                     value = as.vector(t(wide[axes])))
  p <- ggradar(wide, vars = all_of(axes), facet = period, limits = limits, label = TRUE)
  q <- ggradar(long, axis, value, facet = period, limits = limits, label = TRUE)
  expect_equal(ggplot2::ggplot_build(p)$data, ggplot2::ggplot_build(q)$data)
  expect_equal(p$data$radius, c(.6, 1, .55, .6, 0, .9))
  expect_equal(p$data$value, long$value)

  spec <- radar_spec(axes, limits)
  expect_identical(spec$limits$axis, axes)
  expect_equal(spec$limits$upper, c(1200, 12, 100))
  base <- ggplot2::ggplot(long, ggplot2::aes(axis = axis, value = value, group = 1)) +
    ggplot2::facet_wrap(~ period) + ggplot2::coord_fixed()
  native <- base + geom_radar_grid(spec) + geom_radar(spec = spec) + geom_radar_label(spec = spec)
  layers <- ggplot2::ggplot_build(native)$data
  expect_equal(lengths(split(layers[[4L]]$label, layers[[4L]]$PANEL)), c(`1` = 10L, `2` = 10L))
  expect_identical(layers[[4L]]$label[1:10], layers[[4L]]$label[11:20])
  expect_equal(layers[[6L]]$radius, p$data$radius)
  expect_identical(layers[[7L]]$label, radar_format_value(p$data$value))
  expect_equal(ggplot2::get_layer_data(base + stat_radar(limits = limits))$radius, p$data$radius)
  expect_s3_class(ggplot2::ggplotGrob(native), "gtable")

  partial <- long[-2L, ]
  gap <- base + geom_radar(data = partial, spec = spec, missing = "gap")
  after <- subset(ggplot2::get_layer_data(gap), PANEL == 1L)
  expect_equal(after$radius, c(.6, .55))
  expect_true(all(!after$.radar_complete))
})

test_that("ticks follow the axis transform while rings stay at fixed fractions", {
  limits <- radar_axis_limits_fixture()
  spec <- radar_spec(c("a", "b", "c"), limits, start = pi / 2, direction = -1)
  grid <- geom_radar_grid(spec)
  expect_equal(unique(grid[[1L]]$data$radius), seq(.25, 1, by = .25))
  ticks <- grid[[3L]][[1L]]$data
  expect_equal(sqrt(ticks$x^2 + ticks$y^2), c(.25, .5, .75, 1, .25, .6, .75, .25, .5, 1))
  expect_identical(ticks$label, c("25", "50", "75", "100", "300", "720", "900", "0", "4", "12"))
  expect_equal(ticks$x[1:4], seq(.25, 1, by = .25))
  expect_equal(ticks$y[1:4], rep(0, 4))
  expect_identical(grid[[4L]]$data$label, c("a\n0 to 100", "b\n0 to 1200", "c\n-4 to 12"))

  limits$breaks <- rep(list(numeric(0)), 3L)
  expect_null(geom_radar_grid(radar_spec(c("a", "b", "c"), limits))[[3L]])
  expect_null(geom_radar_grid(spec, show_ticks = FALSE)[[3L]])
  expect_null(geom_radar_grid(spec, grid = "none")[[1L]])
  expect_error(geom_radar_grid(spec, breaks = c(0, 25)), "limits table")
  # At a large signed span, calculating the upper tick by addition can lose it.
  limits$lower[1L] <- -1e16
  limits$upper[1L] <- 1
  limits$breaks <- NULL
  ticks <- geom_radar_grid(radar_spec(c("a", "b", "c"), limits))[[3L]][[1L]]$data
  expect_equal(sqrt(tail(ticks$x, 1L)^2 + tail(ticks$y, 1L)^2), 1)
  expect_equal(as.numeric(tail(ticks$label, 1L)), 1)
})

test_that("axis bounds and tick definitions fail early with useful messages", {
  limits <- radar_axis_limits_fixture()
  axes <- c("a", "b", "c")
  expect_error(radar_spec(axes, limits[c(1, 1, 2), ]), "each radar axis ID exactly once")
  expect_error(radar_spec(axes, transform(limits, axis = c("a", "b", "unknown"))), "axis ID")
  expect_error(radar_spec(axes, limits[1:2, ]), "axis ID")
  expect_error(radar_spec(axes, limits[c("axis", "lower")]), "axis, lower and upper")
  expect_error(radar_spec(axes, transform(limits, upper = lower)), "finite increasing bounds")
  expect_error(radar_spec(axes, transform(limits, lower = c(-1e308, 0, 0),
                                          upper = c(1e308, 1200, 100))), "finite positive span")
  expect_error(radar_spec(axes, transform(limits, lower = c(NA, 0, 0))), "finite increasing")
  expect_error(radar_spec(axes, transform(limits, breaks = 0)), "list of numeric vectors")
  limits$breaks[1L] <- list(c(-4, 0, 0, 12))
  expect_error(radar_spec(axes, limits), "Breaks for axis.*c")
  limits$breaks[1L] <- list(c(-5, 0))
  expect_error(radar_spec(axes, limits), "inside its limits")
  limits$breaks[1L] <- list(Inf)
  expect_error(radar_spec(axes, limits), "distinct finite values")

  limits <- radar_axis_limits_fixture()
  data <- data.frame(axis = axes, value = c(80, 500, 13))
  expect_error(ggradar(data, axis, value, limits = limits), "outside limits for axis.*c")
  p <- ggplot2::ggplot(data, ggplot2::aes(axis = axis, value = value, group = 1))
  expect_error(ggplot2::ggplot_build(p + geom_radar(spec = radar_spec(axes, limits))),
               "outside limits for axis.*c")
  data$value[3L] <- NaN
  expect_error(ggradar(data, axis, value, limits = limits), "finite numbers or NA")
})
