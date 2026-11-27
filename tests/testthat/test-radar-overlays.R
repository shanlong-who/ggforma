radar_overlay_fixture <- function() {
  axes <- letters[1:5]
  values <- data.frame(period = rep(c("Before", "After"), each = 5L), axis = rep(axes, 2L),
                       score = c(38, 540, 7, 32, -3, 64, 800, 9, 37, 12))
  limits <- data.frame(axis = axes, lower = c(0, 0, 2, 10, -20), upper = c(100, 1200, 14, 50, 20))
  limits$breaks <- list(c(40, 80), c(240, 720), c(5, 11), NULL, c(-10, 10))
  bounds <- data.frame(axis = axes, lower = c(30, 360, 5, 20, -10), upper = c(80, 960, 11, 42, 10))
  list(axes = axes, values = values, limits = limits, bounds = bounds, spec = radar_spec(axes, limits),
       reference = c(d = 34, c = 8, e = 6, a = 60, b = 720))
}

test_that("high-level overlays share axis transforms and keep facet scales and ticks", {
  x <- radar_overlay_fixture()
  base <- ggradar(x$values, axis, score, limits = x$limits, facet = period, label = TRUE)
  plot <- ggradar(x$values, axis, score, limits = x$limits, facet = period, label = TRUE,
                  reference = x$reference, intervals = x$bounds[5:1, ])
  expect_identical(plot$data, base$data)
  old <- ggplot2::ggplot_build(base)$data
  layers <- ggplot2::ggplot_build(plot)$data
  expect_equal(layers[2:7], old[1:6])
  band <- layers[[1L]]
  expect_equal(as.integer(table(band$PANEL)), c(10L, 10L))
  expect_equal(band$subgroup, rep(rep(1:2, each = 5L), 2L))
  expect_equal(sqrt(band$x^2 + band$y^2), rep(c(.8, .8, .75, .8, .75, .25, .25, .25, .3, .3), 2L))
  marks <- layers[[9L]]
  expect_equal(sqrt(marks$x^2 + marks$y^2), rep(c(.6, .6, .5, .6, .65), 2L))
  expect_equal(layers[[8L]]$linetype, rep("dashed", 10L))
  expect_equal(layers[10:13], old[7:10])
  expect_s3_class(ggplot2::ggplotGrob(plot), "gtable")

  scalar <- ggradar(x$values, axis, score, limits = c(-20, 1200), reference = 400, facet = period)
  table <- data.frame(axis = x$axes, value = 400)
  repeated <- ggradar(x$values, axis, score, limits = c(-20, 1200), reference = table, facet = period)
  expect_equal(ggplot2::ggplot_build(scalar)$data, ggplot2::ggplot_build(repeated)$data)

  x$values$.radar_band_ring <- x$values$period
  collision <- ggradar(x$values, axis, score, limits = x$limits, intervals = x$bounds,
                       reference = x$reference, facet = .radar_band_ring)
  expect_equal(nrow(ggplot2::ggplot_build(collision)$layout$layout), 2L)
})

test_that("band runs retain the cyclic seam and leave gaps around missing endpoints", {
  x <- radar_overlay_fixture()
  native <- function(data, missing = "error", spec = x$spec) {
    ggplot2::ggplot(data, ggplot2::aes(axis = axis, lower = lower, upper = upper, group = 1)) +
      geom_radar_band(spec = spec, missing = missing) + ggplot2::coord_fixed()
  }
  bounds <- x$bounds
  bounds$upper[bounds$axis == "c"] <- NA_real_
  expect_error(ggplot2::ggplot_build(native(bounds)), "Missing radar interval bound for axis.*c")
  partial <- ggplot2::get_layer_data(native(bounds, "gap"))
  expect_identical(partial$axis, c("d", "e", "a", "b", "b", "a", "e", "d"))
  expect_equal(unique(partial$subgroup), 1L)
  expect_equal(sqrt(partial$x^2 + partial$y^2), c(.8, .75, .8, .8, .3, .3, .25, .25))
  expect_equal(nrow(ggplot2::get_layer_data(native(bounds, "omit_group"))), 0L)
  expect_equal(nrow(ggplot2::get_layer_data(native(bounds[1L, ], "gap"))), 0L)
  expect_equal(nrow(ggplot2::get_layer_data(native(transform(x$bounds, upper = lower)))), 0L)
  expect_s3_class(ggplot2::ggplotGrob(native(bounds, "omit_group")), "gtable")

  axes <- letters[1:8]
  two_gaps <- data.frame(axis = axes[-c(2, 6)], lower = 2, upper = 6)
  pieces <- ggplot2::get_layer_data(native(two_gaps, "gap", radar_spec(axes, c(0, 10))))
  expect_equal(unname(split(pieces$axis, pieces$group)), list(c("c", "d", "e", "e", "d", "c"),
                                                            c("g", "h", "a", "a", "h", "g")))

  ref <- x$reference[c("b", "d", "e", "a")]
  p <- ggradar(x$values, axis, score, limits = x$limits, facet = period, reference = ref, missing = "gap")
  expect_equal(nrow(p$layers[[7L]]$data), 3L)
  expect_equal(nrow(p$layers[[8L]]$data), 4L)
  expect_error(ggradar(x$values, axis, score, limits = x$limits, facet = period, reference = ref),
               "Missing radar reference value")
  omitted <- ggradar(x$values, axis, score, limits = x$limits, facet = period, reference = ref,
                      missing = "omit_group")
  original <- ggradar(x$values, axis, score, limits = x$limits, facet = period)
  expect_equal(ggplot2::ggplot_build(omitted)$data, ggplot2::ggplot_build(original)$data)
})

test_that("a native interval layer computes groups within panels using one specification", {
  x <- radar_overlay_fixture()
  limits <- rbind(transform(x$bounds, period = "Before", series = "A"),
                  transform(x$bounds, period = "After", series = "A", upper = (upper + lower) / 2),
                  transform(x$bounds[1:3, ], period = "After", series = "B"))
  plot <- ggplot2::ggplot(x$values) + geom_radar_band(
    ggplot2::aes(axis = axis, lower = lower, upper = upper, group = series, fill = series),
    data = limits, spec = x$spec, missing = "gap") + geom_radar_grid(x$spec) +
    ggplot2::facet_wrap(~ period)
  bands <- ggplot2::get_layer_data(plot)
  expect_equal(as.integer(table(bands$PANEL)), c(16L, 10L))
  expect_length(unique(bands$fill), 2L)
  expect_equal(bands$y[bands$axis == "a" & bands$subgroup == 1L], c(.55, .8, .3, .8))
  expect_s3_class(ggplot2::ggplotGrob(plot + ggplot2::coord_fixed()), "gtable")
  expect_error(ggplot2::ggplotGrob(plot + ggplot2::coord_polar()), "linear Cartesian")
})

test_that("overlay input is validated in original units before drawing", {
  x <- radar_overlay_fixture()
  plot <- function(...) ggradar(x$values, axis, score, limits = x$limits, facet = period, ...)
  expect_error(plot(reference = 50), "axis-keyed reference")
  expect_error(plot(reference = c(a = 60, a = 70, c = 8)), "Duplicate radar reference")
  expect_error(plot(reference = c(x$reference, unknown = 1)), "unknown radar axis ID")
  expect_error(plot(reference = replace(x$reference, 2L, 15)), "reference values are outside.*c")
  expect_error(plot(reference = replace(x$reference, 2L, Inf)), "finite numbers or NA")
  expect_error(plot(intervals = rbind(x$bounds, x$bounds[1L, ])), "Duplicate radar interval")
  expect_error(plot(intervals = x$bounds[c("axis", "lower")]), "lower, upper columns")
  expect_error(plot(intervals = transform(x$bounds, upper = as.character(upper))), "must be numeric")
  expect_error(plot(intervals = transform(x$bounds, lower = upper + 1)), "lower bound exceeds")
  expect_error(plot(intervals = transform(x$bounds, upper = replace(upper, 1L, 101))), "upper bounds are outside")
  expect_error(plot(intervals = transform(x$bounds, upper = replace(upper, 1L, NaN))), "finite numbers or NA")
  expect_error(geom_radar_band(spec = x$spec, position = "jitter"), "identity position")

  p <- ggplot2::ggplot(x$bounds, ggplot2::aes(axis = axis, lower = lower, upper = upper,
                                             group = 1, fill = axis)) + geom_radar_band(spec = x$spec)
  expect_error(ggplot2::ggplotGrob(p), "Mapped styles must be constant")
})
