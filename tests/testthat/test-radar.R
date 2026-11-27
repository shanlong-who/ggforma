test_that("wide and long radar inputs give the same plot and coordinates", {
  wide <- data.frame(site = factor(c("B", "A"), levels = c("A", "B")),
                     detection = c(20, 30), lab = c(40, 60),
                     workforce = c(60, 20), response = c(80, 50))
  columns <- c("detection", "lab", "workforce", "response")
  long <- data.frame(site = rep(wide$site, each = 4),
                     indicator = factor(rep(columns, 2), levels = columns),
                     score = as.vector(t(wide[columns])))
  a <- ggradar(wide, vars = c(detection, "lab", workforce, response), group = site,
               limits = c(0, 100))
  b <- ggradar(long[c(8, 5, 3, 2, 7, 4, 1, 6), ], "indicator", score, "site",
               limits = c(0, 100))
  c <- ggradar(wide, vars = all_of(columns), group = site, limits = c(0, 100))
  expect_s3_class(a, "ggplot")
  expect_equal(unname(as.matrix(a$data)), unname(as.matrix(b$data)))
  expect_equal(a$data, c$data)
  expect_equal(levels(a$data$profile), c("A", "B"))
  expect_equal(lapply(ggplot2::ggplot_build(a)$data, as.list),
               lapply(ggplot2::ggplot_build(b)$data, as.list))
  expect_equal(a$data$radius, c(.3, .6, .2, .5, .2, .4, .6, .8))
  expect_s3_class(as_forma(a), "ggplot")
  expect_s3_class(a + ggplot2::labs(title = "Two profiles"), "ggplot")
})

test_that("the pooled range is shared, reversible and stated in raw units", {
  d <- data.frame(id = rep(letters[1:3], times = 2),
                  value = c(-3, 0, 9, 3, 6, -3), site = rep(c("A", "B"), each = 3))
  p <- ggradar(d, id, value, site)
  expect_equal(p$data$radius, c(0, .25, 1, .5, .75, 0))
  expect_equal(multivariate_scale_inverse(p$data$radius, -3, 9), p$data$value)
  limits <- ggplot2::ggplot_build(p)$data[[3]]$label
  expect_equal(limits, c("-3", "0", "3", "6", "9"))

  d$value <- 0
  expect_error(ggradar(d, id, value, site), "positive span")
  expect_equal(ggradar(d, id, value, site, limits = c(0, 100))$data$radius, rep(0, 6))
  expect_equal(multivariate_scale_inverse(multivariate_scale_forward(c(4, 7), c(0, 5), c(8, 9)),
                                         c(0, 5), c(8, 9)), c(4, 7))

  extreme <- data.frame(axis = letters[1:3], score = c(-2147483647L, 0L, 2147483647L))
  expect_equal(ggradar(extreme, axis, score,
                       limits = c(-2147483647L, 2147483647L))$data$radius, c(0, .5, 1))
})

test_that("explicit order and angle preserve the requested directions and grid shape", {
  d <- data.frame(spoke = letters[1:4], score = c(1, 1, 1, 1))
  p <- ggradar(d, spoke, score, order = c("d", "a", "b", "c"),
               start = pi / 2, direction = -1, grid = "circle")
  expect_equal(p$data$axis, c("d", "a", "b", "c"))
  expect_equal(p$data$x, c(1, 0, -1, 0), tolerance = 1e-12)
  expect_equal(p$data$y, c(0, 1, 0, -1), tolerance = 1e-12)
  ring <- p$layers[[1]]$data
  expect_equal(sum(ring$radius == 1), 361L)
  expect_equal(sqrt(ring$x^2 + ring$y^2), ring$radius)
  no_grid <- ggradar(d, spoke, score, grid = "none", fill = FALSE, points = FALSE)
  expect_false(any(vapply(no_grid$layers, function(l) inherits(l$geom, "GeomPath"), logical(1))))
  expect_false(any(vapply(no_grid$layers, function(l) inherits(l$geom, "GeomPolygon"), logical(1))))
  expect_false(any(vapply(no_grid$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1))))
})

test_that("missing spokes break profiles and never create false fill", {
  d <- data.frame(axis = factor(rep(letters[1:5], 2), levels = letters[1:5]),
                  value = c(NA, 20, 30, 40, 50, 50, 20, 100, 40, 50),
                  profile = rep(c("A", "B"), each = 5))
  expect_error(ggradar(d, axis, value, profile), "Missing axis value for profile")
  p <- ggradar(d, axis, value, profile, missing = "gap")
  expect_equal(nrow(p$data), 9L)
  polygon <- p$layers[[5]]$data
  edge <- p$layers[[6]]$data
  expect_identical(as.character(polygon$profile), rep("B", 5))
  expect_equal(edge$axis[edge$profile == "A"], c("b", "c", "d"))
  expect_equal(edge$xend[tail(which(edge$profile == "B"), 1)], p$data$x[p$data$profile == "B"][1])
  omitted <- ggradar(d[-1, ], axis, value, profile, missing = "omit_group")
  expect_equal(omitted$data$radius, p$data$radius[p$data$profile == "B"])
  col_map <- function(plot) ggplot2::ggplot_build(plot)$plot$scales$get_scales("colour")$map("B")
  expect_identical(col_map(omitted), col_map(p))
  expect_error(ggradar(d[1:5, ], axis, value, profile, missing = "omit_group"),
               "No observed radar profiles")
})

test_that("malformed radar inputs are rejected before plotting", {
  d <- data.frame(axis = letters[1:3], score = c(10, 20, 30), profile = "A")
  expect_error(ggradar(d[0, ], axis, score), "nonempty")
  expect_error(ggradar(d, axis, score, vars = c(score, axis)), "Use vars or")
  expect_error(ggradar(d, vars = c(score, axis)), "vars columns must be numeric")
  expect_error(ggradar(d, axis, unknown), "value must name one column")
  expect_error(ggradar(d, axis, score, axis), "distinct")
  expect_error(ggradar(d, axis, score, limits = c(20, 30)), "outside limits")
  expect_error(ggradar(d, axis, score, limits = c(-1e308, 1e308)), "finite positive span")
  expect_error(ggradar(d, axis, score, limits = c(100, 0)), "increasing")
  expect_error(ggradar(d, axis, score, start = Inf), "finite angle")
  expect_error(ggradar(d, axis, score, direction = 0), "direction must be")
  expect_error(ggradar(d, axis, score, order = c("a", "b", "q")), "every observed axis")
  expect_error(ggradar(d, axis, score, fill = NA), "TRUE or FALSE")
  expect_error(ggradar(d[1:2, ], axis, score), "at least three")
  expect_error(ggradar(rbind(d, d[1, ]), axis, score), "Duplicate radar value")
  expect_error(ggradar(transform(d, score = c(NaN, 1, 2)), axis, score), "finite numbers")
  expect_error(ggradar(transform(d, score = c(Inf, 1, 2)), axis, score), "finite numbers")
  expect_error(ggradar(transform(d, axis = c("a", "", "c")), axis, score), "nonempty")
  expect_error(ggradar(transform(d, profile = c("A", NA, "B")), axis, score, profile), "nonmissing")

  wide <- data.frame(id = c("A", "A"), a = 1:2, b = 2:3, c = 3:4)
  expect_error(ggradar(wide, vars = c(a, b, c)), "Supply a group column")
  expect_error(ggradar(wide, group = id, vars = c(a, b, c)), "Duplicate radar value")
})
