radar_facet_fixture <- function() {
  data.frame(
    axis = factor(rep(c("b", "c", "a"), 3L), levels = c("a", "b", "c")),
    score = c(20, 50, 30, 80, 100, 30, 55, 70, 45),
    site = rep(c("A", "A", "B"), each = 3L),
    period = factor(rep(c("Before", "After", "After"), each = 3L),
                    levels = c("Before", "After"))
  )
}

test_that("native stat pools its range before splitting panels and exposes calculated values", {
  d <- radar_facet_fixture()
  p <- ggplot2::ggplot(d, ggplot2::aes(axis = axis, value = score, group = site)) +
    stat_radar(ggplot2::aes(label = ggplot2::after_stat(radius)), geom = "text") +
    ggplot2::facet_wrap(~ period) + ggplot2::coord_fixed()
  result <- ggplot2::ggplot_build(p)$data[[1L]]
  expect_equal(result$radius, result$value / 100)
  expect_equal(result$label, result$radius)
  expect_equal(result$theta[result$axis == "a"], rep(0, 3))
  expect_equal(result$y[result$axis == "a"], c(.3, .3, .45))
  expect_equal(result$label_y[result$axis == "a"], c(.37, .37, .52))
  expect_equal(as.integer(table(result$PANEL)), c(3L, 6L))
})

test_that("the same specification aligns native grids, data and labels across facets", {
  d <- radar_facet_fixture()
  spec <- radar_spec(c("a", "b", "c"), c(0, 120), start = pi / 2, direction = -1)
  p <- ggplot2::ggplot(d, ggplot2::aes(axis = axis, value = score, group = site,
                                      colour = site, fill = site)) +
    geom_radar_grid(spec, grid = "circle", breaks = c(0, 60, 120)) +
    geom_radar(spec = spec, points = TRUE, alpha = .5) +
    geom_radar_label(spec = spec, label_offset = .1) +
    ggplot2::facet_grid(. ~ period) + ggplot2::coord_fixed()
  layers <- ggplot2::ggplot_build(p)$data
  expect_equal(as.integer(table(layers[[1L]]$PANEL)), rep(722L, 2))
  expect_equal(as.integer(table(layers[[2L]]$PANEL)), rep(3L, 2))
  expect_equal(layers[[3L]]$label, rep(c("0", "60", "120"), 2))
  expect_equal(layers[[4L]]$label, rep(spec$axes, 2))
  profiles <- layers[[5L]]
  labels <- layers[[6L]]
  expect_equal(profiles$radius, profiles$value / 120)
  expect_equal(profiles$x[profiles$axis == "a"], c(30, 30, 45) / 120)
  expect_true(all(profiles$.radar_complete))
  expect_equal(labels$label, as.character(labels$value))
  expect_equal(labels$x, labels$label_x)
  expect_equal(sqrt(labels$x^2 + labels$y^2), labels$radius + .1)
  expect_s3_class(ggplot2::ggplotGrob(p), "gtable")

  alternative <- ggplot2::ggplot(d, ggplot2::aes(axis = axis, value = score, group = site)) +
    geom_radar_label(ggplot2::aes(label = ggplot2::after_stat(paste0(value, " points"))),
                     spec = spec) + ggplot2::facet_wrap(~ period)
  custom <- ggplot2::ggplot_build(alternative)$data[[1L]]
  expect_identical(custom$label, paste0(custom$value, " points"))
  inward <- ggplot2::ggplot(d, ggplot2::aes(axis = axis, value = score, group = site)) +
    geom_radar_label(spec = spec, label_offset = -.1) + ggplot2::facet_wrap(~ period)
  inner <- ggplot2::ggplot_build(inward)$data[[1L]]
  expect_equal(sqrt(inner$x^2 + inner$y^2), inner$radius - .1)
})

test_that("native radar protects missing profiles, groups and strict scale validation", {
  d <- radar_facet_fixture()
  spec <- radar_spec(c("a", "b", "c"), c(0, 100))
  d$score[1] <- NA_real_
  p <- ggplot2::ggplot(d, ggplot2::aes(axis = axis, value = score, group = site)) +
    ggplot2::facet_wrap(~ period) + ggplot2::coord_fixed()
  expect_error(ggplot2::ggplot_build(p + geom_radar(spec = spec)), "Missing axis")
  gap <- p + geom_radar(spec = spec, missing = "gap", points = TRUE, fill = "grey70")
  result <- ggplot2::ggplot_build(gap)$data[[1L]]
  incomplete <- result[result$PANEL == 1, ]
  expect_equal(incomplete$axis, c("a", "c"))
  expect_true(all(!incomplete$.radar_complete))
  expect_equal(sum(is.na(incomplete$xend)), 1L)
  expect_s3_class(ggplot2::ggplotGrob(gap), "gtable")
  omitted <- ggplot2::ggplot_build(p + stat_radar(spec = spec, missing = "omit_group"))$data[[1L]]
  expect_equal(unique(as.integer(omitted$PANEL)), 2L)
  expect_equal(nrow(omitted), 6L)
  expect_error(ggplot2::ggplot_build(p + stat_radar(limits = c(0, 70))), "outside limits")
  expect_error(ggplot2::ggplot_build(p + stat_radar(spec = radar_spec(c("a", "b", "d"), c(0, 100)))),
               "absent from")
  expect_error(geom_radar(spec = spec, limits = c(0, 100)), "Supply spec or limits")
  expect_error(stat_radar(position = "jitter"), "identity position")
  expect_error(geom_radar_grid(spec, breaks = c(50, 120)), "inside the radar limits")
  expect_error(radar_spec(c("a", "b", "b"), c(0, 100)), "three distinct")

  repeated <- rbind(d, d[1, ])
  bad <- ggplot2::ggplot(repeated, ggplot2::aes(axis = axis, value = score, group = site)) +
    ggplot2::facet_wrap(~ period) + geom_radar(spec = spec, missing = "gap")
  expect_error(ggplot2::ggplot_build(bad), "Duplicate radar value")

  basic <- ggplot2::ggplot(d, ggplot2::aes(axis = axis, value = score, group = site)) +
    ggplot2::facet_wrap(~ period) + geom_radar(spec = spec, missing = "gap")
  expect_error(ggplot2::ggplotGrob(basic + ggplot2::coord_polar()), "linear Cartesian")
  expect_error(suppressWarnings(ggplot2::ggplot_build(basic + ggplot2::scale_x_log10())),
               "identity position scales")
})

test_that("the high-level plot accepts faceted wide and long data with one scale", {
  long <- radar_facet_fixture()
  wide <- data.frame(period = long$period[c(1, 4, 7)], site = c("A", "A", "B"),
                     a = c(30, 30, 45), b = c(20, 80, 55), c = c(50, 100, 70))
  p <- ggradar(long, axis, score, site, facet = period, label = TRUE)
  q <- ggradar(wide, vars = c(a, b, c), group = site, facet = "period", label = TRUE)
  build <- function(p) lapply(ggplot2::ggplot_build(p)$data, as.list)
  expect_equal(build(p), build(q))
  expect_equal(p$data$radius, p$data$value / 100)
  expect_equal(as.character(ggplot2::ggplot_build(p)$layout$layout$period), levels(long$period))
  label_data <- p$layers[[8L]]$data
  full <- label_data[label_data$value == 100, ]
  expect_equal(sqrt(full$label_x^2 + full$label_y^2), .93)

  empty <- long
  empty$score[empty$period == "Before"] <- NA_real_
  p <- ggradar(empty, axis, score, site, facet = period, missing = "gap")
  expect_equal(nrow(ggplot2::ggplot_build(p)$layout$layout), 2L)
  expect_equal(as.integer(table(ggplot2::ggplot_build(p)$data[[1L]]$PANEL)), c(16L, 16L))

  wide$x <- wide$period
  same_name <- ggradar(wide, vars = c(a, b, c), group = site, facet = x, label = TRUE)
  expect_true(is.numeric(same_name$data$x))
  expect_equal(as.character(ggplot2::ggplot_build(same_name)$layout$layout$x),
               levels(long$period))
  expect_s3_class(ggplot2::ggplotGrob(same_name), "gtable")
  expect_error(ggradar(long, axis, score, site, facet = other), "facet must select")

  single <- ggradar(wide[1:2, ], vars = c(a, b, c), facet = period)
  expect_equal(nrow(single$data), 6L)
})
