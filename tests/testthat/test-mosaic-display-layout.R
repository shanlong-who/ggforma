test_that("expected areas and observed shares retain their separate meanings", {
  tab <- matrix(c(0, 40, 80, 20), 2, dimnames = list(site = c("A", "B"), arm = c("X", "Y")))
  actual <- mosaic_layout(tab)$cells
  fitted <- mosaic_layout(tab, type = "expected")$cells
  reference <- as.vector(stats::chisq.test(tab)$expected)
  expect_equal(fitted$area_mass, reference)
  expect_equal(fitted$area_proportion, reference / sum(tab))
  expect_equal((fitted$xmax - fitted$xmin) * (fitted$ymax - fitted$ymin), fitted$area_proportion)
  expect_equal(fitted$conditional_area_proportion,
               reference / rep(as.numeric(rowSums(tab)), ncol(tab)))
  expect_gt(fitted$area_proportion[1], 0)
  fields <- c("observed", "expected", "residual", "proportion", "conditional_proportion")
  expect_equal(fitted[fields], actual[fields])
  supplied <- tab + matrix(c(1, -1, -1, 1), 2)
  custom <- mosaic_layout(tab, model = "custom", expected = supplied, type = "expected")$cells
  expect_equal(custom$area_mass, as.vector(supplied))
  expect_error(mosaic_layout(tab, model = "none", type = "expected"), "requires a model")
})

test_that("split directions reflect both bounds at every selected depth", {
  f <- mosaic_layout(HairEyeColor, direction = c("v", "top", "right"), gap = "hierarchical")
  r <- mosaic_layout(HairEyeColor, direction = c("left", "h", "left"), gap = f$gap)
  expect_identical(f$direction, r$direction)
  expect_identical(r$reverse, rep(TRUE, 3))
  expect_equal(r$cells$xmin, 1 - f$cells$xmax)
  expect_equal(r$cells$xmax, 1 - f$cells$xmin)
  expect_equal(r$cells$ymin, 1 - f$cells$ymax)
  expect_equal(r$cells$ymax, 1 - f$cells$ymin)
  expect_true(all(diff(f$gap) < 0))
  cond <- mosaic_layout(UCBAdmissions, model = "conditional", given = "Dept", gap = "conditional")
  expect_equal(cond$gap, c(.016, .016, .065))
  given <- c("Survived", "Age")
  cond <- mosaic_layout(Titanic, model = "conditional", given = given, gap = "conditional")
  expect_equal(cond$gap, c(.016, .016, .065 * .75, .065))
  expect_equal(mosaic_gap("conditional", 4, 2), c(.065, .065 * .75, .016, .016))
})

test_that("subdivision of an empty parent separates points without creating mass", {
  tab <- matrix(c(0, 2, 0, 3), 2,
                dimnames = list(site = c("empty", "occupied"), arm = c("one", "two")))
  flat <- mosaic_layout(tab)$cells
  split <- mosaic_layout(tab, zero_split = TRUE)$cells
  empty <- split$site == "empty"
  expect_equal(flat$label_y[empty], c(0, 0))
  expect_equal(split$label_y[empty], c(.25, .75))
  expect_equal(split$xmin[empty], split$xmax[empty])
  expect_true(all(is.na(split$conditional_area_proportion[empty])))
  expect_true(all(is.na(split$conditional_proportion[empty])))
  expect_equal(split$area_mass, flat$area_mass)
  reversed <- mosaic_layout(tab, zero_split = TRUE, direction = c("v", "h"))$cells
  expect_equal(reversed$label_y[empty], c(.75, .25))
  expect_error(mosaic_layout(tab, zero_split = 0), "TRUE or FALSE")
})

test_that("native layers return independent expected area shares in each facet", {
  d <- as.data.frame(UCBAdmissions)
  p <- ggplot2::ggplot(d, ggplot2::aes(weight = Freq)) +
    geom_mosaic(vars = c(Admit, Gender), type = "expected", direction = c("v", "h")) +
    stat_mosaic(ggplot2::aes(x = ggplot2::after_stat(label_x),
                             y = ggplot2::after_stat(label_y),
                             label = ggplot2::after_stat(area_proportion)),
                vars = c(Admit, Gender), geom = "text", type = "expected") +
    ggplot2::facet_wrap(~ Dept)
  tiles <- ggplot2::layer_data(p, 1)
  labels <- ggplot2::layer_data(p, 2)
  expect_equal(tiles$area_proportion, labels$label)
  expect_equal((tiles$xmax - tiles$xmin) * (tiles$ymax - tiles$ymin), labels$label)
  expect_equal(unname(tapply(labels$label, labels$PANEL, sum)), array(rep(1, 6), 6))
})
