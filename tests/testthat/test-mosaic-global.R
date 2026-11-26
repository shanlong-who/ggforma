test_that("an explicit global test changes only chroma and runs once across redraws", {
  a <- array(c(30L, 20L, 22L, 28L), c(2,2), list(x = c("a","b"), y = c("c","d")))
  ref <- stats::chisq.test(a, correct = FALSE)
  expect_gt(ref$p.value, .05)
  calls <- 0L
  global <- function(counts) {
    calls <<- calls + 1L
    stats::chisq.test(counts, correct = FALSE)
  }
  at <- list(x = a, shade = "hcl", cuts = c(.2, .4))
  original <- do.call(ggmosaic, at)
  pale <- do.call(ggmosaic, c(at, list(global_test = global)))
  expect_identical(calls, 1L)
  flat <- ggplot2::layer_data(original)
  shaded <- ggplot2::layer_data(pale)
  expect_equal(flat[c("observed","expected","residual","xmin","xmax","ymin","ymax",".mosaic_shade_band")],
               shaded[c("observed","expected","residual","xmin","xmax","ymin","ymax",".mosaic_shade_band")])
  expect_false(identical(flat$fill, shaded$fill))
  expect_equal(shaded$.mosaic_diagnostics[[1L]]$global_test$p.value, ref$p.value)
  expect_identical(shaded$.mosaic_diagnostics[[1L]]$global_test$method, ref$method)
  expect_match(ggplot2::get_labs(pale + locale_forma("ar"))$fill, "Global p", fixed = TRUE)
  expect_identical(calls, 1L)
  if (requireNamespace("vcd", quietly = TRUE)) {
    col <- vcd::shading_hcl(a, residuals = ref$residuals, expected = ref$expected, df = 1L,
                           interpolate = c(.2, .4), p.value = ref$p.value)(ref$residuals)$fill
    expect_identical(shaded$fill, as.vector(col))
  }
  full <- do.call(ggmosaic, c(at, list(global_test = global, global_alpha = .9)))
  expect_identical(ggplot2::layer_data(full)$fill, flat$fill)
  # Select a table whose rows remain positive under a later facet.
  rows <- as.data.frame(as.table(a))
  d <- rbind(transform(rows, site = "first"), transform(rows, site = "second"))
  external <- ggmosaic(d, vars = c(x, y), weight = Freq, shade = "friendly", global_test = global)
  expect_error(ggplot2::layer_data(external + ggplot2::facet_wrap(~site)), "match this panel")
  expect_error(ggmosaic(d, vars = c(x, y), weight = Freq, facet = site, shade = TRUE,
                        global_test = global), "single table")
  expect_error(ggmosaic(a, shade = "hcl", global_test = function(x) 1), "htest")
  expect_error(ggmosaic(a, shade = "hcl", global_test = global, global_alpha = 1), "global_alpha")
  expect_error(ggmosaic(a, shade = "residual", global_test = global), "HCL or Friendly")
  expect_error(ggmosaic(a, shade = TRUE, weight_type = "survey", global_test = global), "frequency counts")
})
