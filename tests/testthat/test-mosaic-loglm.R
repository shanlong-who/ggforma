test_that("retained loglm observations and expectations survive changes to the fitting environment", {
  skip_if_not_installed("MASS")
  original <- UCBAdmissions
  f <- MASS::loglm(~ Admit * Dept + Gender * Dept, original, fitted = TRUE, keep.frequencies = TRUE)
  original <- "this object has changed"
  p <- ggmosaic(f, type = "expected", shade = TRUE)
  cells <- ggplot2::layer_data(p)
  expect_equal(cells$expected, as.vector(f[["fitted"]]))
  expect_equal(cells$pearson, as.vector(stats::residuals(f, type = "pearson")))
  expect_equal(sum(cells$deviance^2), stats::deviance(f), tolerance = 1e-7)
  fit <- mosaic_layout(aperm(UCBAdmissions, c(3, 2, 1)), model = f)
  expect_equal(fit$cells$expected, as.vector(aperm(f[["fitted"]], c(3, 2, 1))))
  expect_equal(fit$diagnostics$reported_df, f$df)
  expect_true(is.na(fit$diagnostics$df_residual))
  expect_lt(fit$diagnostics$max_margin_error, 1e-6)
  native <- ggplot2::ggplot(as.data.frame(UCBAdmissions)) +
    geom_mosaic(ggplot2::aes(weight = Freq, fill = ggplot2::after_stat(residual)),
                vars = c(Admit, Gender, Dept), model = f)
  expect_equal(ggplot2::layer_data(native)$expected, cells$expected)
  compact <- MASS::loglm(~ Admit + Gender + Dept, UCBAdmissions)
  expect_error(ggmosaic(compact), "keep.frequencies")
  expect_error(mosaic_layout(UCBAdmissions + 1L, model = f), "original frequency counts")
  expect_error(mosaic_layout(UCBAdmissions, model = f, residual = "standardized"), "no leverage")
  damaged <- f
  damaged$fitted[1L] <- damaged$fitted[1L] + 1
  damaged$fitted[2L] <- damaged$fitted[2L] - 1
  expect_error(mosaic_layout(UCBAdmissions, model = damaged), "generating margin")
})

test_that("supplied residual arrays preserve model fields and are labeled separately", {
  tab <- marginSums(HairEyeColor, c("Hair", "Eye"))
  values <- tab / 10
  p <- ggmosaic(tab, residuals = values, shade = "residual", residual_title = "External score")
  out <- ggplot2::layer_data(p)
  expect_identical(out$residual, as.double(values))
  expect_equal(out$pearson, as.vector(stats::chisq.test(tab)$residuals))
  expect_identical(ggplot2::get_labs(p)$fill, "External score")
  dictionary <- data.frame(id = "External score", context = "stat", lang = "en", label = "Archived score")
  localized <- p + locale_forma("en", dictionary = dictionary)
  expect_identical(ggplot2::get_labs(localized)$fill, "Archived score")
  if (requireNamespace("plotly", quietly = TRUE)) {
    traces <- plotly::ggplotly(localized, width = 700, height = 500)$x$data
    rect <- Filter(function(x) identical(x$fill, "toself"), traces)
    expect_true(all(vapply(rect, function(x) grepl("Archived score:", x$text, fixed = TRUE), logical(1))))
  }
  descriptive <- mosaic_layout(tab, model = "none", residuals = values)
  expect_identical(descriptive$cells$residual, as.double(values))
  expect_true(all(is.na(descriptive$cells$expected)))
  expect_error(ggmosaic(tab, residuals = values, shade = "pearson"), "selected residual")
  expect_error(mosaic_layout(tab, residuals = rev(as.vector(values))), "keyed numeric")
  expect_error(mosaic_layout(tab, residuals = values[2:1, ]), "same dimensions")
  expect_error(mosaic_layout(tab, residuals = values * Inf), "finite")
  expect_error(mosaic_layout(tab, model = "none", weight_type = "survey", residuals = values), "frequency")
  a <- array(c(0,0,1,2), c(2,2), list(a = c("x","y"), b = c("p","q")))
  expect_error(mosaic_layout(a, residuals = a), "zero-expectation")
  s <- a == 0
  expect_error(mosaic_layout(a, model = "custom", expected = a, structural = s, residuals = a), "structural")
  score <- a
  score[s] <- NA_real_
  expect_identical(mosaic_layout(a, model = "custom", expected = a, structural = s,
                               residuals = score)$cells$residual, as.double(score))
  if (requireNamespace("vcd", quietly = TRUE)) {
    set.seed(143)
    calibration <- mosaic_max_test(tab, n = 39L)
    expect_error(ggmosaic(tab, shade = calibration, residuals = values), "original Pearson")
  }
})

test_that("external residual callbacks run once per fit and align original keys", {
  tab <- UCBAdmissions
  totals <- numeric()
  score <- function(observed, expected) {
    totals <<- c(totals, sum(observed))
    observed - expected
  }
  shared <- ggmosaic(tab, condvars = "Dept", view = "conditional", fit_scope = "table",
                     model = ~ Admit + Gender + Dept, residuals = score, shade = "residual")
  out <- ggplot2::layer_data(shared)
  expect_equal(out$residual, out$observed - out$expected)
  expect_equal(totals, sum(tab))
  totals <- numeric()
  d <- as.data.frame(tab)
  per.panel <- ggmosaic(d, vars = c(Admit, Gender), weight = Freq, facet = Dept,
                        residuals = score, shade = "bands")
  panel.out <- ggplot2::layer_data(per.panel)
  expect_equal(panel.out$residual, panel.out$observed - panel.out$expected)
  expect_equal(sort(totals), sort(as.double(marginSums(tab, "Dept"))))
  local <- ggmosaic(d, vars = c(Admit, Gender), weight = Freq,
                    residuals = marginSums(tab, c("Admit","Gender")))
  expect_error(ggplot2::layer_data(local + ggplot2::facet_wrap(~ Dept)), "residual function")
})
