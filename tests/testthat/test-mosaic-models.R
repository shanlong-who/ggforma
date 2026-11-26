test_that("complete and stratum-specific margins agree with Poisson GLM influence", {
  tab <- datasets::UCBAdmissions
  df <- as.data.frame(tab)
  for (conditional in c(FALSE, TRUE)) {
    model <- if (conditional) "conditional" else "independence"
    given <- if (conditional) "Dept" else NULL
    formula <- if (conditional) Freq ~ Dept * Gender + Dept * Admit else Freq ~ Dept + Gender + Admit
    fit <- stats::glm(formula, family = stats::poisson(), data = df)
    # A fresh IRLS iteration supplies the final fitted weights to influence().
    fit <- stats::update(fit, start = stats::coef(fit))
    x <- mosaic_layout(tab, model = model, given = given, residual = "standardized")
    expect_equal(x$cells$expected, unname(stats::fitted(fit)), tolerance = 1e-8)
    expect_equal(x$cells$residual, unname(stats::rstandard(fit, type = "pearson")), tolerance = 1e-7)
    expect_equal(x$cells$leverage, unname(stats::hatvalues(fit)), tolerance = 1e-7)
    expect_equal(x$cells$deviance, unname(stats::residuals(fit, "deviance")), tolerance = 1e-8)
    expect_equal(x$diagnostics$deviance, stats::deviance(fit))
    expect_equal(x$diagnostics$df_residual, stats::df.residual(fit))
  }
  chi <- stats::chisq.test(marginSums(tab, 1:2), correct = FALSE)
  cells <- mosaic_layout(marginSums(tab, 1:2), residual = "standardized")$cells
  expect_equal(cells$residual, as.double(chi$stdres))
})

test_that("five-way conditional fits handle nonadjacent, reordered and empty strata", {
  keys <- list(A = letters[1:2], B = LETTERS[1:3], C = c("u", "v"),
               D = letters[7:8], E = c("F", "T"))
  tab <- array(1 + ((seq_len(prod(lengths(keys))) * 23) %% 41), lengths(keys), keys)
  fit <- stats::loglin(tab, margin = list(c(1, 3, 5), c(2, 3, 5), c(4, 3, 5)),
                       fit = TRUE, eps = 1e-9, print = FALSE)
  x <- mosaic_layout(tab, model = "conditional", given = c("E", "C"), residual = "standardized")
  y <- mosaic_layout(tab, model = ~ A*C*E + B*C*E + D*C*E, residual = "standardized")
  expect_equal(x$cells$expected, as.double(fit$fit))
  expect_equal(x$cells$residual, y$cells$residual, tolerance = 1e-7)
  expect_equal((x$cells$xmax - x$cells$xmin) * (x$cells$ymax - x$cells$ymin),
               as.double(tab) / sum(tab))
  tab[, , 1, , 2] <- 0
  z <- mosaic_layout(tab, model = "conditional", given = c("C", "E"), residual = "standardized")
  empty <- z$cells$C == "u" & z$cells$E == "T"
  expect_true(all(z$cells$expected[empty] == 0 & is.na(z$cells$residual[empty])))
  expect_equal(z$diagnostics$positive_expected_cells, sum(!empty))
  expect_false(any(z$cells$structural))
})

test_that("structural zeros yield restricted-support predictions and rank-based degrees of freedom", {
  tab <- matrix(c(0, 6, 9, 4, 0, 7, 2, 8, 0), 3, dimnames = list(A = letters[1:3], B = 1:3))
  structural <- tab == 0
  x <- mosaic_layout(tab, model = ~ A + B, structural = structural, residual = "deviance")
  active <- !as.vector(structural)
  ref <- stats::loglin(tab, list(1, 2), start = !structural, fit = TRUE,
                       eps = 1e-10, iter = 200, print = FALSE)
  expect_equal(x$cells$expected, as.double(ref$fit), tolerance = 1e-8)
  expect_equal(x$diagnostics$df_residual, 1)
  expect_equal(x$diagnostics$deviance, as.double(ref$lrt))
  expect_true(all(is.na(x$cells$residual[!active])))
  expect_equal(sum(x$cells$residual[active]^2), x$diagnostics$deviance)
  # A keyed externally fitted model may have different row order.
  df <- as.data.frame(as.table(tab))[which(active)[c(2, 5, 1, 3, 6, 4)], ]
  ref_glm <- stats::glm(Freq ~ A + B, data = df, family = stats::poisson())
  fitted <- mosaic_layout(tab, model = ref_glm, structural = structural, residual = "standardized")
  computed <- mosaic_layout(tab, model = ~ A + B, structural = structural, residual = "standardized")
  expect_equal(fitted$cells$residual, computed$cells$residual)
  expect_equal(fitted$cells$leverage, computed$cells$leverage)
  expect_equal(fitted$cells$proportion, as.double(tab) / sum(tab))
  expect_error(mosaic_layout(tab, model = ref_glm), "one row per possible")
  tab[2] <- tab[2] + 1
  expect_error(mosaic_layout(tab, model = ref_glm, structural = structural), "must equal")
})

test_that("zero observations, fixed means and unit leverage have explicit residual definitions", {
  tab <- matrix(c(0, 7, 2, 4), 2)
  x <- mosaic_layout(tab, residual = "deviance")$cells
  expect_equal(x$residual[1], -sqrt(2 * x$expected[1]))
  expect_equal(x$pearson[1], -sqrt(x$expected[1]))
  fixed <- mosaic_layout(tab, model = "custom", expected = tab, residual = "deviance")
  expect_equal(fixed$cells$residual, c(NA, 0, 0, 0))
  expect_true(is.na(fixed$diagnostics$df_residual))
  expect_error(mosaic_layout(tab, model = "custom", expected = tab, residual = "standardized"),
               "no leverage")
  positive <- tab + 1
  saturated <- mosaic_layout(positive, model = ~ Dim1 * Dim2, residual = "standardized")
  expect_equal(saturated$cells$leverage, rep(1, 4), tolerance = 1e-10)
  expect_true(all(is.na(saturated$cells$residual)))
  expect_equal(saturated$diagnostics$df_residual, 0)
  # Subtracting near-equal billion-scale values in the deviance loses precision.
  tab <- matrix(rep(1e9, 4), 2)
  fit <- mosaic_layout(tab, model = "custom", expected = tab + c(1, -1, 0, 0),
                       residual = "deviance")
  expect_equal(fit$cells$residual[1:2], c(-1, 1) / sqrt(1e9), tolerance = 1e-8)
})

test_that("invalid, unidentified and boundary fits receive actionable diagnostics", {
  tab <- matrix(c(2, 0, 0, 3), 2, dimnames = list(A = letters[1:2], B = letters[3:4]))
  expect_error(mosaic_layout(tab, model = ~ A:B), "hierarchical")
  expect_error(mosaic_layout(tab, model = ~ log(A) + B), "one-sided")
  expect_error(mosaic_layout(tab, model = ~ Wrong + B), "dimension names")
  expect_error(mosaic_layout(tab, model = "conditional", given = "A"), "at least two")
  expect_error(mosaic_layout(tab, given = "A"), "only with")
  expect_error(mosaic_layout(tab, model = ~ A + B, structural = tab == 0), "rank-deficient")
  expect_error(mosaic_layout(tab, model = ~ A * B), "interior")
  expect_error(mosaic_layout(tab, model = stats::glm(Freq ~ A + B, data = as.data.frame(as.table(tab)))),
               "Poisson log-link")
  fit <- stats::glm(Freq ~ A + B, stats::poisson(), as.data.frame(as.table(tab)))
  # Force a genuinely incomplete one-iteration IRLS fit.
  expect_warning(short <- stats::update(fit, control = stats::glm.control(maxit = 1)), "converge")
  expect_error(mosaic_layout(tab, model = short), "did not converge")
  expect_error(mosaic_layout(tab, model = ~ A + B, weight_type = "survey"), "Survey weights")
  # A positive diagonal still has an interior independence fit on the full table.
  expect_equal(mosaic_layout(tab, model = ~ A + B)$cells$expected,
               mosaic_layout(tab)$cells$expected)
})
