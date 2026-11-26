# Compute mutual independence within each conditioning stratum. The Cartesian
# product permits an orthogonal decomposition into the intercept and centred
# main effects. Their diagonal projections give leverage without a dense QR.
mosaic_product_fit <- function(counts, given, need_hat) {
  sizes <- dim(counts)
  conditioned <- match(given, names(dimnames(counts)))
  targets <- setdiff(seq_along(sizes), conditioned)
  perm <- c(targets, conditioned)
  tab <- matrix(aperm(counts, perm), nrow = prod(sizes[targets]))
  totals <- colSums(tab)
  denominator <- pmax(totals, 1)
  expected <- matrix(rep(totals, each = nrow(tab)), nrow = nrow(tab))
  if (need_hat) inverse <- matrix(1 - length(targets), nrow(tab), ncol(tab))
  ranks <- as.numeric(totals > 0)
  stride <- 1
  for (k in targets) {
    index <- (seq_len(nrow(tab)) - 1) %/% stride %% sizes[k] + 1
    margin <- rowsum(tab, index, reorder = FALSE)
    ranks <- ranks + pmax(0, colSums(margin > 0) - 1)
    prob <- sweep(margin, 2L, denominator, "/")[index, , drop = FALSE]
    expected <- expected * prob
    if (need_hat) inverse <- inverse + 1 / prob
    stride <- stride * sizes[k]
  }
  restore <- function(values) {
    as.double(aperm(array(values, sizes[perm]), order(perm)))
  }
  hat <- NULL
  if (need_hat) {
    h <- sweep(expected, 2L, denominator, "/") * inverse
    h[expected == 0] <- NA_real_
    hat <- restore(h)
  }
  list(expected = restore(expected), hat = hat, rank = sum(ranks),
       method = "product of within-stratum margins", iterations = 0L,
       converged = TRUE)
}

mosaic_check_expected <- function(expected, observed, structural) {
  if (!is.numeric(expected) || any(!is.finite(expected)) || any(expected < 0)) {
    stop("Expected frequencies must be finite and non-negative.")
  }
  if (abs(sum(expected) - sum(observed)) > 1e-10 * sum(observed)) {
    stop("Expected and observed totals must agree.")
  }
  if (any(expected[structural] != 0)) stop("A structural zero must have expected count zero.")
  if (any(expected == 0 & observed > 0)) stop("A positive observation has zero expectation.")
}

# Evaluate twice the Poisson log-likelihood difference. Near equality the
# Taylor form avoids subtracting two nearly equal counts.
mosaic_deviance <- function(observed, expected) {
  out <- rep(NA_real_, length(expected))
  zeros <- which(expected > 0 & observed == 0)
  out[zeros] <- -sqrt(2 * expected[zeros])
  positive <- which(expected > 0 & observed > 0)
  y <- observed[positive]
  mu <- expected[positive]
  delta <- y - mu
  close <- abs(delta) < 1e-4 * mu
  value <- numeric(length(mu))
  if (any(close)) {
    u <- delta[close] / mu[close]
    value[close] <- delta[close] * u * (1/2 - u/6 + u^2/12 - u^3/20)
  }
  far <- !close
  value[far] <- y[far] * (log(y[far]) - log(mu[far])) - delta[far]
  out[positive] <- sign(delta) * sqrt(2 * pmax(value, 0))
  out
}

mosaic_cell_statistics <- function(counts, model, expected, structural, weight_type,
                                   given, residual, residuals = NULL) {
  if (inherits(model, "forma_mosaic_stratum_fit")) return(unclass(model))
  kind <- if (inherits(model, "forma_mosaic_pair_joint")) "pair_joint" else
    if (inherits(model, "loglm")) "loglm" else
    if (inherits(model, "formula")) "formula" else if (inherits(model, "glm")) "glm" else
    match.arg(model, c("independence", "conditional", "none", "custom"))
  if (weight_type == "survey" && kind != "none") {
    stop("Survey weights support descriptive areas only. Set model = 'none'.")
  }
  if (!is.null(expected) && kind != "custom") stop("Supply model = 'custom' with expected.")
  if (kind == "conditional") {
    if (!is.character(given) || !length(given) || anyNA(given) || anyDuplicated(given) ||
        !all(given %in% names(dimnames(counts))) || length(dim(counts)) - length(given) < 2L) {
      stop("given must name distinct conditioning dimensions and leave at least two response dimensions.")
    }
  } else if (!is.null(given)) stop("given is used only with model = 'conditional'.")
  if (is.null(structural)) {
    structural <- array(FALSE, dim(counts), dimnames(counts))
  } else {
    mosaic_check_alignment(structural, counts, "structural")
    if (!is.logical(structural) || anyNA(structural)) stop("structural must be a logical mask.")
    if (any(counts[structural] != 0)) stop("A structural zero cannot contain observations.")
  }
  if (any(structural) && kind %in% c("independence", "conditional", "pair_joint")) {
    stop("Use an explicit log-linear formula or custom fit for independence on restricted support.")
  }
  observed <- as.double(counts)
  missing <- rep(NA_real_, length(observed))
  need_hat <- residual == "standardized"
  if (kind == "custom" && need_hat) {
    stop("An expected array supplies no leverage. Supply a fitted Poisson GLM for standardized residuals.")
  }
  fit <- list(method = kind, expected = missing, rank = NA_integer_,
              converged = NA, iterations = NA_integer_)
  if (kind == "custom") {
    if (is.null(expected)) stop("Supply an aligned expected array for a custom model.")
    mosaic_check_alignment(expected, counts, "expected")
    if (!is.numeric(expected)) stop("Expected frequencies must be finite and non-negative.")
    fit$expected <- as.double(expected)
  } else if (kind %in% c("independence", "conditional")) {
    fit <- mosaic_product_fit(counts, given, need_hat)
  } else if (kind == "pair_joint") {
    fit <- mosaic_pair_joint_fit(counts, need_hat)
  } else if (kind == "loglm") {
    fit <- mosaic_loglm_fit(counts, structural, model, need_hat)
  } else if (kind %in% c("formula", "glm")) {
    fit <- mosaic_glm_fit(counts, structural, model, need_hat)
  }
  expected <- fit$expected
  if (kind != "none") mosaic_check_expected(expected, observed, structural)
  defined <- which(expected > 0)
  pearson <- standardized <- hat <- missing
  pearson[defined] <- (observed[defined] - expected[defined]) / sqrt(expected[defined])
  deviance <- mosaic_deviance(observed, expected)
  ft <- missing
  ft[defined] <- sqrt(observed[defined]) + sqrt(observed[defined] + 1) - sqrt(4 * expected[defined] + 1)
  if (!is.null(fit$hat)) {
    hat <- fit$hat
    if (any(hat < -1e-10 | hat > 1 + 1e-10, na.rm = TRUE)) stop("Invalid fitted model leverage.")
    hat <- pmax(0, pmin(hat, 1))
    usable <- which(expected > 0 & 1 - hat > 1e-12)
    standardized[usable] <- pearson[usable] / sqrt(1 - hat[usable])
  }
  cells <- data.frame(observed, expected, residual = switch(residual, pearson = pearson,
                      standardized = standardized, deviance = deviance, FT = ft),
                      proportion = observed / sum(observed), structural = as.vector(structural),
                      pearson, standardized, deviance, FT = ft, leverage = hat)
  diagnostics <- list(method = fit$method, converged = fit$converged, iterations = fit$iterations,
                      possible_cells = sum(!structural), structural_cells = sum(structural),
                      positive_expected_cells = if (kind == "none") NA_integer_ else length(defined),
                      rank = fit$rank, df_residual = length(defined) - fit$rank,
                      pearson_x2 = if (kind == "none") NA_real_ else sum(pearson[defined]^2),
                      deviance = if (kind == "none") NA_real_ else sum(deviance[defined]^2))
  if (kind == "loglm") {
    diagnostics$reported_df <- fit$reported_df
    diagnostics$max_margin_error <- fit$max_margin_error
  }
  if (!is.null(residuals)) {
    cells$residual <- mosaic_supplied_residual(residuals, counts, cells, weight_type, residual)
    diagnostics$residual_source <- "supplied"
  }
  if (is.infinite(diagnostics$pearson_x2)) stop("Pearson sum of squares exceeds numeric precision.")
  list(cells = cells, diagnostics = diagnostics)
}
