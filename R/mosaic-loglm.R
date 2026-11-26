# MASS may refit the recorded call when fitted() or residuals() is used on a
# compact object. Read the retained arrays directly, including after reload.
mosaic_loglm_observed <- function(model) {
  if (!is.array(model[["fitted"]]) || !is.array(model[["frequencies"]])) {
    stop("Store both arrays in MASS::loglm(..., fitted = TRUE, keep.frequencies = TRUE). ",
         "For an independently supplied expected array, use model = 'custom'.")
  }
  model[["frequencies"]]
}

mosaic_loglm_fit <- function(counts, structural, model, need_hat) {
  if (need_hat) stop("A frozen loglm fit has no leverage. Use a matching fitted Poisson GLM for standardized residuals.")
  ids <- names(dimnames(counts))
  observed <- mosaic_permute_input(mosaic_loglm_observed(model), ids)
  mu <- mosaic_permute_input(model[["fitted"]], ids)
  mosaic_check_alignment(observed, counts, "Stored loglm frequencies")
  mosaic_check_alignment(mu, counts, "Stored loglm fitted values")
  if (!identical(as.double(observed), as.double(counts))) {
    stop("Stored loglm observations must match this panel's keyed original frequency counts.")
  }
  mosaic_check_expected(mu, counts, structural)
  margins <- model[["margin"]]
  if (!is.list(margins) || !length(margins)) stop("The frozen loglm fit must retain its generating margins.")
  error <- vapply(margins, function(margin) {
    if (!is.character(margin) || !length(margin) || !all(margin %in% ids)) {
      stop("The loglm generating margins must name dimensions of the original counts.")
    }
    target <- marginSums(counts, margin)
    actual <- marginSums(mu, margin)
    max(abs(actual - target) / pmax(1, target))
  }, numeric(1))
  if (max(error) > 1e-6) {
    stop("The stored loglm fit misses a generating margin by more than 1e-6 relative to max(1, observed). ",
         "Refit with a smaller eps and adequate iter, retaining frequencies and fitted values.")
  }
  list(method = "frozen MASS::loglm fit", expected = as.double(mu), rank = NA_integer_,
       converged = NA, iterations = NA_integer_, reported_df = model[["df"]],
       max_margin_error = max(error))
}

mosaic_supplied_residual <- function(values, counts, cells, weight_type, residual) {
  if (!identical(weight_type, "frequency")) stop("Supplied residuals require frequency counts.")
  if (!identical(residual, "pearson")) stop("Choose a built-in residual or supply residuals, using one source.")
  expected <- array(cells$expected, dim(counts), dimnames(counts))
  if (is.function(values)) values <- values(counts, expected)
  if (!is.array(values) || !is.numeric(values) || any(is.infinite(values) | is.nan(values))) {
    stop("Supply a keyed numeric residual array with finite values or NA.")
  }
  values <- mosaic_permute_input(values, names(dimnames(counts)))
  mosaic_check_alignment(values, counts, "Supplied residuals")
  undefined <- cells$structural | (!is.na(cells$expected) & cells$expected == 0)
  if (any(!is.na(values[undefined]))) stop("Supplied residuals must be NA for structural or zero-expectation cells.")
  as.double(values)
}
