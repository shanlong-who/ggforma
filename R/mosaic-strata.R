# A conditional display fits a joint model only on explicit request. Arrange
# the variables so each stratum is a contiguous slice in R's array order.
mosaic_shared_fit <- function(spec, facets) {
  settings <- spec$args
  ids <- c(spec$dims, facets)
  counts <- mosaic_counts(spec$input, ids, spec$weight, settings$weight_type, settings$max_cells)
  resolve <- function(x) if (is.function(x)) x(counts) else mosaic_permute_input(x, ids)
  expected <- resolve(spec$expected)
  structural <- resolve(spec$structural)
  if (!is.null(spec$shading$test)) {
    mosaic_check_shading_test(spec$shading$test, counts, settings$model, settings$given,
                              settings$residual, structural, settings$weight_type)
  }
  result <- mosaic_cell_statistics(counts, settings$model, expected, structural,
                                   settings$weight_type, settings$given, settings$residual, settings$residuals)
  result$diagnostics$scope <- "table"
  list(result = result, levels = dimnames(counts), facets = facets)
}

mosaic_stratum_layout <- function(counts, spec, rows) {
  shared <- spec$table_fit
  if (!length(rows)) stop("A table-wide model needs the original rows of a conditioning stratum.")
  strata <- unique(spec$input[rows, shared$facets, drop = FALSE])
  if (nrow(strata) != 1L) stop("Each panel must contain exactly one model stratum.")
  index <- 0
  stride <- 1
  for (id in shared$facets) {
    levels <- shared$levels[[id]]
    at <- match(as.character(strata[[id]]), levels)
    if (is.na(at)) stop("Unknown conditioning level for the shared fit.")
    index <- index + (at - 1) * stride
    stride <- stride * length(levels)
  }
  selected <- index * length(counts) + seq_along(counts)
  fit <- shared$result
  fit$cells <- fit$cells[selected, , drop = FALSE]
  if (!identical(unname(dimnames(counts)), unname(shared$levels[spec$dims])) ||
      !identical(as.double(counts), fit$cells$observed)) {
    stop("Panel observations differ from the fitted stratum. Include additional facets in the original fit.")
  }
  fit$cells$table_proportion <- fit$cells$proportion
  fit$cells$proportion <- fit$cells$observed / sum(counts)
  fit$diagnostics$stratum <- lapply(strata, as.character)
  fit$diagnostics$panel_observed <- sum(counts)
  fit$diagnostics$panel_expected <- sum(fit$cells$expected)
  settings <- spec$args
  settings$model <- structure(fit, class = "forma_mosaic_stratum_fit")
  settings$given <- NULL
  result <- do.call(mosaic_layout, c(list(counts = counts), settings))
  result$model <- spec$args$model
  result$given <- spec$args$given
  result
}
