# The author selects a global test. The global test modulates chroma only.
# Each cell retains its descriptive band, residual and numerical model.
mosaic_global_shading <- function(style, counts, test, alpha, weight_type, structural) {
  if (!is.function(test) || is.null(style) || !style$mode %in% c("hcl", "friendly")) {
    stop("global_test must be a function used with HCL or Friendly residual shading.")
  }
  if (!is_finite_scalar(alpha) || alpha <= 0 || alpha >= 1) stop("global_alpha must be between zero and one.")
  if (weight_type != "frequency" || is.function(structural) || (!is.null(structural) && any(structural))) {
    stop("Global-test shading requires frequency counts with unrestricted support.")
  }
  diagnostic <- test(counts)
  if (!inherits(diagnostic, "htest") || !is_finite_scalar(diagnostic$p.value) ||
      diagnostic$p.value < 0 || diagnostic$p.value > 1 || !is_scalar_string(diagnostic$method) ||
      !nzchar(trimws(diagnostic$method))) {
    stop("global_test must return an htest with a finite p.value from zero to one and a method name.")
  }
  style$global <- list(observed = counts, method = diagnostic$method,
                       p.value = unname(diagnostic$p.value), alpha = alpha)
  if (diagnostic$p.value <= alpha) return(style)
  if (style$default_colours && style$mode == "hcl") {
    intensity <- abs(style$scores) / max(style$scores)
    style$colours <- grDevices::hcl(ifelse(style$scores < 0, 0, 260), 20 * intensity, 90 - 40 * intensity)
  } else {
    # Preserve CIE L* and opacity while reducing CIE L*u*v* chroma.
    rgb <- t(grDevices::col2rgb(style$colours, alpha = TRUE)) / 255
    luv <- grDevices::convertColor(rgb[, 1:3, drop = FALSE], "sRGB", "Luv")
    luv[, 2:3] <- luv[, 2:3] * .2
    muted <- grDevices::convertColor(luv, "Luv", "sRGB")
    style$colours <- grDevices::rgb(muted[, 1L], muted[, 2L], muted[, 3L], rgb[, 4L])
  }
  if (style$mode == "friendly" && style$default_border) {
    style$border[c(1L, 3L)] <- style$colours[c(1L, length(style$colours))]
  }
  style
}
