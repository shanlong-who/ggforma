mosaic_field_size <- function(size, gap) {
  if (is.null(size)) return(if (grid::is.unit(gap)) c(100, 100))
  if (!is.numeric(size) || length(size) != 2L || any(!is.finite(size) | size <= 0)) {
    stop("layout_size must contain a positive tile width and height in millimetres.")
  }
  unname(size)
}

mosaic_absolute_mm <- function(gap) {
  units <- grid::unitType(gap)
  scale <- c(mm = 1, cm = 10, inches = 25.4, points = 25.4 / 72.27,
             bigpts = 25.4 / 72, picas = 12 * 25.4 / 72.27)
  if (any(!units %in% names(scale))) stop("Use absolute gap units such as mm, cm, inches or points.")
  as.numeric(gap) * unname(scale[units])
}
