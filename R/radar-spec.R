#' Define a shared specification for radar layers
#'
#' Use the same specification for data, grid and label layers. Its axis
#' order, angular direction and common or per-axis scales are applied in every
#' panel. Limits table rows are matched by axis ID and stored in drawing order.
#'
#' @param axes A character vector of at least three unique axis IDs in
#'   drawing order.
#' @inheritParams ggradar
#' @return A radar specification for [geom_radar()], [stat_radar()],
#'   [geom_radar_grid()] and [geom_radar_label()].
#' @examples
#' radar_spec(c("Detection", "Laboratory", "Response"), c(0, 100))
#' @export
radar_spec <- function(axes, limits, start = 0, direction = 1) {
  if (!is.character(axes) || length(axes) < 3L || anyNA(axes) ||
      any(!nzchar(axes)) || anyDuplicated(axes)) {
    stop("axes must contain at least three distinct nonempty axis IDs.", call. = FALSE)
  }
  if (!radar_numeric(start) || !is_finite_scalar(start)) {
    stop("start must be a finite angle in radians.", call. = FALSE)
  }
  if (!radar_numeric(direction) || !is_finite_scalar(direction) || !direction %in% c(-1, 1)) {
    stop("direction must be 1 or -1.", call. = FALSE)
  }
  axes <- unname(axes)
  structure(list(axes = axes, limits = radar_scale_limits(axes, limits),
                 start = start, direction = direction), class = "forma_radar_spec")
}

radar_check_spec <- function(spec) {
  if (!inherits(spec, "forma_radar_spec")) {
    stop("Supply a specification created with radar_spec().", call. = FALSE)
  }
  radar_spec(spec$axes, spec$limits, spec$start, spec$direction)
}

radar_validate_position <- function(position) {
  if (!identical(position, "identity") && !inherits(position, "PositionIdentity")) {
    stop("Radar layers require the identity position adjustment.", call. = FALSE)
  }
}
