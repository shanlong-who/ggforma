radar_overlay_table <- function(data, required, argument) {
  if (!is.data.frame(data) || !nrow(data) || anyDuplicated(names(data)) ||
      !all(required %in% names(data))) {
    stop(argument, " must be a nonempty data frame with ", paste(required, collapse = ", "),
         " columns.", call. = FALSE)
  }
  as.data.frame(data)[required]
}

radar_overlay_axis <- function(axis, spec, argument) {
  radar_ids(axis, "axis")
  index <- match(as.character(axis), spec$axes)
  if (anyNA(index)) {
    stop(argument, " has an unknown radar axis ID ",
         sQuote(as.character(axis[which(is.na(index))[1L]])), ".", call. = FALSE)
  }
  index
}

radar_overlay_values <- function(value, index, spec, what) {
  if (!radar_numeric(value)) stop(what, " must be numeric.", call. = FALSE)
  radar_check_finite(value, what)
  radar_check_scale_values(value, index, spec, what)
}

radar_reference_layers <- function(reference, spec, angles, missing) {
  if (is.null(reference)) return(NULL)
  if (radar_numeric(reference) && !is.null(names(reference))) {
    data <- data.frame(axis = names(reference), value = unname(reference))
  } else if (radar_numeric(reference) && length(reference) == 1L) {
    if (is.data.frame(spec$limits)) {
      stop("Supply axis-keyed reference values when using per-axis limits.", call. = FALSE)
    }
    data <- data.frame(axis = spec$axes, value = reference)
  } else {
    data <- radar_overlay_table(reference, c("axis", "value"), "reference")
  }
  data$axis_index <- radar_overlay_axis(data$axis, spec, "reference")
  radar_overlay_values(data$value, data$axis_index, spec, "Radar reference values")
  if (anyDuplicated(data$axis_index)) stop("Duplicate radar reference axis ID.", call. = FALSE)
  if (missing == "error" && (nrow(data) < length(spec$axes) || anyNA(data$value))) {
    stop("Missing radar reference value. Supply one value per axis or choose a different missing policy.",
         call. = FALSE)
  }
  data$profile <- factor(rep("Reference", nrow(data)))
  data <- data[base::order(data$axis_index), , drop = FALSE]
  geometry <- radar_geometry(data, angles, spec$limits, missing, allow_empty = TRUE)
  if (!nrow(geometry$points)) return(NULL)
  ink <- "#90520A"
  list(
    ggplot2::geom_segment(
      ggplot2::aes(.data$x, .data$y, xend = .data$xend, yend = .data$yend),
      data = geometry$edges[c("x", "y", "xend", "yend")], colour = ink, linetype = "dashed",
      linewidth = 0.55, lineend = "round", inherit.aes = FALSE, show.legend = FALSE),
    ggplot2::geom_point(ggplot2::aes(.data$x, .data$y), data = geometry$points[c("x", "y")],
                        colour = ink, shape = 18, size = 2.3, inherit.aes = FALSE, show.legend = FALSE)
  )
}

radar_check_band <- function(data, spec) {
  index <- radar_overlay_axis(data$axis, spec, "Radar intervals")
  radar_overlay_values(data$lower, index, spec, "Radar interval lower bounds")
  radar_overlay_values(data$upper, index, spec, "Radar interval upper bounds")
  inverted <- which(data$lower > data$upper)
  if (length(inverted)) {
    stop("Radar interval lower bound exceeds upper bound for axis ",
         sQuote(spec$axes[index[inverted[1L]]]), ".", call. = FALSE)
  }
  data$axis_index <- index
  data
}

radar_band_group <- function(data, spec, angles, missing) {
  n_axes <- length(angles)
  observed <- !is.na(data$lower) & !is.na(data$upper)
  complete <- all(observed) && nrow(data) == n_axes
  if (!complete) {
    if (missing == "error") {
      absent <- setdiff(seq_len(n_axes), data$axis_index[observed])
      stop("Missing radar interval bound for axis ", sQuote(spec$axes[absent[1L]]),
           ". Supply both bounds or choose a different missing policy.", call. = FALSE)
    }
    if (missing == "omit_group") return(NULL)
  }
  data <- data[observed, , drop = FALSE]
  inner <- radar_xy(radar_scale_radius(data$lower, spec$limits, data$axis_index), angles[data$axis_index])
  outer <- radar_xy(radar_scale_radius(data$upper, spec$limits, data$axis_index), angles[data$axis_index])
  vertices <- function(rows, part, hole) {
    if (length(rows) < 2L || !any(data$lower[rows] < data$upper[rows])) return(NULL)
    reversed <- rev(rows)
    piece <- data[c(rows, reversed), , drop = FALSE]
    piece$x <- c(outer$x[rows], inner$x[reversed])
    piece$y <- c(outer$y[rows], inner$y[reversed])
    piece$subgroup <- rep(c(1L, if (hole) 2L else 1L), each = length(rows))
    piece$.radar_part <- part
    piece
  }
  if (complete) return(vertices(base::order(data$axis_index), 1L, hole = TRUE))

  # Walk from just after a gap so the last-to-first seam stays in one run.
  gap <- setdiff(seq_len(n_axes), data$axis_index)[1L]
  cycle <- (gap + seq_len(n_axes) - 1L) %% n_axes + 1L
  rows <- match(cycle, data$axis_index)
  present <- !is.na(rows)
  runs <- split(rows[present], cumsum(!present)[present])
  do.call(rbind, lapply(seq_along(runs), function(i) vertices(runs[[i]], i, hole = FALSE)))
}

radar_band_geometry <- function(data, spec, angles, missing) {
  if (anyDuplicated(data[c("group", "axis_index")])) {
    stop("Duplicate radar interval for an axis within a panel and group.", call. = FALSE)
  }
  groups <- split(data, data$group)
  pieces <- do.call(rbind, lapply(groups, radar_band_group, spec = spec, angles = angles, missing = missing))
  if (is.null(pieces)) {
    pieces <- data[0, , drop = FALSE]
    pieces$x <- pieces$y <- numeric()
    pieces$subgroup <- integer()
    return(pieces)
  }
  key <- paste(pieces$group, pieces$.radar_part, sep = ":")
  pieces$group <- match(key, unique(key))
  pieces$.radar_part <- NULL
  pieces
}

radar_interval_layer <- function(intervals, spec, angles, missing) {
  if (is.null(intervals)) return(NULL)
  data <- radar_overlay_table(intervals, c("axis", "lower", "upper"), "intervals")
  data$group <- 1L
  data <- radar_band_geometry(radar_check_band(data, spec), spec, angles, missing)
  if (!nrow(data)) return(NULL)
  data <- data[c("x", "y", "group", "subgroup")]
  names(data)[3:4] <- c(".radar_band_id", ".radar_band_ring")
  ggplot2::geom_polygon(
    ggplot2::aes(.data$x, .data$y, group = .data$.radar_band_id, subgroup = .data$.radar_band_ring),
    data = data, fill = "#88C5B3", alpha = 0.47, colour = NA, rule = "evenodd",
    inherit.aes = FALSE, show.legend = FALSE)
}

StatFormaRadarBand <- ggplot2::ggproto("StatFormaRadarBand", ggplot2::Stat,
  required_aes = c("axis", "lower", "upper"),
  extra_params = c("na.rm", "spec", "missing"),
  compute_layer = function(self, data, params, layout) {
    if (!nrow(data)) return(data)
    if (!all(self$required_aes %in% names(data))) {
      stop("Map axis, lower and upper for the radar band.", call. = FALSE)
    }
    spec <- params$spec
    data <- radar_check_band(data, spec)
    angles <- radar_angles(length(spec$axes), spec$start, spec$direction)
    radar_compute_panels(data, layout, function(panel) {
      radar_band_geometry(panel, spec, angles, params$missing)
    })
  }
)

GeomFormaRadarBand <- ggplot2::ggproto("GeomFormaRadarBand", ggplot2::GeomPolygon,
  default_aes = ggplot2::aes(colour = NA, fill = "#88C5B3", alpha = 0.47,
                            linewidth = 0.4, linetype = 1, subgroup = NULL),
  draw_panel = function(data, panel_params, coord, rule = "evenodd", linejoin = "round") {
    radar_check_cartesian(coord)
    styles <- unique(data[c("group", "colour", "fill", "alpha", "linewidth", "linetype")])
    if (anyDuplicated(styles$group)) {
      stop("Mapped styles must be constant within each radar band group.", call. = FALSE)
    }
    ggplot2::GeomPolygon$draw_panel(data, panel_params, coord, rule = rule, linejoin = linejoin)
  }
)

#' Draw a radar interval band from original-unit bounds
#'
#' Map `axis`, `lower` and `upper` from long data. Map `group` to the interval
#' series, or use `group = 1` for one series per panel. Use fixed Cartesian
#' coordinates and share one [radar_spec()] with profiles, grids and labels.
#'
#' @param mapping,data,position,...,na.rm,show.legend,inherit.aes See [geom_radar()].
#' @param spec A specification from [radar_spec()]. Its bounds and spoke order
#'   apply in every panel. Data can contain facet variables for panel-specific
#'   intervals. Data without facet variables are repeated across panels.
#' @param missing How to handle a missing bound or missing axis row within a
#'   band group and panel. Use `"error"`, `"gap"` to leave both adjacent sectors
#'   open, or `"omit_group"` to skip the incomplete band.
#' @return A ggplot2 layer.
#' @details Bounds must be within the scale for their axis, and the lower bound
#'   must be at most the upper bound. Contiguous sectors form one filled path.
#'   Complete bands retain a hole where their inner boundary encloses an area.
#'   An isolated spoke or a run with zero width has no filled area. Each band's
#'   mapped fill, colour, alpha, linewidth and linetype must be constant within
#'   the group. Use `colour` to draw a boundary. Add the band before profile
#'   layers to keep points and lines clear. Supplied intervals describe the
#'   individual indicators. A joint coverage claim requires a separate model.
#' @seealso [ggradar()], [geom_radar_grid()]
#' @examples
#' bounds <- data.frame(axis = c("Coverage", "Testing", "Response"),
#'                      lower = c(50, 40, 62), upper = c(74, 82, 90))
#' spec <- radar_spec(bounds$axis, c(0, 100))
#' ggplot2::ggplot(bounds, ggplot2::aes(axis = axis, lower = lower, upper = upper, group = 1)) +
#'   geom_radar_band(spec = spec) + geom_radar_grid(spec) +
#'   ggplot2::coord_fixed(xlim = c(-1.5, 1.5), ylim = c(-0.9, 1.35)) +
#'   ggplot2::theme_void()
#' @export
geom_radar_band <- function(mapping = NULL, data = NULL, position = "identity", ..., spec,
                             missing = c("error", "gap", "omit_group"), na.rm = FALSE,
                             show.legend = NA, inherit.aes = TRUE) {
  spec <- radar_check_spec(spec)
  radar_validate_position(position)
  ggplot2::layer(mapping = mapping, data = data, stat = StatFormaRadarBand, geom = GeomFormaRadarBand,
                 position = position, show.legend = show.legend, inherit.aes = inherit.aes,
                 params = list(spec = spec, missing = match.arg(missing), na.rm = na.rm, ...))
}
