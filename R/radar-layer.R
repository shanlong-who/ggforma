radar_compute_panels <- function(data, layout, compute_panel) {
  if (!nrow(data)) return(data)
  panels <- split(data, data$PANEL, drop = TRUE)
  do.call(rbind, lapply(panels, function(panel) {
    check_identity_position_scales(layout$get_scales(as.integer(panel$PANEL[1L])),
                                   "Radar geometry requires continuous identity position scales.")
    compute_panel(panel)
  }))
}

radar_check_cartesian <- function(coord) {
  if (!inherits(coord, "CoordCartesian") || !coord$is_linear()) {
    stop("Radar geometry requires linear Cartesian coordinates. Use coord_fixed().",
         call. = FALSE)
  }
}

radar_panel_stat <- function(data, spec, missing, label_offset) {
  data$axis <- as.character(data$axis)
  data$axis_index <- match(data$axis, spec$axes)
  data$profile <- factor(data$group)
  radar_check_duplicates(data, c("profile", "axis"))
  angles <- radar_angles(length(spec$axes), spec$start, spec$direction)
  data <- data[base::order(data$group, data$axis_index), , drop = FALSE]
  geometry <- radar_geometry(data, angles, spec$limits, missing, allow_empty = TRUE)
  result <- geometry$points
  result$profile <- NULL
  result$theta <- angles[result$axis_index]
  result$.radar_complete <- geometry$complete
  result$xend <- result$x[geometry$next_row]
  result$yend <- result$y[geometry$next_row]
  result$value_label <- radar_format_value(result$value)
  cbind(result, radar_label_positions(result$radius, result$theta, label_offset))
}

StatFormaRadar <- ggplot2::ggproto("StatFormaRadar", ggplot2::Stat,
  required_aes = c("axis", "value"),
  extra_params = c("na.rm", "spec", "limits", "missing", "label_offset"),
  setup_params = function(data, params) {
    if (!nrow(data)) return(params)
    if (!all(c("axis", "value") %in% names(data))) {
      stop("Map axis and value for the radar statistic.", call. = FALSE)
    }
    axes <- levels(radar_ids(data$axis, "axis"))
    if (!radar_numeric(data$value)) stop("value must be numeric.", call. = FALSE)
    spec <- params$spec
    if (is.null(spec)) {
      params$spec <- radar_observation_spec(data$value, match(data$axis, axes), axes, params$limits)
    } else {
      axis_index <- match(data$axis, spec$axes)
      if (anyNA(axis_index)) stop("A mapped axis ID is absent from the radar specification.",
                                 call. = FALSE)
      params$spec <- radar_observation_spec(data$value, axis_index, spec$axes, spec$limits,
                                             spec$start, spec$direction)
    }
    params
  },
  compute_layer = function(self, data, params, layout) {
    # Stat's default layer dispatcher removes missing required aesthetics
    # before computing each panel. Keep missing values through topology
    # and preserve errors from the validation of individual panels.
    radar_compute_panels(data, layout, function(panel) {
      radar_panel_stat(panel, params$spec, params$missing, params$label_offset)
    })
  }
)

StatFormaRadarLabel <- ggplot2::ggproto("StatFormaRadarLabel", StatFormaRadar,
  default_aes = ggplot2::aes(
    x = ggplot2::after_stat(.data$label_x), y = ggplot2::after_stat(.data$label_y),
    label = ggplot2::after_stat(.data$value_label),
    hjust = ggplot2::after_stat(.data$label_hjust), vjust = ggplot2::after_stat(.data$label_vjust)
  )
)

GeomFormaRadar <- ggplot2::ggproto("GeomFormaRadar", ggplot2::Geom,
  required_aes = c("x", "y"),
  default_aes = ggplot2::aes(colour = "black", fill = NA, alpha = NA, linewidth = 0.65,
                            linetype = 1, shape = 19, size = 2, stroke = 0.5),
  draw_key = ggplot2::draw_key_polygon,
  draw_panel = function(data, panel_params, coord, points = FALSE, na.rm = FALSE) {
    radar_check_cartesian(coord)
    grobs <- list()
    polygon <- data[data$.radar_complete, , drop = FALSE]
    if (nrow(polygon) && any(!is.na(polygon$fill))) {
      styles <- unique(polygon[c("group", "fill", "alpha")])
      if (anyDuplicated(styles$group)) {
        stop("Mapped fill and alpha must be constant within each filled radar profile.", call. = FALSE)
      }
      polygon$colour <- NA
      grobs[[length(grobs) + 1L]] <- ggplot2::GeomPolygon$draw_panel(polygon, panel_params, coord)
    }
    edges <- data[!is.na(data$xend) & !is.na(data$yend), , drop = FALSE]
    if (nrow(edges)) {
      grobs[[length(grobs) + 1L]] <- ggplot2::GeomSegment$draw_panel(
        edges, panel_params, coord, lineend = "round"
      )
    }
    if (points) {
      grobs[[length(grobs) + 1L]] <- ggplot2::GeomPoint$draw_panel(data, panel_params, coord)
    }
    grid::gTree(children = do.call(grid::gList, grobs))
  }
)

radar_native_layer <- function(mapping, data, stat, geom, position, spec, limits, missing,
                               label_offset, na.rm, show.legend, inherit.aes, ...) {
  radar_validate_position(position)
  if (!is.null(spec)) {
    if (!is.null(limits)) stop("Supply spec or limits, depending on the layer.", call. = FALSE)
    spec <- radar_check_spec(spec)
  }
  if (!radar_numeric(label_offset) || !is_finite_scalar(label_offset)) {
    stop("label_offset must be one finite number.", call. = FALSE)
  }
  ggplot2::layer(mapping = mapping, data = data, stat = stat, geom = geom,
                 position = position, show.legend = show.legend, inherit.aes = inherit.aes,
                 params = list(spec = spec, limits = limits, missing = missing,
                               label_offset = label_offset, na.rm = na.rm, ...))
}

#' Draw radar profiles, compute their coordinates or label measurements
#'
#' For long data, map the axis ID to `axis` and the raw measurement to
#' `value`. Explicitly map `group` to the profile, or use `group = 1` for
#' a single profile per panel. Colours, fills and other styles use standard
#' ggplot2 scales. A filled profile needs constant fill and alpha.
#'
#' @param mapping A mapping from [ggplot2::aes()].
#' @param data Layer data. `NULL` inherits the plot data.
#' @param position Identity position adjustment.
#' @param ... Fixed aesthetics and geom parameters.
#' @param spec Optional specification from [radar_spec()]. Reuse it when
#'   different layers should use the same axis order and scale.
#' @param geom Geom object or name for `stat_radar()`. The default draws
#'   points at the computed coordinates. Use `geom = "radar"` for profiles
#'   that respect missing edges. A stock path or polygon connects the rows it
#'   receives according to its own drawing rules.
#' @param label_offset Signed distance from the point in normalized radius
#'   units. Positive values move labels outward, negative values move them
#'   inward up to the centre.
#' @param na.rm Standard ggplot2 geom argument. Radar input missingness is
#'   controlled by `missing`.
#' @param show.legend,inherit.aes Standard ggplot2 layer settings.
#' @inheritParams ggradar
#' @section Computed variables:
#' The stat supplies `x`, `y`, `axis`, `axis_index`, `value`, `radius` (0 to
#' 1), `theta` (radians), `value_label`, `label_x`, `label_y`,
#' `label_hjust` and `label_vjust`. Use these with [ggplot2::after_stat()].
#' `geom_radar_label()` defaults to the original value at its outward anchor.
#' @details With no explicit specification, each layer computes its order
#'   and any automatic range from all its data across panels. An explicit
#'   per-axis limits table is matched by axis ID. Give multiple layers the
#'   same `spec` when they use different data. With an explicit specification,
#'   absent axes are handled according to the missing policy. Use fixed
#'   facet scales and [ggplot2::coord_fixed()] to preserve equal units.
#'   Use `clip = "off"`, suitable plot margins and `theme(panel.spacing.x = ...)`
#'   as needed for long labels in adjacent facets.
#' @return A ggplot2 layer.
#' @seealso [geom_radar_grid()], [ggradar()]
#' @examples
#' d <- data.frame(axis = rep(c("Detection", "Lab", "Response"), 2),
#'                 score = c(72, 62, 87, 78, 81, 60),
#'                 period = rep(c("Before", "After"), each = 3))
#' spec <- radar_spec(c("Detection", "Lab", "Response"), c(0, 100))
#' p <- ggplot2::ggplot(d, ggplot2::aes(axis = axis, value = score, group = 1))
#' p + geom_radar_grid(spec, show_ticks = FALSE) + geom_radar(spec = spec) +
#'   geom_radar_label(spec = spec, size = 3, label_offset = 0.05) +
#'   ggplot2::facet_wrap(~ period) +
#'   ggplot2::coord_fixed(xlim = c(-1.65, 1.65), ylim = c(-0.9, 1.35)) +
#'   ggplot2::theme_void()
#' @export
geom_radar <- function(mapping = NULL, data = NULL, position = "identity", ...,
                       spec = NULL, limits = NULL, missing = c("error", "gap", "omit_group"),
                       points = FALSE, na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  if (!is.logical(points) || length(points) != 1L || is.na(points)) {
    stop("points must be TRUE or FALSE.", call. = FALSE)
  }
  radar_native_layer(mapping, data, StatFormaRadar, GeomFormaRadar, position,
                     spec, limits, match.arg(missing), 0.07, na.rm, show.legend, inherit.aes,
                     points = points, ...)
}

#' @rdname geom_radar
#' @export
stat_radar <- function(mapping = NULL, data = NULL, geom = "point", position = "identity", ...,
                       spec = NULL, limits = NULL, missing = c("error", "gap", "omit_group"),
                       label_offset = 0.07, na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  if (identical(geom, "radar")) geom <- GeomFormaRadar
  radar_native_layer(mapping, data, StatFormaRadar, geom, position,
                     spec, limits, match.arg(missing), label_offset, na.rm, show.legend,
                     inherit.aes, ...)
}

#' @rdname geom_radar
#' @export
geom_radar_label <- function(mapping = NULL, data = NULL, position = "identity", ...,
                             spec = NULL, limits = NULL, missing = c("error", "gap", "omit_group"),
                             label_offset = 0.07, na.rm = FALSE, show.legend = FALSE,
                             inherit.aes = TRUE) {
  radar_native_layer(mapping, data, StatFormaRadarLabel, ggplot2::GeomText, position,
                     spec, limits, match.arg(missing), label_offset, na.rm, show.legend,
                     inherit.aes, ...)
}
