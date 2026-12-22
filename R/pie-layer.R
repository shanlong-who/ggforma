pie_check_position_scales <- function(scales) {
  check_identity_position_scales(scales, "Pie geometry requires continuous identity position scales in Cartesian data units.")
}

# Identity angles bypass the statistical calculation but still require linear
# data units. A logarithmic scale would change the meaning of a radial offset.
StatFormaPieIdentity <- ggplot2::ggproto("StatFormaPieIdentity", ggplot2::StatIdentity,
  compute_layer = function(self, data, params, layout) {
    for (panel in unique(as.integer(data$PANEL))) {
      pie_check_position_scales(layout$get_scales(panel))
    }
    data
  }
)

# ggplot2 calls this public Stat hook once per layer, before the Geom draws.
# Computing panels explicitly keeps invalid counts as errors and preserves all
# groups needed for the denominator even when ggplot2 groups the fill.
StatFormaPie <- ggplot2::ggproto("StatFormaPie", ggplot2::Stat,
  optional_aes = c("slice", "weight", "pie_id", "x0", "y0", "r", "r0", "explode", "fill"),
  extra_params = c("na.rm", "pie_options"),
  compute_layer = function(self, data, params, layout) {
    if (!nrow(data)) return(data)
    panels <- split(seq_len(nrow(data)), data$PANEL, drop = TRUE)
    result <- lapply(panels, function(i) {
      pie_check_position_scales(layout$get_scales(as.integer(data$PANEL[i[1L]])))
      pie_panel(data[i, , drop = FALSE], params$pie_options)
    })
    do.call(rbind, unname(result))
  }
)

# A default mapping at the stat stage lets either plot or layer mappings take
# precedence, including inherited after_stat() labels.
StatFormaPieText <- ggplot2::ggproto("StatFormaPieText", StatFormaPie,
  default_aes = ggplot2::aes(label = ggplot2::after_stat(.data$display_label))
)

pie_angles <- function(d) {
  if (!is.numeric(d$start) || !is.numeric(d$end) ||
      any(!is.finite(d$start) | !is.finite(d$end)) ||
      any(abs(d$end - d$start) > 2 * pi + 1e-10)) {
    stop("Each sector needs finite start and end angles at most one turn apart.", call. = FALSE)
  }
}

pie_polygon <- function(d, resolution, gap) {
  arc <- d$end - d$start
  first <- d$start + sign(arc) * gap / 2
  last <- d$end - sign(arc) * gap / 2
  segments <- max(2L, ceiling(abs(last - first) * resolution / (2 * pi)))
  a <- seq(first, last, length.out = segments + 1L)
  full <- if (is.null(d$full_turn)) last == first + sign(arc) * 2 * pi else d$full_turn
  complete <- arc != 0 && gap == 0 && full
  # A complete disk has only its circumference. A complete ring has two
  # closed contours. Joining either boundary to the centre leaves a false seam.
  angles <- a
  radii <- rep(d$r, length(a))
  if (!complete || d$r0 > 0) {
    inner <- if (d$r0 == 0) first else rev(a)
    angles <- c(angles, inner)
    radii <- c(radii, rep(d$r0, length(inner)))
  }
  polygon <- d[rep(1L, length(angles)), , drop = FALSE]
  if (complete && d$r0 > 0) {
    polygon$subgroup <- rep(2 * d$group + c(-1, 0), each = length(a))
  }
  polygon$x <- d$cx + radii * sin(angles)
  polygon$y <- d$cy + radii * cos(angles)
  polygon
}

GeomFormaPie <- ggplot2::ggproto("GeomFormaPie", ggplot2::Geom,
  required_aes = c("start", "end"),
  optional_aes = c("slice", "pie_id", "x0", "y0", "r", "r0", "explode"),
  default_aes = ggplot2::aes(colour = NA, fill = "grey60", alpha = NA,
                             linewidth = 0.45, linetype = 1),
  extra_params = c("na.rm", "pie_options", "resolution"),
  draw_key = ggplot2::draw_key_polygon,
  setup_data = function(data, params) {
    data <- pie_positions(data, params$pie_options)
    pie_angles(data)
    mid <- data$start + (data$end - data$start) / 2
    data$cx <- data$x0 + data$explode * sin(mid)
    data$cy <- data$y0 + data$explode * cos(mid)
    # All position scales are trained on the full radii, including lone pies.
    data$xmin <- data$cx - data$r
    data$xmax <- data$cx + data$r
    data$ymin <- data$cy - data$r
    data$ymax <- data$cy + data$r
    if (any(!is.finite(data$xmin) | !is.finite(data$xmax) |
            !is.finite(data$ymin) | !is.finite(data$ymax) |
            data$xmin >= data$cx | data$xmax <= data$cx |
            data$ymin >= data$cy | data$ymax <= data$cy)) {
      stop("Pie radii cannot be resolved at these centres. Use smaller centre coordinates or rescale the data.",
           call. = FALSE)
    }
    data
  },
  draw_panel = function(data, panel_params, coord, pie_options, resolution = 180L,
                        na.rm = FALSE) {
    if (!coord$is_linear()) {
      stop("Pie polygons require a linear Cartesian coordinate system.", call. = FALSE)
    }
    data <- data[abs(data$end - data$start) > pie_options$gap, , drop = FALSE]
    if (!nrow(data)) return(grid::nullGrob())
    data$group <- seq_len(nrow(data))
    polygons <- lapply(seq_len(nrow(data)), function(i) {
      pie_polygon(data[i, , drop = FALSE], resolution, pie_options$gap)
    })
    if (any(vapply(polygons, function(p) !is.null(p$subgroup), logical(1)))) {
      polygons <- lapply(polygons, function(p) {
        if (is.null(p$subgroup)) p$subgroup <- 2 * p$group - 1
        p
      })
    }
    ggplot2::GeomPolygon$draw_panel(do.call(rbind, polygons), panel_params, coord)
  }
)

pie_layer <- function(mapping, data, stat, geom, position, settings, resolution,
                      na.rm, show.legend, inherit.aes, ...) {
  params <- list(na.rm = na.rm, pie_options = settings, ...)
  if (identical(geom, GeomFormaPie)) {
    pie_scalar(resolution, "resolution", 8, 4096)
    params$resolution <- resolution
  }
  ggplot2::layer(data = data, mapping = mapping, stat = stat, geom = geom,
                 position = position, show.legend = show.legend, inherit.aes = inherit.aes,
                 params = params)
}

#' Cartesian pie sectors and their compositional statistics
#'
#' Each panel is split by mapped pie ID or centre. The stat aggregates repeated
#' category IDs and normalizes the resulting sectors inside each pie. Use equal
#' axis units, e.g. `coord_fixed()`, for circular pies. The high-level
#' [ggpie()] sets equal units automatically.
#'
#' @param mapping A mapping from [ggplot2::aes()]. Map the category to `slice`
#'   or to `fill`. Map optional nonnegative `weight`, `pie_id`, centre `x0`
#'   and `y0`, outer radius `r`, inner radius `r0` or per-sector `explode`.
#'   Each pie has one centre and pair of radii. Mapped values take precedence
#'   over corresponding numeric defaults. Without a weight each row counts once.
#' @param data Layer data or `NULL` to inherit the plot data.
#' @param stat A stat object or `"identity"` for one row per sector with mapped
#'   `start` and `end` in radians. Identity mode accepts optional centre and radii.
#' @param geom A geom object or name, e.g. `"text"` using
#'   `aes(label = after_stat(percent_label))`.
#' @param position Layer position adjustment. The supported value is `"identity"`.
#' @param ... Other ggplot2 layer parameters, such as colour, linewidth or alpha.
#' @param x0,y0 Default centre in data units. Position scales must be continuous
#'   with the identity transform. Pie sectors use linear Cartesian coordinates.
#'   Supply centres and radii that keep both sides of each diameter finite and
#'   distinguishable from the centre in double precision.
#' @param r,r0 Default outer and inner radii in data units, with `0 <= r0 < r`.
#' @param start Starting angle in radians clockwise from 12 o'clock.
#' @param direction Use 1 for clockwise or -1 for counterclockwise.
#' @param order Sector order. `"levels"` uses factor order or first appearance,
#'   `"data"` uses first appearance, and `"legacy"` reverses factor or sorted
#'   character levels. An explicit character vector specifies the order of IDs.
#' @param explode Radial displacement of the sector in data units.
#' @param gap Angular space in radians between adjacent sectors. The geom trims
#'   half the gap from each end. A sector no wider than the gap has no visible
#'   polygon. Statistical shares and angles use the untrimmed geometry.
#' @param resolution Number of line segments used for a full circle (8 to 4096).
#' @param label_radius Label position as a fraction of the distance from the
#'   inner radius to the outer radius. Values above one place labels outside.
#' @param lang Optional language tag used to format computed display labels.
#' @param dictionary Optional local display dictionary accepted by [forma_labels()].
#' @param variable Variable key for dictionary lookup. The stat retains original
#'   category IDs in `slice` and translated strings in `category_label`.
#' @param na.rm Passed to the geom. Invalid categories and weights raise errors.
#' @param show.legend,inherit.aes Standard ggplot2 legend and mapping settings.
#' @section Computed variables:
#' `after_stat()` can access `count`, `total`, `prop` (0 to 1), `percent`
#' (0 to 100), `percent_label`, `count_label`, `total_label`, `start`, `end`, `mid`, `label_x`, `label_y`,
#' `r` and `r0`. The stat also sets `x` and `y` to the label anchors.
#' Zero-weight sectors inside a positive-total pie have zero angle. A pie
#' with a zero total raises an error. The grouping aesthetic does not define
#' pie totals. Supply `pie_id` or separate centres for multiple pies.
#' @return A ggplot2 layer object.
#' @seealso [ggpie()], [geom_pie_label()].
#' @examples
#' d <- data.frame(kind = c("A", "B", "A", "C"), centre = c(0, 0, 3, 3))
#' ggplot2::ggplot(d, ggplot2::aes(x0 = centre, fill = kind)) +
#'   geom_pie(r = 0.8) + ggplot2::coord_fixed()
#' ggplot2::ggplot(d, ggplot2::aes(x0 = centre, slice = kind)) +
#'   geom_pie(ggplot2::aes(fill = kind)) +
#'   stat_pie(ggplot2::aes(label = ggplot2::after_stat(percent_label)), geom = "text") +
#'   ggplot2::coord_fixed() + ggplot2::theme_void()
#' @export
geom_pie <- function(mapping = NULL, data = NULL, stat = StatFormaPie,
                     position = "identity", ..., x0 = 0, y0 = 0, r = 1, r0 = 0,
                     start = 0, direction = 1, order = "levels", explode = 0,
                     gap = 0, resolution = 180L, label_radius = 0.5, lang = NULL,
                     dictionary = NULL, variable = "slice",
                     na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  if (!identical(position, "identity") && !inherits(position, "PositionIdentity")) {
    stop("Pie sectors support the identity position adjustment.", call. = FALSE)
  }
  settings <- pie_settings(start, direction, order, x0, y0, r, r0, explode, gap,
                           label_radius, lang, dictionary, variable)
  if (identical(stat, "pie")) stat <- StatFormaPie
  if (identical(stat, "identity") || identical(stat, ggplot2::StatIdentity)) {
    stat <- StatFormaPieIdentity
  }
  pie_layer(mapping, data, stat, GeomFormaPie, position, settings, resolution,
            na.rm, show.legend, inherit.aes, ...)
}

#' @rdname geom_pie
#' @export
stat_pie <- function(mapping = NULL, data = NULL, geom = GeomFormaPie,
                     position = "identity", ..., x0 = 0, y0 = 0, r = 1, r0 = 0,
                     start = 0, direction = 1, order = "levels", explode = 0,
                     gap = 0, resolution = 180L, label_radius = 0.5, lang = NULL,
                     dictionary = NULL, variable = "slice",
                     na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  if (!identical(position, "identity") && !inherits(position, "PositionIdentity")) {
    stop("Pie sectors support the identity position adjustment.", call. = FALSE)
  }
  settings <- pie_settings(start, direction, order, x0, y0, r, r0, explode, gap,
                           label_radius, lang, dictionary, variable)
  if (identical(geom, "pie")) geom <- GeomFormaPie
  pie_layer(mapping, data, StatFormaPie, geom, position, settings, resolution,
            na.rm, show.legend, inherit.aes, ...)
}
