#' Draw a radar chart
#'
#' Compare profiles on equally spaced spokes with common or per-axis scaling.
#' Both long and wide inputs use the same coordinate calculation. The plot
#' is a standard ggplot with fixed aspect ratio and ordinary Cartesian layers.
#'
#' @param data A nonempty data frame with uniquely named columns.
#' @param axis,value Long-format columns giving an axis ID and a numeric
#'   measurement. Supply bare names or single strings.
#' @param group Optional profile column, as a bare name or single string.
#'   Supply one measurement per axis and profile. Each row of wide data
#'   is one profile.
#' @param vars Wide-format numeric columns. Use an ordered `c()` of bare or
#'   quoted names, or `all_of(column_names)` with a character vector. Omit
#'   `axis` and `value` when using `vars`.
#' @param limits Two finite, increasing numbers for one shared scale, or a data
#'   frame with `axis`, `lower` and `upper` columns for per-axis scales. In the
#'   table, give each axis ID exactly once. Bounds use the original units and
#'   must be finite, increasing and have a finite span. An optional `breaks`
#'   list-column supplies distinct, in-range tick values for each axis. Use
#'   `NULL` for default ticks or `numeric(0)` to omit an axis's ticks. When the
#'   entire `limits` argument is `NULL`, one range covers zero and all observed
#'   values. Supply explicit bounds when comparing separate figures.
#' @param order Optional character vector with every observed axis ID exactly
#'   once. By default long input uses factor level order or first appearance.
#'   Wide input uses the selection order.
#' @param grid Ring style. Choose `"polygon"`, `"circle"`, or `"none"`.
#' @param start Starting angle in radians measured clockwise from the top.
#' @param direction Use `1` for clockwise or `-1` for counterclockwise.
#' @param missing How to handle NA or a missing axis row. Use `"error"`,
#'   `"gap"` for open lines and points, or `"omit_group"` to drop incomplete
#'   profiles. Missing axes leave both incident edges open.
#' @param fill Fill complete profiles with a translucent colour.
#' @param points Draw points at observed values.
#' @param facet Optional facet columns, selected like `vars`. Short profiles
#'   are resolved separately in each panel. Axis order, bounds and breaks are
#'   identical across all panels.
#' @param label Display original values near the data vertices. Labels near
#'   the outer boundary are placed inward to leave room for axis names.
#' @param reference Optional target values in original units. Supply a numeric
#'   vector named by axis ID, a data frame with `axis` and `value`, or one
#'   number when all axes share a scale. Targets appear as diamonds with a
#'   dashed outline where adjoining axes have targets.
#' @param intervals Optional data frame with `axis`, `lower` and `upper` in
#'   original units. Supply one row per axis. Adjoining axes with both bounds
#'   form a shaded band. Use [geom_radar_band()] for intervals that vary by
#'   panel or series.
#' @return A [ggplot2::ggplot()] object. Add titles, layers, scales and themes
#'   with ordinary ggplot2 grammar. Use equal x and y units to keep the shape.
#' @details Supply a bounds table for measurements in different units. Each value
#'   is positioned by the fraction of its axis range above the lower bound.
#'   Out-of-range values, duplicated profile and axis
#'   pairs, and nonfinite values other than NA produce errors. Incomplete
#'   profiles are never filled. When `points = FALSE`, an isolated value
#'   in a gapped profile has no visible mark.
#'
#'   A closed shape's area depends on the spoke order and scale. Interpret
#'   values along their spokes. Use `facet` when subjects repeat across panels.
#'   The same reference and interval band repeat in each facet. Both use the
#'   data scale and must fit within its bounds. Supply explicit limits when
#'   overlays extend beyond the scale inferred from observations. The `missing`
#'   policy applies separately to each overlay. Supplied interval bounds describe
#'   individual indicators. The filled shape carries no joint coverage guarantee.
#' @examples
#' scores <- data.frame(site = c("A", "B"), detection = c(84, 66),
#'                      laboratory = c(63, 83), response = c(90, 62))
#' ggradar(scores, vars = c(detection, laboratory, response),
#'         group = site, limits = c(0, 100))
#'
#' indicators <- data.frame(axis = c("Detection", "Lab", "Response"),
#'                          score = c(84, 63, 90))
#' ggradar(indicators, axis, score, limits = c(0, 100), grid = "circle")
#'
#' measures <- data.frame(axis = c("Coverage (%)", "Tests", "Wait (days)"),
#'                        value = c(80, 600, 7))
#' ranges <- data.frame(axis = measures$axis, lower = c(0, 0, 2),
#'                      upper = c(100, 1200, 14))
#' ranges$breaks <- list(c(25, 50, 75), c(300, 600, 900), c(5, 8, 11))
#' ggradar(measures, axis, value, limits = ranges, label = TRUE)
#' band <- data.frame(axis = measures$axis, lower = c(60, 400, 5), upper = c(85, 900, 10))
#' ggradar(measures, axis, value, limits = ranges, intervals = band,
#'         reference = c("Coverage (%)" = 75, Tests = 800, "Wait (days)" = 8))
#' @seealso [geom_radar()], [geom_radar_grid()], [geom_radar_band()], [theme_forma()], [ggassemble()]
#' @export
ggradar <- function(data, axis = NULL, value = NULL, group = NULL, vars = NULL,
                    limits = NULL, order = NULL, grid = c("polygon", "circle", "none"),
                    start = 0, direction = 1, missing = c("error", "gap", "omit_group"),
                    fill = TRUE, points = TRUE, facet = NULL, label = FALSE,
                    reference = NULL, intervals = NULL) {
  grid <- match.arg(grid)
  missing <- match.arg(missing)
  for (flag in list(fill, points, label)) {
    if (!is.logical(flag) || length(flag) != 1L || is.na(flag)) {
      stop("fill, points and label must be TRUE or FALSE.", call. = FALSE)
    }
  }
  input <- radar_input(data, rlang::enquo(axis), rlang::enquo(value), rlang::enquo(group),
                      rlang::enquo(vars), order, rlang::enquo(facet))
  spec <- radar_observation_spec(input$points$value, input$points$axis_index,
                                   input$axes, limits, start, direction)
  angles <- radar_angles(length(input$axes), start, direction)
  geometry <- radar_high_geometry(input, angles, spec$limits, missing)
  independent <- is.data.frame(spec$limits)
  grid_layers <- geom_radar_grid(spec, grid = grid)
  plot <- ggplot2::ggplot(geometry$points) + radar_interval_layer(intervals, spec, angles, missing)
  if (!independent) plot <- plot + grid_layers
  if (fill && nrow(geometry$polygons)) {
    plot <- plot + ggplot2::geom_polygon(
      ggplot2::aes(.data$x, .data$y, group = .data$profile, fill = .data$profile),
      data = geometry$polygons, alpha = 0.12, colour = NA, show.legend = FALSE)
  }
  if (independent) plot <- plot + grid_layers
  plot <- plot + radar_reference_layers(reference, spec, angles, missing)
  plot <- plot + ggplot2::geom_segment(
    ggplot2::aes(.data$x, .data$y, xend = .data$xend, yend = .data$yend,
                 colour = .data$profile),
    data = geometry$edges, linewidth = 0.8, lineend = "round")
  if (points) {
    plot <- plot + ggplot2::geom_point(
      ggplot2::aes(.data$x, .data$y, colour = .data$profile), size = 2)
  }
  if (label) {
    d <- geometry$points
    offset <- ifelse(d$radius > 0.92, -0.07, 0.07)
    d <- cbind(d, radar_label_positions(d$radius, angles[d$axis_index], offset))
    d$value_label <- radar_format_value(d$value)
    plot <- plot + ggplot2::geom_text(
      ggplot2::aes(.data$label_x, .data$label_y, label = .data$value_label,
                   hjust = .data$label_hjust, vjust = .data$label_vjust, colour = .data$profile),
      data = d, size = 2.7, show.legend = FALSE)
  }
  if (length(input$facet_cols)) {
    outside <- setdiff(input$facet_cols, input$facet_nested)
    seed_cols <- c(outside, if (length(input$facet_nested)) ".radar_facet")
    seed <- unique(input$points[seed_cols])
    nested <- rlang::sym(".radar_facet")
    mappings <- lapply(input$facet_cols, function(name) {
      if (name %in% input$facet_nested) rlang::expr((!!nested)[[!!name]]) else rlang::sym(name)
    })
    names(mappings) <- input$facet_cols
    plot <- plot + ggplot2::geom_blank(data = seed, inherit.aes = FALSE) +
      ggplot2::facet_wrap(ggplot2::vars(!!!mappings))
  }

  profiles <- levels(input$points$profile)
  colours <- if (length(profiles) <= 9L) {
    forma_palette(9L)[c(6, 7, 4, 8, 1, 3, 9, 2, 5)[seq_along(profiles)]]
  } else {
    grDevices::hcl.colors(length(profiles), "Dark 3")
  }
  colours <- stats::setNames(colours, profiles)
  plot <- plot + ggplot2::scale_colour_manual(values = colours, name = input$group_name)
  if (fill) plot <- plot + ggplot2::scale_fill_manual(values = colours, guide = "none")
  half_width <- if (length(input$facet_cols)) 1.43 else 1.26
  if (independent) half_width <- half_width + 0.21
  plot + ggplot2::coord_fixed(xlim = c(-half_width, half_width), ylim = c(-1.24, 1.24),
                             expand = FALSE, clip = "off") +
    theme_forma(preset = "journal", grid = "none") +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme(axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                  axis.line = ggplot2::element_blank(), panel.border = ggplot2::element_blank(),
                  legend.position = if (is.null(input$group_name)) "none" else "bottom",
                  panel.spacing.x = grid::unit(16, "pt"),
                  plot.margin = ggplot2::margin(10, 27, 10, 27))
}

#' Add a shared radar grid
#'
#' Draw rings, spokes, value ticks and axis names from one specification.
#' The same grid is drawn in all facets, including panels with missing data.
#'
#' @param spec A specification from [radar_spec()].
#' @inheritParams ggradar
#' @param breaks Optional radial breaks in the original value units. The
#'   default for a shared scale uses five equally spaced values including both
#'   ends. For per-axis scales, supply breaks in `spec` via its limits table.
#' @param colour,linewidth,linetype Style of the rings.
#' @param axis_colour,axis_linewidth Style of the spokes.
#' @param show_axes,show_ticks,show_labels Draw the spokes, tick labels and
#'   axis names, respectively.
#' @details With per-axis scales, rings mark fixed fractions of each axis range
#'   at 25%, 50%, 75% and 100%. Individual tick values are positioned on their own
#'   spokes. By default each nonzero ring has a tick on every spoke. The axis names
#'   include their ranges. Lower bounds share the centre and are shown only in the
#'   axis names to avoid overprinting. When constructing a layered plot, add
#'   the grid after filled profiles to keep the ticks visible inside the fill.
#' @return A list of ggplot2 layers, addable with `+`.
#' @seealso [geom_radar()], [radar_spec()]
#' @export
geom_radar_grid <- function(spec, grid = c("polygon", "circle", "none"), breaks = NULL,
                            colour = "#CEDADC", linewidth = 0.35, linetype = 1,
                            axis_colour = "#A7B9BB", axis_linewidth = 0.35,
                            show_axes = TRUE, show_ticks = TRUE, show_labels = TRUE) {
  spec <- radar_check_spec(spec)
  grid <- match.arg(grid)
  for (flag in list(show_axes, show_ticks, show_labels)) {
    if (!is.logical(flag) || length(flag) != 1L || is.na(flag)) {
      stop("show_axes, show_ticks and show_labels must be TRUE or FALSE.", call. = FALSE)
    }
  }
  ids <- spec$axes
  limits <- spec$limits
  angles <- radar_angles(length(ids), spec$start, spec$direction)
  independent <- is.data.frame(limits)
  if (independent) {
    if (!is.null(breaks)) {
      stop("Set per-axis breaks in the specification's limits table.", call. = FALSE)
    }
    radii <- seq(0, 1, by = 0.25)
  } else if (is.null(breaks)) {
    radii <- seq(0, 1, by = 0.25)
    breaks <- multivariate_scale_inverse(radii, limits[1L], limits[2L])
  } else {
    if (!radar_numeric(breaks) || any(!is.finite(breaks)) ||
        any(breaks < limits[1L] | breaks > limits[2L]) || anyDuplicated(breaks)) {
      stop("breaks must contain distinct finite values inside the radar limits.", call. = FALSE)
    }
    radii <- multivariate_scale_forward(breaks, limits[1L], limits[2L])
  }
  rings <- NULL
  if (grid != "none" && any(radii > 0)) {
    ring_angles <- if (grid == "circle") seq(0, 2 * pi, length.out = 361L) else
      c(angles, angles[1L])
    rings <- do.call(rbind, lapply(radii[radii > 0], function(radius) {
      cbind(radar_xy(radius, ring_angles), radius = radius)
    }))
    rings <- ggplot2::geom_path(
      ggplot2::aes(.data$x, .data$y, group = .data$radius),
      data = rings, colour = colour, linewidth = linewidth, linetype = linetype,
      inherit.aes = FALSE, show.legend = FALSE)
  }
  spokes <- radar_xy(1, angles)
  anchors <- radar_xy(1.13, angles)
  anchors$label <- if (independent) {
    paste0(ids, "\n", radar_format_value(limits$lower), " to ", radar_format_value(limits$upper))
  } else ids
  anchors$just <- ifelse(abs(anchors$x) < 1e-9, 0.5, ifelse(anchors$x > 0, 0, 1))
  if (independent) {
    tick_layers <- if (show_ticks) radar_axis_tick_layers(limits, angles)
  } else {
    ticks <- radar_xy(radii, angles[1L])
    ticks$label <- radar_format_value(breaks)
    tick_layers <- if (show_ticks) ggplot2::geom_text(
      ggplot2::aes(.data$x, .data$y, label = .data$label),
      data = ticks, hjust = 0, nudge_x = 0.035, colour = "#536367", size = 2.6,
      inherit.aes = FALSE, show.legend = FALSE)
  }
  list(rings,
       if (show_axes) ggplot2::geom_segment(
         ggplot2::aes(x = 0, y = 0, xend = .data$x, yend = .data$y), data = spokes,
         colour = axis_colour, linewidth = axis_linewidth, inherit.aes = FALSE, show.legend = FALSE),
       tick_layers,
       if (show_labels) ggplot2::geom_text(
         ggplot2::aes(.data$x, .data$y, label = .data$label, hjust = .data$just),
         data = anchors, size = 3.3, lineheight = 0.95, inherit.aes = FALSE, show.legend = FALSE))
}

radar_axis_tick_layers <- function(limits, angles) {
  entries <- lapply(seq_along(angles), function(i) {
    low <- limits$lower[i]
    high <- limits$upper[i]
    values <- limits$breaks[[i]]
    if (is.null(values)) {
      interior <- multivariate_scale_inverse(c(0.25, 0.5, 0.75), low, high)
      values <- c(interior[interior < high], high)
    }
    values <- sort(unique(values[values > low]))
    radius <- multivariate_scale_forward(values, low, high)
    ticks <- radar_xy(radius, angles[i])
    dx <- cos(angles[i])
    dy <- -sin(angles[i])
    ticks$xend <- ticks$x + dx * 0.022
    ticks$yend <- ticks$y + dy * 0.022
    ticks$label_x <- ticks$x + dx * 0.047
    ticks$label_y <- ticks$y + dy * 0.047
    justify <- function(component) if (abs(component) < 1e-9) 0.5 else as.numeric(component < 0)
    ticks$hjust <- rep(justify(dx), length(radius))
    ticks$vjust <- rep(justify(dy), length(radius))
    ticks$label <- if (length(values)) radar_format_value(values) else character()
    ticks
  })
  ticks <- do.call(rbind, entries)
  if (!nrow(ticks)) return(NULL)
  list(ggplot2::geom_segment(
    ggplot2::aes(.data$x, .data$y, xend = .data$xend, yend = .data$yend),
    data = ticks, colour = "#536367", linewidth = 0.28, inherit.aes = FALSE, show.legend = FALSE),
    ggplot2::geom_text(
      ggplot2::aes(.data$label_x, .data$label_y, label = .data$label,
                   hjust = .data$hjust, vjust = .data$vjust),
      data = ticks, colour = "#536367", size = 2.4, inherit.aes = FALSE, show.legend = FALSE))
}
