# Tables expose the panel through layout tracks. A ggplot builds its table
# on the active scratch device so the measured and captured objects agree.
#' @export
adapter_capabilities.forma_adapter_table <- function(x) {
  capabilities <- NextMethod()
  capabilities$fixed_aspect <- TRUE
  capabilities
}

#' @export
adapter_measure.forma_adapter_ggplot2 <- function(x, size, context) {
  alignment_gtable_edges(ggplot2::ggplotGrob(x$plot), context$allow_fixed)
}

#' @export
adapter_measure.forma_adapter_gtable <- function(x, size, context) {
  alignment_gtable_edges(x$plot, context$allow_fixed)
}

alignment_gtable_edges <- function(table, allow_fixed = FALSE) {
  panels <- table$layout[grepl("^panel($|-)", table$layout$name), ]
  if (nrow(panels) != 1L || any(table$respect != 0)) {
    if (allow_fixed && nrow(panels) == 1L) return(alignment_fixed_gtable(table, panels))
    type <- if (!nrow(panels)) {
      "ggforma_panel_missing"
    } else if (nrow(panels) > 1L) {
      "ggforma_panel_ambiguous"
    } else {
      "ggforma_aspect_conflict"
    }
    forma_abort(type, "Panel alignment requires one unconstrained ggplot panel. ",
                "Use cell layout for facets or fixed aspect.")
  }

  measurement <- new.env(parent = emptyenv())
  probe <- grid::grob(measurement = measurement, cl = "forma_panel_probe")
  instrumented <- gtable::gtable_add_grob(table, probe, t = panels$t, b = panels$b,
                                         l = panels$l, r = panels$r, name = "forma-panel-probe")
  grid::grid.draw(instrumented)
  list(fixed_aspect = FALSE, edges = measurement$edges, picture = table)
}

alignment_fixed_gtable <- function(table, panel) {
  if (!is.null(table$vp) || length(table$gp)) {
    forma_abort("ggforma_aspect_conflict",
                "A fixed-aspect table with its own viewport or graphical parameters ",
                "requires cell layout. Use align = 'cell'.")
  }
  width <- table$widths[panel$l]
  height <- table$heights[panel$t]
  if (panel$t != panel$b || panel$l != panel$r ||
      grid::unitType(width) != "null" || grid::unitType(height) != "null" ||
      sum(grid::unitType(table$widths) == "null") != 1L ||
      sum(grid::unitType(table$heights) == "null") != 1L ||
      any(table$respect == 0)) {
    forma_abort("ggforma_aspect_conflict",
                "A fixed-aspect table needs full respect and exactly one flexible row and column. ",
                "Use cell layout for other track arrangements.")
  }
  aspect <- as.numeric(height) / as.numeric(width)
  measure_tracks <- function(units, indices, convert) {
    if (length(indices)) convert(sum(units[indices]), "mm", valueOnly = TRUE) else 0
  }
  cols <- seq_along(table$widths)
  rows <- seq_along(table$heights)
  insets <- c(left = measure_tracks(table$widths, cols[cols < panel$l], grid::convertWidth),
              right = measure_tracks(table$widths, cols[cols > panel$r], grid::convertWidth),
              bottom = measure_tracks(table$heights, rows[rows > panel$b], grid::convertHeight),
              top = measure_tracks(table$heights, rows[rows < panel$t], grid::convertHeight))
  list(fixed_aspect = TRUE, picture = table, aspect = aspect, insets = insets,
       panel_row = panel$t, panel_col = panel$l)
}

# Resolve tracks at the fitted size, including compound units and relative
# insets. Only the layout is needed. Do not draw the panel's contents here.
alignment_fixed_edges <- function(info, size, device) {
  table <- info$picture
  layout <- grid::grid.layout(length(table$heights), length(table$widths),
                              widths = table$widths, heights = table$heights,
                              respect = table$respect)
  scratch <- (ceiling(size) + 2) / 25.4
  composition_device(scratch[1], scratch[2], function(id) {
    grid::pushViewport(grid::viewport(layout = layout, x = 0, y = 0,
                                     width = grid::unit(size[1], "mm"),
                                     height = grid::unit(size[2], "mm"),
                                     just = c("left", "bottom")))
    grid::pushViewport(grid::viewport(layout.pos.row = info$panel_row,
                                     layout.pos.col = info$panel_col))
    alignment_viewport_edges()
  }, open = device)
}
