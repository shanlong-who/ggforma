# Base and Lattice draw into the canvas. Their final measurement supplies
# the display list for capture without executing another plot callback.
#' @export
adapter_render.forma_adapter_replay <- function(x, size, context) {
  result <- adapter_measure(x, size, context)
  grid::seekViewport("forma-panel-canvas")
  result$picture <- grid::grid.grab(warn = 2)
  result
}

#' @export
adapter_prepare.forma_adapter_base <- function(x, context) {
  if (!requireNamespace("gridGraphics", quietly = TRUE)) {
    forma_abort("ggforma_unsupported_graphic", "Install the 'gridGraphics' package.")
  }
  if (!inherits(x$plot, "recordedplot")) {
    inches <- context$slot / 25.4
    x$plot <- composition_device(inches[1], inches[2], function(id) {
      composition_base_record(x$plot, id, compact = TRUE)
    }, open = context$device)
  }
  x
}

#' @export
adapter_measure.forma_adapter_base <- function(x, size, context) {
  composition_echo(x$plot, newpage = FALSE)
  tree <- as.character(grid::current.vpTree())
  matches <- gregexpr("(?<=viewport\\[)[^\\[\\]]+-plot-[0-9]+(?=\\])", tree, perl = TRUE)
  panels <- unique(regmatches(tree, matches)[[1L]])
  if (length(panels) != 1L) {
    type <- if (length(panels)) "ggforma_panel_ambiguous" else "ggforma_panel_missing"
    forma_abort(type, "Expected one Base data panel. ",
                "Use cell layout for multi-panel or unsupported drawings.")
  }
  grid::seekViewport(panels[1L])
  list(fixed_aspect = FALSE, edges = alignment_viewport_edges())
}

#' @export
adapter_prepare.forma_adapter_lattice <- function(x, context) {
  if (!requireNamespace("lattice", quietly = TRUE)) {
    forma_abort("ggforma_unsupported_graphic", "Install the 'lattice' package.")
  }
  multiple <- prod(lengths(x$plot$condlevels)) > 1L
  if (multiple || !identical(x$plot$aspect.fill, TRUE)) {
    type <- if (multiple) "ggforma_panel_ambiguous" else "ggforma_aspect_conflict"
    forma_abort(type, "Panel alignment requires single-panel Lattice with a filling aspect.")
  }
  x
}

#' @export
adapter_measure.forma_adapter_lattice <- function(x, size, context) {
  print(x$plot, newpage = FALSE, panel.error = NULL)
  grid::seekViewport(lattice::trellis.vpname("panel", column = 1L, row = 1L))
  list(fixed_aspect = FALSE, edges = alignment_viewport_edges())
}
