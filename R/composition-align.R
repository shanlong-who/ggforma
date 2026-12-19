#' Align data panels across graphics systems
#'
#' Match the physical edges of a single data panel in a Base R drawing,
#' Lattice plot, or ggplot. Combine the returned plots using patchwork's
#' `+`, `|`, or `/` operators.
#'
#' @param ... Original graphics or a single unnamed list of graphics. Use a
#'   Base formula, callback or same-session recording, a trellis, a ggplot,
#'   or a Grid grob. Pass original graphics before wrapping with [as_forma()].
#' @param plots Optional list of original graphics.
#' @param slot Two positive numbers giving each child's width and height
#'   in millimetres.
#' @param axis Edges to match. Use `"x"` for left and right edges in a
#'   column, `"y"` for bottom and top edges in a row, or `"both"` to match
#'   all edges relative to the origin of each slot.
#' @param device Optional graphics opener taking named `file`, `width`, and
#'   `height` arguments, with dimensions in inches. Use the same device
#'   and settings for the final output. The opener must leave exactly one
#'   newly opened device active. The default measures on a PDF device.
#' @param insets Optional list with one entry per graphic. Use `NULL` to
#'   measure a panel, or four non-negative numbers for a Grid grob or
#'   gtable with known insets in left, right, bottom, top order (mm).
#' @param tolerance Maximum spread between corresponding measured edges,
#'   in millimetres. This does not relax the physical size of a slot.
#' @return A list containing `plots` (wrapped patchwork elements), matrices
#'   `before` and `after` (edges in mm relative to each slot's lower-left
#'   corner), and the requested `slot`, `axis` and `tolerance`. Input names
#'   are carried through to the list of plots and to the matrices.
#'   Use [forma_layout()] for a table of original or planned panel edges.
#' @details Allocate equal slots along the matched axis and keep their
#'   origins aligned. The returned figures are sized in physical units.
#'   The allocated cells must fit the requested slots. Up to 0.1 mm is
#'   allowed for device rounding. Data panels must fit inside their own
#'   slots on both axes, including any axis left unaligned. Choose a larger
#'   slot or remove fixed panel dimensions if necessary. Export with enough
#'   space for patchwork margins, tags and annotations. Re-run alignment if
#'   changing the output device, font settings or slot dimensions. A change
#'   in device name or known raster resolution triggers a warning.
#'   Matching names cannot verify fonts
#'   or device settings. For nested layouts, use [check_forma()] to test
#'   the final size and [save_forma()] to protect the output file.
#'
#'   The engine measures and lays out each child at its new viewport size.
#'   Base formulas and callbacks start with compact margins and axis spacing
#'   on the capture device. Settings supplied inside the drawing, including
#'   `par(mar = ...)` and `par(mai = ...)`, take precedence. Existing
#'   recorded plots keep their original settings. Base callbacks execute
#'   once and the resulting drawing is replayed at each size. Unsupported
#'   Base drawing operations depend on gridGraphics.
#'
#'   An aligned panel narrower or shorter than 15 mm triggers a warning.
#'   Increase the slot and output size or reduce the margins on the
#'   graphics identified in the warning.
#'   Lattice panels may be redrawn while sizing. Automatic identification
#'   supports one panel. Use ordinary composition for fixed-aspect ggplots,
#'   non-filling Lattice panels and faceted or multi-panel figures. Padding
#'   the panels does not change coordinate limits to match across plots.
#' @seealso [as_forma()], [ggassemble()], [patchwork::plot_layout()]
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' by_weight <- p + ggplot2::scale_y_continuous(labels = function(x) sprintf("%06.2f", x))
#' aligned <- align_forma(p, by_weight, slot = c(100, 75), axis = "x")
#' aligned$after
#' figure <- aligned$plots[[1]] / aligned$plots[[2]]
#' ggplot2::ggsave(tempfile(fileext = ".pdf"), figure, device = grDevices::pdf,
#'                 width = 112, height = 162, units = "mm")
#' @export
align_forma <- function(..., plots = NULL, slot, axis = c("both", "x", "y"),
                        device = NULL, insets = NULL, tolerance = 0.1) {
  inputs <- composition_inputs(list(...), plots)
  axis <- match.arg(axis)
  if (is.complex(slot) || !is.numeric(slot) || length(slot) != 2L || any(!is.finite(slot) | slot <= 0)) {
    stop("slot must give positive width and height in millimetres.", call. = FALSE)
  }
  if (!is.null(device) && !is.function(device)) {
    stop("device must be a graphics opener function.", call. = FALSE)
  }
  if (is.complex(tolerance) || !is_finite_scalar(tolerance) || tolerance <= 0) {
    stop("tolerance must be a positive number in millimetres.", call. = FALSE)
  }
  if (is.null(insets)) insets <- vector("list", length(inputs))
  if (!is.list(insets) || length(insets) != length(inputs)) {
    stop("Supply one insets entry per graphic.", call. = FALSE)
  }
  items <- seq_along(inputs)
  group <- rep.int(1L, length(items))
  groups <- list(if (axis != "y") group, if (axis != "x") group)
  original_slot <- slot
  slot <- as.numeric(slot)
  adapted <- alignment_inputs(inputs, insets, slot, device)
  plan <- alignment_parts(adapted, slot, groups, device, tolerance)
  records <- panel_records(adapted, plan, slot)
  children <- Map(alignment_wrap, plan$pictures, records,
                  MoreArgs = list(slot = slot, tolerance = tolerance))
  result <- list(plots = children, before = plan$before, after = plan$after,
                 slot = original_slot, axis = axis, tolerance = tolerance)
  attr(result, "forma_records") <- records
  result
}

alignment_viewport_edges <- function() {
  stats::setNames(page_bounds(0:1, 0:1, "npc"), c("left", "right", "bottom", "top"))
}

#' @importFrom grid drawDetails
#' @export
drawDetails.forma_panel_probe <- function(x, recording) {
  x$measurement$edges <- alignment_viewport_edges()
}

alignment_picture <- function(picture, size, offset) {
  grid::grobTree(picture, vp = grid::viewport(
    x = grid::unit(offset[1], "mm"), y = grid::unit(offset[2], "mm"),
    width = grid::unit(size[1], "mm"), height = grid::unit(size[2], "mm"),
    just = c("left", "bottom")))
}

alignment_wrap <- function(picture, record, slot, tolerance) {
  frame <- grid::gTree(contents = picture, slot = slot, tolerance = tolerance,
                       measured_on = record$device, index = record$index, info = record,
                       cl = "forma_panel_slot")
  wrap_elements(full = frame) + ggplot2::theme(plot.margin = ggplot2::margin(0, 0, 0, 0))
}

#' @export
makeContent.forma_panel_slot <- function(x) {
  width <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  height <- grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  if (!is.null(x$tracking)) {
    entry <- x$tracking[[1L]]
    entry$available <- c(width, height)
    entry$status <- "drawing"
  }
  if (any(c(width, height) < x$slot - alignment_rounding_mm)) {
    forma_abort("ggforma_insufficient_space",
                "An aligned graphic needs a ", x$slot[1], " x ", x$slot[2],
                " mm cell. ", if (!is.null(x$index)) paste0("Graphic ", x$index, " "),
                sprintf("has %.2f x %.2f mm available. ", width, height),
                "Increase the output size or calculate alignment with smaller slots.",
                index = x$index, required = x$slot, available = c(width, height))
  }
  if (!is.null(x$info$planned)) alignment_check_bounds(x$index, x$info$planned, x$slot)
  check_measurement_device(x)
  contents <- tracked_picture(x$contents, x$tracking[[1L]])
  frame <- grid::grobTree(contents, vp = grid::viewport(
    width = grid::unit(x$slot[1], "mm"), height = grid::unit(x$slot[2], "mm")))
  grid::setChildren(x, grid::gList(frame))
}
