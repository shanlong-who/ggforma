#' Combine graphics with optional data-panel alignment
#'
#' Arrange plots in a regular grid. Panel alignment uses the space allocated
#' on the graphics device when the figure is drawn.
#'
#' @param ... Original graphics or a single unnamed list of graphics.
#'   Panel mode supports Base drawings, single-panel filling Lattice plots,
#'   single-panel ggplots with a free aspect ratio, and gtables with a
#'   recognized data panel.
#' @param ncol Number of columns. The default chooses a grid for the number
#'   of inputs.
#' @param align Use `"cell"` for standard patchwork layout or `"panel"`
#'   to match the top and bottom data-panel edges within each row and the
#'   left and right edges within each column.
#' @return A patchwork composition in cell mode or a wrapped patchwork
#'   element in panel mode. Both support patchwork's `+`, `|`, and `/`.
#' @details Panel mode builds an equal-cell grid inside a single patchwork
#'   element. Apply themes, axes and other child styling before assembly.
#'   Annotations and other plots can be added around the assembled grid
#'   with patchwork. Axis ranges and tick values belong to each input.
#'
#'   Panel alignment supports one unconstrained panel per input. The grid
#'   measures again when rendered at a different size. Base formulas and
#'   callbacks run when first drawn, and the recordings are reused on
#'   subsequent draws. Base capture requires 'gridGraphics'.
#'   A panel narrower or shorter than 15 mm triggers a warning.
#'   Measurement uses the corresponding scratch backend for standard PDF,
#'   Cairo PDF, ragg PNG, svglite SVG and native Windows screen output.
#'   Other devices use standard PDF measurements.
#' @seealso [align_forma()], [ggassemble()], [as_forma()]
#' @examples
#' p <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
#' q <- p + theme_forma()
#' ggplus(p, q, ncol = 2, align = "panel")
#' @export
ggplus <- function(..., ncol = NULL, align = c("cell", "panel")) {
  inputs <- composition_inputs(list(...), NULL)
  align <- match.arg(align)
  if (!is.null(ncol) && (!is_finite_scalar(ncol) || ncol < 1 ||
                        ncol > .Machine$integer.max || ncol != trunc(ncol))) {
    stop("ncol must be a positive integer.", call. = FALSE)
  }
  if (align == "cell") return(ggassemble(plots = inputs, ncol = ncol))

  n <- length(inputs)
  if (is.null(ncol)) ncol <- grDevices::n2mfrow(n)[2L]
  nrow <- ceiling(n / ncol)
  rows <- (seq_len(n) - 1L) %/% ncol + 1L
  columns <- (seq_len(n) - 1L) %% ncol + 1L
  picture <- grid::gTree(inputs = inputs, groups = list(columns, rows),
                         nrow = nrow, ncol = ncol, state = new.env(parent = emptyenv()),
                         cl = "forma_panel_grid")
  wrap_elements(full = picture)
}

#' @export
makeContent.forma_panel_grid <- function(x) {
  slot <- c(grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE) / x$ncol,
            grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE) / x$nrow)
  if (any(slot <= 0)) stop("The panel grid needs a larger drawing area.", call. = FALSE)
  device <- alignment_scratch_device()
  if (is.null(x$state$adapted)) {
    insets <- vector("list", length(x$inputs))
    x$state$adapted <- alignment_inputs(x$inputs, insets, slot, device)
  }
  plan <- alignment_parts(x$state$adapted, slot, x$groups, device)
  cells <- lapply(seq_along(plan$pictures), function(i) {
    grid::grobTree(plan$pictures[[i]], vp = grid::viewport(
      layout.pos.row = x$groups[[2L]][i], layout.pos.col = x$groups[[1L]][i]
    ))
  })
  layout <- grid::grid.layout(x$nrow, x$ncol)
  panel_grid <- grid::gTree(children = do.call(grid::gList, cells),
                            vp = grid::viewport(layout = layout))
  grid::setChildren(x, grid::gList(panel_grid))
}

alignment_scratch_device <- function() {
  switch(names(grDevices::dev.cur()),
    agg_png = {
      dpi <- round(grDevices::dev.size("px")[1L] / grDevices::dev.size("in")[1L])
      function(file, width, height) {
        ragg::agg_png(file, width = width, height = height, units = "in", res = dpi)
      }
    },
    windows = {
      dpi <- round(grDevices::dev.size("px")[1L] / grDevices::dev.size("in")[1L])
      function(file, width, height) {
        grDevices::png(file, width = width, height = height, units = "in",
                       res = dpi, type = "windows")
      }
    },
    devSVG = if (requireNamespace("svglite", quietly = TRUE)) svglite::svglite,
    cairo_pdf = grDevices::cairo_pdf,
    NULL
  )
}
