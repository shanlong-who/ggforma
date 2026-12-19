#' Combine graphics with optional data-panel alignment
#'
#' Arrange plots in a regular grid. Panel alignment uses the space allocated
#' on the graphics device when the figure is drawn.
#'
#' @param ... Original graphics or a single unnamed list of graphics.
#'   Panel mode supports Base drawings, single-panel filling Lattice plots,
#'   single-panel ggplots, and gtables with a recognized data panel.
#' @param ncol,nrow Number of columns and rows. Supply either one to infer
#'   the other. When both are supplied, the grid must fit all inputs.
#'   With neither supplied, the arrangement is chosen automatically.
#' @param align Use `"cell"` for standard patchwork layout or `"panel"`
#'   to match the top and bottom data-panel edges within each row and the
#'   left and right edges within each column.
#' @param gap Extra space between adjacent cells, in millimetres. Use one
#'   non-negative number for both directions or two numbers for horizontal
#'   and vertical spacing, optionally named `x` and `y`. The default adds
#'   no extra space. Axis labels, legends and plot margins still contribute
#'   to the distance between data panels.
#' @return A patchwork composition in cell mode or a wrapped patchwork
#'   element in panel mode. Both support patchwork's `+`, `|`, and `/`.
#' @details In cell mode, the gaps have fixed physical sizes and patchwork
#'   can adjust the plot rows and columns to respect fixed-aspect coordinates.
#'   For example, a single-panel radar chart can share its panel height with
#'   a scatter plot in the same row while keeping its circular grid.
#'
#'   Panel mode builds an equal-cell grid inside a single patchwork
#'   element. Apply themes, axes and other child styling before assembly.
#'   Annotations and other plots can be added around the assembled grid
#'   with patchwork. Axis ranges and tick values belong to each input.
#'
#'   Panel alignment normally uses one unconstrained panel per input.
#'   A row of two plots can include one fixed-aspect single-panel ggplot
#'   such as a radar chart. The companion can be a single-panel Base R,
#'   filling Lattice or unconstrained ggplot graphic. The panel heights
#'   match while the fixed-aspect plot keeps its coordinate ratio.
#'   A fixed table must respect the whole layout and have just one
#'   flexible track in each direction, occupied by the data panel.
#'   The data panel must fit the assigned cell on both axes.
#'   These pairs have a small outer margin to accommodate plot labels.
#'   The grid measures again when rendered at a different size. Base formulas and
#'   callbacks run when first drawn, and the recordings are reused on
#'   subsequent draws. Base capture requires 'gridGraphics'.
#'   Rebuild grids created before 0.3.0 from the original inputs. An older
#'   cached Base recording raises `ggforma_legacy_recording` before any
#'   callback is run again. Base recordings belong to their R session.
#'   A panel narrower or shorter than 15 mm triggers a warning.
#'   Measurement uses the corresponding scratch backend for standard PDF,
#'   Cairo PDF, ragg PNG, svglite SVG and native Windows screen output.
#'   Other devices use standard PDF measurements. If a panel fails to draw,
#'   the output can be incomplete. Use [save_forma()] for checked export,
#'   including when nesting a panel grid inside another layout.
#' @seealso [align_forma()], [ggassemble()], [as_forma()]
#' @examples
#' p <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
#' q <- p + theme_forma()
#' ggplus(p, q, nrow = 1, align = "panel", gap = 4)
#' @export
ggplus <- function(..., ncol = NULL, align = c("cell", "panel"), nrow = NULL, gap = NULL) {
  inputs <- composition_inputs(list(...), NULL)
  align <- match.arg(align)
  n <- length(inputs)
  for (dimension in c("ncol", "nrow")) {
    size <- if (dimension == "ncol") ncol else nrow
    if (!is.null(size) && (!is_finite_scalar(size) || is.complex(size) ||
                          size < 1 || size > .Machine$integer.max || size != trunc(size))) {
      stop(dimension, " must be a positive integer.", call. = FALSE)
    }
  }
  if (!is.null(ncol) && !is.null(nrow) && as.double(ncol) * nrow < n) {
    stop("nrow and ncol must provide at least one cell per graphic.", call. = FALSE)
  }
  gap <- composition_gap(gap)
  if (align == "cell" && !any(gap > 0)) {
    return(ggassemble(plots = inputs, ncol = ncol, nrow = nrow))
  }

  if (align == "panel" && is.null(ncol) && is.null(nrow)) ncol <- grDevices::n2mfrow(n)[2L]
  dimensions <- ggplot2::wrap_dims(n, nrow, ncol)
  nrow <- dimensions[1L]
  ncol <- dimensions[2L]
  rows <- as.integer((seq_len(n) - 1L) %/% ncol + 1L)
  columns <- as.integer((seq_len(n) - 1L) %% ncol + 1L)
  # Patchwork uses -1 null units for tracks that can respond to an aspect ratio.
  weight <- if (align == "cell") -1 else 1
  widths <- composition_tracks(ncol, gap[1L], weight)
  heights <- composition_tracks(nrow, gap[2L], weight)
  grid_rows <- if (gap[2L] > 0) 2 * rows - 1 else rows
  grid_columns <- if (gap[1L] > 0) 2 * columns - 1 else columns

  if (align == "cell") {
    if (n < as.double(nrow) * ncol) {
      inputs <- c(inputs, list(patchwork::plot_spacer()))
      grid_rows <- c(grid_rows, length(heights))
      grid_columns <- c(grid_columns, length(widths))
    }
    design <- do.call(c, Map(patchwork::area, grid_rows, grid_columns))
    return(ggassemble(plots = inputs, widths = widths, heights = heights, design = design))
  }

  picture <- grid::gTree(inputs = inputs, groups = list(columns, rows),
                         nrow = nrow, ncol = ncol, gap = gap,
                         layout = grid::grid.layout(length(heights), length(widths),
                                                    widths = widths, heights = heights),
                         rows = grid_rows, columns = grid_columns,
                         state = new.env(parent = emptyenv()),
                         cl = "forma_panel_grid")
  wrap_elements(full = picture)
}

composition_gap <- function(gap) {
  if (is.null(gap)) return(c(0, 0))
  if (!is.numeric(gap) || is.complex(gap) || !is.null(dim(gap)) ||
      !length(gap) %in% c(1L, 2L) || any(!is.finite(gap) | gap < 0)) {
    stop("gap must be one or two finite non-negative numbers in millimetres.", call. = FALSE)
  }
  if (length(gap) == 1L) return(rep(unname(gap), 2L))
  if (!is.null(names(gap))) {
    if (!setequal(names(gap), c("x", "y"))) {
      stop("A named gap pair must contain x and y.", call. = FALSE)
    }
    gap <- gap[c("x", "y")]
  }
  unname(gap)
}

composition_tracks <- function(n, gap, weight) {
  if (gap == 0 || n == 1L) return(grid::unit(rep(weight, n), "null"))
  spacer <- seq_len(2 * n - 1) %% 2 == 0
  grid::unit(ifelse(spacer, gap, weight), ifelse(spacer, "mm", "null"))
}

#' @export
makeContent.forma_panel_grid <- function(x) {
  size <- c(grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE),
            grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE))
  dimensions <- c(x$ncol, x$nrow)
  slot <- (size - (dimensions - 1) * x$gap) / dimensions
  if (any(slot <= 0)) {
    forma_abort("ggforma_insufficient_space",
                "The panel grid needs a larger drawing area or a smaller gap.", available = size)
  }
  device <- alignment_scratch_device()
  insets <- vector("list", length(x$inputs))
  adapted <- alignment_inputs(x$inputs, insets, slot, device, state = x$state)
  if (!is.null(x$tracking)) {
    for (i in seq_along(adapted)) {
      x$tracking[[i]]$info$engine <- adapted[[i]]$engine
    }
  }
  fixed_pair <- x$nrow == 1L && x$ncol == 2L && length(x$inputs) == 2L
  plan <- alignment_parts(adapted, slot, x$groups, device, fixed_pair = fixed_pair)
  if (!is.null(x$tracking)) {
    effective <- slot
    if (!is.null(plan$padding)) effective <- slot - plan$padding * c(1, 2)
    records <- panel_records(adapted, plan, effective, x$groups,
                             fallback = is.null(device) && names(grDevices::dev.cur()) != "pdf")
    for (i in seq_along(records)) {
      x$tracking[[i]]$info <- records[[i]]
      x$tracking[[i]]$available <- effective
    }
  }
  cells <- lapply(seq_along(plan$pictures), function(i) {
    picture <- tracked_picture(plan$pictures[[i]], x$tracking[[i]])
    grid::grobTree(picture, vp = grid::viewport(
      layout.pos.row = x$rows[i], layout.pos.col = x$columns[i],
      clip = if (i %in% plan$clip) "on" else "inherit"
    ))
  })
  canvas <- grid::viewport(layout = x$layout)
  if (!is.null(plan$padding)) {
    canvas <- grid::viewport(
      layout = x$layout,
      width = grid::unit(1, "npc") - grid::unit(2 * plan$padding[1L], "mm"),
      height = grid::unit(1, "npc") - grid::unit(2 * plan$padding[2L], "mm")
    )
  }
  panel_grid <- grid::gTree(children = do.call(grid::gList, cells), vp = canvas)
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
