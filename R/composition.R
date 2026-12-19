#' Adapt a graphic for composition
#'
#' Convert Base R and Lattice drawings and Grid objects into native patchwork
#' elements. Existing ggplot and patchwork objects pass through directly.
#' Combine the result with patchwork's `+`, `|`, and `/` operators or
#' [ggassemble()].
#'
#' @param x A ggplot, patchwork, Grid grob or gtable, Lattice trellis, same-session
#'   Base `recordedplot`, one-sided Base drawing formula, or function called
#'   with zero arguments that draws on the current device.
#' @param width,height Positive capture dimensions in inches for Base and
#'   Lattice. Choose values close to the child's intended output size when
#'   labels or margins depend on the drawing dimensions.
#' @param clip Should patchwork clip the wrapped graphic to its allocated area?
#'   Has no effect on native ggplot or patchwork inputs.
#' @return The original ggplot or patchwork, or a patchwork wrapped element.
#' @details Formula and function callbacks run once, at conversion time.
#'   They should draw one page using Base graphics on the supplied device.
#'   Keep device management outside the callback. A Base multi-panel page
#'   may be captured as one element. For a recording, use [grDevices::recordPlot()]
#'   from a device with display-list recording enabled in the same R session.
#'   Base capture requires the optional 'gridGraphics' package.
#'
#'   Capture runs on a temporary in-memory PDF device. Wrapped graphics keep
#'   their own axes, styling and guides. Patchwork can style the wrapper and
#'   arrange its outer area. Theme propagation, guide collection and axis
#'   collection can use the structure of native ggplots. Manual styling of
#'   the original Base or Lattice plot belongs before capture.
#' @seealso [ggassemble()], [align_forma()], [patchwork::wrap_elements()]
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' g <- as_forma(grid::textGrob("Fuel economy and vehicle weight"))
#' g / p
#'
#' if (requireNamespace("gridGraphics", quietly = TRUE)) {
#'   as_forma(~ graphics::hist(mtcars$mpg)) | p
#' }
#' @importFrom patchwork wrap_elements wrap_plots
#' @export
as_forma <- function(x, width = 5, height = 4, clip = TRUE) {
  if (inherits(x, c("ggplot", "patchwork"))) return(x)
  if (!is.logical(clip) || length(clip) != 1L || is.na(clip)) {
    stop("clip must be TRUE or FALSE.", call. = FALSE)
  }
  if (grid::is.grob(x)) return(wrap_elements(full = x, clip = clip))

  trellis <- inherits(x, "trellis")
  base <- inherits(x, c("formula", "recordedplot")) || is.function(x)
  if (!trellis && !base) {
    stop("Unsupported graphic. Supply a ggplot, patchwork, Grid grob, trellis, or Base drawing.",
         call. = FALSE)
  }
  if (!is_finite_scalar(width) || !is_finite_scalar(height) || width <= 0 || height <= 0) {
    stop("width and height must be positive finite numbers in inches.", call. = FALSE)
  }
  if (base && !requireNamespace("gridGraphics", quietly = TRUE)) {
    stop("Install the 'gridGraphics' package to convert Base graphics.", call. = FALSE)
  }
  if (trellis) {
    if (!requireNamespace("lattice", quietly = TRUE)) {
      stop("Install the 'lattice' package to convert a trellis object.", call. = FALSE)
    }
    grob <- composition_device(width, height, function(device) {
      print(x, newpage = FALSE, panel.error = NULL)
      grid::grid.grab(warn = 2)
    })
  } else {
    grob <- composition_device(width, height, function(device) {
      record <- composition_base_record(x, device)
      composition_echo(record)
      grid::grid.grab(warn = 2)
    })
  }
  if (is.null(grob)) {
    stop("The drawing did not produce a supported graphic on the capture device.", call. = FALSE)
  }
  wrap_elements(full = grob, clip = clip)
}

composition_device <- function(width, height, draw, open = NULL) {
  previous <- grDevices::dev.cur()
  devices <- grDevices::dev.list()
  file <- if (!is.null(open)) tempfile("ggforma-panel-")
  completed <- FALSE
  on.exit({
    for (device in rev(setdiff(grDevices::dev.list(), devices))) {
      # Grid can leave a device locked when drawing aborts. A cleanup
      # warning must not replace the primary error under warn = 2.
      if (completed) grDevices::dev.off(device)
      else tryCatch(suppressWarnings(grDevices::dev.off(device)), error = function(e) NULL)
    }
    if (previous %in% grDevices::dev.list()) grDevices::dev.set(previous)
    if (!is.null(file)) unlink(file)
  })
  if (is.null(open)) {
    grDevices::pdf(file = NULL, width = width, height = height)
  } else {
    open(file = file, width = width, height = height)
  }
  device <- grDevices::dev.cur()
  opened <- setdiff(grDevices::dev.list(), devices)
  if (length(opened) != 1L || !device %in% opened) {
    stop("The capture device function must open a graphics device and leave it active.", call. = FALSE)
  }
  result <- draw(device)
  completed <- TRUE
  result
}

composition_echo <- function(record, newpage = TRUE) {
  replay_device <- NULL
  caller <- grDevices::dev.cur()
  open_replay <- function(width, height) {
    grDevices::pdf(file = NULL, width = width, height = height)
    replay_device <<- grDevices::dev.cur()
  }
  on.exit({
    if (!is.null(replay_device) && replay_device %in% grDevices::dev.list()) {
      grDevices::dev.off(replay_device)
    }
    if (caller %in% grDevices::dev.list()) grDevices::dev.set(caller)
  })
  gridGraphics::grid.echo(record, newpage = newpage, device = open_replay)
}

composition_base_record <- function(x, device, compact = FALSE) {
  if (inherits(x, "recordedplot")) return(x)
  if (inherits(x, "formula") && length(x) != 2L) {
    stop("Use a one-sided Base drawing formula such as ~plot(x, y).", call. = FALSE)
  }
  grDevices::dev.control(displaylist = "enable")
  if (compact) {
    graphics::par(mar = c(3.2, 3.6, 2, 0.8), mgp = c(2, 0.6, 0))
  }
  if (inherits(x, "formula")) eval(x[[2L]], envir = environment(x)) else x()
  if (grDevices::dev.cur() != device) {
    stop("The Base callback changed the capture device. Keep device management outside it.",
         call. = FALSE)
  }
  grDevices::recordPlot()
}

#' Assemble graphics in a patchwork layout
#'
#' Accept mixed inputs supported by [as_forma()] and lay out the resulting
#' graphics with [patchwork::wrap_plots()]. The layout arranges outer cells.
#' Data panel alignment within wrapped graphics depends on the original
#' plots' margins.
#'
#' @param ... Graphics to adapt or a single unnamed list of graphics. Names
#'   can identify corresponding areas in a patchwork design string.
#' @param plots Optional list of graphics. Supply either `plots` or
#'   individual graphics in `...`.
#' @param ncol,nrow Number of columns and rows.
#' @param byrow Fill cells by row when true and by column when false.
#' @param widths,heights Relative column widths and row heights.
#' @param design A patchwork design string or a vector of [patchwork::area()]s.
#' @return A patchwork that can receive `plot_layout()`, `plot_annotation()`,
#'   theme changes and other native patchwork operations.
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' ggassemble(A = grid::textGrob("Fuel economy"), B = p, design = "A\nB") +
#'   patchwork::plot_annotation(tag_levels = "A")
#' @seealso [as_forma()], [align_forma()], [patchwork::wrap_plots()]
#' @export
ggassemble <- function(..., plots = NULL, ncol = NULL, nrow = NULL,
                       byrow = NULL, widths = NULL, heights = NULL, design = NULL) {
  children <- lapply(composition_inputs(list(...), plots), as_forma)
  wrap_plots(children, ncol = ncol, nrow = nrow, byrow = byrow,
             widths = widths, heights = heights, design = design)
}

composition_inputs <- function(inputs, plots) {
  if (!is.null(plots)) {
    if (length(inputs)) stop("Supply graphics through either ... or plots.", call. = FALSE)
    inputs <- plots
  } else if (length(inputs) == 1L && is.null(names(inputs)) &&
             is.list(inputs[[1L]]) && !is.object(inputs[[1L]])) {
    inputs <- inputs[[1L]]
  }
  if (!is.list(inputs) || is.object(inputs) || !length(inputs)) {
    stop("Supply at least one graphic using ... or a list in plots.", call. = FALSE)
  }
  inputs
}
