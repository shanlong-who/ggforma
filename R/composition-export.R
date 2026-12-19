# Some printers catch errors from grid.draw(). Signal the diagnostic before
# they unwind the stack, including errors in children of a panel grid.
panel_draw_failure <- function(e, x) {
  mark_failed_panel(x, e)
  warning(warningCondition(
    paste0("Output may be incomplete. ", conditionMessage(e),
           " Use save_forma() for checked export."),
    class = "ggforma_incomplete_output", parent = e, call = NULL
  ))
}

#' @importFrom grid grid.draw
#' @export
grid.draw.forma_panel_slot <- function(x, recording = TRUE) {
  withCallingHandlers(NextMethod(), error = function(e) panel_draw_failure(e, x))
}

#' @export
grid.draw.forma_panel_grid <- function(x, recording = TRUE) {
  withCallingHandlers(NextMethod(), error = function(e) panel_draw_failure(e, x))
}

#' Check or save a figure at its final size
#'
#' Draw a composition on the target device. Use `check_forma()` to try a
#' layout without keeping a file. `save_forma()` performs its own checked
#' draw, so a separate check is optional.
#'
#' @param filename A single output path in an existing directory.
#' @param plot A patchwork, a wrapped element, a ggplot or a Grid grob.
#' @param width,height Positive output dimensions in millimetres.
#' @param device A function accepting named `file`, `width` and `height`
#'   arguments in inches, as in [align_forma()]. Open exactly one file
#'   device and leave it active. By default, checks use standard PDF and
#'   saves select standard PDF, svglite SVG or ragg PNG from the extension.
#'   Use the same opener and settings as for alignment.
#' @param dpi Resolution for the default PNG opener. Custom openers control
#'   their own resolution.
#' @param overwrite Allow replacement of an existing file after a successful
#'   render. If the file system cannot rename over it, the save fails.
#' @param details If true, collect the geometry of managed panels during this
#'   draw. No second draw is required.
#' @return Invisibly, `TRUE` for a successful check or the supplied filename
#'   for a successful save. With `details = TRUE`, both return a
#'   `forma_layout_report` containing `summary`, `layout`, `devices`, `solver`
#'   and `diagnostics`. See [forma_layout()] for coordinate conventions.
#'   A failed render still signals an error. Its `report` field includes
#'   any completed measurements and the reason for failure.
#' @details Fixed slots must fit their actual cells, including in nested
#'   layouts. A printer can catch drawing errors and leave an empty or
#'   partial page. These functions build the figure on the open device and
#'   draw its grob directly. A save renders once to a temporary file in the
#'   destination directory. Only a non-empty file from a successful draw
#'   and device close is moved into place.
#'
#'   Errors, device close warnings and patchwork's "Dropping plots"
#'   warning stop the check or save. Ordinary warnings such as small
#'   panels and device changes remain warnings. Inspect the final figure
#'   for clipping, font coverage and content omitted without an error.
#'   Custom openers and plot callbacks must leave other devices untouched.
#'   Errors from a custom opener retain their classes so an existing handler
#'   can recover. Detailed reports use dimensions only from ggforma's own
#'   conditions. A failure before the device opens has no measured page.
#'   The device table keeps its usual columns even when it has zero rows.
#' @seealso [align_forma()], [ggplus()], [forma_device_info()]
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' figure <- ggplus(p, p, nrow = 1, align = "panel")
#' check_forma(figure, width = 180, height = 90)
#' save_forma(tempfile(fileext = ".pdf"), figure, width = 180, height = 90)
#' @export
save_forma <- function(filename, plot, width, height, device = NULL,
                       dpi = 300, overwrite = FALSE, details = FALSE) {
  session <- report_session(details, width, height)
  with_layout_report(session, save_figure_file(filename, plot, width, height, device,
                                               dpi, overwrite, session))
}

save_figure_file <- function(filename, plot, width, height, device, dpi, overwrite, session) {
  if (!is_scalar_string(filename) || !nzchar(filename) ||
      !dir.exists(dirname(filename)) || dir.exists(filename)) {
    stop("Supply a file path in an existing directory.", call. = FALSE)
  }
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    stop("overwrite must be TRUE or FALSE.", call. = FALSE)
  }
  destination <- file.path(normalizePath(dirname(filename), mustWork = TRUE), basename(filename))
  check_destination <- function() {
    if (!overwrite && file.exists(destination)) {
      stop("File already exists. Choose another name or set overwrite = TRUE.", call. = FALSE)
    }
  }
  check_destination()
  extension <- tolower(tools::file_ext(filename))
  if (is.null(device)) device <- export_device(extension, dpi)
  suffix <- if (nzchar(extension)) paste0(".", extension) else ""
  path <- tempfile(".ggforma-", tmpdir = dirname(destination), fileext = suffix)
  on.exit(unlink(path, expand = FALSE))
  render_composition(plot, width, height, device, path, session)
  # Finish all fallible reporting before changing an existing destination.
  result <- if (is.null(session)) filename else layout_report(session, TRUE, filename)
  check_destination()
  if (!file.rename(path, destination)) {
    stop("Could not move the completed figure into place.", call. = FALSE)
  }
  result
}

#' @rdname save_forma
#' @export
check_forma <- function(plot, width, height, device = grDevices::pdf, details = FALSE) {
  session <- report_session(details, width, height)
  path <- tempfile("ggforma-check-")
  on.exit(unlink(path, expand = FALSE))
  with_layout_report(session, {
    render_composition(plot, width, height, device, path, session)
    if (is.null(session)) TRUE else layout_report(session, TRUE)
  })
}

export_device <- function(extension, dpi) {
  switch(extension,
    pdf = grDevices::pdf,
    svg = {
      if (!requireNamespace("svglite", quietly = TRUE)) {
        stop("SVG output requires svglite or a custom device.", call. = FALSE)
      }
      svglite::svglite
    },
    png = {
      if (!is_finite_scalar(dpi) || is.complex(dpi) || dpi <= 0) {
        stop("dpi must be a positive number.", call. = FALSE)
      }
      if (!requireNamespace("ragg", quietly = TRUE)) {
        stop("PNG output requires ragg or a custom device.", call. = FALSE)
      }
      function(file, width, height) {
        ragg::agg_png(file, width = width, height = height, units = "in", res = dpi)
      }
    },
    stop("Use a .pdf, .svg or .png filename or supply a device function.", call. = FALSE)
  )
}

render_composition <- function(plot, width, height, device, path, session) {
  if (!is_finite_scalar(width) || is.complex(width) || width <= 0 ||
      !is_finite_scalar(height) || is.complex(height) || height <= 0) {
    stop("width and height must be positive numbers in millimetres.", call. = FALSE)
  }
  if (!is.function(device)) stop("Supply a device function.", call. = FALSE)
  if (!inherits(plot, c("ggplot", "patchwork", "patch")) && !grid::is.grob(plot)) {
    forma_abort("ggforma_unsupported_graphic", "Supply a patchwork, wrapped element, ggplot or Grid grob.")
  }

  previous <- grDevices::dev.cur()
  devices <- grDevices::dev.list()
  opened <- function() setdiff(grDevices::dev.list(), devices)
  on.exit({
    # A failed Grid draw can leave the device locked. Keep the original error.
    for (id in rev(opened())) suppressWarnings(grDevices::dev.off(id))
    if (previous %in% grDevices::dev.list()) grDevices::dev.set(previous)
  })
  device(file = path, width = width / 25.4, height = height / 25.4)
  target <- grDevices::dev.cur()
  if (length(opened()) != 1L || !target %in% opened()) {
    stop("Open exactly one file device and leave it active.", call. = FALSE)
  }
  report_device(session)
  failure <- NULL
  withCallingHandlers({
    grid::grid.newpage()
    picture <- if (inherits(plot, c("patchwork", "patch"))) {
      adapter <- composition_adapter(plot)
      adapter_render(adapter, c(width, height), list())$picture
    } else if (inherits(plot, "ggplot")) {
      ggplot2::ggplotGrob(plot)
    } else plot
    if (!is.null(session)) picture <- track_composition(picture, session)
    grid::grid.draw(picture)
  }, warning = function(w) {
    if (inherits(w, "ggforma_incomplete_output")) {
      failure <<- w$parent
      invokeRestart("muffleWarning")
    }
    # patchwork 1.3.2 signals this loss with an unclassed warning.
    if (any(grepl("Dropping plots", conditionMessage(w), fixed = TRUE))) {
      stop(conditionMessage(w), call. = FALSE)
    }
  })
  if (!is.null(failure)) stop(failure)
  if (!identical(grDevices::dev.cur(), target) || length(opened()) != 1L) {
    stop("The drawing changed the output device.", call. = FALSE)
  }
  # File devices can report a failed write only when flushing the last page.
  tryCatch(close_export_device(target), warning = function(w) {
    stop("Could not finish writing the figure. ", conditionMessage(w), call. = FALSE)
  })
  if (!isTRUE(file.size(path) > 0) || dir.exists(path)) {
    stop("The graphics device produced no output file.", call. = FALSE)
  }
  invisible(NULL)
}

close_export_device <- function(id) grDevices::dev.off(id)
