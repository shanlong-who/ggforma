#' Inspect the active R graphics device
#'
#' Call this while the target device is active. With no device open, the
#' capability is unknown. The query leaves the current device unchanged.
#' The capability comes from `grDevices::dev.capabilities("glyphs")`.
#' Font coverage, font embedding and text search require additional checks.
#' Standalone plotmath and statistical geometry use separate device facilities.
#'
#' @return A one-row data frame with the device name, device number, active
#'   state, positioned-glyph capability (TRUE, FALSE or NA) and advice.
#' @seealso [font_check()], [markup_grob()].
#' @examples
#' forma_device_info()
#' @export
forma_device_info <- function() {
  current <- grDevices::dev.cur()
  device <- names(current)
  number <- as.integer(current)
  active <- number != 1L
  glyphs <- if (active) grDevices::dev.capabilities("glyphs")$glyphs else NA
  if (!length(glyphs)) glyphs <- NA
  advice <- if (!active) {
    "Open the target device, then run forma_device_info() again."
  } else if (isTRUE(glyphs) && identical(device, "pdf")) {
    paste("Base PDF reports glyph support and can reference unembedded fonts.",
          "For a portable shaped label, use grDevices::cairo_pdf() and inspect the exported PDF.")
  } else if (isTRUE(glyphs)) {
    "The device reports positioned glyph support. Use font_check() to inspect font coverage."
  } else {
    detail <- if (is.na(glyphs)) "has unknown positioned glyph support" else "cannot draw positioned glyphs"
    ide <- if (identical(device, "RStudioGD")) {
      " In RStudio choose the AGG graphics backend in Global Options, then open a new graphics device."
    } else ""
    paste0("The ", device, " device ", detail, ".", ide,
           " For file output use ragg::agg_png(), grDevices::cairo_pdf() or grDevices::svg().")
  }
  data.frame(device = device, number = number, active = active,
             positioned_glyphs = glyphs, advice = advice, stringsAsFactors = FALSE)
}
