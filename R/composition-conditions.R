forma_abort <- function(type, ..., index = NULL, required = NULL, available = NULL, metrics = NULL) {
  stop(errorCondition(paste0(...), class = c(type, "ggforma_error"),
                      index = index, required = required, available = available,
                      metrics = metrics, call = NULL))
}

alignment_context <- function(i, expr) {
  tryCatch(expr, error = function(e) {
    if (!inherits(e, "ggforma_error")) {
      e <- errorCondition(conditionMessage(e), parent = e, call = NULL,
                          class = c("ggforma_alignment_failed", "ggforma_error"))
    }
    e$message <- paste0("Graphic ", i, ": ", conditionMessage(e))
    e$index <- i
    stop(e)
  })
}

forma_device_dpi <- function() {
  if (!names(grDevices::dev.cur()) %in% c("agg_png", "png", "jpeg", "tiff", "bmp", "windows")) {
    return(NA_real_)
  }
  unname(round(grDevices::dev.size("px")[1L] / grDevices::dev.size("in")[1L]))
}

check_measurement_device <- function(x) {
  current <- names(grDevices::dev.cur())
  dpi <- forma_device_dpi()
  old <- x$info$dpi
  changed <- isTRUE(is.finite(old) & is.finite(dpi) & old != dpi)
  if (!is.null(x$measured_on) && (!identical(current, x$measured_on) || changed)) {
    message <- paste0("Graphic ", x$index, " was measured on ", x$measured_on,
                      if (changed) paste0(" (", old, " dpi)"),
                      " and is being drawn on ", current,
                      if (changed) paste0(" (", dpi, " dpi)"),
                      ". Re-run align_forma() with the output device for accurate alignment.")
    warning(warningCondition(message, class = "ggforma_device_mismatch", index = x$index,
                             call = NULL))
  }
}
