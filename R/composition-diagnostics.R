# A session belongs only to this call. Reports contain plain values, never
# the tracking environments, the plot or temporary paths.
report_session <- function(details, width, height) {
  if (!is.logical(details) || length(details) != 1L || is.na(details)) {
    stop("details must be TRUE or FALSE.", call. = FALSE)
  }
  if (!details) return(NULL)
  session <- new.env(parent = emptyenv())
  session$requested <- c(width, height)
  session$entries <- list()
  session$messages <- list()
  session
}

report_device <- function(session) {
  if (is.null(session)) return(invisible(NULL))
  info <- forma_device_info()
  size <- grDevices::dev.size("in") * 25.4
  pixels <- grDevices::dev.size("px")
  session$device <- list(output_device = info$device, width_mm = size[1L], height_mm = size[2L],
                         width_px = pixels[1L], height_px = pixels[2L],
                         dpi = forma_device_dpi(), glyphs = info$positioned_glyphs)
}

diagnostic_row <- function(session, condition, severity) {
  # External conditions can have unrelated fields with the same names.
  pair <- function(field) {
    if (inherits(condition, "ggforma_insufficient_space")) {
      x <- condition[[field]]
      if (is.numeric(x) && !is.object(x) && is.null(dim(x)) && length(x) == 2L &&
          all(is.finite(x))) return(as.double(x))
    }
    rep(NA_real_, 2L)
  }
  required <- pair("required")
  available <- pair("available")
  shortage <- pmax(0, required - available)
  index <- NA_integer_
  if (inherits(condition, c("ggforma_error", "ggforma_device_mismatch"))) {
    i <- condition[["index"]]
    if (is.numeric(i) && !is.object(i) && length(i) == 1L && is.finite(i)) index <- i
  }
  hits <- which(vapply(session$entries, function(entry) {
    entry$status %in% c("drawing", "failed") &&
      (is.na(index) || isTRUE(index == entry$info$index))
  }, logical(1)))
  occurrence <- if (length(hits) == 1L) paste0("o", hits) else NA_character_
  session$messages[[length(session$messages) + 1L]] <- list(
    severity = severity, type = class(condition)[1L], index = index, occurrence_id = occurrence,
    message = paste(conditionMessage(condition), collapse = "\n"),
    required_width_mm = required[1L], required_height_mm = required[2L],
    available_width_mm = available[1L], available_height_mm = available[2L],
    width_shortage_mm = shortage[1L], height_shortage_mm = shortage[2L]
  )
}

layout_report <- function(session, success, filename = NULL) {
  records <- lapply(session$entries, function(entry) {
    info <- entry$info
    info$status <- entry$status
    info$parent <- entry$parent
    info
  })
  layout <- layout_table(records, "rendered")
  if (success && any(layout$status != "rendered")) {
    forma_abort("ggforma_incomplete_output", "Some managed panels did not finish drawing.")
  }
  device <- session$device
  if (is.null(device)) device <- list(output_device = NA_character_, dpi = NA_real_)
  devices <- data.frame(occurrence_id = layout$occurrence_id,
                        measured_on = record_column(records, "device"),
                        measured_dpi = record_column(records, "dpi", NA_real_),
                        fallback = record_column(records, "fallback", NA),
                        output_device = rep(device$output_device, length.out = length(records)),
                        output_dpi = rep(device$dpi, length.out = length(records)))
  residuals <- record_column(records, "residual_mm", NA_real_)
  solver <- data.frame(occurrence_id = layout$occurrence_id,
                       iterations = record_column(records, "iterations", NA_integer_),
                       residual_mm = residuals,
                       converged = record_column(records, "converged", NA),
                       constraint = record_column(records, "constraint"))
  messages <- session$messages
  diagnostics <- data.frame(severity = record_column(messages, "severity"),
                            type = record_column(messages, "type"),
                            occurrence_id = record_column(messages, "occurrence_id"),
                            source_index = record_column(messages, "index", NA_real_),
                            message = record_column(messages, "message"))
  for (field in c("required_width_mm", "required_height_mm", "available_width_mm",
                  "available_height_mm", "width_shortage_mm", "height_shortage_mm")) {
    diagnostics[[field]] <- record_column(messages, field, NA_real_)
  }
  summary <- list(success = success, requested_mm = session$requested, device = session$device,
                  managed_panels = nrow(layout), rendered_panels = sum(layout$status == "rendered"),
                  max_residual_mm = if (any(is.finite(residuals))) max(residuals, na.rm = TRUE) else NA_real_,
                  warnings = sum(diagnostics$severity == "warning"), filename = filename)
  structure(list(summary = summary, layout = layout, devices = devices, solver = solver,
                 diagnostics = diagnostics), class = "forma_layout_report")
}

with_layout_report <- function(session, expr) {
  # Ordinary callers can continue handling the original device conditions.
  if (is.null(session)) return(invisible(expr))
  tryCatch({
    result <- withCallingHandlers(expr, warning = function(w) {
      diagnostic_row(session, w, "warning")
    })
    invisible(result)
  }, error = function(e) {
    # Never let a secondary failure while reporting hide the original error.
    reported <- tryCatch({
      diagnostic_row(session, e, "error")
      failure <- e
      if (!inherits(e, "ggforma_error")) {
        if (!is.list(e) || isS4(e)) failure <- errorCondition(conditionMessage(e), parent = e)
        if (is.null(failure[["parent"]])) failure$parent <- e
        class(failure) <- unique(c("ggforma_export_failed", "ggforma_error", class(e)))
      }
      failure$report <- layout_report(session, FALSE)
      failure
    }, error = function(report_error) e)
    stop(reported)
  })
}

#' @export
print.forma_layout_report <- function(x, ...) {
  s <- x$summary
  cat("ggforma layout report\n")
  if (length(s$device)) {
    cat(sprintf("Output: %.2f x %.2f mm (%s)\n", s$device$width_mm,
                s$device$height_mm, s$device$output_device))
  }
  cat(sprintf("Managed panels drawn: %d of %d\n", s$rendered_panels, s$managed_panels))
  if (is.finite(s$max_residual_mm)) {
    cat(sprintf("Maximum solver residual: %.4f mm\n", s$max_residual_mm))
  }
  cat("Status:", if (s$success) "passed" else "failed", "\n")
  if (nrow(x$diagnostics)) cat(paste0("- ", x$diagnostics$message, "\n"), sep = "")
  invisible(x)
}
