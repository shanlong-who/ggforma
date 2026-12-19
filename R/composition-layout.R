# A record is a value object. Never retain an adapter, a callback or a device.
panel_records <- function(adapted, plan, slot, groups = NULL, fallback = FALSE) {
  lapply(seq_along(adapted), function(i) {
    c(list(index = i, engine = adapted[[i]]$engine, source = adapted[[i]]$source,
           name = if (is.null(names(adapted))) NA_character_ else names(adapted)[i],
           row = if (is.null(groups)) NA_integer_ else groups[[2L]][i],
           col = if (is.null(groups)) NA_integer_ else groups[[1L]][i],
           slot = unname(slot), original = unname(plan$before[i, ]),
           planned = unname(plan$after[i, ]), fallback = fallback),
      plan$metrics[[i]])
  })
}

#' Inspect the geometry of managed data panels
#'
#' Read the measurements from a fixed alignment plan or one checked draw.
#' This function does not open a device or redraw the figure.
#'
#' @param x A result from [align_forma()] or a detailed report from
#'   [check_forma()] or [save_forma()].
#' @param stage For a plan use `"original"` or `"planned"` (the default).
#'   For a report the only stage is `"rendered"` (the default).
#' @return A data frame with one row per managed panel occurrence. All
#'   lengths are in millimetres from the lower left of the slot (plans)
#'   or page (reports). Use `occurrence_id` within a report. The graphic
#'   index identifies an input within its own group. Names are labels and
#'   can repeat. Unavailable coordinates are missing.
#' @details Only fixed alignment slots and adaptive panel grids managed by
#'   ggforma contribute rows. Native plots outside them may draw successfully
#'   with no rows. A report records the panel viewport where available or
#'   projects the measured or manual edges from the actual slot on the page.
#'   These are physical layout coordinates, not independent file readback.
#'   A failed draw can have rendered, failed and unmeasured rows.
#'   A rotated placement reports the axis-aligned bounding box of its
#'   four corners on the page. Clipping and visibility are separate.
#'   Static managed children of a ggplot are included. Children created
#'   dynamically by other drawing code can be outside this report.
#'   Recreate older plans to include their metadata. A pre-0.3.0 fixed
#'   slot without metadata draws with a warning during a detailed check.
#'
#'   The `measurement_source` is `measured` or `manual` in a plan.
#'   In a report, `viewport` uses the output table's panel viewport,
#'   `projected` places captured edges in the actual slot and `manual`
#'   uses supplied insets. `parent_id` is a local path, not a key across
#'   devices or changes in the composition.
#'
#'   Join a report's `solver` and `devices` tables by `occurrence_id`.
#'   The residual is the maximum discrepancy from the target edges along
#'   constrained dimensions, measured before export. Iterations count size
#'   adjustments. Analytical fixed-aspect fits have no iterative residual
#'   or convergence flag. A missing DPI means that it was unavailable or
#'   not applicable. Device names cannot identify every font setting.
#' @examples
#' p <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
#' plan <- align_forma(p, p, slot = c(90, 65), axis = "y")
#' forma_layout(plan, "original")
#' forma_layout(plan)
#' figure <- plan$plots[[1]] | plan$plots[[2]]
#' report <- check_forma(figure, 210, 90, details = TRUE)
#' forma_layout(report)
#' @export
forma_layout <- function(x, stage = NULL) {
  report <- inherits(x, "forma_layout_report")
  choices <- if (report) "rendered" else c("planned", "original")
  if (is.null(stage)) stage <- choices[1L]
  if (!is_scalar_string(stage) || !stage %in% choices) {
    stop("Available layout stages: ", paste(choices, collapse = ", "), ".", call. = FALSE)
  }
  if (report) return(x$layout)
  records <- attr(x, "forma_records", exact = TRUE)
  if (!length(records)) {
    stop("Supply an align_forma() plan or a detailed check_forma() or save_forma() report.",
         call. = FALSE)
  }
  layout_table(records, stage)
}

# Use typed vectors so zero-row reports and partially drawn layouts share a schema.
record_column <- function(records, name, missing = NA_character_) {
  unname(vapply(records, function(item) {
    value <- item[[name]]
    if (is.null(value)) missing else value
  }, missing))
}

layout_table <- function(records, stage) {
  n <- length(records)
  rendered <- stage == "rendered"
  coords <- t(vapply(records, function(item) {
    edges <- item[[stage]]
    if (is.null(edges)) rep(NA_real_, 4L) else edges
  }, numeric(4)))
  index <- record_column(records, "index", NA_integer_)
  data.frame(
    graphic_id = sprintf("g%d", index), source_index = index,
    input_name = record_column(records, "name"),
    occurrence_id = sprintf("o%d", seq_len(n)), panel_id = rep("p1", n),
    parent_id = if (rendered) record_column(records, "parent") else rep("plan", n),
    engine = record_column(records, "engine"), stage = rep(stage, n),
    role = rep("panel", n), row = record_column(records, "row", NA_integer_),
    col = record_column(records, "col", NA_integer_),
    left_mm = coords[, 1L], right_mm = coords[, 2L],
    bottom_mm = coords[, 3L], top_mm = coords[, 4L],
    width_mm = coords[, 2L] - coords[, 1L], height_mm = coords[, 4L] - coords[, 3L],
    coordinate_space = rep(if (rendered) "page" else "slot", n),
    measurement_source = record_column(records, "source"),
    status = if (rendered) record_column(records, "status") else rep(stage, n),
    row.names = NULL
  )
}
