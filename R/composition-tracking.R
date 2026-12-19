# A composition has multiple potential occurrences. Preserve patchwork's
# allocation and measure the managed children only during actual placement.
composition_adapter <- function(plot) {
  structure(list(plot = plot, engine = "composition", source = "placement"),
            class = c("forma_adapter_composition", "forma_adapter"))
}

#' @export
adapter_capabilities.forma_adapter_composition <- function(x) {
  capabilities <- NextMethod()
  capabilities$multiple_panels <- TRUE
  capabilities
}

#' @export
adapter_measure.forma_adapter_composition <- function(x, size, context) {
  forma_abort("ggforma_unsupported_graphic",
              "Check the assembled composition at its output size or align its original inputs.")
}

#' @export
adapter_render.forma_adapter_composition <- function(x, size, context) {
  picture <- if (inherits(x$plot, "patchwork")) {
    patchwork::patchworkGrob(x$plot)
  } else {
    patchwork::patchGrob(x$plot)
  }
  list(picture = picture)
}

# Instrument a local copy of the assembled Grid tree. Each placement receives
# independent state even when the same wrapped plot occurs more than once.
track_composition <- function(picture, session) {
  visit <- function(x, parent) {
    if (inherits(x, c("forma_panel_grid", "forma_panel_slot"))) {
      fixed <- inherits(x, "forma_panel_slot")
      # Older serialized fixed slots have no geometry metadata.
      if (fixed && is.null(x$info)) {
        warning(warningCondition(
          "Rebuild this pre-0.3.0 fixed slot to include it in the layout report.",
          class = "ggforma_untracked_slot", call = NULL
        ))
        return(x)
      }
      if (!fixed) x$groups <- lapply(x$groups, as.integer)
      indices <- if (fixed) x$index else seq_along(x$inputs)
      x$tracking <- lapply(indices, function(i) {
        entry <- new.env(parent = emptyenv())
        entry$parent <- parent
        entry$status <- "unmeasured"
        if (fixed) {
          entry$info <- x$info
        } else {
          entry$info <- list(index = i, row = x$groups[[2L]][i], col = x$groups[[1L]][i],
                             name = names(x$inputs)[i])
        }
        session$entries[[length(session$entries) + 1L]] <- entry
        entry
      })
      return(x)
    }
    # Preserve gList ordering and classes. Native plots do not acquire probes.
    if (inherits(x, "gtable")) {
      for (i in seq_along(x$grobs)) {
        x$grobs[[i]] <- visit(x$grobs[[i]], paste0(parent, "/", i))
      }
    } else if (inherits(x, "gTree")) {
      for (i in seq_along(x$children)) {
        x$children[[i]] <- visit(x$children[[i]], paste0(parent, "/", i))
      }
    }
    x
  }
  visit(picture, "page")
}

# Use the actual panel viewport of a table. Captured drawings and manual
# grobs retain the measured slot-relative edges, placed on the output page.
tracked_picture <- function(picture, entry) {
  if (is.null(entry)) return(picture)
  table <- picture$children[[1L]]
  if (entry$info$engine %in% c("ggplot2", "gtable") && inherits(table, "gtable")) {
    panel <- table$layout[grepl("^panel($|-)", table$layout$name), ]
    if (nrow(panel) == 1L) {
      probe <- grid::grob(measurement = entry, cl = "forma_panel_probe")
      picture$children[[1L]] <- gtable::gtable_add_grob(
        table, probe, t = panel$t, b = panel$b, l = panel$l, r = panel$r,
        name = "forma-output-probe"
      )
    }
  }
  marker <- function(start) grid::grob(entry = entry, start = start, cl = "forma_layout_marker")
  grid::grobTree(marker(TRUE), picture, marker(FALSE))
}

# A rotated parent can exchange or reverse either axis. The enclosing
# rectangle in page coordinates needs all four transformed corners.
page_bounds <- function(x, y, units) {
  corners <- grid::deviceLoc(grid::unit(x[c(1L, 2L, 2L, 1L)], units),
                             grid::unit(y[c(1L, 1L, 2L, 2L)], units),
                             valueOnly = TRUE)
  c(range(corners$x), range(corners$y)) * 25.4
}

#' @export
drawDetails.forma_layout_marker <- function(x, recording) {
  entry <- x$entry
  if (x$start) {
    entry$status <- "drawing"
    return(invisible(NULL))
  }
  if (!is.null(entry$edges)) {
    entry$info$source <- "viewport"
    entry$info$rendered <- unname(entry$edges)
  } else {
    edges <- entry$info$planned
    entry$info$rendered <- page_bounds(edges[1:2], edges[3:4], "mm")
    entry$info$source <- if (entry$info$source == "manual") "manual" else "projected"
  }
  entry$status <- "rendered"
  invisible(NULL)
}

mark_failed_panel <- function(x, error) {
  entries <- x$tracking
  if (!length(entries)) return(invisible(NULL))
  drawing <- vapply(entries, function(entry) entry$status == "drawing", logical(1))
  index <- if (inherits(error, "ggforma_error")) error[["index"]]
  metrics <- if (inherits(error, "ggforma_error")) error[["metrics"]]
  for (entry in entries) {
    if (entry$status == "drawing" ||
        (!any(drawing) && entry$status == "unmeasured" &&
         (is.null(index) || isTRUE(entry$info$index == index)))) {
      entry$status <- "failed"
      if (length(metrics)) {
        entry$info[names(metrics)] <- metrics
      }
    }
  }
  invisible(NULL)
}
