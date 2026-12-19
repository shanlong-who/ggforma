# Private panel adapters leave the input object and its dispatch classes alone.
# Preparation may record a callback. Measurements always use a fresh canvas.
forma_adapter <- function(plot, insets = NULL) {
  adapter <- function(engine, family = NULL, source = "measured") {
    structure(list(engine = engine, source = source, plot = plot, insets = insets),
              class = c(paste0("forma_adapter_", engine), family, "forma_adapter"))
  }
  if (!is.null(insets)) {
    if (!grid::is.grob(plot) || !is.numeric(insets) || is.complex(insets) ||
        length(insets) != 4L || any(!is.finite(insets) | insets < 0)) {
      forma_abort("ggforma_unsupported_graphic",
                  "Manual insets require a Grid grob and four non-negative mm values.")
    }
    # Keep the linear order used for four-value matrix insets in 0.2.3.
    insets <- as.vector(insets)
    return(adapter("grid", source = "manual"))
  }
  if (inherits(plot, c("patchwork", "wrapped_patch"))) {
    forma_abort("ggforma_unsupported_graphic",
                "Supply the original graphic before wrapping or combining it.")
  }
  if (inherits(plot, "ggplot")) return(adapter("ggplot2", "forma_adapter_table"))
  if (inherits(plot, "gtable")) return(adapter("gtable", "forma_adapter_table"))
  if (inherits(plot, "trellis")) return(adapter("lattice", "forma_adapter_replay"))
  if (inherits(plot, c("formula", "recordedplot")) || is.function(plot)) {
    return(adapter("base", "forma_adapter_replay"))
  }
  type <- if (grid::is.grob(plot)) "ggforma_panel_missing" else "ggforma_unsupported_graphic"
  forma_abort(type, "No panel recognized. Supply manual insets for a Grid grob or use cell layout.")
}

adapter_capabilities <- function(x) UseMethod("adapter_capabilities")
adapter_prepare <- function(x, context) UseMethod("adapter_prepare")
adapter_measure <- function(x, size, context) UseMethod("adapter_measure")
adapter_render <- function(x, size, context) UseMethod("adapter_render")

#' @export
adapter_capabilities.forma_adapter <- function(x) {
  list(engine = x$engine, panel_measurement = x$source, resize = TRUE,
       fixed_aspect = FALSE, multiple_panels = FALSE, semantic_parts = FALSE)
}

#' @export
adapter_prepare.forma_adapter <- function(x, context) x

#' @export
adapter_render.forma_adapter <- function(x, size, context) {
  adapter_measure(x, size, context)
}

alignment_inputs <- function(inputs, insets, slot, device, state = NULL) {
  # Each panel grid owns its state. Retain successful recordings even if a
  # later callback fails and the caller retries the same grid at another size.
  context <- list(slot = slot, device = device)
  if (!is.null(state) && is.null(state$prepared)) {
    # Old grids cached same-session Base recordings under a different key.
    # Rebuilding that cache here would silently execute user code a second time.
    if (!is.null(state$adapted)) {
      base <- which(vapply(state$adapted, function(item) identical(item$kind, "base"), logical(1)))
      if (length(base)) {
        forma_abort("ggforma_legacy_recording", "Graphic ", base[1L],
                    " has a Base recording from an older layout. ",
                    "Rebuild the grid from the original inputs with ggplus().", index = base[1L])
      }
    }
    state$prepared <- vector("list", length(inputs))
  }
  prepare <- function(i) {
    if (!is.null(state) && !is.null(state$prepared[[i]])) return(state$prepared[[i]])
    x <- alignment_context(i, adapter_prepare(forma_adapter(inputs[[i]], insets[[i]]), context))
    if (!is.null(state)) state$prepared[[i]] <- x
    x
  }
  stats::setNames(lapply(seq_along(inputs), prepare), names(inputs))
}

#' @export
adapter_measure.forma_adapter_grid <- function(x, size, context) {
  insets <- x$insets
  edges <- c(left = insets[1], right = size[1] - insets[2],
             bottom = insets[3], top = size[2] - insets[4])
  list(fixed_aspect = FALSE, edges = edges, picture = x$plot)
}

# All engines pass through the same geometry checks before the solver sees
# their output. A fixed-aspect probe reports constraints until the pair fits.
validate_adapter_measurement <- function(result, capture) {
  if (!is.logical(result$fixed_aspect) || length(result$fixed_aspect) != 1L ||
      is.na(result$fixed_aspect)) {
    forma_abort("ggforma_alignment_failed", "Missing fixed-aspect declaration.")
  }
  if (result$fixed_aspect) {
    if (!is_finite_scalar(result$aspect) || result$aspect <= 0 ||
        length(result$insets) != 4L || any(!is.finite(result$insets))) {
      forma_abort("ggforma_aspect_conflict", "The panel aspect ratio or insets could not be measured.")
    }
  } else {
    edges <- result$edges
    if (!is.numeric(edges) || length(edges) != 4L || any(!is.finite(edges)) ||
        any(edges[c(2L, 4L)] <= edges[c(1L, 3L)])) {
      forma_abort("ggforma_panel_missing", "The data panel is empty or could not be measured.")
    }
    result$edges <- stats::setNames(edges, c("left", "right", "bottom", "top"))
  }
  if (capture || result$fixed_aspect) {
    if (!grid::is.grob(result$picture)) {
      forma_abort("ggforma_panel_missing", "The data panel could not be captured.")
    }
  } else {
    result$picture <- NULL
  }
  result
}

alignment_measure <- function(adapter, size, device, capture, allow_fixed = FALSE) {
  # Devices can round their outer dimensions to pixels or PDF points.
  size <- unname(size)
  scratch <- (ceiling(size) + 2) / 25.4
  composition_device(scratch[1], scratch[2], function(id) {
    grid::pushViewport(grid::viewport(name = "forma-panel-canvas", x = 0, y = 0,
      width = grid::unit(size[1], "mm"), height = grid::unit(size[2], "mm"),
      just = c("left", "bottom")))
    context <- list(allow_fixed = allow_fixed && adapter_capabilities(adapter)$fixed_aspect)
    result <- if (capture) {
      adapter_render(adapter, size, context)
    } else {
      adapter_measure(adapter, size, context)
    }
    result <- validate_adapter_measurement(result, capture)
    result$device <- names(id)
    result$dpi <- forma_device_dpi()
    result
  }, open = device)
}
