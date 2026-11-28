#' Align data panels across graphics systems
#'
#' Match the physical edges of a single data panel in a Base R drawing,
#' Lattice plot, or ggplot. Combine the returned plots using patchwork's
#' `+`, `|`, or `/` operators.
#'
#' @param ... Original graphics or a single unnamed list of graphics. Use a
#'   Base formula, callback or same-session recording, a trellis, a ggplot,
#'   or a Grid grob. Pass original graphics before wrapping with [as_forma()].
#' @param plots Optional list of original graphics.
#' @param slot Two positive numbers giving each child's width and height
#'   in millimetres.
#' @param axis Edges to match. Use `"x"` for left and right edges in a
#'   column, `"y"` for bottom and top edges in a row, or `"both"` to match
#'   all edges relative to the origin of each slot.
#' @param device Optional graphics opener taking named `file`, `width`, and
#'   `height` arguments, with dimensions in inches. Use the same device
#'   and settings for the final output. The opener must leave exactly one
#'   newly opened device active. The default measures on a PDF device.
#' @param insets Optional list with one entry per graphic. Use `NULL` to
#'   measure a panel, or four non-negative numbers for a Grid grob or
#'   gtable with known insets in left, right, bottom, top order (mm).
#' @param tolerance Maximum spread between corresponding measured edges,
#'   in millimetres.
#' @return A list containing `plots` (wrapped patchwork elements), matrices
#'   `before` and `after` (edges in mm relative to each slot's lower-left
#'   corner), and the requested `slot`, `axis` and `tolerance`. Input names
#'   are carried through to the list of plots and to the matrices.
#' @details Allocate equal slots along the matched axis and keep their
#'   origins aligned. The returned figures are sized in physical units.
#'   The allocated cells must fit the requested slots. Export with enough
#'   space for patchwork margins, tags and annotations. Re-run alignment if
#'   changing the output device, font settings or slot dimensions.
#'
#'   The engine measures and lays out each child at its new viewport size.
#'   Base formulas and callbacks start with compact margins and axis spacing
#'   on the capture device. Settings supplied inside the drawing, including
#'   `par(mar = ...)` and `par(mai = ...)`, take precedence. Existing
#'   recorded plots keep their original settings. Base callbacks execute
#'   once and the resulting drawing is replayed at each size. Unsupported
#'   Base drawing operations depend on gridGraphics.
#'
#'   An aligned panel narrower or shorter than 15 mm triggers a warning.
#'   Increase the slot and output size or reduce the margins on the
#'   graphics identified in the warning.
#'   Lattice panels may be redrawn while sizing. Automatic identification
#'   supports one panel. Use ordinary composition for fixed-aspect ggplots,
#'   non-filling Lattice panels and faceted or multi-panel figures. Padding
#'   the panels does not change coordinate limits to match across plots.
#' @seealso [as_forma()], [ggassemble()], [patchwork::plot_layout()]
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' by_weight <- p + ggplot2::scale_y_continuous(labels = function(x) sprintf("%06.2f", x))
#' aligned <- align_forma(p, by_weight, slot = c(100, 75), axis = "x")
#' aligned$after
#' figure <- aligned$plots[[1]] / aligned$plots[[2]]
#' ggplot2::ggsave(tempfile(fileext = ".pdf"), figure, device = grDevices::pdf,
#'                 width = 112, height = 162, units = "mm")
#' @export
align_forma <- function(..., plots = NULL, slot, axis = c("both", "x", "y"),
                        device = NULL, insets = NULL, tolerance = 0.1) {
  inputs <- composition_inputs(list(...), plots)
  axis <- match.arg(axis)
  if (!is.numeric(slot) || length(slot) != 2L || any(!is.finite(slot) | slot <= 0)) {
    stop("slot must give positive width and height in millimetres.", call. = FALSE)
  }
  if (!is.null(device) && !is.function(device)) {
    stop("device must be a graphics opener function.", call. = FALSE)
  }
  if (!is_finite_scalar(tolerance) || tolerance <= 0) {
    stop("tolerance must be a positive number in millimetres.", call. = FALSE)
  }
  if (is.null(insets)) insets <- vector("list", length(inputs))
  if (!is.list(insets) || length(insets) != length(inputs)) {
    stop("Supply one insets entry per graphic.", call. = FALSE)
  }
  items <- seq_along(inputs)
  group <- rep.int(1L, length(items))
  groups <- list(if (axis != "y") group, if (axis != "x") group)
  adapted <- alignment_inputs(inputs, insets, slot, device)
  plan <- alignment_parts(adapted, slot, groups, device, tolerance)
  children <- lapply(plan$pictures, alignment_wrap, slot = slot, tolerance = tolerance)
  list(plots = children, before = plan$before, after = plan$after,
       slot = slot, axis = axis, tolerance = tolerance)
}

alignment_inputs <- function(inputs, insets, slot, device) {
  adapted <- lapply(seq_along(inputs), function(i) {
    alignment_context(i, alignment_input(inputs[[i]], insets[[i]], slot, device))
  })
  stats::setNames(adapted, names(inputs))
}

alignment_parts <- function(adapted, slot, groups, device = NULL, tolerance = 0.1,
                            fixed_pair = FALSE) {
  items <- seq_along(adapted)
  measure <- function(i, size, capture = FALSE, allow_fixed = FALSE) {
    alignment_context(i, alignment_measure(adapted[[i]], size, device, capture, allow_fixed))
  }

  if (fixed_pair) {
    measured <- lapply(items, measure, size = slot, allow_fixed = TRUE)
    fixed <- vapply(measured, is.list, logical(1))
    if (any(fixed)) return(alignment_fixed_pair(measured, fixed, slot, measure, tolerance))
    before <- do.call(rbind, measured)
  } else {
    before <- t(vapply(items, measure, numeric(4), size = slot))
  }
  dims <- which(lengths(groups) > 0L)
  start <- c(1L, 3L)[dims]
  end <- start + 1L
  target <- before
  for (j in seq_along(dims)) {
    group <- groups[[dims[j]]]
    target[, start[j]] <- stats::ave(before[, start[j]], group, FUN = max)
    target[, end[j]] <- stats::ave(before[, end[j]], group, FUN = min)
  }
  spans <- target[, end, drop = FALSE] - target[, start, drop = FALSE]
  if (any(spans <= 0)) {
    stop("The common data region is empty. Increase the available space or reduce plot margins.",
         call. = FALSE)
  }

  positions <- before
  children <- vector("list", length(items))
  for (i in items) {
    fitted <- alignment_fit_panel(i, measure, slot, before[i, ], target[i, ], dims, tolerance)
    positions[i, ] <- fitted$edges
    children[[i]] <- fitted$picture
  }
  names(children) <- names(adapted)
  rownames(before) <- rownames(positions) <- names(adapted)
  alignment_check_panel_size(before, positions, groups)
  list(pictures = children, before = before, after = positions)
}

alignment_fit_panel <- function(i, measure, slot, edges, target, dims, tolerance) {
  start <- c(1L, 3L)[dims]
  end <- start + 1L
  span <- target[end] - target[start]
  size <- slot
  for (attempt in seq_len(12L)) {
    change <- span - (edges[end] - edges[start])
    if (all(abs(change) <= tolerance / 4)) break
    size[dims] <- size[dims] + change
    if (any(size <= 0)) stop("Graphic ", i, " needs a larger slot.", call. = FALSE)
    edges <- measure(i, size)
  }
  measured <- measure(i, size, capture = TRUE)
  edges <- measured$edges
  offset <- numeric(2)
  offset[dims] <- target[start] - edges[start]
  if (any(offset < -tolerance | offset + size > slot + tolerance) ||
      any(abs(edges[end] - edges[start] - span) > tolerance / 2)) {
    stop("Could not match graphic ", i, " within the slot. Review its margins and aspect.",
         call. = FALSE)
  }
  list(edges = edges + rep(offset, each = 2L),
       picture = alignment_picture(measured$picture, size, offset))
}

alignment_fixed_pair <- function(measured, fixed, slot, measure, tolerance) {
  if (sum(fixed) != 1L) {
    stop("A fixed-aspect panel row needs one unconstrained companion. Use cell layout for two fixed-aspect plots.",
         call. = FALSE)
  }
  i <- which(fixed)
  j <- which(!fixed)
  info <- measured[[i]]
  # Leave space for labels that radar draws beyond the data panel.
  padding <- c(4, 3)
  slot <- slot - c(padding[1L], 2 * padding[2L])
  if (any(slot <= 0)) {
    stop("The fixed-aspect pair needs a larger drawing area or a smaller gap.", call. = FALSE)
  }
  edges <- measure(j, slot)
  insets <- info$insets
  bottom <- max(insets["bottom"], edges["bottom"])
  top <- min(slot[2L] - insets["top"], edges["top"])
  panel_width <- slot[1L] - sum(insets[1:2])
  height <- min(top - bottom, panel_width * info$aspect)
  if (!is.finite(height) || height <= 0) {
    stop("The fixed-aspect pair has no room for aligned panels. Increase the output size or reduce the gap or margins.",
         call. = FALSE)
  }
  target <- edges
  target["bottom"] <- (bottom + top - height) / 2
  target["top"] <- target["bottom"] + height
  companion <- alignment_fit_panel(j, measure, slot, edges, target, 2L, tolerance)

  width <- height / info$aspect
  size <- c(width + sum(insets[1:2]), height + sum(insets[3:4]))
  # Place any remaining width on the outside of the pair.
  left <- if (i == 1L) slot[1L] - size[1L] else 0
  offset <- c(left, target["bottom"] - insets["bottom"])
  pictures <- vector("list", 2L)
  pictures[[i]] <- alignment_picture(info$picture, size, offset)
  pictures[[j]] <- companion$picture
  before <- rbind(edges, edges)
  before[i, ] <- c(left + insets[1L] + c(0, width), target[3:4])
  after <- before
  after[j, ] <- companion$edges
  alignment_check_panel_size(before, after, list(NULL, c(1L, 1L)))
  list(pictures = pictures, clip = j, padding = padding)
}

alignment_check_panel_size <- function(before, after, groups) {
  sizes <- after[, c(2L, 4L), drop = FALSE] - after[, c(1L, 3L), drop = FALSE]
  smallest <- apply(sizes, 2L, min)
  small <- which(smallest < 15)
  if (!length(small)) return(invisible())

  details <- vapply(small, function(dimension) {
    start <- 2L * dimension - 1L
    end <- start + 1L
    plot <- which.min(sizes[, dimension])
    group <- groups[[dimension]]
    limiting <- if (length(group)) {
      members <- which(group == group[plot])
      unique(members[c(which.max(before[members, start]), which.min(before[members, end]))])
    } else {
      plot
    }
    paste0(c("width", "height")[dimension], " ",
           formatC(smallest[dimension], format = "f", digits = 1), " mm (",
           if (length(limiting) == 1L) "graphic " else "graphics ",
           paste(limiting, collapse = ", "), ")")
  }, character(1))
  warning("Small data panel: ", paste(details, collapse = "; "),
          ". Increase the available space or reduce the limiting plot margins.",
          call. = FALSE)
}

alignment_context <- function(i, expr) {
  tryCatch(expr, error = function(e) {
    stop("Graphic ", i, ": ", conditionMessage(e), call. = FALSE)
  })
}

alignment_input <- function(plot, insets, slot, device) {
  if (!is.null(insets)) {
    if (!grid::is.grob(plot) || !is.numeric(insets) || length(insets) != 4L ||
        any(!is.finite(insets) | insets < 0)) {
      stop("Manual insets require a Grid grob and four non-negative mm values.")
    }
    return(list(kind = "manual", plot = plot, insets = unname(insets)))
  }
  if (inherits(plot, c("patchwork", "wrapped_patch"))) {
    stop("Supply the original graphic before wrapping or combining it.")
  }
  if (inherits(plot, "ggplot") || inherits(plot, "gtable")) {
    return(list(kind = "gtable", plot = plot))
  }
  if (inherits(plot, "trellis")) {
    if (!requireNamespace("lattice", quietly = TRUE)) stop("Install the 'lattice' package.")
    if (prod(lengths(plot$condlevels)) > 1L || !identical(plot$aspect.fill, TRUE)) {
      stop("Panel alignment requires single-panel Lattice with a filling aspect.")
    }
    return(list(kind = "lattice", plot = plot))
  }
  if (inherits(plot, "formula") || inherits(plot, "recordedplot") || is.function(plot)) {
    if (!requireNamespace("gridGraphics", quietly = TRUE)) stop("Install the 'gridGraphics' package.")
    record <- composition_device(slot[1] / 25.4, slot[2] / 25.4,
      function(id) composition_base_record(plot, id, compact = TRUE), open = device)
    return(list(kind = "base", plot = record))
  }
  stop("No panel recognized. Supply manual insets for a Grid grob or use cell layout.")
}

alignment_measure <- function(adapter, size, device, capture, allow_fixed = FALSE) {
  # The inner viewport keeps the requested size even on devices that round
  # their outer dimensions to pixels or PDF points.
  scratch <- (ceiling(size) + 2) / 25.4
  composition_device(scratch[1], scratch[2], function(id) {
    grid::pushViewport(grid::viewport(name = "forma-panel-canvas", x = 0, y = 0,
      width = grid::unit(size[1], "mm"), height = grid::unit(size[2], "mm"),
      just = c("left", "bottom")))
    picture <- adapter$plot
    edges <- switch(adapter$kind,
      manual = stats::setNames(c(adapter$insets[1], size[1] - adapter$insets[2],
                                 adapter$insets[3], size[2] - adapter$insets[4]),
                               c("left", "right", "bottom", "top")),
      gtable = {
        if (inherits(picture, "ggplot")) picture <- ggplot2::ggplotGrob(picture)
        alignment_gtable_edges(picture, allow_fixed)
      },
      lattice = {
        print(picture, newpage = FALSE, panel.error = NULL)
        grid::seekViewport(lattice::trellis.vpname("panel", column = 1L, row = 1L))
        alignment_viewport_edges()
      },
      base = {
        composition_echo(picture, newpage = FALSE)
        tree <- as.character(grid::current.vpTree())
        matches <- gregexpr("(?<=viewport\\[)[^\\[\\]]+-plot-[0-9]+(?=\\])",
                            tree, perl = TRUE)
        panels <- unique(regmatches(tree, matches)[[1L]])
        if (length(panels) != 1L) {
          stop("Expected one Base data panel. Use cell layout for multi-panel or unsupported drawings.")
        }
        grid::seekViewport(panels[1L])
        alignment_viewport_edges()
      })
    if (is.list(edges)) return(edges)
    if (length(edges) != 4L || any(!is.finite(edges)) ||
        any(edges[c(2L, 4L)] <= edges[c(1L, 3L)])) {
      stop("The data panel is empty or could not be measured.")
    }
    if (!capture) return(edges)
    if (adapter$kind %in% c("lattice", "base")) {
      grid::seekViewport("forma-panel-canvas")
      picture <- grid::grid.grab(warn = 2)
      if (is.null(picture)) stop("The data panel could not be captured.")
    }
    list(edges = edges, picture = picture)
  }, open = device)
}

alignment_viewport_edges <- function() {
  low <- grid::deviceLoc(grid::unit(0, "npc"), grid::unit(0, "npc"), valueOnly = TRUE)
  high <- grid::deviceLoc(grid::unit(1, "npc"), grid::unit(1, "npc"), valueOnly = TRUE)
  c(left = low$x, right = high$x, bottom = low$y, top = high$y) * 25.4
}

alignment_gtable_edges <- function(table, allow_fixed = FALSE) {
  panels <- table$layout[grepl("^panel($|-)", table$layout$name), ]
  if (allow_fixed && nrow(panels) == 1L && any(table$respect != 0)) {
    return(alignment_fixed_gtable(table, panels))
  }
  if (nrow(panels) != 1L || any(table$respect != 0)) {
    stop("Panel alignment requires one unconstrained ggplot panel. Use cell layout for facets or fixed aspect.")
  }
  measurement <- new.env()
  probe <- grid::grob(measurement = measurement, cl = "forma_panel_probe")
  table <- gtable::gtable_add_grob(table, probe, t = panels$t, b = panels$b,
                                  l = panels$l, r = panels$r, name = "forma-panel-probe")
  grid::grid.draw(table)
  measurement$edges
}

alignment_fixed_gtable <- function(table, panel) {
  width <- table$widths[panel$l]
  height <- table$heights[panel$t]
  if (panel$t != panel$b || panel$l != panel$r ||
      grid::unitType(width) != "null" || grid::unitType(height) != "null") {
    stop("Panel alignment requires a fixed-aspect panel with one flexible row and column.")
  }
  aspect <- as.numeric(height) / as.numeric(width)
  if (!is.finite(aspect) || aspect <= 0) stop("The panel aspect ratio could not be measured.")
  measure_tracks <- function(units, indices, convert) {
    if (length(indices)) convert(sum(units[indices]), "mm", valueOnly = TRUE) else 0
  }
  cols <- seq_along(table$widths)
  rows <- seq_along(table$heights)
  insets <- c(left = measure_tracks(table$widths, cols[cols < panel$l], grid::convertWidth),
              right = measure_tracks(table$widths, cols[cols > panel$r], grid::convertWidth),
              bottom = measure_tracks(table$heights, rows[rows > panel$b], grid::convertHeight),
              top = measure_tracks(table$heights, rows[rows < panel$t], grid::convertHeight))
  list(picture = table, aspect = aspect, insets = insets)
}

#' @importFrom grid drawDetails
#' @export
drawDetails.forma_panel_probe <- function(x, recording) {
  x$measurement$edges <- alignment_viewport_edges()
}

alignment_picture <- function(picture, size, offset) {
  grid::grobTree(picture, vp = grid::viewport(
    x = grid::unit(offset[1], "mm"), y = grid::unit(offset[2], "mm"),
    width = grid::unit(size[1], "mm"), height = grid::unit(size[2], "mm"),
    just = c("left", "bottom")))
}

alignment_wrap <- function(picture, slot, tolerance) {
  frame <- grid::gTree(contents = picture, slot = slot, tolerance = tolerance,
                       cl = "forma_panel_slot")
  wrap_elements(full = frame) + ggplot2::theme(plot.margin = ggplot2::margin(0, 0, 0, 0))
}

#' @export
makeContent.forma_panel_slot <- function(x) {
  width <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  height <- grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  if (any(c(width, height) < x$slot - x$tolerance)) {
    stop("An aligned graphic needs a ", x$slot[1], " x ", x$slot[2],
         " mm cell. Increase the output size or calculate alignment with smaller slots.",
         call. = FALSE)
  }
  frame <- grid::grobTree(x$contents, vp = grid::viewport(
    width = grid::unit(x$slot[1], "mm"), height = grid::unit(x$slot[2], "mm")))
  grid::setChildren(x, grid::gList(frame))
}
