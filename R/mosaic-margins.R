# A border axis describes the conditional splits that reach one chosen edge.
# Coordinates remain in data space until the panel and device are known.
mosaic_margin_spec <- function(direction, dimensions, sides = NULL, rotate = NULL,
                               repeat_labels = TRUE, abbrev = NULL, style = "plain") {
  n <- length(dimensions)
  direction <- mosaic_split_settings(direction, n)$axis
  automatic <- character(n)
  for (axis in c("x", "y")) {
    at <- which(direction == axis)
    pair <- if (axis == "x") c("top", "bottom") else c("left", "right")
    automatic[at] <- rep(pair, length.out = length(at))
  }
  per_dimension <- function(value, default, what) {
    if (is.null(value)) return(default)
    ids <- names(value)
    if (!is.null(ids)) {
      if (anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids) || !all(ids %in% dimensions)) {
        stop(what, " names must be distinct Mosaic dimension names.", call. = FALSE)
      }
      default[match(ids, dimensions)] <- unname(value)
      return(default)
    }
    if (!length(value) %in% c(1L, n)) {
      stop(what, " must be scalar, in split order, or named by dimension.", call. = FALSE)
    }
    rep(value, length.out = n)
  }
  if (!is.null(sides) && !is.character(sides)) stop("label_sides must contain side names.")
  sides <- per_dimension(sides, automatic, "label_sides")
  valid <- sides == "none" | (direction == "x" & sides %in% c("top", "bottom")) |
    (direction == "y" & sides %in% c("left", "right"))
  if (anyNA(sides) || !all(valid)) {
    stop("Choose top/bottom for an x split, left/right for a y split, or none.")
  }
  if (!is.null(rotate) && (!is.numeric(rotate) || any(!is.finite(rotate)))) {
    stop("label_rotation must contain finite angles in degrees.")
  }
  angle <- per_dimension(rotate, rep(NA_real_, n), "label_rotation")
  if (!is.logical(repeat_labels) || anyNA(repeat_labels)) {
    stop("label_repeat must contain TRUE or FALSE.")
  }
  repeated <- per_dimension(repeat_labels, rep(TRUE, n), "label_repeat")
  if (!is.null(abbrev) && (!is.numeric(abbrev) || anyNA(abbrev) ||
                            any(abbrev != floor(abbrev) | abbrev < 2))) {
    stop("label_abbrev must contain whole lengths of at least two graphemes.")
  }
  limit <- per_dimension(abbrev, rep(Inf, n), "label_abbrev")
  style <- per_dimension(style, rep("plain", n), "label_style")
  if (!is.character(style) || !all(style %in% c("plain", "boxed", "left", "boxed_left"))) {
    stop("label_style must use plain, boxed, left or boxed_left.")
  }
  data.frame(depth = seq_len(n), variable = dimensions, axis = direction, side = sides,
             angle = ifelse(is.na(angle), 0, angle), automatic = is.na(angle),
             repeated = repeated, limit = limit, style = style, stringsAsFactors = FALSE)
}

mosaic_margin_limits <- function(margins) {
  space <- function(side) {
    # Reserve panel space without changing any fitted cell or overlay position.
    # Repeated splits on one side get separate physical tracks.
    tracks <- sum(margins$side == side)
    min(0.55, tracks * if (side %in% c("left", "right")) 0.18 else 0.13)
  }
  # Stacked horizontal tracks share a leading column for their names.
  stacked <- any(table(factor(margins$side, levels = c("bottom", "top"))) > 1L)
  list(x = c(-max(space("left"), if (stacked) .18 else 0), 1 + space("right")),
       y = c(-space("bottom"), 1 + space("top")))
}

mosaic_margin_nodes <- function(layout, spec, margins) {
  nodes <- layout$nodes
  side_names <- c("left", "right", "bottom", "top")
  on_edge <- matrix(FALSE, nrow(nodes), 4L, dimnames = list(NULL, side_names))
  visible <- nodes$xmax > nodes$xmin & nodes$ymax > nodes$ymin
  # Trace only exterior children of exterior parents. A small positive strip
  # next to the edge can be arbitrarily thin and must still own its boundary.
  for (k in seq_along(layout$direction)) {
    ix <- which(visible & nodes$depth == k)
    if (!length(ix)) next
    on_edge[ix, ] <- if (k == 1L) TRUE else on_edge[nodes$parent[ix], , drop = FALSE]
    axis <- layout$direction[k]
    ord <- ix[order(nodes$parent[ix], nodes[[paste0(axis, "min")]][ix], method = "radix")]
    sides <- if (axis == "x") c("left", "right") else c("bottom", "top")
    on_edge[ord[duplicated(nodes$parent[ord])], sides[1L]] <- FALSE
    on_edge[ord[duplicated(nodes$parent[ord], fromLast = TRUE)], sides[2L]] <- FALSE
  }
  side <- margins$side[nodes$depth]
  visible <- which(side != "none" & visible)
  selected <- visible[on_edge[cbind(visible, match(side[visible], side_names))]]
  nodes$side <- side
  nodes <- nodes[selected, c("depth", "node", "variable", "level", "parent",
                              "xmin", "xmax", "ymin", "ymax", "side")]
  nodes$label <- nodes$level
  keep <- rep(TRUE, nrow(nodes))
  for (variable in unique(nodes$variable)) {
    at <- which(nodes$variable == variable)
    setting <- margins[margins$variable == variable, ]
    if (!setting$repeated) {
      axis <- setting$axis
      width <- nodes[[paste0(axis, "max")]][at] - nodes[[paste0(axis, "min")]][at]
      ordered <- at[order(-width, nodes$node[at], method = "radix")]
      keep[ordered[duplicated(nodes$level[ordered])]] <- FALSE
      at <- at[keep[at]]
    }
    nodes$label[at] <- forma_labels(nodes$level[at], variable, spec$lang, spec$dictionary)
    if (is.finite(setting$limit)) {
      unique_text <- unique(nodes$label[at])
      chars <- stringi::stri_split_boundaries(unique_text, type = "character")
      short <- vapply(chars, function(glyphs) {
        if (length(glyphs) <= setting$limit) return(paste0(glyphs, collapse = ""))
        paste0(paste0(utils::head(glyphs, setting$limit - 1), collapse = ""), "\u2026")
      }, character(1))
      nodes$label[at] <- short[match(nodes$label[at], unique_text)]
    }
  }
  nodes <- nodes[keep, , drop = FALSE]
  nodes$title <- forma_translate(nodes$variable, spec$lang, context = "variable",
                                 dictionary = spec$dictionary)
  nodes$angle <- margins$angle[nodes$depth]
  nodes$automatic <- margins$automatic[nodes$depth]
  nodes$style <- margins$style[nodes$depth]
  nodes
}

mosaic_margin_grob <- function(data, display, panel_params, coord) {
  ix <- which(lengths(data$.mosaic_margin) > 0L)
  if (!length(ix)) return(grid::nullGrob())
  nodes <- data$.mosaic_margin[[ix[1L]]]
  if (!nrow(nodes)) return(grid::nullGrob())
  a <- coord$transform(data.frame(x = nodes$xmin, y = nodes$ymin), panel_params)
  b <- coord$transform(data.frame(x = nodes$xmax, y = nodes$ymax), panel_params)
  # Determine which physical side each data edge occupies under the actual
  # Cartesian coordinate system, including reversed axes.
  transform_point <- function(x, y) coord$transform(data.frame(x = x, y = y), panel_params)
  centre <- transform_point(.5, .5)
  edge <- transform_point(c(.5, .5, 0, 1), c(1, 0, .5, .5))
  dx <- edge$x - centre$x
  dy <- edge$y - centre$y
  sides <- ifelse(abs(dx) > abs(dy), ifelse(dx < 0, "left", "right"),
                  ifelse(dy < 0, "bottom", "top"))
  nodes$side <- sides[match(nodes$side, c("top", "bottom", "left", "right"))]
  nodes$xmin <- pmin(a$x, b$x)
  nodes$xmax <- pmax(a$x, b$x)
  nodes$ymin <- pmin(a$y, b$y)
  nodes$ymax <- pmax(a$y, b$y)
  corners <- transform_point(c(0, 1), c(0, 1))
  box <- c(left = min(corners$x), right = max(corners$x),
           bottom = min(corners$y), top = max(corners$y))
  layout <- if (!is.null(display$label_fn)) data$.mosaic_margin_layout[[ix[1L]]]
  grid::gTree(nodes = nodes, box = box, display = display, layout = layout, cl = "forma_mosaic_margins")
}

# Match callback rows by original ID. The callback can change display content
# and visibility, while ancestry and geometry remain traceable to the model.
mosaic_margin_callback <- function(fn, layout, nodes, panel, measure) {
  horizontal <- nodes$side %in% c("top", "bottom")
  metrics <- t(vapply(seq_len(nrow(nodes)), function(i) measure(nodes$label[i], nodes$angle[i]), numeric(2L)))
  candidates <- nodes
  ends <- c("xmin", "xmax", "ymin", "ymax")
  names(candidates)[match(ends, names(candidates))] <- paste0(ends, "_mm")
  candidates$anchor_mm <- ifelse(horizontal, (nodes$xmin + nodes$xmax) / 2, (nodes$ymin + nodes$ymax) / 2)
  candidates$span_mm <- ifelse(horizontal, nodes$xmax - nodes$xmin, nodes$ymax - nodes$ymin)
  candidates$text_width_mm <- metrics[, 1L]
  candidates$text_height_mm <- metrics[, 2L]
  candidates$panel_width_mm <- panel[["x"]]
  candidates$panel_height_mm <- panel[["y"]]
  result <- fn(layout, candidates)
  if (!is.data.frame(result) || anyDuplicated(names(result)) || !"node" %in% names(result) ||
      !is.numeric(result$node) || anyNA(result$node) || anyDuplicated(result$node) ||
      !all(result$node %in% nodes$node) || !all(names(result) %in% names(candidates))) {
    stop("The labeling callback must return unique original node IDs and known margin columns.")
  }
  idx <- match(result$node, nodes$node)
  changes <- c("label", "title", "angle", "automatic", "style")
  fixed <- setdiff(names(result), c(changes, "node"))
  if (any(!vapply(fixed, function(nm) identical(result[[nm]], candidates[[nm]][idx]), logical(1)))) {
    stop("The labeling callback cannot change margin geometry, measurements or original keys.")
  }
  nodes <- nodes[idx, , drop = FALSE]
  for (nm in intersect(names(result), changes)) nodes[[nm]] <- result[[nm]]
  if (!is.character(nodes$label) || !is.character(nodes$title) || anyNA(nodes$label) ||
      anyNA(nodes$title) || !is.numeric(nodes$angle) || any(!is.finite(nodes$angle)) ||
      !is.logical(nodes$automatic) || anyNA(nodes$automatic) ||
      !all(nodes$style %in% c("plain", "boxed", "left", "boxed_left"))) {
    stop("The labeling callback returned invalid text, angle, automatic or style values.")
  }
  if (anyDuplicated(unique(nodes[c("depth", "title", "angle", "automatic", "style")])$depth)) {
    stop("The labeling callback must use one title, angle, automatic and style setting per depth.")
  }
  nodes
}

# Fit labels in anchor order. The isotonic fit displaces neighbouring labels
# as little as possible subject to the required gap. A connector preserves
# the original conditional anchor when a narrow level needs more room.
mosaic_margin_positions <- function(anchor, size, span, lower, upper, gap = 1) {
  pos <- rep(NA_real_, length(anchor))
  available <- upper - lower
  if (!length(pos) || available <= 0) return(pos)
  keep <- which(is.finite(size) & size > 0 & size <= available &
                  anchor >= lower & anchor <= upper)
  if (!length(keep)) return(pos)
  if (sum(size[keep]) + (length(keep) - 1L) * gap > available) {
    priority <- keep[order(-span[keep], anchor[keep], method = "radix")]
    used <- cumsum(size[priority] + gap) - gap
    keep <- priority[used <= available]
  }
  if (!length(keep)) return(pos)
  keep <- keep[order(anchor[keep], method = "radix")]
  offsets <- c(0, cumsum(utils::head(size[keep] + gap, -1L))) + size[keep] / 2
  slack <- max(0, available - sum(size[keep]) - (length(keep) - 1L) * gap)
  free <- anchor[keep] - lower - offsets
  placement <- if (length(free) > 1L) stats::isoreg(free)$yf else free
  pos[keep] <- lower + offsets + pmax(0, pmin(slack, placement))
  pos
}

#' @importFrom grid makeContent
#' @export
makeContent.forma_mosaic_margins <- function(x) {
  panel <- c(x = grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE),
             y = grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE))
  if (any(!is.finite(panel)) || min(panel) <= 0) return(x)
  box <- x$box * unname(panel[c("x", "x", "y", "y")])
  nodes <- x$nodes
  nodes$xmin <- nodes$xmin * panel[["x"]]
  nodes$xmax <- nodes$xmax * panel[["x"]]
  nodes$ymin <- nodes$ymin * panel[["y"]]
  nodes$ymax <- nodes$ymax * panel[["y"]]
  children <- list()
  make_text <- function(text, angle, title = FALSE) {
    markup_grob(text, format = "plain", family = x$display$family,
                size = x$display$size * if (title) 1.1 else 1,
                face = if (title) "bold" else "plain", colour = "#22323A",
                angle = angle, lang = x$display$lang,
                text_direction = if (is.null(x$display$text_direction)) "auto" else x$display$text_direction)
  }
  bounds <- function(g) c(grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE),
                          grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE))
  if (!is.null(x$display$label_fn)) {
    measure <- function(text, angle) bounds(make_text(text, angle))
    nodes <- mosaic_margin_callback(x$display$label_fn, x$layout, nodes, panel, measure)
  }
  for (side in unique(nodes$side)) {
    horizontal <- side %in% c("bottom", "top")
    above <- side %in% c("right", "top")
    sign <- if (above) 1 else -1
    along <- if (horizontal) "x" else "y"
    across <- if (horizontal) "y" else "x"
    side_bounds <- if (horizontal) c("left", "right") else c("bottom", "top")
    lower <- max(0, box[side_bounds[1L]])
    upper <- min(panel[[along]], box[side_bounds[2L]])
    edge <- box[[side]]
    if (edge < 0 || edge > panel[[across]] || upper <= lower) next
    depths <- sort(unique(nodes$depth[nodes$side == side]), decreasing = TRUE)
    rail <- (if (above) panel[[across]] - edge else edge) / length(depths)
    if (rail < 2) next
    # All layout below is in the same physical coordinate system, with the
    # first coordinate following the side and the second moving outwards.
    place <- function(g, parallel, normal, name) {
      xy <- if (horizontal) c(parallel, edge + sign * normal) else c(edge + sign * normal, parallel)
      g$x <- grid::unit(xy[1L], "mm")
      g$y <- grid::unit(xy[2L], "mm")
      g$name <- name
      g
    }
    leader <- function(anchors, positions, from, to) {
      xx <- if (horizontal) cbind(anchors, positions) else cbind(edge + sign * from, edge + sign * to)
      yy <- if (horizontal) cbind(edge + sign * from, edge + sign * to) else cbind(anchors, positions)
      grid::segmentsGrob(x0 = xx[, 1L], y0 = yy[, 1L], x1 = xx[, 2L], y1 = yy[, 2L],
                         default.units = "mm", gp = grid::gpar(col = "#586A70", lwd = .65))
    }
    for (i in seq_along(depths)) {
      block <- nodes[nodes$side == side & nodes$depth == depths[i], , drop = FALSE]
      lo <- block[[paste0(along, "min")]]
      hi <- block[[paste0(along, "max")]]
      anchor <- (lo + hi) / 2
      base <- (i - 1L) * rail
      band_end <- base + rail - .6
      title <- make_text(block$title[1L], if (horizontal) 0 else if (above) -90 else 90, TRUE)
      title_box <- bounds(title)
      cross_index <- if (horizontal) 2L else 1L
      long_index <- 3L - cross_index
      text_lower <- lower
      tick <- min(2.2, rail * .19)
      # At thumbnail sizes, keep both names and levels on a single track.
      # A short run at the leading end is enough for the dimension name.
      compact <- rail < title_box[cross_index] + bounds(make_text("M", 0))[2L] + tick + 2.1
      side_title <- horizontal && length(depths) > 1L && lower >= title_box[1L] + 1.8 &&
        title_box[2L] < rail - 1.2
      if (side_title) {
        children[[length(children) + 1L]] <- place(title, lower - 1.5 - title_box[1L] / 2,
          base + rail / 2, paste0("mosaic-margin-title-", depths[i]))
      } else if (compact && title_box[cross_index] < rail - .8 &&
                 title_box[long_index] < (upper - lower) / 3) {
        children[[length(children) + 1L]] <- place(title, lower + title_box[long_index] / 2,
          base + rail / 2, paste0("mosaic-margin-title-", depths[i]))
        text_lower <- lower + title_box[long_index] + 1.3
      } else if (title_box[cross_index] < rail / 2 &&
          title_box[long_index] <= upper - lower) {
        children[[length(children) + 1L]] <- place(title, (lower + upper) / 2,
          band_end - title_box[cross_index] / 2, paste0("mosaic-margin-title-", depths[i]))
        band_end <- band_end - title_box[cross_index] - .8
      }
      # An equal-sized row of repeated level labels needs only one set of
      # glyph metrics for each distinct display string.
      labels <- unique(block$label)
      ids <- match(block$label, labels)
      boxed <- block$style[1L] %in% c("boxed", "boxed_left")
      left <- block$style[1L] %in% c("left", "boxed_left")
      inset <- if (boxed) .45 else 0
      fit <- function(angle) {
        grobs <- lapply(labels, make_text, angle = angle)
        boxes <- vapply(grobs, bounds, numeric(2L))
        width <- boxes[long_index, ids] + 2 * inset
        height <- boxes[cross_index, ids] + 2 * inset
        width[height > band_end - base - tick - .65] <- NA_real_
        width[anchor < lower | anchor > upper | !nzchar(block$label)] <- NA_real_
        target <- if (left) lo + width / 2 else anchor
        target <- pmax(text_lower, pmin(upper, target))
        list(grobs = grobs, height = height, boxes = boxes,
             pos = mosaic_margin_positions(target, width, hi - lo, text_lower, upper))
      }
      fitted <- fit(block$angle[1L])
      if (isTRUE(block$automatic[1L]) && anyNA(fitted$pos)) {
        turned <- fit(90)
        if (sum(!is.na(turned$pos)) > sum(!is.na(fitted$pos))) fitted <- turned
      }
      pos <- fitted$pos
      visible <- which(!is.na(pos))
      if (!length(visible)) next
      # The span line identifies the full predictor block even when its
      # printed level moves to make space for the neighbouring label.
      if (side_title) {
        ends <- pmin(.45, (hi[visible] - lo[visible]) / 4)
        children[[length(children) + 1L]] <- leader(lo[visible] + ends, hi[visible] - ends,
                                                     base + .2, base + .2)
      }
      children[[length(children) + 1L]] <- leader(anchor[visible], pos[visible], base, base + tick)
      for (j in visible) {
        normal <- base + tick + .4 + fitted$height[j] / 2
        label <- place(fitted$grobs[[ids[j]]], pos[j], normal, paste0("mosaic-margin-level-", block$node[j]))
        if (boxed) {
          dims <- fitted$boxes[, ids[j]] + 2 * inset
          children[[length(children) + 1L]] <- grid::rectGrob(
            x = label$x, y = label$y, width = grid::unit(dims[1L], "mm"), height = grid::unit(dims[2L], "mm"),
            gp = grid::gpar(fill = "white", col = "#74838A", lwd = .6),
            name = paste0("mosaic-margin-box-", block$node[j]))
        }
        children[[length(children) + 1L]] <- label
      }
    }
  }
  grid::setChildren(x, do.call(grid::gList, children))
}
