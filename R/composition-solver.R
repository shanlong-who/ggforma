# Physical placement is independent of the requested edge matching tolerance.
alignment_rounding_mm <- 0.1

alignment_check_bounds <- function(i, edges, slot) {
  # Grid resolves the panel in physical units on an exact-size viewport.
  # Only allow numerical noise here. Device rounding applies to outer cells.
  overrun <- pmax(0, -edges[c(1L, 3L)]) + pmax(0, edges[c(2L, 4L)] - slot)
  if (any(overrun > 0.001)) {
    required <- unname(slot + overrun)
    forma_abort("ggforma_insufficient_space",
                "Graphic ", i, " has a data panel outside its slot. ",
                sprintf("The occupied area is %.2f x %.2f mm with %.2f x %.2f mm available. ",
                        required[1L], required[2L], slot[1L], slot[2L]),
                "Increase the slot size or remove fixed panel dimensions.",
                index = i, required = required, available = unname(slot))
  }
}

alignment_parts <- function(adapted, slot, groups, device = NULL, tolerance = 0.1,
                            fixed_pair = FALSE) {
  items <- seq_along(adapted)
  measure <- function(i, size, capture = FALSE, allow_fixed = FALSE) {
    alignment_context(i, alignment_measure(adapted[[i]], size, device, capture, allow_fixed))
  }

  measured <- lapply(items, measure, size = slot, allow_fixed = fixed_pair)
  fixed <- vapply(measured, function(x) x$fixed_aspect, logical(1))
  if (any(fixed)) return(alignment_fixed_pair(measured, fixed, slot, measure, tolerance, device))
  before <- do.call(rbind, lapply(measured, function(x) x$edges))
  for (i in items) alignment_check_bounds(i, before[i, ], slot)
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
    forma_abort("ggforma_insufficient_space", "The common data region is empty. Increase the available space or reduce plot margins.")
  }

  positions <- before
  children <- vector("list", length(items))
  fits <- vector("list", length(items))
  for (i in items) {
    fitted <- alignment_fit_panel(i, measure, slot, before[i, ], target[i, ], dims, tolerance)
    positions[i, ] <- fitted$edges
    children[[i]] <- fitted$picture
    fits[[i]] <- fitted$metrics
  }
  names(children) <- names(adapted)
  rownames(before) <- rownames(positions) <- names(adapted)
  alignment_check_panel_size(before, positions, groups)
  list(pictures = children, before = before, after = positions, metrics = fits)
}

alignment_fit_panel <- function(i, measure, slot, edges, target, dims, tolerance) {
  start <- c(1L, 3L)[dims]
  end <- start + 1L
  span <- target[end] - target[start]
  size <- slot
  iterations <- 0L
  for (attempt in seq_len(12L)) {
    change <- span - (edges[end] - edges[start])
    if (all(abs(change) <= tolerance / 4)) break
    size[dims] <- size[dims] + change
    if (any(size <= 0)) {
      forma_abort("ggforma_insufficient_space", "Graphic ", i, " needs a larger slot.", index = i)
    }
    iterations <- attempt
    edges <- measure(i, size)$edges
  }
  measured <- measure(i, size, capture = TRUE)
  edges <- measured$edges
  offset <- numeric(2)
  offset[dims] <- target[start] - edges[start]
  positioned <- edges + rep(offset, each = 2L)
  alignment_check_bounds(i, positioned, slot)
  metrics <- fit_metrics(measured, iterations,
                         max(abs(positioned[c(start, end)] - target[c(start, end)])))
  if (any(offset < -alignment_rounding_mm | offset + size > slot + alignment_rounding_mm) ||
      any(abs(edges[end] - edges[start] - span) > tolerance / 2)) {
    metrics$converged <- FALSE
    forma_abort("ggforma_alignment_failed", "Could not match graphic ", i,
                " within the slot. Review its margins and aspect.", index = i, metrics = metrics)
  }
  list(edges = positioned, metrics = metrics,
       picture = alignment_picture(measured$picture, size, offset))
}

fit_metrics <- function(measured, iterations, residual) {
  list(device = measured$device, dpi = measured$dpi,
       iterations = iterations, residual_mm = residual,
       converged = if (measured$fixed_aspect) NA else TRUE,
       constraint = if (measured$fixed_aspect) "fixed_aspect" else "flexible")
}

alignment_fixed_pair <- function(measured, fixed, slot, measure, tolerance, device) {
  if (sum(fixed) != 1L) {
    forma_abort("ggforma_aspect_conflict", "A fixed-aspect panel row needs one unconstrained companion. ",
                "Use cell layout for two fixed-aspect plots.")
  }
  i <- which(fixed)
  j <- which(!fixed)
  info <- measured[[i]]
  # Leave space for labels that radar draws beyond the data panel.
  padding <- c(4, 3)
  slot <- slot - c(padding[1L], 2 * padding[2L])
  if (any(slot <= 0)) {
    forma_abort("ggforma_insufficient_space",
                "The fixed-aspect pair needs a larger drawing area or a smaller gap.")
  }
  edges <- measure(j, slot)$edges
  alignment_check_bounds(j, edges, slot)
  insets <- info$insets
  bottom <- max(insets["bottom"], edges["bottom"])
  top <- min(slot[2L] - insets["top"], edges["top"])
  panel_width <- slot[1L] - sum(insets[1:2])
  height <- min(top - bottom, panel_width * info$aspect)
  if (!is.finite(height) || height <= 0) {
    forma_abort("ggforma_insufficient_space", "The fixed-aspect pair has no room for aligned panels. ",
                "Increase the output size or reduce the gap or margins.")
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
  fitted <- alignment_context(i, alignment_fixed_edges(info, size, device))
  positioned <- fitted + rep(offset, each = 2L)
  expected <- c(left + insets[1L] + c(0, width), target[3:4])
  if (any(!is.finite(positioned)) ||
      any(abs(positioned - expected) > tolerance / 2) ||
      any(abs(positioned[3:4] - companion$edges[3:4]) > tolerance)) {
    forma_abort("ggforma_aspect_conflict", "Graphic ", i,
                " has a fixed panel that cannot match the proposed layout. Use cell layout.",
                index = i)
  }
  alignment_check_bounds(i, positioned, slot)
  pictures <- vector("list", 2L)
  pictures[[i]] <- alignment_picture(info$picture, size, offset)
  pictures[[j]] <- companion$picture
  before <- rbind(edges, edges)
  before[i, ] <- positioned
  after <- before
  after[j, ] <- companion$edges
  alignment_check_panel_size(before, after, list(NULL, c(1L, 1L)))
  # The fixed panel was solved analytically. Its original edges are unknown.
  before[i, ] <- NA_real_
  metrics <- vector("list", 2L)
  metrics[[i]] <- fit_metrics(info, 0L, NA_real_)
  metrics[[j]] <- companion$metrics
  list(pictures = pictures, before = before, after = after, metrics = metrics,
       clip = j, padding = padding)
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
