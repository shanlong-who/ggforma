# Inline math uses the Unicode object replacement character in the paragraph's
# bidi stream. Text shaping places that character; grid supplies its real box.
type_math_boxes <- function(runs) {
  boxes <- vector("list", nrow(runs))
  for (i in which(lengths(runs$math) > 0L)) {
    boxes[[i]] <- type_math_box(runs$math[[i]], runs[i, , drop = FALSE])
  }
  boxes
}

type_inline_lines <- function(g, boxes, line, align, width, height, shift) {
  # The shaper returns glyphs by input run. Visual order comes from positions.
  # Use the pen start of each object, then translate every glyph to its right
  # by the difference between the object's measured and nominal advances.
  is_object <- lengths(boxes)[g$style] > 0L
  markers <- which(is_object)
  expected <- which(lengths(boxes) > 0L)
  if (!identical(sort(g$style[markers]), expected)) {
    stop("An inline formula must occupy one shaping cluster. ",
         "Separate it from combining marks or joiners.", call. = FALSE)
  }
  adjustments <- numeric(nrow(g))
  advances <- g$advance
  extra_top <- extra_bottom <- line_width <- numeric(max(line))
  for (l in unique(line)) {
    extra_top[l] <- max(0, shift[line == l])
    extra_bottom[l] <- max(0, -shift[line == l])
  }
  objects <- vector("list", length(markers))
  for (i in seq_along(markers)) {
    j <- markers[i]
    box <- boxes[[g$style[j]]]
    l <- line[j]
    right <- line == l & g$x_offset >= g$x_offset[j] + advances[j]
    right[j] <- FALSE
    adjustments[right] <- adjustments[right] + box$width - advances[j]
    g$advance[j] <- box$width
    extra_top[l] <- max(extra_top[l], box$ascent + shift[j] - g$ascender[j])
    rule_depth <- if (g$underline[j]) 0.14 * g$font_size[j] else 0
    extra_bottom[l] <- max(extra_bottom[l],
                           box$descent - shift[j] + rule_depth + g$descender[j])
    objects[[i]] <- box
  }
  g$x_offset <- g$x_offset + adjustments
  for (l in unique(line)) {
    indices <- which(line == l & g$advance > 0)
    if (length(indices)) line_width[l] <- max(g$x_offset[indices] + g$advance[indices])
  }
  natural_width <- max(line_width)
  box_width <- max(width, natural_width)
  align_factor <- switch(align, left = 0, center = 0.5, right = 1)
  g$x_offset <- g$x_offset + (box_width - line_width[line]) * align_factor
  # Increase the line box on the affected side of the baseline only. This
  # keeps neighbouring lines clear even for successive nested fractions.
  g$y_offset <- g$y_offset + type_line_offsets(line, extra_top, extra_bottom)
  for (i in seq_along(markers)) {
    j <- markers[i]
    objects[[i]]$x <- g$x_offset[j]
    objects[[i]]$baseline <- g$y_offset[j]
    objects[[i]]$line <- line[j]
    objects[[i]]$style <- g$style[j]
    objects[[i]]$underline <- g$underline[j]
    objects[[i]]$strike <- g$strike[j]
  }
  list(glyphs = g[!is_object, , drop = FALSE], objects = objects,
       width = box_width, natural_width = natural_width,
       height = height + sum(extra_top + extra_bottom))
}

# Paragraphs resolve their own base reading direction. Only the finished boxes
# are stacked. Logical cluster offsets in the combined result count code points
# in the returned, wrapped text, including the two paragraph separators.
type_paragraph_layout <- function(runs, chars, ids, breaks, width, lang, direction,
                                  align, lineheight, paragraph_spacing) {
  start <- c(1L, breaks + 2L)
  end <- c(breaks - 1L, length(chars))
  parts <- vector("list", length(start))
  for (i in seq_along(start)) {
    if (start[i] <= end[i]) {
      positions <- seq.int(start[i], end[i])
      indices <- ids[positions]
      source_ids <- unique(indices)
      local_runs <- runs[source_ids, , drop = FALSE]
      local_runs$text <- vapply(split(chars[positions], factor(indices, levels = unique(indices))),
                                paste0, "", collapse = "", USE.NAMES = FALSE)
    } else {
      source_ids <- 1L
      local_runs <- runs[1L, , drop = FALSE]
      local_runs$text <- ""
      if (!is.null(local_runs$math)) local_runs$math <- list(NULL)
    }
    parts[[i]] <- type_layout(local_runs, width, lang, direction, align, lineheight)
    if (nrow(parts[[i]]$glyphs)) {
      parts[[i]]$glyphs$style <- source_ids[parts[[i]]$glyphs$style]
    }
    for (j in seq_along(parts[[i]]$objects)) {
      parts[[i]]$objects[[j]]$style <- source_ids[parts[[i]]$objects[[j]]$style]
    }
  }
  widths <- vapply(parts, "[[", 0, "width")
  heights <- vapply(parts, "[[", 0, "height")
  gap <- paragraph_spacing + max(0, lineheight - 1) * runs$size[1L]
  bottom <- rev(cumsum(rev(heights + gap))) - heights - gap
  x <- (max(widths) - widths) * switch(align, left = 0, center = 0.5, right = 1)
  line_offset <- char_offset <- 0L
  for (i in seq_along(parts)) {
    part <- parts[[i]]
    g <- part$glyphs
    if (nrow(g)) {
      g$glyph <- g$glyph + char_offset
      g$line <- g$line + line_offset
      g$x_offset <- g$x_offset + x[i]
      g$y_offset <- g$y_offset + bottom[i]
      parts[[i]]$glyphs <- g
    }
    for (j in seq_along(part$objects)) {
      part$objects[[j]]$baseline <- part$objects[[j]]$baseline + bottom[i]
      part$objects[[j]]$x <- part$objects[[j]]$x + x[i]
      part$objects[[j]]$line <- part$objects[[j]]$line + line_offset
    }
    parts[[i]]$objects <- part$objects
    line_offset <- line_offset + stringi::stri_count_fixed(part$lines, "\n") + 2L
    char_offset <- char_offset + nchar(part$lines) + 2L
  }
  glyph_lists <- lapply(parts, "[[", "glyphs")
  nonempty <- vapply(glyph_lists, nrow, integer(1)) > 0L
  glyphs <- if (any(nonempty)) do.call(rbind, glyph_lists[nonempty]) else glyph_lists[[1L]]
  directions <- vapply(parts, "[[", logical(1), "ltr")
  list(glyphs = glyphs, objects = unlist(lapply(parts, "[[", "objects"), recursive = FALSE),
       width = max(widths), height = sum(heights) + gap * (length(parts) - 1L),
       lines = paste0(vapply(parts, "[[", "", "lines"), collapse = "\n\n"),
       ltr = directions[1L], paragraph_ltr = directions)
}
