# The shaper sees one paragraph ID. Paint-only changes are deliberately
# excluded from the list of attributes that split a shaping run.
type_shape <- function(chars, style_id, runs, align, direction, lineheight) {
  if (!length(chars)) {
    spans <- 1L
    texts <- ""
  } else {
    metric_id <- style_id
    if (nrow(runs) > 1L) {
      attrs <- runs[c("family", "size", "bold", "italic")]
      changed <- lapply(attrs, function(value) value[-1L] != value[-length(value)])
      metric_id <- cumsum(c(TRUE, Reduce(`|`, changed)))[style_id]
    }
    groups <- cumsum(c(TRUE, diff(metric_id) != 0L))
    starts <- !duplicated(groups)
    spans <- style_id[starts]
    texts <- vapply(split(chars, factor(groups, levels = unique(groups))),
                    paste0, "", collapse = "", USE.NAMES = FALSE)
  }
  textshaping::shape_text(texts, id = rep.int(1L, length(texts)),
                          family = runs$family[spans], size = runs$size[spans],
                          italic = runs$italic[spans],
                          weight = ifelse(runs$bold[spans], "bold", "normal"),
                          align = align, direction = direction,
                          lineheight = lineheight, res = 72)
}

type_wrap_breaks <- function(chars, advances, width, lang) {
  if (!length(chars)) return(integer())
  text <- paste0(chars, collapse = "")
  boundaries <- i18n_line_boundaries(text, lang)
  ends <- boundaries[, 2L]
  starts <- boundaries[, 1L]
  cumulative <- c(0, cumsum(advances))
  out <- integer(length(ends))
  count <- 0L
  line.start <- 1L
  for (i in seq_along(ends)) {
    # ICU includes trailing space in a line-break token. Its trailing advance
    # is not visible ink, but counting it gives a conservative fit.
    if (starts[i] > line.start && cumulative[ends[i] + 1L] - cumulative[line.start] > width) {
      count <- count + 1L
      out[count] <- starts[i] - 1L
      line.start <- starts[i]
    }
    if (chars[ends[i]] %in% c("\n", "\u2028", "\u2029")) line.start <- ends[i] + 1L
  }
  out[seq_len(count)]
}

type_layout <- function(runs, width = NULL, lang = "root", direction = "auto",
                        align = "left", lineheight = 1.15, paragraph_spacing = 0) {
  text <- paste0(runs$text, collapse = "")
  chars <- strsplit(text, "", fixed = TRUE)[[1L]]
  style_id <- rep.int(seq_len(nrow(runs)), nchar(runs$text, type = "chars"))
  breaks <- gregexpr("\n\n", text, fixed = TRUE)[[1L]]
  if (breaks[1L] > 0) {
    return(type_paragraph_layout(runs, chars, style_id, breaks, width, lang, direction,
                                 align, lineheight, paragraph_spacing))
  }
  boxes <- type_math_boxes(runs)
  has_math <- any(lengths(boxes) > 0L)
  shaping_align <- if (has_math) "left" else align
  shape_paragraph <- function(chars, ids, reading_direction) {
    shape <- type_shape(chars, ids, runs, shaping_align, reading_direction, lineheight)
    if (has_math) {
      # A local font can give U+FFFC no advance. The visual positions of two
      # adjacent zero-width objects would then be indistinguishable. A visible
      # ASCII neutral of the same bidi class gives each object a unique slot.
      marks <- which(chars == "\uFFFC" & lengths(boxes)[ids] > 0L)
      cells <- match(marks, shape$shape$glyph)
      if (anyNA(cells) || any(shape$shape$advance[cells] <= 0)) {
        chars[marks] <- "|"
        shape <- type_shape(chars, ids, runs, shaping_align, reading_direction, lineheight)
        cells <- match(marks, shape$shape$glyph)
        if (anyNA(cells) || any(shape$shape$advance[cells] <= 0)) {
          stop("The local font cannot position inline math. Choose another font family.")
        }
      }
    }
    shape
  }
  shape <- shape_paragraph(chars, style_id, direction)
  if (!is.null(width) && length(chars)) {
    advance <- numeric(length(chars))
    if (nrow(shape$shape)) {
      # A HarfBuzz cluster can produce several positioned glyphs.
      by_cluster <- rowsum(shape$shape$advance, shape$shape$glyph, reorder = FALSE)
      advance[as.integer(rownames(by_cluster))] <- by_cluster[, 1L]
    }
    if (has_math) {
      for (i in which(lengths(boxes) > 0L)) advance[style_id == i] <- boxes[[i]]$width
    }
    breaks <- type_wrap_breaks(chars, advance, width, lang)
    if (length(breaks)) {
      repeat_count <- 1L + (seq_along(chars) %in% breaks)
      indices <- rep.int(seq_along(chars), repeat_count)
      chars <- chars[indices]
      chars[duplicated(indices)] <- "\n"
      style_id <- style_id[indices]
      # Keep the paragraph base direction when a line starts with a digit.
      base.direction <- if (shape$metrics$ltr[1L]) "ltr" else "rtl"
      shape <- shape_paragraph(chars, style_id, base.direction)
    }
  }
  glyphs <- as.data.frame(shape$shape)
  metrics <- shape$metrics
  text.width <- metrics$width[1L]
  content.width <- if (is.null(width)) text.width else max(width, text.width)
  offset <- (content.width - text.width) * switch(align, left = 0, center = 0.5, right = 1)
  if (nrow(glyphs)) {
    styles <- style_id[glyphs$glyph]
    glyphs$style <- styles
    glyphs$colour <- runs$colour[styles]
    glyphs$underline <- runs$underline[styles]
    glyphs$strike <- if (is.null(runs$strike)) FALSE else runs$strike[styles]
    glyphs$line <- (1L + cumsum(chars == "\n"))[glyphs$glyph]
    missing_glyph <- glyphs$index == 0L & lengths(boxes)[styles] == 0L
    if (any(missing_glyph)) {
      missing <- unique(chars[glyphs$glyph[missing_glyph]])
      ids <- sprintf("U+%04X", utf8ToInt(paste0(missing, collapse = "")))
      warning("No available font mapped ", paste(ids, collapse = ", "),
              ". Choose a local family with these glyphs or install a suitable font.",
              call. = FALSE)
    }
    if (!has_math) glyphs$x_offset <- glyphs$x_offset + offset
    glyphs$y_offset <- glyphs$y_offset + runs$shift[styles]
  }
  height <- metrics$height[1L]
  objects <- list()
  if (has_math) {
    inline <- type_inline_lines(glyphs, boxes, glyphs$line, align, width, height,
                                runs$shift[glyphs$style])
    glyphs <- inline$glyphs
    objects <- inline$objects
    text.width <- inline$natural_width
    content.width <- inline$width
    height <- inline$height
  } else if (nrow(glyphs) && any(runs$shift != 0)) {
    shifts <- runs$shift[glyphs$style]
    top <- bottom <- numeric(max(glyphs$line))
    for (l in unique(glyphs$line)) {
      top[l] <- max(0, shifts[glyphs$line == l])
      bottom[l] <- max(0, -shifts[glyphs$line == l])
    }
    glyphs$y_offset <- glyphs$y_offset + type_line_offsets(glyphs$line, top, bottom)
    height <- height + sum(top + bottom)
  }
  if (!is.null(width) && text.width > width + 0.25) {
    warning("An unbreakable label segment exceeds the available width. ",
            "Widen the box, reduce the font size or add an explicit line break.", call. = FALSE)
  }
  list(glyphs = glyphs, objects = objects, width = content.width, height = height,
       lines = paste0(chars, collapse = ""), ltr = metrics$ltr[1L])
}

type_font_list <- function(glyphs) {
  key <- paste(glyphs$font_path, glyphs$font_index, sep = "\r")
  files <- glyphs[!duplicated(key), c("font_path", "font_index")]
  index <- match(key, unique(key))
  info <- systemfonts::font_info(path = files$font_path, index = files$font_index)
  fonts <- lapply(seq_len(nrow(files)), function(i) {
    grDevices::glyphFont(files$font_path[i], files$font_index[i], info$family[i],
                         if (info$bold[i]) 700 else 400,
                         if (info$italic[i]) "italic" else "normal", PSname = info$name[i])
  })
  list(index = index, fonts = do.call(grDevices::glyphFontList, fonts))
}

type_measure <- function(x) {
  pad <- vapply(1:4, function(i) {
    convert <- if (i %% 2L) grid::convertHeight else grid::convertWidth
    convert(x$padding[i], "bigpts", valueOnly = TRUE)
  }, 0)
  width <- NULL
  if (!is.null(x$width)) {
    width <- grid::convertWidth(x$width, "bigpts", valueOnly = TRUE) - sum(pad[c(2, 4)])
    if (!is.finite(width) || width <= 0) stop("The text width must exceed its horizontal padding.")
  }
  # Registry and device font mappings can change for an already-created grob.
  # Both the grid metrics and the positioned glyphs belong to this measurement.
  layout <- type_layout(x$runs, width, x$lang, x$direction, x$align, x$lineheight,
                        if (is.null(x$paragraph_spacing)) 0 else x$paragraph_spacing)
  layout$padding <- pad
  layout$box <- c(layout$width + sum(pad[c(2, 4)]), layout$height + sum(pad[c(1, 3)]))
  layout
}

type_line_offsets <- function(line, top, bottom) {
  (rev(cumsum(rev(bottom + top))) - top)[line]
}
