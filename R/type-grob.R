#' Draw a styled multilingual label
#'
#' Markdown supports emphasis, paragraphs, inline code and line breaks.
#' Inline b, i, strong, em, u, s, del, code, sup, sub, br and span tags are
#' supported. Spans accept color (hex),
#' font-family (a local family), font-size (pt), font-weight (normal or bold),
#' font-style and text-decoration (none, underline or line-through).
#' Images, links and external resources are
#' rejected. Paint changes preserve whole-paragraph shaping. A colour change
#' within one ligature uses the colour at its first source character.
#'
#' The device must support positioned glyphs. Examples include ragg PNG and
#' R Cairo PDF and SVG. Text and font fallback depend on the local fonts.
#' A width includes the horizontal padding. An indivisible segment wider than
#' the requested width keeps its natural width and produces a warning.
#' Lao, Thai, Khmer and Myanmar use ICU root line-break rules with
#' script-selected dictionaries. Other supplied locales request ICU tailoring.
#'
#' @param label One character string. For formulas use one plotmath string
#'   or a length-one expression.
#' @param format Input grammar. Use `"plain"` for literal text, `"markdown"`
#'   for the documented markup subset, or `"mixed"` for markup with plotmath.
#'   In mixed mode a matched pair of single dollar signs encloses an inline
#'   expression. A display expression occupies its own block.
#' @param x,y Position in grid units, or a number in normalized parent units.
#' @param width Optional scalar grid unit for language-aware line wrapping.
#' @param hjust,vjust Numeric horizontal and vertical anchor. Zero and one
#'   select opposite edges. Values outside this interval provide extra offset.
#' @param align Alignment of lines, one of left, center and right.
#' @param angle Counterclockwise rotation in degrees.
#' @param family Local font family. Generic sans, serif and mono are supported.
#' @param size Font size in big points (1/72 inch).
#' @param colour Foreground colour.
#' @param face One of plain, bold, italic or bold.italic.
#' @param lineheight Positive line-height multiplier.
#' @param paragraph_spacing Additional space between paragraphs, in big points.
#' @param lang Optional ICU locale or BCP 47 language tag for line breaks.
#' @param text_direction Base reading direction, auto, ltr or rtl.
#' @param padding A scalar grid unit or four units in top, right, bottom,
#'   left order.
#' @param fill,border Background and border colours. NA leaves them transparent.
#' @param radius A scalar nonnegative grid unit for corner rounding.
#' @return A grid grob. Its width and height include padding and rotation.
#' @seealso [geom_markup()], [element_markup()], [formula_grob()].
#' @examples
#' note <- markup_grob("One **estimate** per group", width = grid::unit(36, "mm"))
#' grid::grobWidth(note)
#' estimate <- markup_grob("Mean $frac(sum(x[i], i == 1, n), n)$", format = "mixed")
#' grid::grobHeight(estimate)
#' @export
markup_grob <- function(label, format = c("markdown", "plain", "mixed"), x = 0.5, y = 0.5,
                        width = NULL, hjust = 0.5, vjust = 0.5, align = "left",
                        angle = 0, family = "sans", size = 12, colour = "black",
                        face = "plain", lineheight = 1.15, lang = NULL,
                        text_direction = "auto", padding = grid::unit(0, "pt"),
                        fill = NA, border = NA, radius = grid::unit(0, "pt"),
                        paragraph_spacing = 0) {
  is_number <- function(z) length(z) == 1L && is.numeric(z) && is.finite(z)
  if (!all(vapply(list(size, lineheight, angle, hjust, vjust), is_number, logical(1))) ||
      size <= 0 || lineheight <= 0) {
    stop("Use positive size and lineheight, a finite angle and finite numeric anchors.")
  }
  if (!is_number(paragraph_spacing) || paragraph_spacing < 0) {
    stop("paragraph_spacing must be a finite nonnegative number of big points.")
  }
  as_position <- function(value) {
    if (is_number(value)) return(grid::unit(value, "npc"))
    if (grid::is.unit(value) && length(value) == 1L) return(value)
    stop("Each anchor position must be one finite coordinate or grid unit.")
  }
  if (!is.character(family) || length(family) != 1L || is.na(family)) {
    stop("Supply one local font family.")
  }
  if (!is.null(lang) && (!is.character(lang) || length(lang) != 1L ||
                         is.na(lang) || !nzchar(lang))) stop("Supply one language tag.")
  if (!is.null(width) && !(grid::is.unit(width) && length(width) == 1L)) {
    stop("width must be one grid unit.")
  }
  if (!grid::is.unit(padding) || !length(padding) %in% c(1L, 4L) ||
      !grid::is.unit(radius) || length(radius) != 1L ||
      any(as.numeric(padding) < 0) || as.numeric(radius) < 0) {
    stop("Supply nonnegative grid units for padding and radius.")
  }
  for (cval in list(colour, fill, border)) {
    if (length(cval) != 1L) stop("Supply scalar text, fill and border colours.")
    grDevices::col2rgb(cval)
  }
  if (is.na(colour)) colour <- "transparent"
  align <- match.arg(align, c("left", "center", "right"))
  text_direction <- match.arg(text_direction, c("auto", "ltr", "rtl"))
  style <- type_style(family, size, colour, face)
  format <- match.arg(format)
  runs <- if (format == "mixed") type_math_runs(label, style) else type_runs(label, style, format)
  declared <- setdiff(unique(runs$family), c("", "sans", "serif", "mono", "symbol"))
  if (length(declared)) {
    matched <- systemfonts::font_info(family = declared)
    differs <- !font_family_available(declared, matched)
    if (any(differs)) {
      warning("Local font substitution: ",
              paste(paste(declared[differs], "->", matched$family[differs]), collapse = ", "),
              ". Use font_check() to inspect coverage or choose an installed family.",
              call. = FALSE)
    }
  }
  grid::gTree(x = as_position(x), y = as_position(y), runs = runs, width = width,
              angle = angle, hjust = hjust, vjust = vjust, align = align,
              lineheight = lineheight, lang = if (is.null(lang)) "root" else lang,
              direction = text_direction, padding = rep(padding, length.out = 4L),
              fill = fill, border = border, radius = radius, paragraph_spacing = paragraph_spacing,
              cl = "forma_markup")
}

#' @importFrom grid widthDetails
#' @export
widthDetails.forma_markup <- function(x) {
  box <- type_measure(x)$box
  angle <- x$angle * pi / 180
  grid::unit(sum(box * abs(c(cos(angle), sin(angle)))), "bigpts")
}

#' @importFrom grid heightDetails
#' @export
heightDetails.forma_markup <- function(x) {
  box <- type_measure(x)$box
  angle <- x$angle * pi / 180
  grid::unit(sum(box * abs(c(sin(angle), cos(angle)))), "bigpts")
}

#' @importFrom grid makeContent
#' @export
makeContent.forma_markup <- function(x) {
  layout <- type_measure(x)
  g <- layout$glyphs
  point <- function(z) grid::unit(z, "bigpts")
  box <- grid::viewport(x = x$x, y = x$y, width = point(layout$box[1L]),
                        height = point(layout$box[2L]), just = c(x$hjust, x$vjust),
                        angle = x$angle)
  background <- grid::roundrectGrob(r = x$radius, gp = grid::gpar(fill = x$fill, col = x$border))
  children <- list(background)
  left <- layout$padding[4L]
  bottom <- layout$padding[3L]
  if (nrow(g)) {
    if (!isTRUE(grDevices::dev.capabilities("glyphs")$glyphs)) {
      stop(forma_device_info()$advice, call. = FALSE)
    }
    fonts <- type_font_list(g)
    positions <- grDevices::glyphInfo(id = g$index, x = g$x_offset, y = g$y_offset,
                                      font = fonts$index, size = g$font_size,
                                      fontList = fonts$fonts, width = layout$width,
                                      height = layout$height, hAnchor = c(left = 0),
                                      vAnchor = c(bottom = 0),
                                      col = g$colour)
    children[[2L]] <- grid::glyphGrob(positions, x = point(left), y = point(bottom),
                                       hjust = "left", vjust = "bottom")
    for (decoration in c("underline", "strike")) {
      under <- g[g[[decoration]] & g$advance > 0, , drop = FALSE]
      if (!nrow(under)) next
      # Draw at visual glyph positions on each line. Combining marks have
      # zero advance. A wrapped or bidi span may have disjoint visual pieces.
      offset <- if (decoration == "underline") -0.1 else 0.3
      rule_y <- bottom + under$y_offset + offset * under$font_size
      children[[length(children) + 1L]] <- grid::segmentsGrob(
        x0 = point(left + under$x_offset), x1 = point(left + under$x_offset + under$advance),
        y0 = point(rule_y), y1 = point(rule_y),
        gp = grid::gpar(col = under$colour, lwd = 0.065 * under$font_size, lineend = "butt")
      )
    }
  }
  for (object in layout$objects) {
    children[[length(children) + 1L]] <- grid::editGrob(
      object$grob, x = point(left + object$x),
      y = point(bottom + object$baseline - object$descent)
    )
    if (object$underline || object$strike) {
      gp <- object$grob$gp
      offsets <- c(if (object$underline) -object$descent - 0.1 * gp$fontsize,
                   if (object$strike) 0.3 * gp$fontsize)
      y <- point(bottom + object$baseline + offsets)
      children[[length(children) + 1L]] <- grid::segmentsGrob(
        x0 = point(left + object$x), x1 = point(left + object$x + object$width),
        y0 = y, y1 = y, gp = grid::gpar(col = gp$col, lwd = 0.065 * gp$fontsize,
                                        lineend = "butt")
      )
    }
  }
  inner <- grid::gTree(children = do.call(grid::gList, children), vp = box)
  grid::setChildren(x, grid::gList(inner))
}

#' Draw a mathematical expression
#'
#' Supports identifiers (including Greek letters), arithmetic and comparison
#' operators, subscripts, powers, fractions, roots, sums, integrals, limits,
#' accents, and common probability notation such as `Pr(X <= x)`.
#' A formula is validated and passed unevaluated to plotmath. For example,
#' `"lim(f(x), x %->% 0)"` places a limit beneath the operator.
#' Matrices, cases and aligned systems are outside this grammar. Use
#' `markup_grob(format = "mixed")` for prose around an equation.
#' @inheritParams markup_grob
#' @param gp Graphical parameters passed to grid.
#' @return A grid text grob containing a plotmath expression.
#' @seealso [geom_formula()], [element_formula()], [markup_grob()].
#' @examples
#' formula_grob("frac(x[i] - mu, sigma)")
#' @export
formula_grob <- function(label, x = 0.5, y = 0.5, hjust = 0.5, vjust = 0.5,
                         angle = 0, gp = grid::gpar()) {
  grid::textGrob(type_formula(label), x = x, y = y, hjust = hjust, vjust = vjust,
                 rot = angle, gp = gp)
}
