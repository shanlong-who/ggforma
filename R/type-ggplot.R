#' Add multilingual labels or mathematical formulas to a plot
#'
#' Both layers understand x, y and label. Size uses millimetres, as in
#' ggplot2 text layers. Family, colour, alpha, fontface, hjust, vjust and
#' angle are aesthetics. Markup also supports lineheight. Reading direction
#' affects text alone. Data positions pass through the panel coordinates.
#' Use `geom_markup_label()` for a measured, padded box with a mapped fill.
#' The border is a fixed colour. Box width, padding and radius use grid units.
#' Line alignment is independent of the hjust and vjust anchor aesthetics.
#' @inheritParams markup_grob
#' @inheritParams ggplot2::geom_text
#' @param border Fixed outline colour of a boxed label. Set to NA for a
#'   transparent outline.
#' @param ... Additional layer parameters or fixed aesthetics.
#' @return A ggplot2 layer.
#' @importFrom rlang .data
#' @seealso [markup_grob()], [formula_grob()], [element_markup()].
#' @examples
#' ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
#'   ggplot2::geom_point() + annotate_formula(4, 30, "frac(x[i], sigma)")
#' labels <- data.frame(x = 1:2, y = 1, site = c("**North**", "**South**"),
#'                      expression = c("x[1]", "x[2]"))
#' p <- ggplot2::ggplot(labels, ggplot2::aes(x, y)) +
#'   geom_markup(ggplot2::aes(label = site)) +
#'   geom_markup_label(ggplot2::aes(y = y + 1, label = site), fill = "grey95") +
#'   geom_formula(ggplot2::aes(y = y - 1, label = expression)) +
#'   annotate_markup(1.5, 2.5, "Two **sites**")
#' ggplot2::layer_data(p, 1L)[c("x", "y", "label")]
#' @export
geom_markup <- function(mapping = NULL, data = NULL, stat = "identity",
                        position = "identity", ..., format = "markdown", width = NULL,
                        lang = NULL, text_direction = "auto", na.rm = FALSE,
                        show.legend = NA, inherit.aes = TRUE,
                        align = "left", paragraph_spacing = 0) {
  layer <- ggplot2::layer(geom = GeomFormaText, stat = stat, position = position, mapping = mapping,
                 data = data, inherit.aes = inherit.aes, show.legend = show.legend,
                 params = list(..., format = format, width = width, lang = lang,
                               text_direction = text_direction, math = FALSE, na.rm = na.rm,
                               align = align, paragraph_spacing = paragraph_spacing))
  attr(layer, "ggforma_text_format") <- if (identical(format, "plain")) "text" else "markup"
  layer
}

#' @rdname geom_markup
#' @export
geom_markup_label <- function(mapping = NULL, data = NULL, stat = "identity",
                              position = "identity", ..., format = "markdown", width = NULL,
                              lang = NULL, text_direction = "auto",
                              padding = grid::unit(1.5, "mm"), radius = grid::unit(1, "mm"),
                              border = "grey50", na.rm = FALSE, show.legend = NA,
                              inherit.aes = TRUE) {
  geom_markup(mapping, data, stat, position, ..., format = format, width = width,
              lang = lang, text_direction = text_direction, padding = padding,
              radius = radius, border = border, boxed = TRUE, na.rm = na.rm,
              show.legend = show.legend, inherit.aes = inherit.aes)
}

#' @rdname geom_markup
#' @export
geom_formula <- function(mapping = NULL, data = NULL, stat = "identity",
                         position = "identity", ..., na.rm = FALSE, show.legend = NA,
                         inherit.aes = TRUE) {
  layer <- ggplot2::layer(geom = GeomFormaText, stat = stat, position = position, mapping = mapping,
                 data = data, inherit.aes = inherit.aes, show.legend = show.legend,
                 params = list(..., math = TRUE, na.rm = na.rm))
  attr(layer, "ggforma_text_format") <- "formula"
  layer
}

#' @rdname geom_markup
#' @export
annotate_markup <- function(x, y, label, ..., format = "markdown", width = NULL,
                            lang = NULL, text_direction = "auto") {
  data <- data.frame(x = x, y = y, label = label, stringsAsFactors = FALSE)
  geom_markup(ggplot2::aes(x = .data$x, y = .data$y, label = .data$label), data = data,
              ..., format = format, width = width, lang = lang, text_direction = text_direction,
              inherit.aes = FALSE, show.legend = FALSE)
}

#' @rdname geom_markup
#' @export
annotate_formula <- function(x, y, label, ...) {
  if (is.expression(label)) label <- vapply(label, function(x) paste(deparse(x), collapse = " "), "")
  layer <- ggplot2::annotate(GeomFormaText, x = x, y = y, label = label, ..., math = TRUE)
  attr(layer, "ggforma_text_format") <- "formula"
  layer
}

GeomFormaText <- ggplot2::ggproto("GeomFormaText", ggplot2::Geom,
  required_aes = c("x", "y", "label"),
  default_aes = ggplot2::aes(colour = "black", alpha = NA, size = 3.88, family = "",
                             fontface = "plain", angle = 0, hjust = 0.5, vjust = 0.5,
                             lineheight = 1.15, fill = "white"),
  draw_key = function(data, params, size) {
    if (isTRUE(params$boxed)) return(ggplot2::draw_key_label(data, params, size))
    ggplot2::draw_key_text(data, params, size)
  },
  draw_panel = function(data, panel_params, coord, format = "markdown", width = NULL,
                        lang = NULL, text_direction = "auto", math = FALSE, na.rm = FALSE,
                        align = "left", paragraph_spacing = 0, boxed = FALSE,
                        padding = grid::unit(0, "pt"), radius = grid::unit(0, "pt"),
                        border = NA) {
    data <- coord$transform(data, panel_params)
    labels <- lapply(seq_len(nrow(data)), function(i) {
      row <- data[i, , drop = FALSE]
      col <- row$colour
      if (!is.na(row$alpha)) col <- grDevices::adjustcolor(col, alpha.f = row$alpha)
      x <- grid::unit(row$x, "native")
      y <- grid::unit(row$y, "native")
      size <- row$size * 72.27 / 25.4
      if (math) {
        return(formula_grob(row$label, x, y, row$hjust, row$vjust, row$angle,
                            grid::gpar(col = col, fontfamily = row$family,
                                       fontface = row$fontface, fontsize = size)))
      }
      markup_grob(as.character(row$label), format, x, y, width, row$hjust, row$vjust,
                  angle = row$angle, family = row$family, size = size, colour = col,
                  face = row$fontface, lineheight = row$lineheight, lang = lang,
                  text_direction = text_direction, align = align, paragraph_spacing = paragraph_spacing,
                  padding = padding, radius = radius, border = border,
                  fill = if (boxed) row$fill else NA)
    })
    grid::gTree(children = do.call(grid::gList, labels))
  }
)

#' Styled text and formula theme elements
#'
#' Use these elements in the slots that draw a label, for example plot.title,
#' axis.title.x, axis.text.y, legend.text or strip.text.x. Standard font
#' properties and margins inherit from the enclosing theme. Each label is
#' shaped and measured separately. Numeric tick positions stay unchanged.
#' @param ... Arguments passed to ggplot2::element_text().
#' @inheritParams markup_grob
#' @return A ggplot2 text theme element.
#' @seealso [geom_markup()], [markup_grob()], [formula_grob()].
#' @examples
#' ggplot2::theme(plot.title = element_markup(face = "bold"))
#' ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
#'   ggplot2::geom_point() + ggplot2::labs(y = "frac(miles, gallons)") +
#'   ggplot2::theme(axis.title.y = element_formula())
#' @export
element_markup <- function(..., format = "markdown", width = NULL, lang = NULL,
                           text_direction = "auto", align = "left", paragraph_spacing = 0) {
  type_element(ggplot2::element_text(...), format, width, lang, text_direction,
               align, paragraph_spacing)
}

#' @rdname element_markup
#' @export
element_formula <- function(...) {
  type_element(ggplot2::element_text(...), "formula", NULL, NULL, "auto")
}

# Keep optional rendering settings together. A native text parent provides the
# usual theme properties; only a forma element supplies these renderer settings.
type_element <- S7::new_class(
  "forma_text_element", parent = ggplot2::element_text, package = "ggforma",
  properties = list(forma_options = S7::class_list),
  constructor = function(base, format, width, lang, direction,
                         align = "left", paragraph_spacing = 0) {
    options <- list(format = match.arg(format, c("plain", "markdown", "mixed", "formula")),
                    width = width, lang = lang, align = align, paragraph_spacing = paragraph_spacing,
                    text_direction = match.arg(direction, c("auto", "ltr", "rtl")))
    S7::new_object(base, forma_options = options)
  }
)

#' @importFrom ggplot2 element_grob
#' @rawNamespace S3method(element_grob, "ggforma::forma_text_element", draw_forma_text_element)
draw_forma_text_element <- function(element, label = "", x = NULL, y = NULL,
                                            family = NULL, face = NULL, colour = NULL,
                                            size = NULL, hjust = NULL, vjust = NULL,
                                            angle = NULL, lineheight = NULL, margin = NULL,
                                            margin_x = TRUE, margin_y = TRUE, ...) {
  if (!length(label)) return(grid::nullGrob())
  settings <- element$forma_options
  value <- function(override, name, default) {
    if (!is.null(override)) return(override)
    if (!is.null(element[[name]])) return(element[[name]])
    default
  }
  family <- value(family, "family", "sans")
  face <- value(face, "face", "plain")
  colour <- value(colour, "colour", "black")
  size <- value(size, "size", 12)
  hj <- value(hjust, "hjust", 0.5)
  vj <- value(vjust, "vjust", 0.5)
  angle <- value(angle, "angle", 0)
  lineheight <- value(lineheight, "lineheight", 1.15)
  margin <- value(margin, "margin", grid::unit(rep(0, 4), "pt"))
  if (!margin_x) margin[c(2, 4)] <- grid::unit(0, "pt")
  if (!margin_y) margin[c(1, 3)] <- grid::unit(0, "pt")
  n <- length(label)
  as_units <- function(values, default) {
    if (is.null(values)) values <- default
    if (!grid::is.unit(values)) values <- grid::unit(values, "npc")
    rep(values, length.out = n)
  }
  # Justification is defined in the label's frame; rotate it into the panel
  # when ggplot2 supplies only one absolute position (e.g. the y-axis title).
  angle_rad <- rep(angle, length.out = n) * pi / 180
  rotated_h <- 0.5 + (hj - 0.5) * cos(angle_rad) - (vj - 0.5) * sin(angle_rad)
  rotated_v <- 0.5 + (hj - 0.5) * sin(angle_rad) + (vj - 0.5) * cos(angle_rad)
  x <- as_units(x, rotated_h)
  y <- as_units(y, rotated_v)
  scalar_at <- function(z, i) z[(i - 1L) %% length(z) + 1L]
  make <- function(i) {
    h <- scalar_at(hj, i)
    v <- scalar_at(vj, i)
    horizontal <- rotated_h[i]
    vertical <- rotated_v[i]
    xp <- x[i] + (1 - horizontal) * margin[4L] - horizontal * margin[2L]
    yp <- y[i] + (1 - vertical) * margin[3L] - vertical * margin[1L]
    if (identical(settings$format, "formula")) {
      return(formula_grob(label[i], xp, yp, h, v, scalar_at(angle, i),
                          grid::gpar(fontfamily = scalar_at(family, i),
                                     fontsize = scalar_at(size, i), col = scalar_at(colour, i),
                                     fontface = scalar_at(face, i))))
    }
    markup_grob(as.character(label[i]), settings$format, xp, yp, settings$width, h, v,
                angle = scalar_at(angle, i), family = scalar_at(family, i),
                size = scalar_at(size, i), colour = scalar_at(colour, i),
                face = scalar_at(face, i), lineheight = scalar_at(lineheight, i),
                lang = settings$lang, text_direction = settings$text_direction,
                align = if (is.null(settings$align)) "left" else settings$align,
                paragraph_spacing = if (is.null(settings$paragraph_spacing)) 0 else settings$paragraph_spacing)
  }
  children <- lapply(seq_len(n), make)
  grid::gTree(children = do.call(grid::gList, children), margin = margin, cl = "forma_text_group")
}

#' @importFrom grid widthDetails
#' @export
widthDetails.forma_text_group <- function(x) {
  widths <- lapply(as.list(x$children), grid::grobWidth)
  do.call(grid::unit.pmax, widths) + x$margin[2] + x$margin[4]
}

#' @importFrom grid heightDetails
#' @export
heightDetails.forma_text_group <- function(x) {
  heights <- lapply(as.list(x$children), grid::grobHeight)
  do.call(grid::unit.pmax, heights) + x$margin[1] + x$margin[3]
}
