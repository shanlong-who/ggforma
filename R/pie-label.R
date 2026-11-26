#' Label sectors or centres of Cartesian pies
#'
#' This layer uses the same panel, centre, category and angle calculation as
#' [geom_pie()]. Supply the same mappings and geometry settings to both layers.
#' Its default label is a localized percentage for sectors or the localized
#' total for each centre. A centre callback receives all sectors of one pie
#' and returns one string. Mapped centre text styles must be constant per pie.
#' Pass after-stat mappings to style or label the resulting rows.
#' @inheritParams geom_pie
#' @inheritParams ggpie
#' @inheritParams markup_grob
#' @param placement Where to place labels: inside sectors, outside sectors, or
#'   once per pie at its original centre.
#' @param label Sector mode or callback as in [ggpie()]. For a centre, use
#'   `"total"`, one literal string, or a function of the sector table.
#' @param label_radius Optional numeric fraction measured from inner to outer
#'   radius. Defaults to 0.5 inside or an outside anchor at 1.14 outer radii.
#' @param check_overlap Hide overlapping labels in this layer and panel.
#'   Device-measured text boxes are considered in descending sector proportion,
#'   with ties resolved in table order. A centre uses its pie total as priority.
#'   The candidates remain available from [ggplot2::layer_data()].
#' @return A ggplot2 layer. Centre rows contain `x`, `y`, `total`,
#'   `total_label`, and `display_label`; sector rows also contain the fields
#'   documented by [stat_pie()].
#' @seealso [geom_pie()], [ggpie()].
#' @examples
#' d <- data.frame(site = c(1, 1, 4, 4), mode = c("A", "B", "A", "B"),
#'                 n = c(9, 11, 12, 8))
#' ggplot2::ggplot(d, ggplot2::aes(x0 = site, slice = mode, fill = mode, weight = n)) +
#'   geom_pie(r0 = 0.5) + geom_pie_label(placement = "center", r0 = 0.5) +
#'   ggplot2::coord_fixed()
#' @export
geom_pie_label <- function(mapping = NULL, data = NULL, ..., placement = c("inside", "outside", "center"),
                           label = NULL, label_format = c("plain", "markdown", "formula"),
                           min_fraction = 0, label_radius = NULL, check_overlap = FALSE,
                           x0 = 0, y0 = 0, r = 1, r0 = 0, start = 0, direction = 1,
                           order = "levels", explode = 0, gap = 0, lang = NULL,
                           dictionary = NULL, variable = "slice", text_direction = "auto",
                           show.legend = FALSE, inherit.aes = TRUE, na.rm = FALSE) {
  placement <- match.arg(placement)
  format <- match.arg(label_format)
  if (is.null(label)) label <- if (placement == "center") "total" else "percent"
  settings <- pie_settings(start, direction, order, x0, y0, r, r0, explode, gap,
                           if (is.null(label_radius)) 0.5 else label_radius,
                           lang, dictionary, variable, min_fraction = min_fraction)
  if (placement == "outside" && is.null(label_radius)) settings$label_radius <- NULL
  pie_text_layer(mapping, data, settings, placement, label, format, lang,
                 text_direction, check_overlap, show.legend, inherit.aes, na.rm, ...)
}

pie_text_layer <- function(mapping, data, settings, placement, label, format, lang,
                           text_direction, check_overlap, show.legend = FALSE,
                           inherit.aes = TRUE, na.rm = FALSE, ...) {
  settings$text_layer <- TRUE
  if (!is.logical(check_overlap) || length(check_overlap) != 1L || is.na(check_overlap)) {
    stop("check_overlap must be TRUE or FALSE.", call. = FALSE)
  }
  if (placement == "center") {
    if (!is.function(label) && (!is.character(label) || length(label) != 1L || is.na(label))) {
      stop("Supply one center label or a center label function.", call. = FALSE)
    }
    settings$center_label <- label
  } else {
    if (!is.function(label)) label <- match.arg(label, c("legacy", "count", "percent", "category"))
    settings$label <- label
  }
  settings$label_format <- format
  layer <- ggplot2::layer(data = data, mapping = mapping, stat = StatFormaPieText,
                          geom = GeomFormaPieLabel, position = "identity",
                          show.legend = show.legend, inherit.aes = inherit.aes,
                          params = list(pie_options = settings, format = format,
                                        lang = lang, text_direction = text_direction,
                                        check_overlap = check_overlap, na.rm = na.rm, ...))
  attr(layer, "ggforma_text_format") <- switch(format, plain = "text", markdown = "markup", formula = "formula")
  layer
}

GeomFormaPieLabel <- ggplot2::ggproto("GeomFormaPieLabel", ggplot2::GeomText,
  draw_panel = function(data, panel_params, coord, format = "plain", lang = NULL,
                        text_direction = "auto", check_overlap = FALSE, na.rm = FALSE) {
    if (!coord$is_linear()) stop("Pie labels require linear Cartesian coordinates.")
    data <- data[nzchar(data$display_label) & !is.na(data$label) & nzchar(data$label), , drop = FALSE]
    if (!nrow(data)) return(grid::nullGrob())
    labels <- GeomFormaText$draw_panel(data, panel_params, coord, format = format,
                                       lang = lang, text_direction = text_direction,
                                       math = identical(format, "formula"))
    if (!check_overlap) return(labels)
    positions <- coord$transform(data, panel_params)
    priority <- if (is.null(data$prop)) data$total else data$prop
    grid::gTree(candidates = labels$children, positions = positions,
                priority = priority, cl = "forma_pie_labels")
  }
)

# Measure only inside the actual panel viewport. The text renderer supplies the
# unrotated run or formula metrics; rotating its four corners also accounts for
# noncentral justification, multiline markup and asymmetric glyph dimensions.
#' @importFrom grid makeContent
#' @export
makeContent.forma_pie_labels <- function(x) {
  rows <- x$positions
  anchors_x <- grid::convertX(grid::unit(rows$x, "native"), "mm", valueOnly = TRUE)
  anchors_y <- grid::convertY(grid::unit(rows$y, "native"), "mm", valueOnly = TRUE)
  boxes <- matrix(0, nrow = nrow(rows), ncol = 4L)
  accepted <- integer()
  for (i in order(-x$priority, seq_along(x$priority))) {
    g <- x$candidates[[i]]
    if (inherits(g, "forma_markup")) g$angle <- 0 else g$rot <- 0
    width <- grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE)
    height <- grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE)
    dx <- (c(0, 1, 0, 1) - rows$hjust[i]) * width
    dy <- (c(0, 0, 1, 1) - rows$vjust[i]) * height
    angle <- rows$angle[i] * pi / 180
    bx <- anchors_x[i] + dx * cos(angle) - dy * sin(angle)
    by <- anchors_y[i] + dx * sin(angle) + dy * cos(angle)
    box <- c(range(bx), range(by))
    collides <- box[1] < boxes[accepted, 2] & box[2] > boxes[accepted, 1] &
      box[3] < boxes[accepted, 4] & box[4] > boxes[accepted, 3]
    if (!any(collides)) {
      boxes[i, ] <- box
      accepted <- c(accepted, i)
    }
  }
  grid::setChildren(x, do.call(grid::gList, as.list(x$candidates)[sort(accepted)]))
}
