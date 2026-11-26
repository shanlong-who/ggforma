# One row per publication setting. Margins and panel gaps share one multiplier.
forma_profiles <- data.frame(
  row.names = c("report", "journal", "editorial", "presentation", "dashboard"),
  size = c(12, 10, 13, 18, 10),
  title = c(1.28, 1.15, 1.55, 1.28, 1.18),
  spacing = c(1, 0.70, 1.25, 1.45, 0.55),
  leading = c(1.15, 1.10, 1.22, 1.14, 1.08),
  rule = c(0.35, 0.25, 0.30, 0.50, 0.30),
  grid = c("both", "y", "y", "y", "y"),
  panel = c("open", "open", "open", "open", "framed")
)

#' A complete theme for reports and faceted statistical graphics
#'
#' @param base_size Base text size in points. The preset supplies a default
#'   when this argument is omitted.
#' @param base_family Installed family or device generic.
#' @param mode Light or dark background.
#' @param panel Open axes or framed panels with a shaded strip.
#' @param grid Major grid lines along both axes, x, y or neither.
#' @param legend_position Position accepted by ggplot2.
#' @param text_engine Native device text or whole-paragraph shaped plain text.
#' @param lang Optional language tag passed to shaped text elements.
#' @param preset Publication setting. Report keeps the original 12 pt design,
#'   journal defaults to 10 pt with thin rules, editorial to 13 pt with a
#'   stronger title hierarchy, presentation to 18 pt with wider spacing,
#'   and dashboard to 10 pt with compact framed panels. Explicit `base_size`,
#'   `grid` and `panel` settings override these defaults. Physical dimensions
#'   are chosen at export. The theme does not resize text for the device.
#' @return A complete ggplot2 theme.
#' @seealso [forma_palette()], [scale_colour_forma()], [element_markup()].
#' @examples
#' ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
#'   ggplot2::geom_point() + theme_forma(grid = "y")
#' @export
theme_forma <- function(base_size = 12, base_family = "sans", mode = c("light", "dark"),
                        panel = c("open", "framed"), grid = c("both", "x", "y", "none"),
                        legend_position = "bottom", text_engine = c("native", "shaped"),
                        lang = NULL, preset = c("report", "journal", "editorial",
                                                "presentation", "dashboard")) {
  profile <- forma_profiles[match.arg(preset), , drop = FALSE]
  if (missing(base_size)) base_size <- profile$size
  if (missing(grid)) grid <- profile$grid
  if (missing(panel)) panel <- profile$panel
  mode <- match.arg(mode)
  panel <- match.arg(panel)
  grid <- match.arg(grid)
  text_engine <- match.arg(text_engine)
  if (!is_finite_scalar(base_size) || base_size <= 0) {
    stop("base_size must be a finite, positive number.")
  }
  if (!is_scalar_string(base_family)) {
    stop("base_family must name one font family.")
  }
  dark <- mode == "dark"
  ink <- if (dark) "grey94" else "grey13"
  secondary <- if (dark) "grey83" else "grey28"
  background <- if (dark) "grey12" else "white"
  grid.ink <- if (dark) "grey30" else "grey87"
  strip <- if (dark) "grey21" else "grey95"
  rule <- ggplot2::element_line(colour = grid.ink, linewidth = profile$rule)
  space <- profile$spacing
  absent <- ggplot2::element_blank()
  text <- if (text_engine == "native") ggplot2::element_text else {
    function(...) element_markup(..., format = "plain", lang = lang, inherit.blank = TRUE)
  }
  result <- ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      text = ggplot2::element_text(family = base_family, colour = ink, lineheight = profile$leading),
      plot.background = ggplot2::element_rect(fill = background, colour = NA),
      panel.background = ggplot2::element_rect(fill = background, colour = NA),
      panel.border = if (panel == "framed") ggplot2::element_rect(fill = NA, colour = grid.ink) else absent,
      panel.grid.minor = absent,
      panel.grid.major.x = if (grid %in% c("both", "x")) rule else absent,
      panel.grid.major.y = if (grid %in% c("both", "y")) rule else absent,
      plot.title.position = "plot", plot.caption.position = "plot",
      plot.title = text(face = "bold", colour = ink, size = ggplot2::rel(profile$title),
                        hjust = 0, margin = ggplot2::margin(b = 5 * space)),
      plot.subtitle = text(colour = secondary, hjust = 0, margin = ggplot2::margin(b = 9 * space)),
      plot.caption = text(size = ggplot2::rel(0.82), colour = secondary, hjust = 0,
                          margin = ggplot2::margin(t = 8 * space)),
      axis.text = text(colour = secondary, size = ggplot2::rel(0.85)),
      axis.title.x = text(margin = ggplot2::margin(t = 6 * space)),
      axis.title.y = text(angle = 90, margin = ggplot2::margin(r = 6 * space)),
      strip.background = if (panel == "framed") ggplot2::element_rect(fill = strip, colour = NA) else absent,
      strip.text = text(face = "bold", colour = ink, margin = ggplot2::margin(5 * space, 6 * space,
                                                                            5 * space, 6 * space)),
      legend.title = text(face = "bold"), legend.text = text(size = ggplot2::rel(0.88)),
      legend.position = legend_position, panel.spacing = grid::unit(9 * space, "pt"),
      plot.margin = ggplot2::margin(12 * space, 14 * space, 10 * space, 12 * space))
  if (dark) {
    result <- result + ggplot2::theme(geom = ggplot2::element_geom(ink = ink, paper = background))
  }
  if (text_engine == "shaped") {
    # A side-specific text element in theme_minimal() controls rendering even
    # when its parent is shaped. Retain its own margins and justification so
    # the other properties can still inherit from the parent theme element.
    sides <- grep("^(axis\\.(text|title)|strip\\.text)\\.[xy]($|\\.)",
                  names(result), value = TRUE)
    for (side in sides) {
      existing <- result[[side]]
      if (inherits(existing, "element_text") && !S7::S7_inherits(existing, type_element)) {
        result[[side]] <- type_element(existing, "plain", NULL, lang, "auto")
      }
    }
  }
  result
}

#' Palettes and scales for professional statistical graphics
#'
#' The light colour scales use Okabe-Ito, the Viridis HCL approximation and
#' Blue-Red 3. In dark mode the black category changes to light grey. The
#' sequential palette uses the brighter section of Viridis, and the diverging
#' palette uses Blue-Red 2. Set the same mode on the theme and scale.
#' Use fixed scale limits with original category IDs to keep a cross-plot key.
#' A label change then retains the category's position and colour.
#'
#' The five-category greyscale uses alternating lightness. Ordered print
#' scales encode magnitude with lightness. On a signed greyscale the labelled
#' midpoint separates the two signs. A legend, text or line pattern can help
#' distinguish values when colours or shades appear similar. Mosaic residual
#' shading and its model-specific breaks are configured with `ggmosaic()`.
#' @param n Number of colours. Discrete values may not exceed palette capacity.
#' @param type Discrete, sequential or diverging.
#' @param reverse Reverse palette order.
#' @param ... Arguments to the corresponding ggplot2 scale.
#' @param midpoint Value at the neutral colour of a diverging scale.
#' @param mode Intended light or dark background.
#' @param medium Colour output or greyscale reproduction.
#' @return A character vector from \code{forma_palette()}, or a ggplot2 scale.
#' @seealso [theme_forma()], [ggmosaic()].
#' @examples
#' forma_palette(4)
#' ggplot2::ggplot(iris, ggplot2::aes(Sepal.Length, Petal.Length, colour = Species)) +
#'   ggplot2::geom_point() + scale_colour_forma()
#' ggplot2::ggplot(iris, ggplot2::aes(Species, fill = Species)) +
#'   ggplot2::geom_bar() + scale_fill_forma()
#' @export
forma_palette <- function(n, type = c("discrete", "sequential", "diverging"), reverse = FALSE,
                          mode = c("light", "dark"), medium = c("colour", "greyscale")) {
  type <- match.arg(type)
  mode <- match.arg(mode)
  medium <- match.arg(medium)
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n < 0 || n != trunc(n)) {
    stop("n must be a non-negative integer.")
  }
  if (!is.logical(reverse) || length(reverse) != 1L || is.na(reverse)) stop("reverse must be TRUE or FALSE.")
  if (n == 0L) return(character())
  dark <- mode == "dark"
  colours <- if (type == "discrete") {
    if (medium == "greyscale") {
      available <- if (dark) grDevices::grey(c(0.94, 0.48, 0.75, 0.58, 0.85)) else
        grDevices::grey(c(0.12, 0.52, 0.31, 0.58, 0.41))
    } else {
      available <- grDevices::palette.colors(palette = "Okabe-Ito")
      if (dark) available[1] <- grDevices::grey(0.94)
    }
    if (n > length(available)) {
      stop("Too many categories for this palette (maximum ", length(available),
           "). Supply a named manual scale.")
    }
    unname(available[seq_len(n)])
  } else if (medium == "greyscale") {
    range <- if (dark) c(0.40, 0.96) else c(0.89, 0.12)
    grDevices::grey(seq(range[1], range[2], length.out = n))
  } else if (type == "sequential" && dark) {
    anchors <- grDevices::hcl.colors(12, "Viridis")[5:12]
    grDevices::colorRampPalette(anchors, space = "Lab")(n)
  } else {
    palette <- if (type == "sequential") "Viridis" else if (dark) "Blue-Red 2" else "Blue-Red 3"
    grDevices::hcl.colors(n, palette)
  }
  if (reverse) rev(colours) else colours
}

forma_scale <- function(aes, type, reverse, midpoint, mode, medium, ...) {
  palette <- function(n) forma_palette(n, type, reverse, mode, medium)
  if (type == "discrete") {
    return(ggplot2::discrete_scale(aesthetics = aes, palette = palette, ...))
  }
  if (type == "diverging") {
    if (!is_finite_scalar(midpoint)) stop("midpoint must be one finite number.")
    anchors <- palette(3L)
    return(ggplot2::scale_colour_gradient2(aesthetics = aes, low = anchors[1L],
           mid = anchors[2L], high = anchors[3L], midpoint = midpoint, ...))
  }
  ggplot2::scale_colour_gradientn(aesthetics = aes, colours = palette(64L), ...)
}

#' @rdname forma_palette
#' @export
scale_colour_forma <- function(type = c("discrete", "sequential", "diverging"), ...,
                               reverse = FALSE, midpoint = 0, mode = c("light", "dark"),
                               medium = c("colour", "greyscale")) {
  mode <- match.arg(mode)
  medium <- match.arg(medium)
  forma_scale("colour", match.arg(type), reverse, midpoint, mode, medium, ...)
}

#' @rdname forma_palette
#' @export
scale_fill_forma <- function(type = c("discrete", "sequential", "diverging"), ...,
                             reverse = FALSE, midpoint = 0, mode = c("light", "dark"),
                             medium = c("colour", "greyscale")) {
  mode <- match.arg(mode)
  medium <- match.arg(medium)
  forma_scale("fill", match.arg(type), reverse, midpoint, mode, medium, ...)
}
