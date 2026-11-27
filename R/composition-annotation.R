#' Annotate a composed figure
#'
#' Add an overall title, subtitle, and caption with ggforma typography.
#' Subplot tags use patchwork's native enumeration and nesting rules.
#' Add the result with `+` after composing the top-level figure.
#'
#' @param title,subtitle,caption Text for the overall figure. Leave a field
#'   unspecified to retain it or set it to `NULL` to remove it.
#' @param format Text format for the supplied annotations. Use `"plain"`,
#'   `"markdown"`, or `"mixed"`. Mixed text supports inline plotmath between
#'   dollar signs. A line with double-dollar delimiters can hold a display
#'   formula. See [markup_grob()] for supported rich-text syntax.
#' @param family Font family for the annotations. Use `NULL` to inherit it
#'   from the theme. Use an installed face or fallback that covers the text.
#' @param lang Optional language tag used for text shaping and line breaking.
#'   Supply the complete text when showing more than one language.
#' @param text_direction Base paragraph direction, one of `"auto"`, `"ltr"`,
#'   or `"rtl"`.
#' @param width Optional Grid unit giving the line width for the annotations.
#'   Give the figure enough room for the width, text margins and panel slots.
#' @param tag_levels,tag_prefix,tag_suffix,tag_sep Subplot enumeration settings
#'   passed to [patchwork::plot_annotation()]. For example, use `"A"` for
#'   letters, `"1"` for numbers, or a list containing custom tag sequences.
#' @param theme Optional ggplot2 theme for the overall annotation. The
#'   supplied text slots use ggforma elements and inherit typography from
#'   this theme. Style individual tags through the native patchwork `&`
#'   operator and `theme(plot.tag = ...)`.
#' @return A patchwork `plot_annotation` object.
#' @details The annotation belongs to the outermost patchwork. Add it after
#'   combining children with `+`, `|`, or `/`. With [align_forma()], add
#'   room for the annotation and the tags when setting the output dimensions.
#'   Use the alignment device or the same backend and settings for export.
#' @seealso [element_markup()], [align_forma()], [patchwork::plot_annotation()]
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' figure <- (p | p) + annotation_forma(
#'   title = "**Fuel economy**", subtitle = "Mean: $bar(x)$",
#'   caption = "**Source**: mtcars", format = "mixed", tag_levels = "A"
#' )
#' if (capabilities("cairo")) {
#'   ggplot2::ggsave(tempfile(fileext = ".pdf"), figure, device = grDevices::cairo_pdf,
#'                   width = 180, height = 110, units = "mm")
#' }
#' @export
annotation_forma <- function(title = ggplot2::waiver(), subtitle = ggplot2::waiver(),
                             caption = ggplot2::waiver(),
                             format = c("markdown", "plain", "mixed"),
                             family = NULL, lang = NULL, text_direction = "auto",
                             width = NULL,
                             tag_levels = ggplot2::waiver(),
                             tag_prefix = ggplot2::waiver(),
                             tag_suffix = ggplot2::waiver(),
                             tag_sep = ggplot2::waiver(), theme = NULL) {
  format <- match.arg(format)
  if (!is.null(width) && (!grid::is.unit(width) || length(width) != 1L)) {
    stop("width must be a single Grid unit.", call. = FALSE)
  }
  element <- element_markup(family = family, lang = lang, format = format,
                            text_direction = text_direction, width = width)
  labels <- list(plot.title = title, plot.subtitle = subtitle, plot.caption = caption)
  supplied <- vapply(labels, function(label) !is.null(label) && !inherits(label, "waiver"),
                     logical(1))
  if (any(supplied)) {
    elements <- lapply(labels[supplied], function(label) element)
    if (is.null(theme)) theme <- ggplot2::theme()
    theme <- theme + do.call(ggplot2::theme, elements)
  }
  patchwork::plot_annotation(title = title, subtitle = subtitle, caption = caption,
    tag_levels = tag_levels, tag_prefix = tag_prefix, tag_suffix = tag_suffix,
    tag_sep = tag_sep, theme = theme)
}
