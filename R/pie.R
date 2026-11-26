#' Draw a pie or ring chart
#'
#' Aggregate observations or nonnegative magnitudes by category. All display
#' labels are applied after aggregation. Each facet computes its own totals,
#' including facets added later with [ggplot2::facet_wrap()].
#'
#' @param df A nonempty data frame with uniquely named columns.
#' @param .x A category column name supplied as a string.
#' @param .y Optional numeric weight column name supplied as a string.
#'   If omitted, each row contributes one.
#' @param .offset Positive multiplier for the default label radius.
#' @param .color Sector border colour.
#' @param .legend Show the legend.
#' @param .label Draw labels for visible sectors.
#' @param .label_size Label text size in millimetres.
#' @param ... Reserved for future named options. Must be empty.
#' @param hole Fraction of the radius occupied by the central hole.
#' @inheritParams geom_pie
#' @param label One of `"legacy"` (name plus percentage), `"count"`,
#'   `"percent"`, `"category"`, or a function returning a character vector
#'   from the per-pie sector table. The table includes `slice`, `category_label`,
#'   `count_label` and `percent_label` as well as the [stat_pie()] variables.
#' @param label_position Position of labels, `"inside"` or `"outside"`.
#' @param label_format Sector text syntax: `"plain"`, `"markdown"`, or
#'   `"formula"` with a callback returning one checked plotmath string per sector.
#' @param center_label Optional centre text. Use `"total"` for the localised
#'   total, one literal string, or a callback returning a string for one pie.
#'   Callbacks have access to `total_label`, the translated statistical
#'   term `total_term`, and the sector-level fields.
#' @param center_format Centre text syntax: `"plain"`, `"markdown"`, or
#'   `"formula"`. Supply an explicit formula for formula mode.
#' @param check_overlap Hide overlapping sector labels within a panel using
#'   the device measurements and priority described in [geom_pie_label()].
#' @param min_fraction Hide labels for slices below this fraction of their
#'   pie total. The slices remain in the statistical table.
#' @param facet Optional character vector of columns for [ggplot2::facet_wrap()].
#'   A local dictionary translates strip labels by column name after the
#'   original IDs have determined panels and their denominators.
#' @param palette Optional vector of category colours. A named vector maps
#'   original category IDs to colours.
#' @param dictionary Optional local dictionary accepted by [forma_labels()].
#' @return A ggplot object.
#' @seealso [geom_pie()], [geom_pie_label()], [locale_forma()].
#' @examples
#' trips <- data.frame(mode = c("Cycle", "Walk", "Bus"), visits = c(12, 20, 18))
#' ggpie(trips, "mode", "visits", hole = 0.45, .legend = TRUE)
#' @export
ggpie <- function(df, .x, .y = NULL, .offset = 1, .color = "white",
                  .legend = FALSE, .label = TRUE, .label_size = 3.5, ...,
                  hole = 0, start = 0, direction = 1, order = "legacy",
                  label = "legacy", label_position = c("inside", "outside"),
                  label_format = c("plain", "markdown", "formula"), min_fraction = 0,
                  facet = NULL, palette = NULL, lang = NULL, dictionary = NULL,
                  gap = 0, explode = 0, center_label = NULL,
                  center_format = c("plain", "markdown", "formula"), check_overlap = FALSE) {
  rlang::check_dots_empty()
  if (!is.data.frame(df) || !nrow(df) || anyDuplicated(names(df))) {
    stop("Supply a nonempty data frame with uniquely named columns.", call. = FALSE)
  }
  single_column <- function(x) {
    is.character(x) && length(x) == 1L && !is.na(x) && x %in% names(df)
  }
  if (!single_column(.x) || (!is.null(.y) && !single_column(.y))) {
    stop(".x and .y must name columns of the data frame.", call. = FALSE)
  }
  if (!is.atomic(df[[.x]]) || !is.null(dim(df[[.x]])) || anyNA(df[[.x]])) {
    stop("Resolve missing categories or invalid category columns before plotting.", call. = FALSE)
  }
  if (!is.null(.y)) {
    pie_check_weights(df[[.y]])
    if (!any(df[[.y]] > 0)) {
      stop("A pie requires a finite, positive total weight.", call. = FALSE)
    }
  }
  if (!is.logical(.legend) || length(.legend) != 1L || is.na(.legend) ||
      !is.logical(.label) || length(.label) != 1L || is.na(.label)) {
    stop(".legend and .label must be logical scalars.", call. = FALSE)
  }
  pie_scalar(hole, "hole", 0, 1)
  if (hole == 1) stop("hole must be less than one.", call. = FALSE)
  pie_scalar(.label_size, ".label_size", 0)
  pie_scalar(.offset, ".offset", 0)
  if (.offset == 0) stop(".offset must be positive.", call. = FALSE)
  if (!is.null(facet) && (!is.character(facet) || !length(facet) ||
                           anyNA(facet) || !all(facet %in% names(df)))) {
    stop("facet must name one or more data columns.", call. = FALSE)
  }
  label_position <- match.arg(label_position)
  label_format <- match.arg(label_format)
  center_format <- match.arg(center_format)
  if (.label && label_format == "formula" && !is.function(label)) {
    stop("Supply an explicit sector formula callback.", call. = FALSE)
  }
  if (center_format == "formula" && identical(center_label, "total")) {
    stop("Supply an explicit center formula or a formula callback.", call. = FALSE)
  }
  if (!is.logical(check_overlap) || length(check_overlap) != 1L || is.na(check_overlap)) {
    stop("check_overlap must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.function(label)) label <- match.arg(label, c("legacy", "count", "percent", "category"))
  # Outside anchors remain outside the outer radius for wide and narrow rings.
  label_radius <- if (label_position == "outside") 1 + 0.14 / (1 - hole) else 0.5
  settings <- pie_settings(start, direction, order, 0, 0, 1, hole, explode, gap,
                           label_radius * .offset, lang, dictionary, .x, label,
                           min_fraction, label_format)
  mapping <- ggplot2::aes(slice = .data[[.x]], fill = factor(.data[[.x]]))
  # Factors retain their original level order, including explicit user levels.
  if (is.factor(df[[.x]]) || is.character(df[[.x]])) {
    mapping <- ggplot2::aes(slice = .data[[.x]], fill = .data[[.x]])
  }
  if (!is.null(.y)) mapping$weight <- ggplot2::aes(weight = .data[[.y]])$weight
  recipe <- list(settings = settings, legend = .legend, colour = .color,
                 label = .label, size = .label_size, center_label = center_label,
                 center_format = center_format, check_overlap = check_overlap)
  p <- ggplot2::ggplot(df, mapping) + pie_chart_layers(recipe)
  display <- locale_category_labeller(.x, lang, dictionary)
  if (!is.null(palette)) {
    ids <- unique(as.character(df[[.x]]))
    if (!is.character(palette) || anyNA(palette) ||
        (is.null(names(palette)) && length(palette) < length(ids)) ||
        (!is.null(names(palette)) && (anyDuplicated(names(palette)) || !all(ids %in% names(palette))))) {
      stop("Supply a colour for every observed category ID.", call. = FALSE)
    }
    p <- p + ggplot2::scale_fill_manual(values = palette, labels = display)
  } else {
    p <- p + ggplot2::scale_fill_discrete(labels = display)
  }
  p <- p + ggplot2::coord_fixed(clip = "off") +
    theme_forma(grid = "none", lang = lang,
                text_engine = if (is.null(lang)) "native" else "shaped") +
    ggplot2::labs(x = NULL, y = NULL, fill = NULL) +
    ggplot2::theme(axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                   axis.line = ggplot2::element_blank(), panel.grid = ggplot2::element_blank(),
                   panel.border = ggplot2::element_blank())
  if (!.legend) p <- p + ggplot2::theme(legend.position = "none")
  if (!is.null(facet)) p <- p + i18n_facet_wrap(facet, lang, dictionary)
  register_locale_chart(p, "pie", .x, facet, lang, dictionary, recipe, .x)
}

pie_chart_layers <- function(recipe, locale = NULL, dictionary = NULL) {
  settings <- recipe$settings
  if (!is.null(locale)) {
    settings$lang <- locale$lang
    settings$dictionary <- dictionary
    settings$number_locale <- locale$number_locale
    settings$percent_locale <- locale$percent_locale
  }
  layers <- list(pie_layer(NULL, NULL, StatFormaPie, GeomFormaPie, "identity",
                           settings, 180L, FALSE, recipe$legend, TRUE, colour = recipe$colour))
  add_text <- function(placement, label, format) {
    pie_text_layer(NULL, NULL, settings, placement, label, format,
                   if (is.null(locale)) settings$lang else locale$break_locale,
                   if (is.null(locale)) "auto" else locale$text_direction,
                   isTRUE(recipe$check_overlap), size = recipe$size,
                   family = if (is.null(locale)) "" else locale$font_family,
                   colour = "black", fontface = "plain", lineheight = 1.15)
  }
  if (recipe$label) {
    layers[[2L]] <- add_text("sector", settings$label, settings$label_format)
  }
  if (!is.null(recipe$center_label)) {
    layers[[length(layers) + 1L]] <- add_text("center", recipe$center_label, recipe$center_format)
  }
  layers
}
