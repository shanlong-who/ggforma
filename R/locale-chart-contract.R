plot_locale_recipe <- function(plot) attr(plot, "ggforma_chart", exact = TRUE)

locale_category_labeller <- function(variable, lang, dictionary) {
  force(variable)
  force(lang)
  force(dictionary)
  function(ids) forma_labels(ids, variable, lang, dictionary)
}

register_locale_chart <- function(plot, kind, variables, facets, lang, dictionary,
                                  recipe, fill_variable, family = "sans") {
  chart <- list(kind = kind, variables = variables, facets = facets, recipe = recipe,
                family = family, dictionary = dictionary,
                locale = if (!is.null(lang)) locale_info(lang, font_family = family),
                layer_refs = plot@layers, theme_ref = plot@theme,
                facet_ref = if (length(facets)) plot@facet,
                fill_variable = fill_variable)
  scale <- plot@scales$get_scales("fill")
  if (!is.null(scale)) {
    # ggplot2 clones scales on addition. A clone inherits this ownership token;
    # scales supplied later by the author have a different origin.
    chart$scale_token <- new.env(parent = emptyenv())
    scale$ggforma_locale_owner <- chart$scale_token
  }
  if (kind == "mosaic" && recipe$spec$shade != "none") {
    category <- recipe$spec$shade == "category"
    chart$labels <- c(fill = if (category) fill_variable else if (!is.null(recipe$spec$residual_title)) recipe$spec$residual_title else
      paste0(recipe$spec$args$residual, "_residual"))
    chart$contexts <- c(fill = if (category) "variable" else "stat")
    chart$fallback <- list(fill = plot@labels$fill)
    value <- chart$fallback$fill
    if (!is.null(lang)) {
      translated <- forma_translate(chart$labels[["fill"]], lang, context = chart$contexts[["fill"]],
                                    dictionary = dictionary, missing = "NA")
      if (!is.na(translated)) value <- translated
    }
    value <- mosaic_shading_title(value, recipe$spec$shading, lang)
    plot <- plot + ggplot2::labs(fill = value)
    chart$displayed <- list(fill = plot@labels$fill)
  }
  attr(plot, "ggforma_chart") <- chart
  plot
}
