#' Set the display locale of a plot
#'
#' Add the component with `p + locale_forma(...)`. Complete Mosaic and Pie
#' charts localize their own layers, original category scales and facet strips.
#' Radar uses the standard ggplot label registration described below. The
#' spoke names, raw ticks and value labels remain as supplied to the Radar plot.
#' Statistical calculations, data keys, coordinates and facet membership use
#' the original data. An author-supplied scale or facet keeps its own labels.
#' Additional layers and theme overrides are carried into the returned plot.
#'
#' On any standard ggplot you can register literal title or axis-label IDs
#' with `labels`. For example, `labels = c(title = "visits")` looks up the ID
#' `visits` in dictionary context `plot.title`. Later locale switches use
#' that ID. A subsequent `labs()` override takes precedence until the field
#' is explicitly registered again. Third-party layer text, custom label
#' callbacks and mathematical expressions remain under the author's control.
#'
#' @param lang Display language tag passed to [locale_info()].
#' @param dictionary Local dictionary accepted by [forma_translate()]. Omitting
#'   this argument reuses the plot's dictionary. Explicit NULL clears it.
#' @param region Optional region override for [locale_info()].
#' @param ... Additional settings for [locale_info()], including number,
#'   percent, date and break locales, text direction and font family.
#' @param labels Optional named character vector of literal dictionary IDs.
#'   Names can be title, subtitle, caption, tag, x, y, colour or fill.
#' @return A ggplot2 addition. Adding it returns a standard ggplot.
#' @seealso [locale_info()], [forma_dictionary()], [extract_plot_text()].
#' @examples
#' d <- data.frame(site = c("N", "S"), n = c(16, 24))
#' dict <- data.frame(variable = "site", id = c("N", "S"), lang = "en",
#'                    label = c("North", "South"))
#' ggpie(d, "site", "n") + locale_forma("en", dictionary = dict)
#' @export
locale_forma <- function(lang, dictionary = NULL, region = NULL, ..., labels = NULL) {
  if (!is.null(labels) &&
      (!is.character(labels) || is.null(names(labels)) || anyNA(labels) ||
       any(!nzchar(labels)) || anyDuplicated(names(labels)) ||
       !all(names(labels) %in% c("title", "subtitle", "caption", "tag", "x", "y", "colour", "fill")))) {
    stop("labels must name each dictionary ID by a supported plot label.", call. = FALSE)
  }
  options <- list(...)
  config <- locale_info(lang = lang, region = region, ...)
  plot_locale_component(settings = list(locale = config, labels = labels,
    dictionary = dictionary, replace_dictionary = !missing(dictionary),
    explicit_family = "font_family" %in% names(options)))
}

plot_locale_component <- S7::new_class("plot_locale", package = "ggforma",
                                       properties = list(settings = S7::class_list))

locale_chart_theme <- function(theme, original, config, explicit_family) {
  # Keep author overrides and custom third-party elements. Only adopt elements
  # still owned by the constructor and preserve the properties of each child.
  strip_parents <- c("strip.text", "strip.text.x", "strip.text.y")
  strip_sides <- c("strip.text.x.top", "strip.text.x.bottom", "strip.text.y.left", "strip.text.y.right")
  changed_strips <- strip_parents[!vapply(strip_parents, function(nm) {
    identical(theme[[nm]], original[[nm]])
  }, logical(1))]
  for (name in union(names(original), strip_sides)) {
    element <- theme[[name]]
    if (!identical(element, original[[name]]) || name %in% strip_parents) next
    if (name %in% strip_sides) {
      parents <- c("strip.text", sub("\\.[^.]+$", "", name))
      if (any(parents %in% changed_strips)) next
      # ggplot2 draws the side-specific child. Keep its native parents available
      # to extensions that read numeric strip properties from the plot theme.
      if (is.null(element)) element <- ggplot2::element_text(inherit.blank = TRUE)
    }
    if (!S7::S7_inherits(element, ggplot2::element_text)) next
    if (name == "text") {
      if (explicit_family) S7::prop(element, "family") <- config$font_family
    } else if (S7::S7_inherits(element, type_element)) {
      settings <- element$forma_options
      settings$lang <- config$break_locale
      settings$text_direction <- config$text_direction
      S7::prop(element, "forma_options") <- settings
    } else if (identical(S7::S7_class(element), ggplot2::element_text)) {
      S7::prop(element, "inherit.blank") <- TRUE
      element <- type_element(element, "plain", NULL, config$break_locale, config$text_direction)
    }
    theme[[name]] <- element
    original[[name]] <- element
  }
  list(theme = theme, original = original)
}

localize_chart <- function(plot, chart, config, dictionary, explicit_family) {
  if (!explicit_family) config$font_family <- chart$family
  layers <- switch(chart$kind, pie = pie_chart_layers(chart$recipe, config, dictionary),
                   mosaic = mosaic_chart_layers(chart$recipe, config, dictionary))
  for (i in seq_along(plot@layers)) {
    at <- which(vapply(chart$layer_refs, identical, logical(1), y = plot@layers[[i]]))
    if (length(at)) plot@layers[[i]] <- layers[[at]]
  }
  chart$layer_refs <- layers
  if (!is.null(chart$facet_ref) && identical(plot@facet, chart$facet_ref)) {
    plot@facet <- i18n_facet_wrap(chart$facets, config$lang, dictionary)
    chart$facet_ref <- plot@facet
  }
  scale <- plot@scales$get_scales("fill")
  if (!is.null(chart$scale_token) && identical(scale$ggforma_locale_owner, chart$scale_token)) {
    plot@scales <- plot@scales$clone()
    scale <- plot@scales$get_scales("fill")
    if (!is.null(chart$fill_variable)) {
      scale$labels <- locale_category_labeller(chart$fill_variable, config$lang, dictionary)
    } else if (!is.null(chart$recipe$spec$shading)) {
      scale$labels <- mosaic_shading_labels(chart$recipe$spec$shading, config$lang,
                                            dictionary, config$number_locale)
    } else if (chart$recipe$spec$shade %in% c("pearson", "residual")) {
      scale$labels <- function(x) forma_format(x, "number", lang = config$number_locale)
    } else {
      scale$labels <- locale_category_labeller("mosaic.band", config$lang, dictionary)
    }
  }
  themes <- locale_chart_theme(plot@theme, chart$theme_ref, config, explicit_family)
  plot@theme <- themes$theme
  chart$theme_ref <- themes$original
  chart$family <- config$font_family
  list(plot = plot, chart = chart, locale = config)
}

apply_plot_locale <- function(object, plot, ...) {
  action <- object@settings
  config <- action$locale
  chart <- plot_locale_recipe(plot)
  if (is.null(chart)) chart <- list(kind = "ggplot")
  dictionary <- if (action$replace_dictionary) action$dictionary else chart$dictionary
  if (chart$kind %in% c("mosaic", "pie")) {
    result <- localize_chart(plot, chart, config, dictionary, action$explicit_family)
    plot <- result$plot
    chart <- result$chart
    config <- result$locale
  }
  if (identical(chart$kind, "mosaic_pairs")) {
    result <- localize_mosaic_pairs(plot, chart, config, dictionary, action$explicit_family)
    plot <- result$plot
    chart <- result$chart
    config <- result$locale
  }
  for (name in union(names(chart$labels), names(action$labels))) {
    if (name %in% names(action$labels)) {
      chart$labels[name] <- action$labels[[name]]
      chart$contexts[name] <- paste0("plot.", name)
      chart$fallback[[name]] <- action$labels[[name]]
    } else if (!identical(plot@labels[[name]], chart$displayed[[name]])) {
      chart$labels <- chart$labels[names(chart$labels) != name]
      chart$contexts <- chart$contexts[names(chart$contexts) != name]
      chart$displayed[[name]] <- NULL
      next
    }
    value <- forma_translate(chart$labels[[name]], config$lang, context = chart$contexts[[name]],
                             dictionary = dictionary, missing = "NA")
    if (is.na(value)) value <- chart$fallback[[name]]
    if (name == "fill" && chart$kind == "mosaic") {
      value <- mosaic_shading_title(value, chart$recipe$spec$shading, config$number_locale)
    }
    plot <- plot + do.call(ggplot2::labs, stats::setNames(list(value), name))
    chart$displayed[[name]] <- value
  }
  chart$locale <- config
  chart$dictionary <- dictionary
  attr(plot, "ggforma_chart") <- chart
  plot
}

#' @importFrom ggplot2 update_ggplot
S7::method(update_ggplot, list(plot_locale_component, ggplot2::class_ggplot)) <- apply_plot_locale

.onLoad <- function(libname, pkgname) S7::methods_register()

# S7 1.0 added explicit cleanup for external methods and their build markers.
# Older S7 versions use methods_register() alone.
.onUnload <- function(libpath) {
  if ("S7_on_unload" %in% getNamespaceExports("S7")) getExportedValue("S7", "S7_on_unload")()
}
if ("S7_on_build" %in% getNamespaceExports("S7")) getExportedValue("S7", "S7_on_build")()
