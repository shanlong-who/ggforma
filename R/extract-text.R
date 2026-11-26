#' Inventory plot text for local review
#'
#' Use ggplot2's built labels, guide keys, panel summaries and layer-data
#' accessors. Standard wrap and grid facets also expose their formatted strips.
#' A custom strip with no matching variable retains an unknown ID. Markup
#' and formulas remain literal. Mosaic labels are candidates before physical
#' size filtering. The inventory can include hidden axis or legend labels.
#' Third-party grobs and arbitrary text geoms are outside the annotation
#' inventory. Building the plot evaluates its statistics and user callbacks.
#' @param plot A ggplot object.
#' @param parts One or more of \code{"labels"}, \code{"guides"},
#'   \code{"facets"}, \code{"categories"} and \code{"annotations"}.
#' @return A data frame with role, context, stable ID (when known), text,
#'   content type, panel, layer and status. Source-only facet rows contain
#'   original keys. Only explicitly registered labels have a translation ID.
#' @seealso [locale_forma()], [forma_dictionary()].
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
#'   ggplot2::geom_point() + ggplot2::labs(title = "Car measurements")
#' extract_plot_text(p, "labels")
#' @export
extract_plot_text <- function(plot, parts = c("labels", "guides", "facets",
                                              "categories", "annotations")) {
  if (!ggplot2::is_ggplot(plot)) stop("plot must be a ggplot object.", call. = FALSE)
  parts <- match.arg(parts, c("labels", "guides", "facets", "categories", "annotations"),
                     several.ok = TRUE)
  built <- ggplot2::ggplot_build(plot)
  meta <- plot_locale_recipe(plot)
  labels <- ggplot2::get_labs(built)
  panels <- ggplot2::summarise_layout(built)
  result <- list(data.frame(role = character(), context = character(), id = character(),
                            text = character(), type = character(), panel = integer(),
                            layer = integer(), status = character()))
  add <- function(role, context, id, values, type = "text", panel = NA_integer_,
                  layer = NA_integer_, status = "display") {
    if (!length(values)) return(invisible())
    if (is.expression(values)) type <- "formula"
    if (is.language(values) && !is.expression(values)) values <- list(values)
    values <- as.list(values)
    expressions <- vapply(values, is.language, logical(1))
    text <- vapply(values, function(x) {
      if (is.language(x)) return(paste(deparse(x), collapse = " "))
      if (length(x) != 1L) return(NA_character_)
      as.character(x)
    }, character(1), USE.NAMES = FALSE)
    types <- rep_len(type, length(text))
    types[expressions] <- "formula"
    types[types == "text" & grepl("<[A-Za-z/][^>]*>|\\*\\*|`", text)] <- "markup"
    keep <- !is.na(text) & nzchar(text)
    if (!any(keep)) return(invisible())
    rows <- data.frame(role = role, context = context, id = as.character(id), text = text,
                       type = types, panel = as.integer(panel), layer = layer, status = status,
                       stringsAsFactors = FALSE)
    result[[length(result) + 1L]] <<- rows[keep, , drop = FALSE]
  }
  positions <- c("x", "y", "x.sec", "y.sec")
  aesthetics <- c("fill", "colour", "shape", "size", "alpha", "linetype", "linewidth")
  if ("labels" %in% parts) {
    for (field in intersect(c("title", "subtitle", "caption", "tag", positions, aesthetics),
                            names(labels))) {
      known <- field %in% names(meta$labels) && field %in% names(meta$displayed) &&
        identical(labels[[field]], meta$displayed[[field]])
      id <- if (known) meta$labels[[field]] else NA_character_
      add("label", paste0("plot.", field), id, labels[[field]])
    }
  }
  if ("guides" %in% parts) {
    add_guide <- function(keys, aesthetic, panel = NA_integer_) {
      if (is.data.frame(keys)) {
        if (!is.null(keys$.label)) {
          ids <- if (is.null(keys$.value)) NA_character_ else keys$.value
          add("guide_key", aesthetic, ids, keys$.label, panel = panel, status = "guide")
        }
      } else if (is.list(keys)) {
        for (part in keys) add_guide(part, aesthetic, panel)
      }
    }
    for (axis in positions) {
      for (panel in as.integer(panels$panel)) {
        add_guide(ggplot2::get_guide_data(built, axis, panel), axis, panel)
      }
    }
    for (aes in aesthetics) add_guide(ggplot2::get_guide_data(built, aes), aes)
  }
  if ("facets" %in% parts) {
    strips <- ggplot2::get_strip_labels(built)
    for (i in seq_len(nrow(panels))) {
      vars <- panels$vars[[i]]
      matched <- character()
      positions <- c(facets = i, rows = panels$row[i], cols = panels$col[i])
      for (group in intersect(names(strips), names(positions))) {
        strip <- strips[[group]]
        at <- positions[[group]]
        if (!is.data.frame(strip) || at > nrow(strip)) next
        for (var in names(strip)) {
          id <- if (var %in% names(vars)) as.character(vars[[var]]) else NA_character_
          add("facet", var, id, strip[[var]][at], panel = panels$panel[i])
        }
        matched <- union(matched, names(strip))
      }
      for (var in setdiff(names(vars), matched)) {
        id <- as.character(vars[[var]])
        add("facet", var, id, id, panel = panels$panel[i], status = "source_only")
      }
    }
  }
  if (any(c("categories", "annotations") %in% parts)) {
    for (i in seq_along(plot@layers)) {
      fmt <- attr(plot@layers[[i]], "ggforma_text_format", exact = TRUE)
      if (is.null(fmt) && is.null(meta$kind)) next
      d <- ggplot2::get_layer_data(built, i)
      if ("annotations" %in% parts) {
        if (!is.null(fmt)) add("annotation", "layer.label", NA_character_, d$label,
                               fmt, d$PANEL, i, "candidate")
        if (!is.null(d$.mosaic_label)) {
          add("tile_label", "mosaic.label", NA_character_, d$.mosaic_label,
              panel = d$PANEL, layer = i, status = "candidate")
        }
      }
      if ("categories" %in% parts) {
        if (!is.null(d$.mosaic_keys)) {
          for (var in names(d$.mosaic_keys)) {
            ids <- as.character(d$.mosaic_keys[[var]])
            add("category", var, ids, forma_labels(ids, var, meta$locale$lang, meta$dictionary),
                panel = d$PANEL, layer = i, status = "key")
          }
        } else if (identical(meta$kind, "pie") && !is.null(d$slice) &&
                   !is.null(d$category_label) && is.null(fmt)) {
          add("category", meta$variables[1L], d$slice, d$category_label,
              panel = d$PANEL, layer = i, status = "key")
        }
      }
    }
  }
  out <- unique(do.call(rbind, result))
  rownames(out) <- NULL
  out
}
