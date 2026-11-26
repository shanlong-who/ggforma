# A pre-stat aesthetic must have a single value per computed cell.
mosaic_cell_aesthetics <- function(layout, keys, data) {
  aesthetics <- intersect(c("fill", "colour", "alpha", "linetype", "linewidth"), names(data))
  if (!length(aesthetics)) return(list())
  totals <- nrow(layout$cells)
  index <- rep(1L, nrow(keys))
  stride <- 1
  for (var in layout$variables) {
    levels <- levels(layout$cells[[layout$key_names[[var]]]])
    index <- index + (match(keys[[var]], levels) - 1) * stride
    stride <- stride * length(levels)
  }
  first <- match(seq_len(totals), index)
  result <- list()
  for (name in aesthetics) {
    value <- data[[name]]
    unique_key <- unique(data.frame(cell = index, value = value))
    if (anyDuplicated(unique_key$cell)) {
      stop("Mapped ", name, " varies within a Mosaic cell. Include its dimension in vars, ",
           "use a facet, or map a computed cell value with after_stat().", call. = FALSE)
    }
    result[[name]] <- value[first]
    # A constant can be used in every cell, including sampling zeros.
    if (length(unique(value)) == 1L) result[[name]] <- rep(value[1L], totals)
  }
  result
}

mosaic_position_scales <- function(layout, panels) {
  for (panel in unique(as.integer(panels))) {
    for (axis in layout$get_scales(panel)) {
      if (!is.null(axis) && (axis$is_discrete() || axis$get_transformation()$name != "identity")) {
        stop("Mosaic area geometry requires continuous identity position scales.", call. = FALSE)
      }
    }
  }
}

StatMosaicIdentity <- ggplot2::ggproto("StatMosaicIdentity", ggplot2::StatIdentity,
  optional_aes = "mosaic_pair_id",
  extra_params = c("na.rm", "pair_hover"),
  compute_layer = function(self, data, params, layout) {
    mosaic_position_scales(layout, data$PANEL)
    data
  }
)

mosaic_native_layer <- function(mapping, data, stat, geom, vars, position, settings,
                                expected, structural, na.rm, show.legend, inherit.aes, ...) {
  if (!identical(position, "identity") && !inherits(position, "PositionIdentity")) {
    stop("Mosaic bounds require an identity position adjustment.")
  }
  if (identical(geom, "mosaic")) geom <- GeomFormaMosaic
  if (identical(stat, "mosaic")) stat <- StatFormaMosaic
  if (identical(stat, "identity") || identical(stat, ggplot2::StatIdentity)) stat <- StatMosaicIdentity
  params <- list(na.rm = na.rm, ...)
  if (identical(stat, StatFormaMosaic)) {
    dims <- mosaic_selection_names(rlang::quo_get_expr(vars), rlang::quo_get_env(vars))
    if (!is.character(dims) || length(dims) < 2L || anyNA(dims) ||
        any(!nzchar(dims)) || anyDuplicated(dims)) {
      stop("Set vars to at least two distinct categorical columns.")
    }
    columns <- stats::setNames(lapply(dims, rlang::data_sym), dims)
    source <- rlang::expr(base::I(base::list2DF(base::list(!!!columns))))
    if (is.null(mapping)) mapping <- ggplot2::aes()
    mapping$mosaic_source <- rlang::new_quosure(source, baseenv())
    params$spec <- list(dims = dims, args = settings, expected = expected,
                        structural = structural, shade = "none", hierarchy = integer(),
                        label = NULL)
  } else if (!rlang::quo_is_null(vars)) {
    stop("Supply vars only with the Mosaic statistic. Identity geometry takes computed bounds.")
  }
  ggplot2::layer(mapping = mapping, data = data, stat = stat, geom = geom,
                 position = position, params = params, show.legend = show.legend,
                 inherit.aes = inherit.aes)
}

#' Draw Mosaic tiles or compute a panel-wise contingency table
#'
#' The statistic builds one complete contingency table per panel. Map an
#' optional count to `weight`. All fill groups share one denominator and one
#' model. Mapped fill, colour, alpha, linewidth and linetype must be constant
#' within each cell. For a complete set of category colours including unused
#' levels use, for example, `after_stat(.mosaic_keys$Sex)`. The layer returns
#' observed, expected, residual and proportion, the plotted area shares
#' `area_proportion` and `conditional_area_proportion`, rectangle bounds, label
#' centres, original dimension columns in the data frame `.mosaic_keys`,
#' and the panel fit summary in the first cell's `.mosaic_diagnostics`.
#' Use the selected residual in `after_stat(residual)`. Use [ggmosaic()] for
#' measured hierarchy and leaf labels, translated guides and zero markers.
#' Position scales must use continuous identity transforms. Tile areas
#' represent the selected observed or expected frequencies in linear
#' Cartesian coordinates with zero gaps.
#'
#' @param mapping Mappings from [ggplot2::aes()]. Use computed values with
#'   [ggplot2::after_stat()]. A mapped group does not split a panel's table.
#' @param data Layer data. The default inherits the plot's data.
#' @param stat,geom Statistic or geom for this layer. With `stat = "identity"`
#'   supply finished xmin, xmax, ymin and ymax aesthetics and omit vars.
#' @param position Identity position adjustment.
#' @param ... Other layer parameters or fixed aesthetics.
#' @param na.rm Passed to the geom. Invalid frequencies always produce an error.
#' @param show.legend,inherit.aes Standard ggplot2 layer controls.
#' @inheritParams ggmosaic
#' @inheritParams mosaic_layout
#' @return A ggplot2 layer.
#' @seealso [ggmosaic()], [mosaic_layout()].
#' @examples
#' d <- as.data.frame(Titanic)
#' ggplot2::ggplot(d) +
#'   geom_mosaic(ggplot2::aes(weight = Freq, fill = ggplot2::after_stat(residual)),
#'               vars = c(Class, Sex, Age)) +
#'   ggplot2::facet_wrap(~ Survived) + ggplot2::coord_fixed()
#' ggplot2::ggplot(d, ggplot2::aes(weight = Freq)) +
#'   stat_mosaic(ggplot2::aes(x = ggplot2::after_stat(label_x),
#'                            y = ggplot2::after_stat(label_y),
#'                            label = ggplot2::after_stat(observed)),
#'               vars = c(Class, Sex), geom = "text") +
#'   ggplot2::coord_fixed()
#' @export
geom_mosaic <- function(mapping = NULL, data = NULL, stat = "mosaic", position = "identity",
                        ..., vars = NULL, model = "independence", expected = NULL,
                        structural = NULL, given = NULL, residual = "pearson",
                        weight_type = "frequency", direction = NULL, gap = 0,
                        sort = "level", max_cells = 100000L, na.rm = FALSE,
                        show.legend = NA, inherit.aes = TRUE, type = "observed",
                        zero_split = FALSE, layout_size = NULL, residuals = NULL) {
  settings <- list(model = model, given = given, residual = residual, residuals = residuals, weight_type = weight_type,
                   direction = direction, gap = gap, sort = sort, max_cells = max_cells,
                   type = type, zero_split = zero_split, layout_size = layout_size)
  mosaic_native_layer(mapping, data, stat, "mosaic", rlang::enquo(vars), position, settings,
                      expected, structural, na.rm, show.legend, inherit.aes, ...)
}

#' @rdname geom_mosaic
#' @export
stat_mosaic <- function(mapping = NULL, data = NULL, geom = "mosaic", position = "identity",
                        ..., vars = NULL, model = "independence", expected = NULL,
                        structural = NULL, given = NULL, residual = "pearson",
                        weight_type = "frequency", direction = NULL, gap = 0,
                        sort = "level", max_cells = 100000L, na.rm = FALSE,
                        show.legend = NA, inherit.aes = TRUE, type = "observed",
                        zero_split = FALSE, layout_size = NULL, residuals = NULL) {
  settings <- list(model = model, given = given, residual = residual, residuals = residuals, weight_type = weight_type,
                   direction = direction, gap = gap, sort = sort, max_cells = max_cells,
                   type = type, zero_split = zero_split, layout_size = layout_size)
  mosaic_native_layer(mapping, data, "mosaic", geom, rlang::enquo(vars), position, settings,
                      expected, structural, na.rm, show.legend, inherit.aes, ...)
}
