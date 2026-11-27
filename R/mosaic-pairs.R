# In joint independence a complete pair and its complete complement are the
# two categorical variables. Folding contiguous dimensions preserves R's cell
# order and lets the common independence fitter compute both means and leverage.
mosaic_pair_joint_fit <- function(counts, need_hat) {
  joint <- matrix(as.double(counts), nrow = prod(dim(counts)[1:2]))
  fit <- mosaic_product_fit(joint, NULL, need_hat)
  fit$method <- "product of the joint pair and complementary margins"
  fit
}

mosaic_pair_layout <- function(tab, row, column, model, type, residual, gap, max_cells) {
  variables <- names(dimnames(tab))
  pair <- c(column, row)
  other <- setdiff(variables, pair)
  if (model == "pairwise") {
    table <- marginSums(tab, match(pair, variables))
  } else {
    first <- if (model == "conditional") c(other, pair) else c(pair, other)
    table <- aperm(tab, match(first, variables))
  }
  given <- if (model == "conditional" && length(other)) other
  fit <- if (!is.null(given)) "conditional" else if (model == "joint") {
    if (!length(other)) stop("Joint independence needs a complementary dimension.")
    structure(list(), class = "forma_mosaic_pair_joint")
  } else "independence"
  z <- mosaic_layout(table, model = fit, given = given, type = type, residual = residual,
                     gap = gap, max_cells = max_cells,
                     direction = rep(c("v", "h"), length.out = length(dim(table))))
  keys <- z$cells[unname(z$key_names)]
  names(keys) <- z$variables
  for (key in setdiff(variables, names(keys))) keys[[key]] <- NA_character_
  keys <- as.data.frame(lapply(keys[variables], as.character), check.names = FALSE)
  cells <- z$cells[setdiff(names(z$cells), unname(z$key_names))]
  cells$.mosaic_keys <- I(keys)
  cells$matrix_row <- factor(row, levels = variables)
  cells$matrix_col <- factor(column, levels = variables)
  cells$matrix_model <- model
  cells
}

mosaic_pairs_facet <- function(lang, dictionary) {
  translate <- function(values) forma_translate(as.character(values), lang, "variable", dictionary)
  ggplot2::facet_grid(rows = ggplot2::vars(matrix_row = .data$matrix_row),
                      cols = ggplot2::vars(matrix_col = .data$matrix_col), drop = FALSE,
                      labeller = ggplot2::labeller(matrix_row = translate, matrix_col = translate))
}

mosaic_pairs_tiles <- function(cells, residual, lang, dictionary, number_locale = lang,
                               percent_locale = lang) {
  hover <- list(cells = cells[c("matrix_cell", ".mosaic_keys", "matrix_model", "observed", "expected",
                                "residual", "proportion")],
                args = list(residual = residual), lang = lang, dictionary = dictionary,
                number_locale = number_locale, percent_locale = percent_locale)
  geom_mosaic(ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = .data$ymin,
                           ymax = .data$ymax, fill = .data$residual,
                           mosaic_pair_id = I(.data$matrix_cell)),
              stat = "identity", colour = "grey60", linewidth = .18, pair_hover = hover)
}

mosaic_pairs_text <- function(chart, lang, dictionary, family) {
  data <- chart$diagonal_data
  if (chart$diagonal == "names") {
    data <- data[!duplicated(data$matrix_row), , drop = FALSE]
    data$label <- forma_translate(as.character(data$matrix_row), lang, "variable", dictionary)
    data$x <- .5
    data$y <- .5
  } else {
    data$label <- data$level
    for (id in levels(data$matrix_row)) {
      at <- which(data$matrix_row == id)
      data$label[at] <- forma_labels(data$level[at], id, lang, dictionary)
    }
    data$y <- .075
  }
  ggplot2::geom_text(ggplot2::aes(x = .data$x, y = .data$y, label = .data$label),
                     data = data, size = if (chart$diagonal == "names") 3.5 else 2.5,
                     family = family, check_overlap = TRUE, inherit.aes = FALSE)
}

localize_mosaic_pairs <- function(plot, chart, config, dictionary, explicit_family) {
  if (!explicit_family) config$font_family <- chart$family
  tile_at <- which(vapply(plot@layers, identical, logical(1), y = chart$recipe$tile_ref))
  if (length(tile_at)) {
    tiles <- mosaic_pairs_tiles(plot@data, chart$recipe$residual, config$lang, dictionary,
                                config$number_locale, config$percent_locale)
    for (i in tile_at) plot@layers[[i]] <- tiles
    chart$recipe$tile_ref <- tiles
  }
  at <- which(vapply(plot@layers, identical, logical(1), y = chart$recipe$text_ref))
  if (length(at)) {
    text <- mosaic_pairs_text(chart$recipe, config$lang, dictionary, config$font_family)
    for (i in at) plot@layers[[i]] <- text
    chart$recipe$text_ref <- text
  }
  if (identical(plot@facet, chart$facet_ref)) {
    plot@facet <- mosaic_pairs_facet(config$lang, dictionary)
    chart$facet_ref <- plot@facet
  }
  scale <- plot@scales$get_scales("fill")
  if (!is.null(scale) && identical(scale$ggforma_locale_owner, chart$scale_token)) {
    plot@scales <- plot@scales$clone()
    scale <- plot@scales$get_scales("fill")
    scale$labels <- function(x) forma_format(x, "number", config$number_locale)
  }
  themes <- locale_chart_theme(plot@theme, chart$theme_ref, config, explicit_family)
  plot@theme <- themes$theme
  chart$theme_ref <- themes$original
  chart$family <- config$font_family
  list(plot = plot, chart = chart, locale = config)
}

#' Compare categorical relationships in a Mosaic matrix
#'
#' Each off-diagonal panel is a separate call to the shared Mosaic layout and
#' model engine. The first dimension of a marginal plot comes from its column.
#' Choose an independence hypothesis separately for the upper and lower
#' triangles. All panels share one residual colour scale.
#'
#' @param x A frequency table, multidimensional array, xtabs, or data frame.
#' @param vars,weight For data frames, dimension columns (in matrix order)
#'   and an optional frequency column. Use bare names, quoted names or
#'   `all_of(names)`. Arrays supply dimension names and counts.
#' @param upper,lower Hypothesis to display in each triangle. `"pairwise"`
#'   sums over other dimensions, then fits independence to the two-way table.
#'   `"total"` fits mutual independence to the full table. `"conditional"`
#'   splits on the remaining variables first and fits independence of the
#'   displayed pair within their joint strata. `"joint"` fits independence
#'   between the pair taken together and its complement taken together.
#'   Use `"none"` to leave one triangle blank.
#' @param diagonal Draw observed univariate marginal proportions as bars, or
#'   print dimension names. Each bar height uses the same zero-to-one scale.
#' @param max_cells Maximum cross-product size of the input and maximum
#'   combined count of all off-diagonal rectangles before drawing.
#' @param gap Parent-relative numeric spacing or a named spacing preset shared
#'   by the panels. Absolute device units are unavailable in a matrix because
#'   its facet size is determined when the whole plot is drawn.
#' @param lang,dictionary Display language and optional local dictionary.
#'   Matrix strips use the variable context. Diagonal level labels use the
#'   corresponding original variable name as their dictionary context.
#' @inheritParams mosaic_layout
#' @return A standard ggplot. Its `data` contains the off-diagonal counts,
#'   expectations, selected residuals, bounds and source IDs in `.mosaic_keys`.
#'   Collapsed dimensions have missing IDs in marginal cells. Diagonal bars
#'   summarize the original observed table for both area types. Shared
#'   residual shading is descriptive across the matrix. In
#'   `plotly::ggplotly()`, off-diagonal tooltips show the panel's model,
#'   original category IDs, observed and expected counts and the selected
#'   residual. Dictionary context `"mosaic.model"` translates the model
#'   IDs `pairwise`, `total`, `conditional` and `joint`.
#' @references Meyer, Zeileis and Hornik (2006), The Strucplot Framework:
#'   Visualizing Multi-way Contingency Tables with vcd. \doi{10.18637/jss.v017.i03}.
#' @seealso [ggmosaic()], [mosaic_layout()].
#' @examples
#' ggmosaic_pairs(HairEyeColor, upper = "pairwise", lower = "conditional")
#' @export
ggmosaic_pairs <- function(x, vars = NULL, weight = NULL, upper = "pairwise", lower = upper,
                           diagonal = c("marginal", "names"), type = c("observed", "expected"),
                           residual = c("pearson", "standardized", "deviance", "FT"),
                           gap = "hierarchical", lang = NULL, dictionary = NULL,
                           max_cells = 100000L) {
  diagonal <- match.arg(diagonal)
  type <- match.arg(type)
  residual <- match.arg(residual)
  choices <- c("pairwise", "total", "conditional", "joint", "none")
  upper <- match.arg(upper, choices)
  lower <- match.arg(lower, choices)
  if (upper == "none" && lower == "none") stop("Choose a model for at least one triangle.")
  if (grid::is.unit(gap) || is.function(gap)) stop("Use relative gaps or a preset for Mosaic matrix panels.")
  select <- function(q) {
    if (!rlang::quo_is_null(q)) column_selection_names(rlang::quo_get_expr(q), rlang::quo_get_env(q))
  }
  dims <- select(rlang::enquo(vars))
  weights <- select(rlang::enquo(weight))
  if (inherits(x, "ftable") || inherits(x, "structable")) x <- as.table(x)
  if (is.data.frame(x)) {
    tab <- mosaic_counts(x, dims, weights, max_cells = max_cells)
  } else {
    if (!is.array(x) || !is.numeric(x) || !is.null(dims) || !is.null(weights)) {
      stop("Supply a frequency array, or a data frame with vars and an optional weight.")
    }
    if (identical(attr(x, "weight_type"), "survey")) stop("Mosaic matrix models require frequency counts.")
    mosaic_check_cell_budget(dim(x), max_cells)
    mosaic_check_weights(x, "frequency")
    tab <- array(as.double(x), dim(x), mosaic_normalized_labels(x))
  }
  dims <- names(dimnames(tab))
  n <- length(dims)
  if (as.double(n) * (n - 1) / 2 * sum(c(upper, lower) != "none") > max_cells) {
    stop("The combined Mosaic matrix exceeds max_cells.")
  }
  idx <- which(upper.tri(matrix(0, length(dims), length(dims))), arr.ind = TRUE)
  tiles <- vector("list", 2L * nrow(idx))
  size <- dim(tab)
  required <- 0
  for (mode in c(upper, lower)) {
    if (mode != "none") required <- required + if (mode == "pairwise") {
      sum(as.double(size[idx[, 1L]]) * size[idx[, 2L]])
    } else nrow(idx) * as.double(length(tab))
  }
  if (required > max_cells) stop("The combined Mosaic matrix exceeds max_cells.")
  for (i in seq_len(nrow(idx))) {
    row <- dims[idx[i, 1L]]
    column <- dims[idx[i, 2L]]
    if (upper != "none") {
      tiles[[i]] <- mosaic_pair_layout(tab, row, column, upper, type, residual, gap, max_cells)
    }
    if (lower != "none") {
      tiles[[i + nrow(idx)]] <- mosaic_pair_layout(tab, column, row, lower, type, residual, gap, max_cells)
    }
  }
  cells <- do.call(rbind, tiles)
  rownames(cells) <- NULL
  cells$matrix_cell <- seq_len(nrow(cells))
  bars <- lapply(seq_along(dims), function(i) {
    values <- marginSums(tab, i)
    n <- length(values)
    centres <- (seq_len(n) - .5) / n
    id <- factor(dims[i], levels = dims)
    data.frame(matrix_row = id, matrix_col = id, level = dimnames(tab)[[i]],
               observed = as.numeric(values), proportion = as.numeric(values) / sum(values),
               x = centres, xmin = centres - .37 / n, xmax = centres + .37 / n)
  })
  recipe <- list(diagonal = diagonal, diagonal_data = do.call(rbind, bars), residual = residual)
  p <- ggplot2::ggplot(cells) + mosaic_pairs_tiles(cells, residual, lang, dictionary)
  if (diagonal == "marginal") {
    p <- p + ggplot2::geom_rect(ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = .16,
                                              ymax = .16 + .8 * .data$proportion),
                                data = recipe$diagonal_data, fill = "grey35")
  }
  titles <- c(pearson = "Pearson residual", standardized = "Standardized Pearson residual",
              deviance = "Deviance residual", FT = "Freeman-Tukey residual")
  title_id <- paste0(residual, "_residual")
  title <- if (!is.null(lang)) forma_translate(title_id, lang, "stat", dictionary, missing = "NA") else NA_character_
  if (is.na(title)) title <- unname(titles[residual])
  p <- p + mosaic_pairs_text(recipe, lang, dictionary, "sans") + mosaic_pairs_facet(lang, dictionary) +
    ggplot2::coord_fixed(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::scale_fill_gradient2(low = "#B2182B", mid = "#F7F7F7", high = "#2166AC", na.value = "grey85") +
    ggplot2::labs(x = NULL, y = NULL, fill = title) +
    theme_forma(grid = "none") +
    ggplot2::theme(axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                   panel.border = ggplot2::element_rect(fill = NA, colour = "grey82", linewidth = .25),
                   panel.spacing = grid::unit(2, "mm"))
  recipe$text_ref <- utils::tail(p@layers, 1L)[[1L]]
  recipe$tile_ref <- p@layers[[1L]]
  p <- register_locale_chart(p, "mosaic_pairs", dims, c("matrix_row", "matrix_col"),
                             lang, dictionary, recipe, NULL)
  chart <- plot_locale_recipe(p)
  chart$labels <- c(fill = title_id)
  chart$contexts <- c(fill = "stat")
  chart$fallback <- list(fill = unname(titles[residual]))
  chart$displayed <- list(fill = title)
  attr(p, "ggforma_chart") <- chart
  p
}
