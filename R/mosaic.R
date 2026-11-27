#' Draw a multidimensional Mosaic plot
#'
#' The Mosaic statistic calculates a complete, independent layout inside
#' each ggplot2 panel from its original rows. Category IDs determine grouping,
#' ordering and colour. Translations affect only displayed text. Each panel
#' must have a positive total. Residual shades describe deviations from the
#' selected model; the cut points are not multiplicity-adjusted tests.
#'
#' @param x A data frame, formula, numeric array, table, xtabs, ftable, vcd structable,
#'   or MASS loglm fit saved with fitted = TRUE and keep.frequencies = TRUE.
#'   In a formula, `response ~ predictors | strata` splits by strata first,
#'   then predictors, then response. Either the response or strata can be omitted.
#'   A dot selects remaining dimensions. Formulas on tables may collapse omitted
#'   dimensions. On data frames, explicitly selected numeric codes are treated as levels.
#' @param subset Optional row selection, evaluated in the input data before
#'   aggregation. Use a logical vector or positive row indices.
#' @param na.action Optional missing-data function on the selected columns
#'   of raw data, such as [stats::na.omit()]. The default diagnoses missing values.
#' @param view `"mosaic"` uses the chosen split directions. `"doubledecker"`
#'   uses predictor widths and response heights. The last dimension supplies
#'   the response unless specified. `"spine"` uses one predictor, binning
#'   numeric data into a spinogram. Its x tick positions are cumulative bin shares.
#'   `"conditional"` draws an equal-sized panel per conditioning stratum
#'   with its own fitted model and local area denominator.
#' @param fit_scope For a conditional display, `"panel"` fits each stratum
#'   separately. `"table"` fits the entire keyed contingency table once and
#'   projects its expectations and residuals into the corresponding panels.
#'   Geometry is normalized within each panel in both displays.
#' @param breaks Numeric bin boundaries, bin count or histogram rule for a
#'   spinogram. Default is Sturges. Intervals close on the right and include
#'   the lowest endpoint. Set cut points explicitly for comparable editions.
#' @param panel Optional function of a computed, single-row cell data frame.
#'   Return a grid grob (or NULL) to draw within its tile's clipped viewport.
#'   Keys are available as `.mosaic_keys`. For interactive marks use a
#'   ggplot2 layer with [stat_mosaic()] instead of a device-specific grob.
#' @param ... Must be empty. Supply further options by exact name.
#' @param data Data frame supplying a formula, or the dataset when x is omitted.
#' @param vars Two or more categorical columns, e.g. \code{c(region, sex)}.
#'   Quoted names and \code{all_of(name_vector)} are supported. Character
#'   levels follow first appearance. Set factor levels for a custom order.
#' @param weight Optional single column of counts or descriptive weights.
#' @param facet Optional data-frame column(s) to facet using facet_wrap().
#'   Ordinary \code{+ facet_wrap()} or \code{+ facet_grid()} on the original
#'   columns also triggers independent per-panel model fitting and geometry.
#' @inheritParams mosaic_layout
#' @param expected,structural Aligned arrays as in [mosaic_layout()]. May also
#'   be functions of the panel's count array returning the corresponding array.
#' @param shade One of \code{"none"}, \code{"pearson"} (continuous Pearson),
#'   \code{"residual"} (continuous selected residual), \code{"bands"} (signed
#'   levels of the selected residual) or \code{"category"}. TRUE or
#'   \code{"hcl"} uses stepped diverging colours. \code{"friendly"} adds
#'   classic signed outlines. A [mosaic_max_test()] result uses calibrated
#'   shading for its original fixed-margin Pearson model.
#' @param residual_title Optional plain-text display name for supplied residuals.
#'   A user dictionary can translate this text in the stat context.
#' @param global_test Optional pure function of the full keyed frequency array,
#'   returning an htest with a p.value and method. With HCL or Friendly shading
#'   a global p above global_alpha reduces fill chroma. Cell bands stay
#'   descriptive. The chosen test is called once and frozen with its table.
#' @param global_alpha Tail probability used only to switch the global palette.
#' @param category Original dimension name for category shading.
#' @param condvars Conditioning dimension names or indices. Their empirical
#'   masses determine the size of each stratum. With two or more remaining
#'   dimensions the default model fits mutual independence within strata.
#' @param highlighting A single response dimension name or index. It is split
#'   last and highlighted by category by default. A two-sided formula does this too.
#' @param highlighting_direction Direction in which the response levels advance:
#'   `"top"`, `"bottom"`, `"left"` or `"right"`.
#' @param highlighting_fill Optional category colours in factor order, or named by original ID.
#' @param split_vertical Logical scalar or vector by depth. TRUE advances from
#'   left to right and FALSE from top to bottom. Use either this or direction.
#' @param labeling Place labels along the `"border"`, in `"cells"`, in `"both"`,
#'   or use `"none"`. Default is border. Explicit leaf or hierarchy settings
#'   retain the cell-label behaviour of earlier versions.
#'   Alternatively, supply a function of `layout` and `margins`. On each draw
#'   it receives the panel's complete layout and a data frame of candidates
#'   with original node IDs, translated labels, anchors, bounds, panel width
#'   and height, and text metrics in millimetres. Return a data frame with
#'   `node` and any subset of the original candidates. You may replace
#'   `label`, `title`, `angle`, `automatic` and `style`. Title, angle,
#'   automatic rotation and style must be consistent within a depth.
#'   Empty output hides the border. Device-specific callbacks affect static
#'   drawing. They may run again on resize or export.
#' @param label_sides,label_rotation Optional border sides or rotation angles,
#'   scalar, by depth, or named by dimension. Use side `"none"` to omit a dimension.
#' @param label_repeat,label_abbrev Border label controls by dimension. Set
#'   repeat to FALSE to label the widest occurrence of each original level.
#'   Set a maximum grapheme count to shorten translated text with an ellipsis.
#' @param label_style Border level style by dimension, following the same
#'   naming rules as label_sides. Choose `"plain"`, `"boxed"`, `"left"`, or
#'   `"boxed_left"`. Left alignment starts at the lower-coordinate edge of
#'   each conditional interval and adjusts for physical collisions.
#' @param zero_size Size in millimetres of the sampling-zero marker. Supplying
#'   a positive size enables marks by default. A size of zero hides them.
#' @param zero_shade Use each cell's fill colour for its sampling-zero marker.
#' @param zero_gp Grid graphical parameters for zero marks. Use scalar
#'   col, fill, lwd and alpha. Shading overrides the outline and fill colours.
#' @param zero_pch Grid point shape (0 to 25). Filled symbols 21 to 25 use
#'   separate outline and interior colours. The default is a cross.
#' @param cuts Increasing positive cut points on absolute selected residuals.
#' @param colours Optional residual colours from negative to positive. For a
#'   continuous scale supply three colours, and for bands one per level.
#' @param label Leaf label. Use NULL to omit, a function of the complete
#'   panel cell table returning one value per row, a field name, or a string
#'   template such as \code{"\{level\}\\n\{observed\}"}. Fields include
#'   level, variable, observed, expected, residual, proportion,
#'   conditional_proportion, percent and conditional_percent.
#' @param hierarchy TRUE for all internal depths, FALSE for none, or the
#'   integer depths to label. Each internal group gets a separate candidate
#'   heading. Labels that cannot fit inside their groups are omitted.
#' @param hierarchy_label Internal heading template. Fields include level,
#'   variable, observed, percent and conditional_percent. A function receives
#'   the eligible nodes and returns one string per row.
#' @param label_hjust,label_vjust Placement of the measured leaf label within
#'   free tile space, from 0 (left or bottom) to 1 (right or top).
#' @param label_format Leaf label grammar: \code{"plain"}, \code{"markdown"}
#'   or \code{"formula"}. For a formula supply a literal plotmath string
#'   or a callback generating valid strings, independently of display language.
#'   With markdown and a function the caller supplies ready-to-render markup.
#'   Text inserted into a markup template is escaped.
#' @param label_size Text size in points.
#' @param family Installed font family used for cell and hierarchy labels.
#' @param padding Space inside a tile between its edge and text, as a grid unit.
#' @param angle Leaf label rotation in degrees.
#' @param mark_zero Draw a cross for sampling zeros. Structural zeros are excluded.
#' @param border,linewidth,linetype Tile outline colour, width and type.
#' @param lang Optional BCP 47 display language, independent of split direction.
#' @param dictionary Optional local translation table accepted by [forma_labels()].
#'   The dimension name is the lookup variable for category levels.
#' @return A standard ggplot. \code{ggplot2::layer_data(plot, 1)} gives the
#'   computed cells with panel IDs, observations, model diagnostics, original IDs
#'   in \code{.mosaic_keys}, and bounds. [mosaic_layout()] returns the hierarchy
#'   directly for numeric array input. Use linear Cartesian coordinates.
#' @seealso [mosaic_layout()], [geom_mosaic()], [ggmosaic_pairs()].
#' @examples
#' ggmosaic(HairEyeColor, shade = "bands", hierarchy = 1)
#' d <- as.data.frame(Titanic)
#' ggmosaic(~ Class + Age, data = d, weight = Freq, facet = Survived)
#' @export
ggmosaic <- function(x, ..., data = NULL, vars = NULL, weight = NULL, facet = NULL,
                     model = "independence", expected = NULL, structural = NULL,
                     weight_type = "frequency", direction = NULL, gap = 0,
                     sort = "level", max_cells = 100000L, shade = "none",
                     category = NULL, cuts = c(2, 4), label = "level", hierarchy = TRUE,
                     label_format = "plain", label_size = 9, family = "sans",
                     padding = grid::unit(1, "mm"), angle = 0, mark_zero = FALSE,
                     border = "white", linewidth = 0.25, linetype = 1,
                     lang = NULL, dictionary = NULL, given = NULL, residual = "pearson",
                     colours = NULL, hierarchy_label = "{level}",
                     label_hjust = 0.5, label_vjust = 0.5,
                     type = c("observed", "expected"), condvars = NULL,
                     highlighting = NULL, highlighting_direction = NULL, highlighting_fill = NULL,
                     split_vertical = NULL, zero_split = FALSE, zero_size = 1.7, zero_shade = FALSE,
                     labeling = NULL, label_sides = NULL, label_rotation = NULL,
                     view = c("mosaic", "doubledecker", "spine", "conditional"),
                     subset = NULL, na.action = NULL, panel = NULL, label_repeat = TRUE,
                     label_abbrev = NULL, breaks = NULL, fit_scope = c("panel", "table"),
                     layout_size = NULL, residuals = NULL, residual_title = NULL,
                     zero_gp = grid::gpar(), zero_pch = 4L, label_style = "plain",
                     global_test = NULL, global_alpha = .05) {
  rlang::check_dots_empty()
  default_model <- missing(model)
  if (!missing(global_alpha) && is.null(global_test)) stop("Supply global_test when setting global_alpha.")
  if (!is.null(residual_title) && (is.null(residuals) || !is_scalar_string(residual_title) ||
                                  !nzchar(residual_title))) stop("Set residual_title to one name for supplied residuals.")
  if (!is.null(residuals) && is.null(residual_title)) residual_title <- "Supplied residual"
  default_shade <- missing(shade)
  default_border <- missing(border)
  default_line <- missing(linetype)
  default_gap <- missing(gap)
  view <- match.arg(view)
  fit_scope <- match.arg(fit_scope)
  if (fit_scope == "table" && view != "conditional") stop("Table-wide fitting requires a conditional display with explicit strata.")
  if (!is.null(panel) && !is.function(panel)) stop("panel must be a function returning a grob or NULL.")
  label_fn <- if (is.function(labeling)) labeling
  if (!is.null(label_fn)) labeling <- "border"
  if (is.null(labeling)) labeling <- if (missing(label) && missing(hierarchy)) "border" else "cells"
  labeling <- match.arg(labeling, c("border", "cells", "both", "none"))
  if (!is.numeric(zero_size) || length(zero_size) != 1L || !is.finite(zero_size) || zero_size < 0) {
    stop("zero_size must be a nonnegative size in millimetres.")
  }
  if (!is.logical(zero_shade) || length(zero_shade) != 1L || is.na(zero_shade)) stop("zero_shade must be TRUE or FALSE.")
  zero_style <- mosaic_zero_style(zero_pch, zero_gp)
  if (!missing(zero_size) && missing(mark_zero)) mark_zero <- zero_size > 0
  type <- match.arg(type)
  if (missing(x)) {
    x <- data
    data <- NULL
  }
  select <- function(q) {
    if (rlang::quo_is_null(q)) return(NULL)
    column_selection_names(rlang::quo_get_expr(q), rlang::quo_get_env(q))
  }
  dims <- select(rlang::enquo(vars))
  weight <- select(rlang::enquo(weight))
  facets <- select(rlang::enquo(facet))
  form <- NULL
  if (inherits(x, "formula")) {
    if (is.null(data) || !is.null(dims)) stop("For a Mosaic formula supply data and omit vars.")
    form <- x
    x <- data
  } else if (!is.null(data)) {
    stop("Supply either a positional dataset or named data.")
  }
  if (inherits(x, "loglm")) {
    if (!default_model || !is.null(expected)) stop("A loglm data argument supplies its own model.")
    model <- x
    default_model <- FALSE
    x <- mosaic_loglm_observed(model)
  }
  if (inherits(x, "structable") || inherits(x, "ftable")) x <- as.table(x)
  table_input <- is.array(x)
  if (table_input) {
    if (!is.null(dims) || !is.null(weight)) stop("An array supplies all dimensions and counts.")
    mosaic_check_cell_budget(dim(x), max_cells)
    if (!is.numeric(x)) stop("Supply a numeric table or array.")
    levels <- mosaic_normalized_labels(x)
    dims <- names(levels)
    weight <- utils::tail(make.unique(c(dims, ".mosaic_count")), 1L)
    input <- expand.grid(lapply(levels, function(v) factor(v, levels = v)),
                         KEEP.OUT.ATTRS = FALSE)
    input[[weight]] <- as.double(x)
  } else {
    if (!is.data.frame(x)) stop("Supply a data frame, formula, table or array.")
    input <- as.data.frame(x)
  }
  if (!is.null(form)) {
    selected <- mosaic_formula_spec(form, names(input), c(weight, facets))
    dims <- selected$dims
    if (length(selected$by)) {
      if (!is.null(condvars)) stop("Specify conditioning dimensions once, in the formula or condvars.")
      condvars <- selected$by
    }
    if (length(selected$response)) {
      if (!is.null(highlighting)) stop("Specify the response once, in the formula or highlighting.")
      highlighting <- selected$response
    }
  }
  original_dims <- dims
  deck <- view %in% c("doubledecker", "spine")
  if (deck && is.null(highlighting)) highlighting <- utils::tail(dims, 1L)
  by <- mosaic_dimension_ids(condvars, dims, "condvars")
  response <- mosaic_dimension_ids(highlighting, dims, "highlighting")
  if (length(response) > 1L || any(response %in% by) || (length(by) && length(by) == length(dims))) {
    stop("Keep the response separate from the conditioning dimensions and leave a dimension to split.")
  }
  dims <- c(by, setdiff(dims, c(by, response)), response)
  if (view == "conditional") {
    if (!length(by) || length(setdiff(dims, by)) < 2L) stop("A conditional display needs strata and at least two panel dimensions.")
    facets <- unique(c(by, facets))
    dims <- setdiff(dims, by)
    by <- character()
  }
  subset_q <- rlang::enquo(subset)
  if (!rlang::quo_is_null(subset_q)) {
    keep <- rlang::eval_tidy(subset_q, input)
    if (is.logical(keep) && length(keep) == nrow(input) && !anyNA(keep)) {
      keep <- which(keep)
    } else if (!is.numeric(keep) || any(!is.finite(keep) | keep != floor(keep) |
                                        keep < 1 | keep > nrow(input))) {
      stop("subset must select rows with a nonmissing logical mask or positive indices.")
    }
    input <- input[keep, , drop = FALSE]
  }
  if (!is.null(na.action) && !table_input) {
    relevant <- unique(c(dims, weight, facets))
    if (!all(relevant %in% names(input))) stop("Unknown Mosaic or facet columns.")
    frame <- input[relevant]
    rownames(frame) <- as.character(seq_len(nrow(frame)))
    retained <- match(rownames(match.fun(na.action)(frame)), rownames(frame))
    if (anyNA(retained) || anyDuplicated(retained)) stop("na.action must preserve original row identities.")
    input <- input[retained, , drop = FALSE]
  }
  bin_breaks <- NULL
  if (view == "spine") {
    if (length(dims) != 2L) stop("A spine display requires one predictor and one response.")
    predictor <- dims[1L]
    values <- input[[predictor]]
    if (is.numeric(values)) {
      if (type != "observed") stop("Spinogram widths require observed bin counts.")
      if (!length(values) || any(!is.finite(values))) stop("A spinogram predictor must be finite after subset and na.action.")
      bin_breaks <- graphics::hist(values, breaks = if (is.null(breaks)) "Sturges" else breaks,
                                   plot = FALSE)$breaks
      input[[predictor]] <- cut(values, breaks = bin_breaks, include.lowest = TRUE)
    }
  }
  if (is.null(bin_breaks) && !is.null(breaks)) stop("breaks requires a numeric predictor in a spine view.")
  if (!is.null(form)) {
    for (nm in dims) {
      if (is.numeric(input[[nm]]) && is.null(dim(input[[nm]]))) input[[nm]] <- factor(input[[nm]])
    }
  }
  if (length(by) && default_model) model <- if (length(dims) - length(by) >= 2L) "conditional" else "none"
  if (fit_scope == "table" && default_model && is.null(expected)) model <- "conditional"
  if (!is.null(expected) && (inherits(expected, "formula") || is.list(expected) && !is.array(expected) && !is.function(expected))) {
    if (!default_model) stop("Supply the model in either expected or model.")
    model <- if (inherits(expected, c("formula", "loglm"))) expected else mosaic_margin_model(expected, original_dims)
    expected <- NULL
  } else if (!is.null(expected) && default_model) model <- "custom"
  if (length(by) && identical(model, "conditional")) {
    if (!is.null(given) && !setequal(given, by)) stop("given and condvars specify different strata.")
    given <- by
  }
  if (fit_scope == "table" && identical(model, "conditional") && is.null(given)) given <- facets
  expected <- mosaic_permute_input(expected, dims)
  structural <- mosaic_permute_input(structural, dims)
  if (length(response)) {
    if (default_shade) shade <- "category"
    if (is.null(category)) category <- response
  }
  if (deck) {
    if (!is.null(direction) || !is.null(split_vertical)) stop("The deck or spine view sets its split directions.")
    if (!is.null(bin_breaks) && (!identical(sort, "level") || (!default_gap && !all(gap == 0)))) {
      stop("Spinogram boundaries require level order and a zero gap.")
    }
    direction <- c(rep("x", length(dims) - 1L), "y")
    if (default_gap) {
      gap <- if (is.null(bin_breaks)) mosaic_gap("hierarchical", length(dims)) else rep(0, length(dims))
      gap[length(dims)] <- 0
    }
    if (is.null(label_sides)) {
      end_side <- if (length(highlighting_direction) == 1L && highlighting_direction %in% c("left","right")) "top" else "left"
      label_sides <- c(rep(if (is.null(bin_breaks)) "bottom" else "top", length(dims) - 1L), end_side)
    }
  }
  if (!is.null(split_vertical)) {
    if (!is.null(direction) || !is.logical(split_vertical) || anyNA(split_vertical) ||
        !length(split_vertical) %in% c(1L, length(dims))) stop("Use direction or a logical split_vertical by depth.")
    direction <- ifelse(split_vertical, "v", "h")
  }
  if (!is.null(highlighting_direction)) {
    if (!length(response)) stop("highlighting_direction requires a response or highlighting dimension.")
    if (is.null(direction)) direction <- rep(c("x", "y"), length.out = length(dims))
    if (length(direction) == 1L) direction <- rep(direction, length(dims))
    if (length(direction) != length(dims)) stop("Supply one direction or one per dimension.")
    direction[length(dims)] <- match.arg(highlighting_direction, c("top", "bottom", "left", "right"))
  }
  if (!is.null(facets) && (!length(facets) || anyDuplicated(facets) ||
                           !all(facets %in% names(input)))) stop("Unknown or duplicated facet columns.")
  # Freeze character level order before panels select different subsets.
  counts <- mosaic_counts(input, dims, weight, weight_type, max_cells)
  for (nm in dims) input[[nm]] <- factor(input[[nm]], levels = dimnames(counts)[[nm]])
  row_key <- utils::tail(make.unique(c(names(input), ".mosaic_row")), 1L)
  input[[row_key]] <- seq_len(nrow(input))

  if (is.logical(shade) && length(shade) == 1L && !is.na(shade)) shade <- if (shade) "hcl" else "none"
  calibrated <- inherits(shade, "forma_mosaic_max_test")
  if (calibrated && !is.null(residuals)) stop("Maximum shading requires the original Pearson residuals.")
  shading <- NULL
  if (calibrated || is.character(shade) && length(shade) == 1L && shade %in% c("hcl", "friendly")) {
    shading <- mosaic_shading_spec(shade, cuts, colours,
                                   if (!default_border) border, if (!default_line) linetype)
    shade <- shading$mode
  } else {
    shade <- match.arg(shade, c("none", "category", "pearson", "bands", "residual"))
  }
  residual <- match.arg(residual, c("pearson", "standardized", "deviance", "FT"))
  if (shade == "pearson" && (residual != "pearson" || !is.null(residuals))) {
    stop("Use shade = 'residual' or 'bands' for the selected residual.")
  }
  if (shade == "category" &&
      (!is.character(category) || length(category) != 1L || !category %in% dims)) {
    stop("category must name one of the Mosaic dimensions.")
  }
  if ((shade %in% c("pearson", "residual", "bands") || !is.null(shading)) &&
      identical(model, "none") && is.null(residuals)) {
    stop("Residual shading requires a frequency model.")
  }
  if (shade == "bands") mosaic_residual_bands(0, cuts)
  if (!is.null(global_test)) {
    if (length(facets) && fit_scope != "table") stop("A global test needs a single table or an explicit table-wide fit.")
    tested <- if (fit_scope == "table") {
      mosaic_counts(input, c(dims, facets), weight, weight_type, max_cells)
    } else counts
    shading <- mosaic_global_shading(shading, tested, global_test, global_alpha, weight_type, structural)
  }
  if (is.logical(hierarchy) && length(hierarchy) == 1L && !is.na(hierarchy)) {
    hierarchy <- if (hierarchy) seq_len(length(dims) - 1L) else integer()
  }
  if (!is.numeric(hierarchy) || any(!is.finite(hierarchy) | hierarchy != floor(hierarchy) |
                                    hierarchy < 1L | hierarchy >= length(dims))) {
    stop("hierarchy must be TRUE, FALSE or a vector of internal split depths.")
  }
  if (length(label_size) != 1L || !is.numeric(label_size) || !is.finite(label_size) ||
      label_size <= 0 || length(angle) != 1L || !is.numeric(angle) || !is.finite(angle)) {
    stop("Supply a positive finite label_size and a finite angle.")
  }
  if (!grid::is.unit(padding) || length(padding) != 1L || !is.finite(as.numeric(padding)) ||
      as.numeric(padding) < 0) stop("padding must be one finite nonnegative grid unit.")
  if (!is.logical(mark_zero) || length(mark_zero) != 1L || is.na(mark_zero)) {
    stop("mark_zero must be TRUE or FALSE.")
  }
  label_format <- match.arg(label_format, c("plain", "markdown", "formula"))
  if (!all(vapply(list(label_hjust, label_vjust), function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0 && x <= 1
  }, logical(1)))) stop("Label justification must be a number between zero and one.")
  margins <- if (labeling %in% c("border", "both")) {
    mosaic_margin_spec(mosaic_split_settings(direction, length(dims))$axis, dims, label_sides,
                       label_rotation, label_repeat, label_abbrev, label_style)
  }
  if (is.character(gap) && length(by)) gap <- mosaic_gap(gap, length(dims), length(by))
  layout_size <- mosaic_field_size(layout_size, gap)
  calculation <- list(direction = direction, gap = gap, sort = sort, model = model, type = type, zero_split = zero_split,
                      layout_size = layout_size,
                      weight_type = weight_type, max_cells = max_cells, given = given,
                      residual = residual, residuals = residuals)
  spec <- list(input = input, dims = dims, weight = weight, args = calculation,
               expected = expected, structural = structural, shade = shade, category = category,
               cuts = cuts, label = label, hierarchy = unique(hierarchy), label_format = label_format,
               hierarchy_label = hierarchy_label, margins = margins, label_fn = label_fn,
               shading = shading, bin_breaks = bin_breaks,
               lang = lang, dictionary = dictionary, residual_title = residual_title)
  if (fit_scope == "table") spec$table_fit <- mosaic_shared_fit(spec, facets)
  # Validate constants before ggplot2 converts a calculation error into a layer
  # warning. Panel-specific callbacks must see only their actual panels.
  if (is.null(facets)) {
    if (!is.function(expected) && !is.function(structural) && !is.function(residuals)) {
      spec$full <- mosaic_panel_layout(counts, spec)
    }
  } else {
    indices <- lapply(input[facets], function(x) match(x, unique(x)))
    groups <- do.call(interaction, c(unname(indices), list(drop = TRUE)))
    if (anyNA(input[facets])) stop("Resolve missing facet values explicitly.")
    if (fit_scope == "panel" && !is.null(residuals) && !is.function(residuals) && nlevels(groups) > 1L) {
      stop("Supply a residual function for independent panels or use a table-wide fit.")
    }
    if (fit_scope == "table" || !is.function(residuals)) for (idx in split(seq_len(nrow(input)), groups)) {
      part <- mosaic_counts(input[idx, , drop = FALSE], dims, weight, weight_type, max_cells)
      mosaic_panel_layout(part, spec, idx)
    }
  }
  display <- list(size = label_size, family = family, padding = padding, angle = angle,
                  format = label_format, lang = lang, mark_zero = mark_zero && zero_size > 0,
                  zero_size = zero_size, zero_shade = zero_shade, zero_style = zero_style,
                  margins = margins, panel = panel, label_fn = label_fn,
                  show_leaf = labeling %in% c("cells", "both"), show_inner = labeling %in% c("cells", "both"),
                  hjust = label_hjust, vjust = label_vjust)
  mapping <- ggplot2::aes(mosaic_row = .data[[row_key]])
  p <- ggplot2::ggplot(input)
  tr <- locale_category_labeller(category, lang, dictionary)
  if (!is.null(colours) && is.null(shading)) {
    n <- if (shade == "bands") 2L * length(cuts) + 1L else 3L
    if (!shade %in% c("bands", "pearson", "residual") ||
        !is.character(colours) || anyNA(colours) || length(colours) != n) {
      stop("Supply one colour per residual band, or three colours for a continuous residual scale.")
    }
    grDevices::col2rgb(colours)
  }
  guide_title <- if (!is.null(residuals)) residual_title else switch(residual, pearson = "Pearson residual",
                        standardized = "Standardized Pearson residual", deviance = "Deviance residual",
                        FT = "Freeman-Tukey residual")
  if (!is.null(highlighting_fill) && shade != "category") stop("highlighting_fill requires category shading.")
  if (!is.null(shading)) {
    mapping <- mosaic_shading_mapping(mapping)
    p <- p + mosaic_shading_scale(shading, lang, dictionary) + ggplot2::labs(fill = guide_title)
  } else if (shade == "category") {
    mapping$fill <- ggplot2::aes(fill = ggplot2::after_stat(.data$.mosaic_category))$fill
    ids <- dimnames(counts)[[category]]
    palette <- if (is.null(highlighting_fill)) ggplot2::scale_fill_viridis_d(end = 0.85, labels = tr) else {
      if (is.function(highlighting_fill)) highlighting_fill <- highlighting_fill(length(ids))
      if (!is.character(highlighting_fill) || anyNA(highlighting_fill) ||
          length(highlighting_fill) != length(ids) ||
          (!is.null(names(highlighting_fill)) && !setequal(names(highlighting_fill), ids))) {
        stop("Supply one highlighting_fill colour per original category level.")
      }
      grDevices::col2rgb(highlighting_fill)
      if (is.null(names(highlighting_fill))) names(highlighting_fill) <- ids
      ggplot2::scale_fill_manual(values = highlighting_fill, labels = tr)
    }
    p <- p + palette + ggplot2::labs(fill = category)
  } else if (shade == "bands") {
    mapping$fill <- ggplot2::aes(fill = ggplot2::after_stat(.data$.mosaic_band))$fill
    nband <- nlevels(mosaic_residual_bands(0, cuts))
    if (is.null(colours)) colours <- grDevices::hcl.colors(nband, "Blue-Red 3", rev = TRUE)
    guide <- ggplot2::guide_legend(ncol = 2L, theme = ggplot2::theme(
      legend.byrow = TRUE, legend.title.position = "top"))
    p <- p + ggplot2::scale_fill_manual(drop = FALSE, values = colours, guide = guide) +
      ggplot2::labs(fill = guide_title)
  } else if (shade %in% c("pearson", "residual")) {
    mapping$fill <- ggplot2::aes(fill = ggplot2::after_stat(.data$residual))$fill
    cols <- if (is.null(colours)) grDevices::hcl.colors(3, "Blue-Red 3", rev = TRUE) else colours
    p <- p + ggplot2::scale_fill_gradient2(low = cols[1L], mid = cols[2L],
                                           high = cols[3L], midpoint = 0) +
      ggplot2::labs(fill = guide_title)
  }
  recipe <- list(mapping = mapping, spec = spec, display = display, colour = border,
                 linewidth = linewidth, linetype = linetype)
  if (!is.null(shading)) {
    recipe$colour <- NULL
    recipe$linetype <- NULL
  } else if (shade == "none" && !is.null(margins)) {
    recipe$fill <- "grey90"
    if (default_border) recipe$colour <- "grey30"
  }
  limits <- mosaic_margin_limits(margins)
  # Physical panel dimensions already specify the aspect ratio of the field.
  coords <- if (is.null(layout_size)) {
    ggplot2::coord_fixed(xlim = limits$x, ylim = limits$y, expand = FALSE)
  } else {
    ggplot2::coord_cartesian(xlim = limits$x, ylim = limits$y, expand = FALSE)
  }
  p <- p + mosaic_chart_layers(recipe) + coords +
    theme_forma(base_family = family, grid = "none", lang = lang,
                text_engine = if (is.null(lang)) "native" else "shaped") +
    ggplot2::theme(axis.text = ggplot2::element_blank(), axis.title = ggplot2::element_blank(),
                   axis.ticks = ggplot2::element_blank(), axis.line = ggplot2::element_blank(),
                   axis.title.x = ggplot2::element_blank(), axis.title.y = ggplot2::element_blank())
  if (!is.null(layout_size)) {
    p <- p + ggplot2::theme(panel.widths = grid::unit(layout_size[1] * diff(limits$x), "mm"),
                            panel.heights = grid::unit(layout_size[2] * diff(limits$y), "mm"))
  }
  if (!is.null(facets)) {
    p <- p + i18n_facet_wrap(facets, lang, dictionary)
  }
  register_locale_chart(p, "mosaic", dims, facets, lang, dictionary, recipe,
                        if (shade == "category") category, family = family)
}

mosaic_chart_layers <- function(recipe, locale = NULL, dictionary = NULL) {
  mapping <- recipe$mapping
  recipe$mapping <- NULL
  if (!is.null(locale)) {
    recipe$spec$lang <- locale$lang
    recipe$spec$number_locale <- locale$number_locale
    recipe$spec$percent_locale <- locale$percent_locale
    recipe$spec$dictionary <- dictionary
    recipe$display$lang <- locale$break_locale
    recipe$display$family <- locale$font_family
    recipe$display$text_direction <- locale$text_direction
  }
  list(ggplot2::layer(stat = StatFormaMosaic, geom = GeomFormaMosaic, position = "identity",
                      inherit.aes = FALSE, mapping = mapping, data = NULL, params = recipe,
                      show.legend = if (!is.null(recipe$spec$shading)) c(fill = TRUE) else NA))
}

mosaic_panel_layout <- function(counts, spec, rows = NULL) {
  if (!is.null(spec$table_fit)) return(mosaic_stratum_layout(counts, spec, rows))
  resolve <- function(x) if (is.function(x)) x(counts) else x
  structural <- resolve(spec$structural)
  if (!is.null(spec$shading$global)) mosaic_match_shading_table(spec$shading$global$observed, counts)
  if (!is.null(spec$shading$test)) {
    mosaic_check_shading_test(spec$shading$test, counts, spec$args$model, spec$args$given,
                              spec$args$residual, structural, spec$args$weight_type)
  }
  do.call(mosaic_layout, c(list(counts = counts, expected = resolve(spec$expected),
                               structural = structural), spec$args))
}
