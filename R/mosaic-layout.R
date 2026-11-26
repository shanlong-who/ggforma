mosaic_check_weights <- function(x, type) {
  if (!is.numeric(x) || any(!is.finite(x)) || any(x < 0)) {
    stop("Counts and weights must be finite, non-negative numbers.")
  }
  if (type == "frequency" && any(x != floor(x))) {
    stop("Frequency weights must be integer counts. Use survey mode for weighted areas.")
  }
  if (!is.finite(sum(x)) || sum(x) <= 0) stop("The total must be finite and positive.")
  if (type == "frequency" && sum(x) > 2^53 - 1) stop("Counts exceed exact integer precision.")
}

mosaic_check_cell_budget <- function(sizes, max_cells) {
  if (length(sizes) < 2L || any(sizes == 0L)) stop("Supply two or more non-empty dimensions.")
  if (length(max_cells) != 1L || !is.numeric(max_cells) || !is.finite(max_cells) ||
      max_cells < 1 || max_cells != floor(max_cells) || max_cells > .Machine$integer.max ||
      prod(as.double(sizes)) > max_cells || sum(cumprod(as.double(sizes))) > 8 * max_cells) {
    stop("The full cross-product exceeds the cell budget. Reduce levels or set max_cells.")
  }
}

# Preserve factor levels and the first appearance of character/logical values.
# Integer indices avoid evaluating column names as R expressions.
mosaic_counts <- function(data, vars, weight = NULL,
                          weight_type = c("frequency", "survey"), max_cells = 100000L) {
  weight_type <- match.arg(weight_type)
  if (!is.data.frame(data) || !is.character(vars) || length(vars) < 2L ||
      anyNA(vars) || anyDuplicated(vars) || anyDuplicated(names(data)) ||
      !all(vars %in% names(data))) {
    stop("Supply a data frame and at least two distinct categorical column names.")
  }
  if (!is.null(weight) && (!is.character(weight) || length(weight) != 1L ||
                            !weight %in% names(data) || weight %in% vars)) {
    stop("weight must name one separate numeric column.")
  }
  values <- if (is.null(weight)) rep(1, nrow(data)) else data[[weight]]
  if (!is.null(dim(values))) stop("The weight column must be a one-dimensional numeric vector.")
  mosaic_check_weights(values, weight_type)
  factors <- lapply(data[vars], function(x) {
    if (!is.null(dim(x))) stop("Category columns must be one-dimensional vectors.")
    if (anyNA(x)) stop("Resolve missing categories explicitly before aggregation.")
    if (is.factor(x)) {
      if (anyNA(levels(x))) stop("Resolve missing factor levels before aggregation.")
      return(x)
    }
    if (!is.character(x) && !is.logical(x)) stop("Convert numeric category codes to factors.")
    factor(x, levels = unique(x))
  })
  labels <- lapply(factors, levels)
  sizes <- lengths(labels)
  mosaic_check_cell_budget(sizes, max_cells)
  index <- rep(1, nrow(data))
  stride <- 1
  for (k in seq_along(vars)) {
    index <- index + (as.integer(factors[[k]]) - 1) * stride
    stride <- stride * sizes[k]
  }
  counts <- array(0, sizes, labels)
  totals <- rowsum(as.double(values), index, reorder = FALSE)
  counts[as.integer(rownames(totals))] <- totals[, 1L]
  attr(counts, "weight_type") <- weight_type
  counts
}

mosaic_normalized_labels <- function(counts) {
  sizes <- dim(counts)
  labels <- dimnames(counts)
  if (is.null(labels)) labels <- vector("list", length(sizes))
  vars <- names(labels)
  if (is.null(vars)) vars <- rep("", length(sizes))
  missing <- is.na(vars) | !nzchar(vars)
  vars[missing] <- paste0("Dim", which(missing))
  if (anyDuplicated(vars)) stop("Dimension names must be unique.")
  for (k in seq_along(labels)) {
    if (is.null(labels[[k]])) labels[[k]] <- as.character(seq_len(sizes[k]))
    if (anyNA(labels[[k]]) || anyDuplicated(labels[[k]])) {
      stop("Dimension levels must be unique and non-missing.")
    }
  }
  names(labels) <- vars
  labels
}

mosaic_check_alignment <- function(other, counts, arg) {
  if (!identical(unname(dim(other)), unname(dim(counts))) ||
      !identical(mosaic_normalized_labels(other), dimnames(counts))) {
    stop(arg, " must have the same dimensions, names and level order as the counts.")
  }
}

mosaic_level_option <- function(x, depth, allowed) {
  if (!is.character(x) || !length(x) %in% c(1L, depth) || !all(x %in% allowed)) {
    stop("Supply one value or one per dimension from ", paste(allowed, collapse = ", "), ".")
  }
  rep(x, length.out = depth)
}

mosaic_split_settings <- function(direction, depth) {
  if (is.null(direction)) direction <- rep(c("x", "y"), length.out = depth)
  choices <- c("x", "y", "v", "h", "left", "right", "top", "bottom")
  direction <- mosaic_level_option(direction, depth, choices)
  list(axis = ifelse(direction %in% c("x", "v", "left", "right"), "x", "y"),
       reverse = direction %in% c("h", "left", "bottom"))
}

mosaic_gap <- function(gap, depth, cond_depth = 0L) {
  if (is.function(gap)) return(rep(list(gap), depth))
  if (grid::is.unit(gap)) {
    if (!length(gap) %in% c(1L, depth)) stop("Supply one physical gap or one per depth.")
    return(rep(gap, length.out = depth))
  }
  if (is.character(gap)) {
    if (length(gap) != 1L || !gap %in% c("hierarchical", "conditional")) {
      stop("Use a numeric gap or the hierarchical or conditional gap preset.")
    }
    if (gap == "hierarchical") return(.055 * .60 ^ (seq_len(depth) - 1L))
    gap <- rep(.016, depth)
    if (cond_depth > 0L) gap[seq_len(cond_depth)] <- .065 * .75 ^ (seq_len(cond_depth) - 1L)
    return(gap)
  }
  if (!is.numeric(gap) || !length(gap) %in% c(1L, depth) ||
      any(!is.finite(gap) | gap < 0 | gap >= 1)) stop("gap must be in [0, 1), once or per level.")
  rep(gap, length.out = depth)
}

# Prefix arrays follow R's column-major order. At depth k the children of
# prefix p are p, p + nparents, ..., independent of the order used to draw them.
mosaic_partition_level <- function(previous, totals, observed, variable, levels, axis, gap,
                                   sort, depth, offset, reverse, zero_split, layout_size) {
  nparents <- nrow(previous)
  n <- length(totals)
  parent_index <- rep(seq_len(nparents), times = length(levels))
  out <- previous[parent_index, c("xmin", "xmax", "ymin", "ymax"), drop = FALSE]
  rownames(out) <- NULL
  out$node <- offset + seq_len(n)
  out$parent <- previous$node[parent_index]
  out$depth <- depth
  out$variable <- variable
  out$level <- rep(levels, each = nparents)
  out$observed <- observed
  out$area_mass <- totals
  out$conditional_area_proportion <- NA_real_
  parent_observed <- previous$observed[parent_index]
  out$conditional_proportion <- ifelse(parent_observed > 0, observed / parent_observed, NA_real_)
  low <- paste0(axis, "min")
  high <- paste0(axis, "max")
  lower <- upper <- numeric(n)
  for (p in seq_len(nparents)) {
    children <- seq.int(p, n, by = nparents)
    if (sort == "decreasing") children <- children[order(-totals[children], method = "radix")]
    mass <- totals[children]
    total <- sum(mass)
    origin <- previous[[low]][p]
    span <- previous[[high]][p] - origin
    if (total == 0) {
      if (!zero_split) {
        lower[children] <- upper[children] <- if (reverse) origin + span else origin
        next
      }
      # A collapsed parent can still have an uncollapsed orthogonal span.
      # Subdivide that span to give its zero children distinct marker positions.
      # Numerical conditional shares stay undefined at a zero denominator.
      share <- rep(1 / length(children), length(children))
    } else {
      share <- mass / total
      out$conditional_area_proportion[children] <- share
    }
    positive <- share > 0
    npositive <- sum(positive)
    between <- numeric(max(0L, npositive - 1L))
    if (length(between) && span > 0) {
      spacing <- gap
      if (is.function(spacing)) {
        split <- list(depth = depth, variable = variable, axis = axis, parent = previous[p, , drop = FALSE],
                      level = out$level[children], mass = mass)
        spacing <- spacing(split)
      }
      if (grid::is.unit(spacing)) {
        if (is.null(layout_size)) stop("Supply layout_size in millimetres for a physical spacing function.")
        mm <- mosaic_absolute_mm(spacing)
        between <- rep_len(mm, length(between)) / (span * layout_size[if (axis == "x") 1L else 2L])
      } else {
        if (!is.numeric(spacing)) stop("A spacing function must return numeric fractions or absolute grid units.")
        between <- if (length(spacing) == 1L) rep(spacing / length(between), length(between)) else spacing
      }
      if (!length(spacing) %in% c(1L, npositive - 1L) || any(!is.finite(between)) ||
          any(between < 0) || sum(between) >= 1) stop("Mosaic gaps must leave positive space in each parent.")
    }
    gap_fraction <- sum(between)
    preceding <- c(0, utils::head(cumsum(positive), -1L))
    before_share <- c(0, utils::head(cumsum(share), -1L))
    offsets <- c(0, cumsum(between))
    start <- (1 - gap_fraction) * before_share + offsets[pmin(preceding, npositive - 1L) + 1L]
    end <- start + (1 - gap_fraction) * share
    if (reverse) {
      forward_start <- start
      start <- 1 - end
      end <- 1 - forward_start
    }
    # Roundoff at the enclosing boundary has no statistical meaning.
    lower[children] <- origin + span * pmin(1, pmax(0, start))
    upper[children] <- origin + span * pmin(1, pmax(start, end))
  }
  out[[low]] <- lower
  out[[high]] <- upper
  out$label_x <- (out$xmin + out$xmax) / 2
  out$label_y <- (out$ymin + out$ymax) / 2
  # Remember the first collapsed ancestor. A non-split empty branch can
  # be marked once at its own centre while all original cells remain keyed.
  out$zero_node <- previous$zero_node[parent_index]
  out$zero_x <- previous$zero_x[parent_index]
  out$zero_y <- previous$zero_y[parent_index]
  collapsed <- !zero_split & totals == 0 & is.na(out$zero_node)
  out$zero_node[collapsed] <- out$node[collapsed]
  out$zero_x[collapsed] <- out$label_x[collapsed]
  out$zero_y[collapsed] <- out$label_y[collapsed]
  out
}

#' Compute a multidimensional Mosaic layout
#'
#' Split the unit square recursively using observed or expected mass in each parent.
#' The product of the defined conditional area shares equals a cell's global
#' area share. With zero gaps this is also the visible area. At each branching split a gap
#' fraction is reserved from the parent span before allocating the remainder.
#' Cells with zero selected mass have zero area. A zero-mass parent has undefined conditional
#' proportions. The default model is mutual independence of all dimensions.
#'
#' @param counts Numeric array, table or xtabs object of dimension two or greater.
#' @param layout_size Optional target tile field width and height in millimetres.
#'   Absolute grid unit gaps use this field, defaulting to 100 by 100 mm.
#'   A high-level plot fixes its panel to this size plus border label space.
#'   Supply enough device space for all panels, titles and legends.
#' @param direction One value or one per split. `"x"`, `"v"`, and `"right"`
#'   place levels from left to right. `"y"` and `"top"` place them bottom to
#'   top. `"left"` reverses the horizontal order. `"h"` and `"bottom"` place
#'   levels top to bottom like a printed table. The default alternates x and y.
#' @param gap Fraction of each parent span reserved for space between positive
#'   siblings, in [0, 1). Supply one number or one per depth. The
#'   `"hierarchical"` preset reserves 0.055 times 0.60 to the power of depth
#'   minus one. `"conditional"` separates the conditioning dimensions in
#'   `given` more strongly and uses 0.016 for other dimensions.
#'   Absolute grid lengths specify the distance between adjacent positive
#'   siblings at the target layout_size. A function receives one named list
#'   with depth, variable, axis, parent, level order and mass. It may return
#'   one total fraction, individual gap fractions, or absolute gap units.
#' @param sort Preserve level order (`"level"`) or order each parent's children
#'   by decreasing mass (`"decreasing"`). Can vary by depth. Ties preserve level order.
#' @param model `"independence"` (mutual independence), `"conditional"`,
#'   `"none"`, `"custom"`, a one-sided hierarchical log-linear formula made
#'   from dimension names, or a fitted Poisson log-link GLM. A GLM must store
#'   a model frame with one matching row per possible cell, all original
#'   dimension keys and the same counts, with unit prior weights. A fitted
#'   MASS loglm object must retain both its fitted and frequency arrays.
#'   Its generating margins are checked to relative tolerance 1e-6 using
#'   max(1, observed) as denominator. Its reported df is stored separately.
#' @param expected For a custom model, a nonnegative expected array with the
#'   same dimensions, keys, ordering and grand total as the counts.
#' @param structural Optional aligned logical array of impossible cells. Their
#'   observed and fitted counts must be zero. Supply an explicit formula
#'   for a fit on restricted support, a matching fitted GLM or custom array,
#'   or use the descriptive model.
#' @param weight_type Frequency counts must be finite nonnegative integers.
#'   Use `"survey"` with `model = "none"` for descriptive weighted areas.
#' @param max_cells Limit on the dense cross-product. The combined number of
#'   hierarchy nodes is also limited to eight times this value.
#' @param given Character vector of conditioning dimensions for
#'   `model = "conditional"`. At least two dimensions must remain. Each
#'   combination of the conditioning levels defines a separate stratum.
#' @param residual Residual returned in the `residual` column. Choices are
#'   `"pearson"`, `"standardized"` (Poisson Pearson divided by the square
#'   root of one minus leverage), signed Poisson `"deviance"`, and
#'   `"FT"` (Freeman-Tukey, square root of observed plus square root of
#'   observed plus one, minus the square root of four times expected plus one). An
#'   expected array alone cannot supply leverage. Unit leverage or zero
#'   expectation gives an undefined standardized residual.
#' @param residuals Optional numeric residual array with named dimensions
#'   matching the original counts, or a function of the observed and expected
#'   arrays returning such an array. Use NA for undefined values. This
#'   replaces the displayed residual and preserves built-in model diagnostics.
#'   For independently fitted panels supply a function. With a table-wide fit
#'   the function runs once on the complete table.
#' @param type Use `"observed"` or `"expected"` frequencies for the area.
#'   Expected area requires a fitted model or supplied expected counts.
#'   The observed frequencies, observed shares and fitted residuals are
#'   available in both displays.
#' @param zero_split If TRUE, subdivide the remaining span of a zero-mass
#'   parent equally among its levels. Their areas remain zero. The default
#'   places their anchors together at the starting edge of the parent split.
#' @return A list with a complete `cells` data frame, a `nodes` hierarchy,
#'   and the named `key_names` mapping from original dimension names to cell
#'   columns. It also records the variables, model, weight type and layout
#'   settings. The `diagnostics` list records method, support, effective rank
#'   and residual degrees of freedom when available, Pearson sum of squares
#'   and Poisson deviance. These are descriptive fit summaries. Each cell has
#'   observed and expected counts, the selected residual, Pearson and deviance
#'   residuals, and (when requested) leverage and standardized residual,
#'   global and immediate-parent observed shares, `area_mass`,
#'   `area_proportion`, `conditional_area_proportion`, rectangle bounds, a label centre,
#'   depth, node ID, parent ID and a structural-zero flag. For zero expectation
#'   the residual is missing. IDs are local to this layout.
#' @seealso [ggmosaic()], [stat_mosaic()], [mosaic_max_test()].
#' @examples
#' layout <- mosaic_layout(Titanic)
#' head(layout$cells[c("Class", "observed", "expected", "residual")])
#' mosaic_layout(UCBAdmissions, model = "conditional", given = "Dept")$diagnostics
#' mosaic_layout(HairEyeColor, model = ~ Hair * Sex + Eye * Sex,
#'               residual = "standardized")$diagnostics
#' @export
mosaic_layout <- function(counts, direction = NULL, gap = 0, sort = "level",
                          model = "independence", expected = NULL,
                          structural = NULL, weight_type = NULL, max_cells = 100000L,
                          given = NULL, residual = c("pearson", "standardized", "deviance", "FT"),
                          type = c("observed", "expected"), zero_split = FALSE, residuals = NULL,
                          layout_size = NULL) {
  residual <- match.arg(residual)
  type <- match.arg(type)
  if (!is.logical(zero_split) || length(zero_split) != 1L || is.na(zero_split)) {
    stop("zero_split must be TRUE or FALSE.")
  }
  declared_type <- attr(counts, "weight_type", exact = TRUE)
  if (!is.null(declared_type) && !is.null(weight_type) && !identical(declared_type, weight_type)) {
    stop("weight_type conflicts with the weights declared during aggregation.")
  }
  if (is.null(weight_type)) weight_type <- if (is.null(declared_type)) "frequency" else declared_type
  weight_type <- match.arg(weight_type, c("frequency", "survey"))
  if (!is.array(counts) || !is.numeric(counts)) stop("Supply a numeric table or array.")
  mosaic_check_cell_budget(dim(counts), max_cells)
  counts <- array(as.double(counts), dim(counts), mosaic_normalized_labels(counts))
  mosaic_check_weights(counts, weight_type)
  fit <- mosaic_cell_statistics(counts, model, expected, structural, weight_type,
                                given, residual, residuals)
  stats <- fit$cells
  mass <- stats[[type]]
  total_mass <- sum(mass)
  if (!is.finite(total_mass) || total_mass <= 0) {
    stop("Expected-area layout requires a model with finite expected frequencies.")
  }
  stats$area_mass <- mass
  stats$area_proportion <- mass / total_mass
  sizes <- dim(counts)
  depth <- length(sizes)
  labels <- dimnames(counts)
  split <- mosaic_split_settings(direction, depth)
  sort <- mosaic_level_option(sort, depth, c("level", "decreasing"))
  if (identical(gap, "conditional") && length(given)) {
    # Conditioning factors need not appear first when using the native API.
    slots <- match(given, names(labels))
    cond <- mosaic_gap(gap, depth, length(given))
    gap <- rep(.016, depth)
    gap[slots] <- cond[seq_along(slots)]
  }
  layout_size <- mosaic_field_size(layout_size, gap)
  gap <- mosaic_gap(gap, depth)
  nodes <- vector("list", depth)
  previous <- data.frame(xmin = 0, xmax = 1, ymin = 0, ymax = 1, node = 0L,
                         observed = sum(counts), zero_node = NA_integer_, zero_x = NA_real_, zero_y = NA_real_)
  offset <- 0L
  for (k in seq_len(depth)) {
    prefix_size <- prod(sizes[seq_len(k)])
    observed <- rowSums(matrix(counts, nrow = prefix_size))
    totals <- if (type == "observed") observed else rowSums(matrix(mass, nrow = prefix_size))
    between <- if (is.list(gap) && !grid::is.unit(gap)) gap[[k]] else gap[k]
    previous <- mosaic_partition_level(previous, totals, observed, names(labels)[k], labels[[k]],
                                split$axis[k], between, sort[k], k, offset, split$reverse[k], zero_split, layout_size)
    previous$area_proportion <- totals / total_mass
    nodes[[k]] <- previous
    offset <- offset + nrow(previous)
  }
  keys <- expand.grid(lapply(labels, function(x) factor(x, levels = x)), KEEP.OUT.ATTRS = FALSE)
  visible_area <- (previous$xmax - previous$xmin) * (previous$ymax - previous$ymin)
  if (any(mass > 0 & visible_area == 0)) {
    stop("A positive cell is too small to resolve in double-precision layout coordinates.")
  }
  fields <- c("conditional_proportion", "conditional_area_proportion",
              "xmin", "xmax", "ymin", "ymax", "label_x", "label_y",
              "depth", "node", "parent", "zero_node", "zero_x", "zero_y")
  # A user dimension may itself be called 'observed' or 'xmin'.
  key_names <- utils::tail(make.unique(c(names(stats), fields, names(labels)), sep = ".dim"), depth)
  names(keys) <- key_names
  list(cells = cbind(keys, stats, previous[fields]), nodes = do.call(rbind, nodes),
       key_names = stats::setNames(key_names, names(labels)),
       variables = names(labels), direction = split$axis, reverse = split$reverse, gap = gap,
       model = model, type = type, zero_split = zero_split, layout_size = layout_size,
       weight_type = weight_type, given = given,
       residual_type = if (is.null(residuals)) residual else "supplied",
       diagnostics = fit$diagnostics)
}

mosaic_residual_bands <- function(x, cuts = c(2, 4)) {
  if (!is.numeric(cuts) || !length(cuts) || any(!is.finite(cuts) | cuts <= 0) ||
      is.unsorted(cuts, strictly = TRUE)) stop("Cuts must be positive and strictly increasing.")
  magnitude <- findInterval(abs(x), cuts)
  intervals <- c(paste0("|r| < ", cuts[1L]),
                 if (length(cuts) > 1L) paste0(utils::head(cuts, -1L), " <= |r| < ", utils::tail(cuts, -1L)),
                 paste0("|r| >= ", utils::tail(cuts, 1L)))
  bands <- c(paste("Negative", rev(intervals[-1L])), intervals[1L],
             paste("Positive", intervals[-1L]))
  code <- length(cuts) + 1L + sign(x) * magnitude
  factor(bands[code], levels = bands)
}
