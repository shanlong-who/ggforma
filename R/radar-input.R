radar_ids <- function(x, argument) {
  if (!(is.factor(x) || is.character(x) || is.logical(x) || radar_numeric(x)) ||
      !is.null(dim(x)) || anyNA(x) || (radar_numeric(x) && any(!is.finite(x)))) {
    stop(argument, " must contain nonmissing category identifiers.", call. = FALSE)
  }
  values <- as.character(x)
  if (any(!nzchar(values))) stop(argument, " must contain nonempty identifiers.", call. = FALSE)
  observed <- unique(values)
  level_order <- if (is.factor(x)) intersect(levels(x), observed) else observed
  factor(values, levels = level_order)
}

radar_check_duplicates <- function(points, keys) {
  repeated <- anyDuplicated(points[keys])
  if (repeated) {
    stop("Duplicate radar value for profile ", sQuote(as.character(points$profile[repeated])),
         " and axis ", sQuote(points$axis[repeated]), ".", call. = FALSE)
  }
}

radar_input <- function(data, axis, value, group, vars, axis_order, facet) {
  if (!is.data.frame(data) || !nrow(data) || anyDuplicated(names(data))) {
    stop("Supply a nonempty data frame with uniquely named columns.", call. = FALSE)
  }
  # Work with the base data frame indexing contract, including for tibbles
  # and data.tables.
  data <- as.data.frame(data)
  columns <- function(q) {
    column_selection_names(rlang::quo_get_expr(q), rlang::quo_get_env(q))
  }
  one_column <- function(q, argument) {
    name <- columns(q)
    if (length(name) != 1L || !name %in% names(data)) {
      stop(argument, " must name one column in data.", call. = FALSE)
    }
    name
  }
  facet_cols <- if (rlang::quo_is_null(facet)) character() else columns(facet)
  if (!rlang::quo_is_null(facet) &&
      (!length(facet_cols) || anyDuplicated(facet_cols) || !all(facet_cols %in% names(data)))) {
    stop("facet must select one or more distinct columns.", call. = FALSE)
  }
  reserved <- intersect(facet_cols, c("axis", "profile", "value", "axis_index", "radius",
                                     "x", "y", "xend", "yend", ".radar_facet", "value_label",
                                     "label_x", "label_y", "label_hjust", "label_vjust",
                                     ".radar_band_id", ".radar_band_ring"))
  group_col <- if (rlang::quo_is_null(group)) NULL else one_column(group, "group")
  profile <- if (is.null(group_col)) factor(rep("Profile", nrow(data))) else
    radar_ids(data[[group_col]], "group")
  source_rows <- seq_len(nrow(data))
  if (rlang::quo_is_null(vars)) {
    if (rlang::quo_is_null(axis) || rlang::quo_is_null(value)) {
      stop("Supply axis and value for long data, or vars for wide data.", call. = FALSE)
    }
    axis_col <- one_column(axis, "axis")
    value_col <- one_column(value, "value")
    if (anyDuplicated(c(axis_col, value_col, group_col))) {
      stop("axis, value and group must use distinct columns.", call. = FALSE)
    }
    axes <- radar_ids(data[[axis_col]], "axis")
    values <- data[[value_col]]
    if (!radar_numeric(values)) stop("value must be numeric.", call. = FALSE)
  } else {
    if (!rlang::quo_is_null(axis) || !rlang::quo_is_null(value)) {
      stop("Use vars or axis and value, depending on the input format.", call. = FALSE)
    }
    names_wide <- columns(vars)
    if (!length(names_wide) || anyDuplicated(names_wide) || !all(names_wide %in% names(data)) ||
        any(names_wide %in% group_col)) {
      stop("vars must select distinct columns apart from group.", call. = FALSE)
    }
    if (!all(vapply(data[names_wide], radar_numeric, logical(1)))) {
      stop("All vars columns must be numeric.", call. = FALSE)
    }
    if (is.null(group_col) && !length(facet_cols) && nrow(data) > 1L) {
      stop("Supply a group column to identify each profile in wide data.", call. = FALSE)
    }
    axes <- factor(rep(names_wide, each = nrow(data)), levels = names_wide)
    values <- unlist(data[names_wide], use.names = FALSE)
    profile <- rep(profile, times = length(names_wide))
    source_rows <- rep(source_rows, times = length(names_wide))
  }

  axis_ids <- levels(axes)
  if (length(axis_ids) < 3L) stop("A radar chart needs at least three axes.", call. = FALSE)
  if (!is.null(axis_order)) {
    if (!is.character(axis_order) || anyDuplicated(axis_order) || !setequal(axis_order, axis_ids)) {
      stop("order must contain every observed axis ID exactly once.", call. = FALSE)
    }
    axis_ids <- axis_order
  }
  points <- data.frame(axis = as.character(axes), profile = profile, value = values,
                       axis_index = match(axes, axis_ids))
  facets <- data[source_rows, facet_cols, drop = FALSE]
  radar_check_duplicates(cbind(points[c("profile", "axis")], facets),
                         c(1L, 2L, seq_along(facet_cols) + 2L))
  sorted <- base::order(points$profile, points$axis_index)
  points <- points[sorted, , drop = FALSE]
  facets <- facets[sorted, , drop = FALSE]
  for (name in setdiff(facet_cols, reserved)) points[[name]] <- facets[[name]]
  # Keep facet names that coincide with geometry fields available to the
  # facet mapping under a separate namespace.
  if (length(reserved)) points$.radar_facet <- facets[reserved]
  list(points = points, axes = axis_ids, group_name = group_col,
       facets = facets, facet_cols = facet_cols, facet_nested = reserved)
}
