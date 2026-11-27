# Linear transforms work on shared or vector bounds. Plot geometry uses
# normalized coordinates and leaves the original values in the plot data.
multivariate_scale_forward <- function(value, lower, upper) {
  (value - lower) / (upper - lower)
}

multivariate_scale_inverse <- function(radius, lower, upper) {
  lower + radius * (upper - lower)
}

radar_numeric <- function(x) {
  is.numeric(x) && !is.complex(x) && is.null(dim(x))
}

radar_valid_bounds <- function(lower, upper) {
  if (!radar_numeric(lower) || !radar_numeric(upper)) return(FALSE)
  span <- as.double(upper) - as.double(lower)
  all(is.finite(span) & span > 0)
}

radar_scale_limits <- function(axes, limits) {
  if (!is.data.frame(limits)) {
    if (!radar_numeric(limits) || length(limits) != 2L ||
        !radar_valid_bounds(limits[1L], limits[2L])) {
      stop("Supply limits with two finite increasing values and a finite positive span.",
           call. = FALSE)
    }
    return(as.double(limits))
  }

  required <- c("axis", "lower", "upper")
  if (anyDuplicated(names(limits)) || !all(required %in% names(limits))) {
    stop("A limits data frame needs uniquely named axis, lower and upper columns.",
         call. = FALSE)
  }
  ids <- limits[["axis"]]
  if ((!is.character(ids) && !is.factor(ids)) || !is.null(dim(ids)) || anyDuplicated(ids) ||
      !setequal(ids, axes)) {
    stop("The limits table must contain each radar axis ID exactly once.", call. = FALSE)
  }
  row <- match(axes, ids)
  lower <- limits[["lower"]]
  upper <- limits[["upper"]]
  if (!radar_valid_bounds(lower, upper)) {
    stop("Each radar axis must have finite increasing bounds and a finite positive span.",
         call. = FALSE)
  }
  result <- data.frame(axis = axes, lower = as.double(lower[row]), upper = as.double(upper[row]))
  breaks <- limits[["breaks"]]
  if (!is.null(breaks)) {
    if (!is.list(breaks) || !is.null(dim(breaks))) {
      stop("The limits breaks column must be a list of numeric vectors or NULL entries.",
           call. = FALSE)
    }
    breaks <- breaks[row]
    for (i in seq_along(breaks)) {
      br <- breaks[[i]]
      if (is.null(br)) next
      if (!radar_numeric(br) || any(!is.finite(br)) || anyDuplicated(br) ||
          any(br < result$lower[i] | br > result$upper[i])) {
        stop("Breaks for axis ", sQuote(axes[i]),
             " must be distinct finite values inside its limits.", call. = FALSE)
      }
    }
    result$breaks <- breaks
  }
  result
}

radar_check_finite <- function(value, what) {
  if (any(is.nan(value) | is.infinite(value))) {
    stop(what, " must be finite numbers or NA. Replace NaN and infinite values.",
         call. = FALSE)
  }
}

radar_check_scale_values <- function(value, axis_index, spec, what) {
  limits <- spec$limits
  if (is.data.frame(limits)) {
    outside <- which(value < limits$lower[axis_index] | value > limits$upper[axis_index])
    if (length(outside)) {
      stop(what, " are outside limits for axis ", sQuote(spec$axes[axis_index[outside[1L]]]),
           ". Choose limits that include all supplied values.", call. = FALSE)
    }
  } else if (any(value < limits[1L] | value > limits[2L], na.rm = TRUE)) {
    stop(what, " are outside limits. Choose limits that include all supplied values.",
         call. = FALSE)
  }
}

radar_observation_spec <- function(value, axis_index, axes, limits, start = 0, direction = 1) {
  radar_check_finite(value, "Radar values")
  if (is.null(limits)) limits <- range(c(0, value), na.rm = TRUE)
  spec <- radar_spec(axes, limits, start, direction)
  radar_check_scale_values(value, axis_index, spec, "Radar data")
  spec
}

radar_scale_radius <- function(value, limits, axis_index) {
  if (is.data.frame(limits)) {
    return(multivariate_scale_forward(value, limits$lower[axis_index], limits$upper[axis_index]))
  }
  multivariate_scale_forward(value, limits[1L], limits[2L])
}
