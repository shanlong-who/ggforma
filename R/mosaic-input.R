mosaic_selection_names <- function(expr, env) {
  if (is.character(expr)) return(unname(expr))
  if (is.symbol(expr)) return(as.character(expr))
  if (rlang::is_call(expr, "c") && is.null(names(as.list(expr)[-1L]))) {
    parts <- lapply(as.list(expr)[-1L], mosaic_selection_names, env = env)
    return(unlist(parts, use.names = FALSE))
  }
  if ((rlang::is_call(expr, "all_of", ns = "") ||
       rlang::is_call(expr, "all_of", ns = "tidyselect")) &&
      length(expr) == 2L && is.symbol(expr[[2L]])) {
    value <- get(as.character(expr[[2L]]), envir = env, inherits = TRUE)
    if (!is.character(value)) stop("all_of() requires a character vector of column names.")
    return(unname(value))
  }
  stop("Use bare column names, quoted names, c(), or all_of(name).")
}

mosaic_formula_names <- function(expr, dots = character()) {
  if (is.symbol(expr)) {
    name <- as.character(expr)
    return(if (name == ".") dots else name)
  }
  if (rlang::is_call(expr, "+", n = 2L)) {
    return(c(mosaic_formula_names(expr[[2L]], dots), mosaic_formula_names(expr[[3L]], dots)))
  }
  stop("Use an additive one-sided or response formula with optional | conditioning columns.")
}

mosaic_dimension_ids <- function(value, dims, name) {
  if (is.null(value)) return(character())
  if (is.numeric(value) && all(is.finite(value) & value == floor(value) &
                               value >= 1 & value <= length(dims))) value <- dims[value]
  if (!is.character(value) || !length(value) || anyNA(value) || anyDuplicated(value) ||
      !all(value %in% dims)) stop(name, " must select distinct Mosaic dimensions by name or index.")
  unname(value)
}

mosaic_formula_spec <- function(form, available, excluded) {
  rhs <- form[[length(form)]]
  by <- character()
  if (rlang::is_call(rhs, "|", n = 2L)) {
    by <- mosaic_formula_names(rhs[[3L]])
    if (!length(by)) stop("Name the conditioning dimensions after |.")
    rhs <- rhs[[2L]]
  }
  response <- if (length(form) == 3L) mosaic_formula_names(form[[2L]]) else character()
  if (length(form) == 3L && length(response) != 1L) stop("Select one response dimension.")
  predictors <- mosaic_formula_names(rhs, setdiff(available, c(response, by, excluded)))
  dims <- c(by, predictors, response)
  if (length(dims) < 2L || anyDuplicated(dims) || !all(dims %in% available)) {
    stop("The formula must select at least two distinct, available categorical columns.")
  }
  list(dims = dims, by = by, response = response)
}

# Convert documented loglin-style generating margins to a hierarchical model.
mosaic_margin_model <- function(margins, dims) {
  if (!length(margins)) stop("Supply at least one generating margin.")
  terms <- lapply(margins, function(margin) {
    ids <- mosaic_dimension_ids(margin, dims, "Each generating margin")
    Reduce(function(a, b) call("*", a, b), lapply(ids, as.name))
  })
  stats::as.formula(call("~", Reduce(function(a, b) call("+", a, b), terms)), env = baseenv())
}

# A keyed full table can be supplied in its original order after a formula
# permutes dimensions. An array on a different support still fails validation.
mosaic_permute_input <- function(x, dims) {
  if (!is.array(x)) return(x)
  source <- names(dimnames(x))
  if (length(source) == length(dims) && setequal(source, dims) && !identical(source, dims)) {
    return(aperm(x, match(dims, source)))
  }
  x
}
