# Scalar contracts shared by input, design and text layout.
is_scalar_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x)
}

is_finite_scalar <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x)
}

check_identity_position_scales <- function(scales, message) {
  for (axis in scales) {
    if (!is.null(axis) && (axis$is_discrete() || !identical(axis$get_transformation()$name, "identity"))) {
      stop(message, call. = FALSE)
    }
  }
}

column_selection_names <- function(expr, env) {
  if (is.character(expr)) return(unname(expr))
  if (is.symbol(expr)) return(as.character(expr))
  if (rlang::is_call(expr, "c") && is.null(names(as.list(expr)[-1L]))) {
    parts <- lapply(as.list(expr)[-1L], column_selection_names, env = env)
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
