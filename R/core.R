# Scalar contracts shared by input, design and text layout.
is_scalar_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x)
}

is_finite_scalar <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x)
}
