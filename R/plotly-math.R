# Linear mathematical notation for browser text traces; no MathJax service.
plotly_forma_math <- function(label) {
  if (length(label) == 1L && is.atomic(label) && is.na(label)) return(NA_character_)
  expr <- type_formula(label)[[1L]]
  lower <- strsplit("alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega", " ")[[1L]]
  upper <- paste0(toupper(substr(lower, 1L, 1L)), substring(lower, 2L))
  greek <- stats::setNames(intToUtf8(c(0x3b1:0x3c1, 0x3c3:0x3c9, 0x391:0x3a1, 0x3a3:0x3a9),
                                     multiple = TRUE), c(lower, upper))
  operators <- c("+" = "+", "-" = "\u2212", "/" = "/", "*" = "", "==" = " = ",
                 "<=" = " \u2264 ", ">=" = " \u2265 ", "%+-%" = " \u00b1 ", "%*%" = " \u00d7 ")
  render <- function(node) {
    if (!is.call(node)) {
      value <- as.character(node)
      if (is.symbol(node) && value %in% names(greek)) return(unname(greek[value]))
      if (is.symbol(node) && value == "infinity") return("\u221e")
      return(plotly_forma_escape(value))
    }
    op <- as.character(node[[1L]])
    a <- vapply(as.list(node)[-1L], render, character(1), USE.NAMES = FALSE)
    if (op %in% names(operators)) {
      if (length(a) == 1L) return(paste0(operators[[op]], a))
      return(paste(a, collapse = operators[[op]]))
    }
    switch(op,
      "[" = paste0(a[1], "<sub>", a[2], "</sub>"),
      "^" = paste0(a[1], "<sup>", a[2], "</sup>"),
      "(" = paste0("(", a, ")"), frac = paste0("(", a[1], ")/(", a[2], ")"),
      sqrt = if (length(a) == 1L) paste0("\u221a(", a, ")") else
        paste0("root<sub>", a[2], "</sub>(", a[1], ")"), plain = a,
      underline = paste0("<span style='text-decoration:underline'>", a, "</span>"),
      hat = paste0("hat(", a, ")"), bar = paste0("bar(", a, ")"),
      sum = paste0("\u2211<sub>", a[2], "</sub><sup>", a[3], "</sup> ", a[1]),
      integral = paste0("\u222b<sub>", a[2], "</sub><sup>", a[3], "</sup> ", a[1]),
      plotly_forma_escape(paste(deparse(node, width.cutoff = 500L), collapse = " ")))
  }
  render(expr)
}

#' @exportS3Method plotly::to_basic
to_basic.GeomFormaText <- function(data, prestats_data, layout, params, p, ...) {
  if (!nrow(data)) return(plotly_forma_blank(data))
  format <- if (isTRUE(params$math)) "formula" else if (is.null(params$format)) "markdown" else params$format
  data$label <- plotly_forma_label(data$label, format)
  if (identical(p$tooltip, "all")) data$hovertext <- data$label
  class(data) <- c("GeomText", "data.frame")
  data
}
