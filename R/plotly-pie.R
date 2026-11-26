# Plotly's public converter supplies one built row per sector, the trained
# colours and the panel IDs. Reuse the static tessellator so that identity
# arcs, the signed angle convention, displacements, radii and gaps agree.
#' @exportS3Method plotly::to_basic
to_basic.GeomFormaPie <- function(data, prestats_data, layout, params, p, ...) {
  if (!p$coordinates$is_linear()) stop("Pie polygons require linear Cartesian coordinates.")
  gap <- params$pie_options$gap
  visible <- which(abs(data$end - data$start) > gap)
  if (!length(visible)) return(plotly_forma_blank(data))
  data <- plotly_forma_fill_domain(data, p)
  lapply(visible, function(i) {
    row <- data[i, , drop = FALSE]
    row$group <- i
    vertices <- pie_polygon(row, params$resolution, gap)
    if (!is.null(vertices$subgroup)) vertices$group <- vertices$subgroup
    if (!is.null(row$count)) {
      vertices$hovertext <- pie_browser_hover(row, p$tooltip, params$hoverTextAes)
    }
    class(vertices) <- c("GeomPolygon", "data.frame")
    vertices
  })
}

pie_browser_hover <- function(row, tooltip, fields) {
  if (identical(tooltip, "all")) {
    category <- plotly_forma_escape(row$category_label)
    if (as.character(row$slice) != row$category_label) {
      category <- paste0(category, " [", plotly_forma_escape(row$slice), "]")
    }
    detail <- paste0(category, "<br>", plotly_forma_escape(row$count_label), " / ",
                     plotly_forma_escape(row$total_label), " (", plotly_forma_escape(row$percent_label), ")")
    if ("text" %in% names(fields) && !is.null(row$text) && !is.na(row$text)) {
      detail <- paste0(detail, "<br>", plotly_forma_escape(row$text))
    }
    return(detail)
  }
  # A mapped input weight in plotly's default hover record is just the first
  # contributing observation. An explicit request for weight needs its aggregate.
  if (!"weight" %in% names(fields)) return(row$hovertext)
  parts <- vapply(names(fields), function(aes) {
    if (!aes %in% names(row)) return("")
    value <- if (aes == "weight") row$count_label else {
      domain <- paste0(aes, "_plotlyDomain")
      if (domain %in% names(row)) row[[domain]] else row[[aes]]
    }
    prefix <- if (aes == "text") "" else paste0(plotly_forma_escape(fields[[aes]]), ": ")
    paste0(prefix, plotly_forma_escape(value))
  }, character(1))
  paste(parts[nzchar(parts)], collapse = "<br>")
}

#' @exportS3Method plotly::to_basic
to_basic.GeomFormaPieLabel <- function(data, prestats_data, layout, params, p, ...) {
  keep <- !is.na(data$label) & nzchar(data$label) & nzchar(data$display_label)
  if (!any(keep)) return(plotly_forma_blank(data))
  data <- plotly_forma_fill_domain(data, p)
  data <- data[keep, , drop = FALSE]
  data$label <- plotly_forma_label(data$label, params$format)
  if (identical(p$tooltip, "all")) data$hovertext <- data$label
  class(data) <- c("GeomText", "data.frame")
  data
}
