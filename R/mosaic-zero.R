# One grid unit of line width is 1/96 inch. GeomPoint's stroke parameter
# is scaled by a factor of two before it reaches grid.
mosaic_zero_style <- function(pch, gp) {
  if (!is.numeric(pch) || length(pch) != 1L || !is.finite(pch) || !pch %in% 0:25) {
    stop("zero_pch must be a point symbol from 0 to 25.")
  }
  if (!inherits(gp, "gpar") || !all(names(gp) %in% c("col", "fill", "lwd", "alpha")) ||
      any(lengths(gp) != 1L)) stop("Use scalar col, fill, lwd and alpha settings in zero_gp.")
  defaults <- list(col = "grey25", fill = NA_character_, lwd = 1, alpha = 1)
  defaults[names(gp)] <- unclass(gp)
  grDevices::col2rgb(defaults$col)
  grDevices::col2rgb(defaults$fill)
  if (!is_finite_scalar(defaults$lwd) || defaults$lwd < 0 ||
      !is_finite_scalar(defaults$alpha) || defaults$alpha < 0 || defaults$alpha > 1) {
    stop("zero_gp needs a nonnegative line width and opacity between zero and one.")
  }
  list(pch = as.integer(pch), gp = defaults)
}

mosaic_zero_points <- function(data, display) {
  z <- data[data$observed == 0 & !data$structural, , drop = FALSE]
  if (!nrow(z)) return(NULL)
  x <- z$label_x
  y <- z$label_y
  sources <- seq_len(nrow(z))
  if (!isTRUE(display$zero_shade) && any(!is.na(z$zero_node))) {
    branch <- !is.na(z$zero_node)
    x[branch] <- z$zero_x[branch]
    y[branch] <- z$zero_y[branch]
    key <- ifelse(branch, z$zero_node, z$node)
    group <- interaction(z$PANEL, key, drop = TRUE)
    sources <- which(!duplicated(group))
    if (!is.null(z$hovertext)) {
      for (g in split(seq_len(nrow(z)), group)) {
        if (length(g) > 1L) {
          excerpts <- z$hovertext[utils::head(g, 8L)]
          z$hovertext[g[1L]] <- paste(c(paste(length(g), "sampling-zero cells"),
                                           excerpts, if (length(g) > 8L) "..."), collapse = "<br><br>")
        }
      }
    }
  }
  mark <- z[sources, intersect(c("PANEL", "group", "hovertext"), names(z)), drop = FALSE]
  mark$x <- x[sources]
  mark$y <- y[sources]
  style <- display$zero_style
  mark$shape <- style$pch
  mark$size <- display$zero_size
  mark$colour <- if (display$zero_shade) z$fill[sources] else style$gp$col
  mark$fill <- if (display$zero_shade) z$fill[sources] else style$gp$fill
  mark$alpha <- style$gp$alpha
  mark
}
