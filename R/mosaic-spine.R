# A spinogram has a nonlinear horizontal scale: every bin occupies its share
# of the sample. Empty bins coincide, so print their two limiting cut points.
mosaic_spine_ticks <- function(nodes, layout, spec) {
  template <- nodes[nodes$depth == 1L, , drop = FALSE]
  if (!nrow(template)) return(nodes)
  bins <- layout$nodes[layout$nodes$depth == 1L, ]
  at <- c(bins$xmin[1L], bins$xmax)
  group <- match(at, unique(at))
  first <- !duplicated(group)
  last <- !duplicated(group, fromLast = TRUE)
  lang <- if (is.null(spec$number_locale)) spec$lang else spec$number_locale
  digits <- max(3L, min(14L, ceiling(-log10(min(diff(spec$bin_breaks)))) + 2L))
  values <- forma_format(spec$bin_breaks, "number", lang = lang)
  if (anyDuplicated(values)) values <- forma_format(spec$bin_breaks, "number", lang = lang, digits = digits)
  # ICU's optional trailing digits depend on the requested precision. For
  # edges too close to distinguish, retain a round-trip representation.
  if (anyDuplicated(values)) values <- format(spec$bin_breaks, digits = 17, trim = TRUE)
  ticks <- template[rep(1L, sum(first)), , drop = FALSE]
  ticks$xmin <- ticks$xmax <- at[first]
  ticks$label <- ifelse(values[first] == values[last], values[first],
                        paste0(values[first], "\u2026", values[last]))
  ticks$node <- -seq_len(nrow(ticks))
  rbind(ticks, nodes[nodes$depth != 1L, , drop = FALSE])
}
