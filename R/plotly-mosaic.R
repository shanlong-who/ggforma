# Build accessible hover text from computed panel cells. Source IDs distinguish
# categories whose translated names coincide in the display language.
mosaic_widget_hover <- function(data, spec) {
  lang <- if (is.null(spec$lang)) "en" else spec$lang
  dictionary <- spec$dictionary
  output <- rep("", nrow(data))
  for (variable in names(data$.mosaic_keys)) {
    id <- as.character(data$.mosaic_keys[[variable]])
    rows <- which(!is.na(id))
    if (!length(rows)) next
    id <- id[rows]
    label <- forma_labels(id, variable, lang, dictionary)
    label <- ifelse(id == label, id, paste0(label, " [", id, "]"))
    name <- forma_translate(variable, lang, "variable", dictionary)
    if (!is.null(data$matrix_model) && name != variable) name <- paste0(name, " [", variable, "]")
    output[rows] <- paste0(output[rows], ifelse(nzchar(output[rows]), "<br>", ""),
                           plotly_forma_escape(name), ": ", plotly_forma_escape(label))
  }
  if (!is.null(data$matrix_model)) {
    mode <- forma_translate(data$matrix_model, lang, "mosaic.model", dictionary)
    mode <- ifelse(mode == data$matrix_model, mode, paste0(mode, " [", data$matrix_model, "]"))
    title <- forma_translate("model", lang, "stat", dictionary, missing = "NA")
    if (is.na(title)) title <- "Model"
    output <- paste0(plotly_forma_escape(title), ": ", plotly_forma_escape(mode), "<br>", output)
  }
  number <- if (is.null(spec$number_locale)) lang else spec$number_locale
  percent <- if (is.null(spec$percent_locale)) lang else spec$percent_locale
  type <- spec$args$residual
  residual_name <- switch(type, standardized = "Standardized Pearson residual",
                          deviance = "Deviance residual", FT = "Freeman-Tukey residual", "Pearson residual")
  supplied <- !is.null(spec$args$residuals)
  if (supplied) residual_name <- if (is.null(spec$residual_title)) "Supplied residual" else spec$residual_title
  for (key in c("observed", "expected", "residual", "percentage")) {
    value <- if (key == "percentage") data$proportion else data[[key]]
    id <- if (key != "residual") key else if (supplied) residual_name else paste0(type, "_residual")
    name <- forma_translate(id, lang, "stat", dictionary, missing = "NA")
    if (is.na(name)) name <- if (key == "residual") residual_name else key
    at <- is.finite(value)
    text <- if (key == "percentage") forma_format(value[at], "percent", lang = percent) else
      forma_format(value[at], "number", lang = number)
    output[at] <- paste0(output[at], "<br>", plotly_forma_escape(name), ": ", plotly_forma_escape(text))
    if (key == "residual" && !is.null(data$matrix_model) && any(!at)) {
      output[!at] <- paste0(output[!at], "<br>", plotly_forma_escape(name), ": NA")
    }
  }
  if (!is.null(data$.mosaic_p_adjusted)) {
    at <- is.finite(data$.mosaic_p_adjusted)
    text <- forma_format(data$.mosaic_p_adjusted[at], "number", lang = number, digits = 7L)
    output[at] <- paste0(output[at], "<br>p(max): ", plotly_forma_escape(text))
  }
  # Grid resolves heading fit on the physical device. The browser exposes the
  # full ancestry on hover so that narrow or repeated levels remain accessible.
  for (rows in split(seq_len(nrow(data)), data$PANEL, drop = TRUE)) {
    has_nodes <- which(lengths(data$.mosaic_nodes[rows]) > 0L)
    if (!length(has_nodes)) next
    nodes <- data$.mosaic_nodes[[rows[has_nodes[1L]]]]
    parent <- data$parent[rows]
    path <- rep("", length(rows))
    for (depth in rev(sort(unique(nodes$depth)))) {
      index <- match(parent, nodes$node)
      present <- !is.na(index)
      heading <- nodes$.mosaic_label[index]
      use <- present & !is.na(heading) & nzchar(heading)
      path[use] <- paste0("<br>", plotly_forma_label(heading[use]), path[use])
      parent[present] <- nodes$parent[index[present]]
    }
    output[rows] <- paste0(output[rows], path)
  }
  has_label <- !is.na(data$.mosaic_label) & nzchar(data$.mosaic_label)
  if (any(has_label)) {
    visible <- plotly_forma_label(data$.mosaic_label[has_label], spec$label_format)
    output[has_label] <- paste0(output[has_label], "<br>", visible)
  }
  output
}

#' @exportS3Method plotly::to_basic
to_basic.GeomFormaMosaic <- function(data, prestats_data, layout, params, p, ...) {
  if (!p$coordinates$is_linear()) stop("Mosaic tiles require linear Cartesian coordinates.")
  if (!nrow(data)) return(plotly_forma_blank(data))
  if (identical(p$tooltip, "all") && !is.null(data$.mosaic_keys)) {
    data$hovertext <- mosaic_widget_hover(data, params$spec)
  } else if (identical(p$tooltip, "all") && !is.null(params$pair_hover)) {
    hover <- params$pair_hover
    ids <- match(as.integer(data$mosaic_pair_id), hover$cells$matrix_cell)
    cells <- hover$cells[ids, , drop = FALSE]
    cells$PANEL <- data$PANEL
    data$hovertext <- mosaic_widget_hover(cells, hover)
  }
  spec <- params$spec
  if (!is.null(spec$shading) || identical(spec$shade, "category") || identical(spec$shade, "bands")) {
    data <- plotly_forma_fill_domain(data, p)
  }
  # Nested cell keys, fit diagnostics and headings have fulfilled their role.
  # Passing those tables to an ordinary rectangular geom breaks its row bind.
  shared <- c("PANEL", "group", "hovertext", "colour", "fill", "alpha", "linetype", "linewidth",
              "key", "customdata", "ids", "frame")
  columns <- intersect(c("xmin", "xmax", "ymin", "ymax", shared,
                         grep("_plotlyDomain$", names(data), value = TRUE)), names(data))
  visible <- data$xmax > data$xmin & data$ymax > data$ymin
  output <- list()
  if (any(visible)) {
    tiles <- data[visible, columns, drop = FALSE]
    class(tiles) <- c("GeomRect", "data.frame")
    output[[1L]] <- plotly::to_basic(tiles, prestats_data, layout, params, p, ...)
  }
  if (isTRUE(params$display$mark_zero)) {
    marks <- mosaic_zero_points(data, params$display)
    if (!is.null(marks)) {
      marks$stroke <- params$display$zero_style$gp$lwd * 2 * 25.4 / 96
      class(marks) <- c("GeomPoint", "data.frame")
      output[[length(output) + 1L]] <- marks
    }
  }
  if (!length(output)) return(plotly_forma_blank(data))
  output
}
