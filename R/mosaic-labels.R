mosaic_escape_label <- function(x) {
  for (pair in list(c("&", "&amp;"), c("<", "&lt;"), c(">", "&gt;"),
                    c("*", "&#42;"), c("_", "&#95;"), c("[", "&#91;"),
                    c("]", "&#93;"), c("\x60", "&#96;"))) {
    x <- gsub(pair[1L], pair[2L], x, fixed = TRUE)
  }
  x
}

mosaic_template <- function(label, fields, rows, spec, format = "plain") {
  if (is.null(label)) return(rep("", nrow(rows)))
  if (is.function(label)) {
    labels <- label(rows)
    if (!is.atomic(labels) || !is.null(dim(labels)) || length(labels) != nrow(rows)) {
      stop("The label function must return one value per cell.")
    }
    return(as.character(labels))
  }
  if (!is.character(label) || length(label) != 1L || is.na(label)) {
    stop("label must be a single template, field name, function or NULL.")
  }
  if (format == "formula") return(rep(label, nrow(rows)))
  if (label %in% names(fields)) label <- paste0("{", label, "}")
  tokens <- regmatches(label, gregexpr("\\{[^{}]*\\}|[^{}]+|[{}]", label, perl = TRUE))[[1L]]
  output <- rep("", nrow(rows))
  for (token in tokens) {
    if (token %in% c("{", "}")) stop("Unpaired brace in Mosaic label template.")
    if (startsWith(token, "{")) {
      key <- substring(token, 2L, nchar(token) - 1L)
      if (!key %in% names(fields)) stop("Unknown Mosaic label field: ", key)
      value <- fields[[key]]
      if (is.numeric(value)) {
        missing <- is.na(value)
        type <- if (key %in% c("percent", "conditional_percent")) "percent" else "number"
        formatter <- if (type == "percent") spec$percent_locale else spec$number_locale
        value <- forma_format(value, type = type, lang = if (is.null(formatter)) spec$lang else formatter)
        value[missing] <- "\u2014"
      }
      if (format == "markdown") value <- mosaic_escape_label(value)
    } else {
      value <- token
    }
    output <- paste0(output, value)
  }
  output
}

mosaic_leaf_labels <- function(layout, spec) {
  cells <- layout$cells
  if (is.null(spec$label)) return(rep("", nrow(cells)))
  leaf <- utils::tail(layout$variables, 1L)
  fields <- list(
    variable = forma_translate(leaf, spec$lang, context = "variable", dictionary = spec$dictionary),
    level = forma_labels(as.character(cells[[layout$key_names[[leaf]]]]), leaf,
                         lang = spec$lang, dictionary = spec$dictionary),
    observed = cells$observed, expected = cells$expected, residual = cells$residual,
    pearson = cells$pearson, standardized = cells$standardized, deviance = cells$deviance, FT = cells$FT,
    proportion = cells$proportion, conditional_proportion = cells$conditional_proportion,
    percent = cells$proportion, conditional_percent = cells$conditional_proportion
  )
  mosaic_template(spec$label, fields, cells, spec, spec$label_format)
}

StatFormaMosaic <- ggplot2::ggproto("StatFormaMosaic", ggplot2::Stat,
  optional_aes = c("mosaic_row", "mosaic_source", "weight", "fill", "colour", "alpha",
                   "linetype", "linewidth"),
  compute_layer = function(self, data, params, layout) {
    mosaic_position_scales(layout, data$PANEL)
    ggplot2::ggproto_parent(ggplot2::Stat, self)$compute_layer(data, params, layout)
  },
  setup_params = function(data, params) {
    spec <- params$spec
    native <- is.null(spec$input)
    if (native) {
      input <- data$mosaic_source
      class(input) <- "data.frame"
      if (!is.null(data$weight)) {
        spec$weight <- utils::tail(make.unique(c(names(input), ".mosaic_weight")), 1L)
        input[[spec$weight]] <- data$weight
      }
      for (var in spec$dims) {
        value <- input[[var]]
        if (is.character(value) || is.logical(value)) input[[var]] <- factor(value, unique(value))
      }
      spec$input <- input
    }
    # Prepare all panel models before ggplot2's recoverable compute stage. A
    # failed panel must stop the plot rather than quietly leave a partial fit.
    groups <- split(seq_len(nrow(data)), data$PANEL, drop = TRUE)
    if (length(groups) > 1L && is.null(spec$table_fit) && !is.null(spec$args$residuals) &&
        !is.function(spec$args$residuals)) stop("Supply a residual function for independent panels or use a table-wide fit.")
    models <- vector("list", length(groups))
    names(models) <- names(groups)
    for (panel in names(groups)) {
      indices <- groups[[panel]]
      rows <- if (native) indices else as.integer(data$mosaic_row[indices])
      if (!is.null(spec$full) && identical(rows, seq_len(nrow(spec$input)))) {
        models[[panel]] <- spec$full
      } else {
        models[[panel]] <- tryCatch({
          counts <- mosaic_counts(spec$input[rows, , drop = FALSE], spec$dims, spec$weight,
                                  spec$args$weight_type, spec$args$max_cells)
          fit <- mosaic_panel_layout(counts, spec, rows)
          if (native) {
            fit$mapped <- mosaic_cell_aesthetics(fit, spec$input[rows, spec$dims, drop = FALSE],
                                                 data[indices, , drop = FALSE])
          }
          fit
        }, error = function(e) {
          stop("Mosaic panel ", panel, ": ", conditionMessage(e), call. = FALSE)
        })
      }
    }
    params$spec$models <- models
    params
  },
  compute_panel = function(data, scales, spec) {
    layout <- spec$models[[as.character(data$PANEL[[1L]])]]
    cells <- layout$cells
    # Keep user data keys separate from ggplot2's scale and grouping columns.
    keys <- cells[unname(layout$key_names)]
    names(keys) <- layout$variables
    result <- cells[setdiff(names(cells), layout$key_names)]
    result$.mosaic_keys <- I(keys)
    for (name in names(layout$mapped)) result[[name]] <- layout$mapped[[name]]
    diagnostics <- vector("list", nrow(result))
    if (!is.null(spec$shading$global)) {
      layout$diagnostics$global_test <- spec$shading$global[c("method", "p.value", "alpha")]
    }
    diagnostics[1L] <- list(layout$diagnostics)
    result$.mosaic_diagnostics <- diagnostics
    if (spec$shade == "category") result$.mosaic_category <- keys[[spec$category]]
    if (spec$shade == "bands") result$.mosaic_band <- mosaic_residual_bands(cells$residual, spec$cuts)
    if (!is.null(spec$shading)) {
      shade <- mosaic_shading_cells(cells$residual, spec$shading)
      result[names(shade)] <- shade
    }
    result$.mosaic_label <- mosaic_leaf_labels(layout, spec)
    drawable <- layout$nodes$xmax > layout$nodes$xmin & layout$nodes$ymax > layout$nodes$ymin
    nodes <- layout$nodes[layout$nodes$depth < length(spec$dims) & drawable, ]
    nodes$.mosaic_label <- rep("", nrow(nodes))
    show <- nodes$depth %in% spec$hierarchy
    if (any(show)) {
      selected <- nodes[show, , drop = FALSE]
      levels <- selected$level
      for (var in unique(selected$variable)) {
        at <- which(selected$variable == var)
        levels[at] <- forma_labels(levels[at], var, lang = spec$lang, dictionary = spec$dictionary)
      }
      fields <- list(variable = forma_translate(selected$variable, spec$lang, context = "variable",
                                                dictionary = spec$dictionary),
                     level = levels, observed = selected$observed,
                     percent = selected$observed / sum(cells$observed),
                     conditional_percent = selected$conditional_proportion)
      nodes$.mosaic_label[show] <- mosaic_template(spec$hierarchy_label, fields, selected, spec)
    }
    node_data <- vector("list", nrow(result))
    node_data[[1L]] <- nodes
    result$.mosaic_nodes <- node_data
    if (!is.null(spec$margins)) {
      margin_data <- vector("list", nrow(result))
      margin_nodes <- mosaic_margin_nodes(layout, spec, spec$margins)
      if (!is.null(spec$bin_breaks)) margin_nodes <- mosaic_spine_ticks(margin_nodes, layout, spec)
      margin_data[[1L]] <- margin_nodes
      result$.mosaic_margin <- margin_data
      if (!is.null(spec$label_fn)) {
        panel_layout <- vector("list", nrow(result))
        panel_layout[[1L]] <- layout
        result$.mosaic_margin_layout <- panel_layout
      }
    }
    result$group <- 1L
    result
  }
)

GeomFormaMosaic <- ggplot2::ggproto("GeomFormaMosaic", ggplot2::GeomRect,
  required_aes = c("xmin", "xmax", "ymin", "ymax"),
  setup_data = function(data, params) {
    bounds <- data[c("xmin", "xmax", "ymin", "ymax")]
    if (!all(vapply(bounds, function(x) is.numeric(x) && all(is.finite(x)), logical(1))) ||
        any(data$xmax < data$xmin | data$ymax < data$ymin)) {
      stop("Supply finite, ordered Mosaic tile bounds.")
    }
    data
  },
  draw_panel = function(data, panel_params, coord, display = NULL) {
    if (!coord$is_linear()) stop("Mosaic tiles require linear Cartesian coordinates.")
    if (is.null(display)) {
      visible <- data$xmax > data$xmin & data$ymax > data$ymin
      return(ggplot2::GeomRect$draw_panel(data[visible, , drop = FALSE], panel_params, coord))
    }
    visible <- data$xmax > data$xmin & data$ymax > data$ymin
    tiles <- ggplot2::GeomRect$draw_panel(data[visible, , drop = FALSE], panel_params, coord)
    panel_content <- mosaic_panel_grobs(data, display, panel_params, coord)
    marks <- grid::nullGrob()
    zero <- if (display$mark_zero) mosaic_zero_points(data, display)
    if (!is.null(zero)) {
      at <- coord$transform(zero[c("x", "y")], panel_params)
      marks <- grid::pointsGrob(at$x, at$y, pch = zero$shape, size = grid::unit(display$zero_size, "mm"),
                                default.units = "npc", gp = grid::gpar(col = zero$colour, fill = zero$fill,
                                  lwd = display$zero_style$gp$lwd, alpha = zero$alpha))
    }
    rails <- mosaic_margin_grob(data, display, panel_params, coord)
    stored <- which(lengths(data$.mosaic_nodes) > 0)
    nodes <- if (length(stored)) data$.mosaic_nodes[[stored[1L]]] else data[FALSE, ]
    if (identical(display$show_inner, FALSE)) nodes <- nodes[FALSE, , drop = FALSE]
    leaf <- data[visible & !identical(display$show_leaf, FALSE) & !is.na(data$.mosaic_label) &
                   nzchar(data$.mosaic_label), , drop = FALSE]
    fields <- c("xmin", "xmax", "ymin", "ymax", "node", "parent", ".mosaic_label")
    rows <- rbind(nodes[fields], leaf[fields])
    if (!nrow(rows)) return(grid::grobTree(tiles, panel_content, marks, rails))
    # Use the fill's displayed lightness to keep leaf text readable.
    fills <- leaf$fill
    fills[is.na(fills)] <- "white"
    if (length(fills)) {
      rgb <- grDevices::col2rgb(fills, alpha = TRUE) / 255
      alpha <- rgb[4L, ]
      rgb <- sweep(rgb[1:3, , drop = FALSE], 2L, alpha, "*") +
        matrix(rep(1 - alpha, each = 3L), nrow = 3L)
      rgb <- ifelse(rgb <= 0.04045, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
      ink <- ifelse(c(0.2126, 0.7152, 0.0722) %*% rgb > 0.179, "black", "white")
    } else ink <- character()
    rows$ink <- c(rep("black", nrow(nodes)), ink)
    a <- coord$transform(data.frame(x = rows$xmin, y = rows$ymin), panel_params)
    b <- coord$transform(data.frame(x = rows$xmax, y = rows$ymax), panel_params)
    rows$xmin <- pmax(0, pmin(a$x, b$x))
    rows$xmax <- pmin(1, pmax(a$x, b$x))
    rows$ymin <- pmax(0, pmin(a$y, b$y))
    rows$ymax <- pmin(1, pmax(a$y, b$y))
    rows$heading <- seq_len(nrow(rows)) <= nrow(nodes)
    labels <- grid::gTree(rows = rows, display = display, cl = "forma_mosaic_labels")
    grid::grobTree(tiles, panel_content, marks, labels, rails)
  }
)

# Delay measurements until grid has entered the panel viewport. The same
# saved ggplot can then make different fit decisions on two physical devices.
#' @importFrom grid makeContent
#' @export
makeContent.forma_mosaic_labels <- function(x) {
  rows <- x$rows
  style <- x$display
  w <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  h <- grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  px <- grid::convertWidth(style$padding, "mm", valueOnly = TRUE)
  py <- grid::convertHeight(style$padding, "mm", valueOnly = TRUE)
  headings <- new.env(parent = emptyenv())
  children <- list()
  for (i in seq_len(nrow(rows))) {
    r <- rows[i, ]
    left <- r$xmin * w + px
    right <- r$xmax * w - px
    bottom <- r$ymin * h + py
    top <- r$ymax * h - py
    # Parent IDs map to the lowest occupied heading in the same ancestry.
    # A hidden or unrequested intermediate node inherits the nearest ceiling.
    parent_key <- as.character(r$parent)
    if (exists(parent_key, envir = headings, inherits = FALSE)) {
      top <- min(top, headings[[parent_key]])
    }
    if (r$heading) headings[[as.character(r$node)]] <- top
    if (right <= left || top <= bottom || !nzchar(r$.mosaic_label)) next
    if (!r$heading && style$format == "formula") {
      label <- formula_grob(r$.mosaic_label, angle = style$angle,
                            gp = grid::gpar(fontsize = style$size, fontfamily = style$family, col = r$ink))
    } else {
      label <- markup_grob(r$.mosaic_label, format = if (r$heading) "plain" else style$format,
                           size = style$size, family = style$family, lang = style$lang,
                           text_direction = if (is.null(style$text_direction)) "auto" else style$text_direction,
                           colour = r$ink, face = if (r$heading) "bold" else "plain",
                           angle = if (r$heading) 0 else style$angle)
    }
    width <- grid::convertWidth(grid::grobWidth(label), "mm", valueOnly = TRUE)
    height <- grid::convertHeight(grid::grobHeight(label), "mm", valueOnly = TRUE)
    if (!is.finite(width) || !is.finite(height) || width > right - left || height > top - bottom) next
    if (r$heading) {
      cx <- left + width / 2
      cy <- top - height / 2
      headings[[as.character(r$node)]] <- top - height - py
    } else {
      ax <- if (is.null(style$hjust)) 0.5 else style$hjust
      ay <- if (is.null(style$vjust)) 0.5 else style$vjust
      cx <- left + width / 2 + ax * (right - left - width)
      cy <- bottom + height / 2 + ay * (top - bottom - height)
    }
    # The independent viewport preserves the text grob's own transformation.
    vp <- grid::viewport(x = grid::unit(cx, "mm"), y = grid::unit(cy, "mm"),
                         width = grid::unit(width, "mm"), height = grid::unit(height, "mm"))
    backing <- if (r$heading) grid::rectGrob(gp = grid::gpar(fill = "white", col = NA)) else grid::nullGrob()
    children[[length(children) + 1L]] <- grid::grobTree(backing, label, vp = vp)
  }
  grid::setChildren(x, do.call(grid::gList, children))
}
