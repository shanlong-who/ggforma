radar_angles <- function(n, start, direction) {
  start %% (2 * pi) + direction * 2 * pi * (seq_len(n) - 1L) / n
}

radar_xy <- function(radius, angle) {
  data.frame(x = radius * sin(angle), y = radius * cos(angle))
}

radar_geometry <- function(points, axes, limits, missing, allow_empty = FALSE) {
  n_axes <- length(axes)
  points$profile <- droplevels(points$profile)
  points$radius <- radar_scale_radius(points$value, limits, points$axis_index)
  points <- cbind(points, radar_xy(points$radius, axes[points$axis_index]))
  observed <- !is.na(points$value)
  counts <- tabulate(as.integer(points$profile[observed]), nbins = nlevels(points$profile))
  complete <- counts == n_axes
  if (missing == "error" && any(!complete)) {
    id <- levels(points$profile)[which(!complete)[1L]]
    stop("Missing axis value for profile ", sQuote(id), ". Map one group per profile in native layers, ",
         "or choose missing = \"gap\" or \"omit_group\" for incomplete profiles.",
         call. = FALSE)
  }
  complete_rows <- complete[as.integer(points$profile)]
  if (missing == "omit_group") observed <- observed & complete_rows
  points <- points[observed, , drop = FALSE]
  if (!allow_empty && !nrow(points)) stop("No observed radar profiles remain to draw.", call. = FALSE)
  points$profile <- droplevels(points$profile)
  polygons <- points[complete_rows[observed], , drop = FALSE]
  groups <- split(seq_len(nrow(points)), points$profile)
  next_row <- unlist(lapply(groups, function(i) {
    index <- points$axis_index[i]
    i[match(index %% n_axes + 1L, index)]
  }), use.names = FALSE)
  edge <- !is.na(next_row)
  edges <- points[edge, , drop = FALSE]
  edges$xend <- points$x[next_row[edge]]
  edges$yend <- points$y[next_row[edge]]
  list(points = points, polygons = polygons, edges = edges,
       complete = complete_rows[observed], next_row = next_row)
}

radar_format_value <- function(value) {
  format(value, digits = 8L, trim = TRUE, drop0trailing = TRUE)
}

radar_label_positions <- function(radius, angle, offset) {
  pos <- radar_xy(pmax(0, radius + offset), angle)
  direction <- ifelse(offset < 0, -1, 1)
  justify <- function(component) {
    ifelse(abs(component) < 1e-9, 0.5, ifelse(component * direction > 0, 0, 1))
  }
  pos$label_hjust <- justify(sin(angle))
  pos$label_vjust <- justify(cos(angle))
  names(pos)[1:2] <- c("label_x", "label_y")
  pos
}

radar_high_geometry <- function(input, angles, limits, missing) {
  if (!length(input$facet_cols)) return(radar_geometry(input$points, angles, limits, missing))
  keys <- lapply(input$facets, function(x) match(x, unique(x)))
  panel <- do.call(paste, c(unname(keys), list(sep = ":")))
  rows <- split(seq_len(nrow(input$points)), panel)
  pieces <- lapply(rows, function(i) {
    radar_geometry(input$points[i, , drop = FALSE], angles, limits, missing, allow_empty = TRUE)
  })
  combine <- function(name) do.call(rbind, lapply(pieces, `[[`, name))
  result <- list(points = combine("points"), polygons = combine("polygons"), edges = combine("edges"))
  if (!nrow(result$points)) stop("No observed radar profiles remain to draw.", call. = FALSE)
  result
}
