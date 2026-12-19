# Research fixture for a single page of four equally sized, fixed-scale facets.
# Run with Rscript --vanilla facet-prototype.R <existing empty output directory>.
# This fixture has no public package entry point.
library(ggplot2)
library(grid)
library(lattice)
library(svglite)
library(xml2)

match_panels <- function(reference, candidate) {
  valid <- function(keys) {
    is.character(keys) && length(keys) == 4L && !anyNA(keys) &&
      all(nzchar(keys)) && !anyDuplicated(keys)
  }
  if (!valid(reference) || !valid(candidate) || !setequal(reference, candidate)) {
    stop("Expected the same four distinct panel keys on both sides.")
  }
  match(reference, candidate)
}

# Allocate the two panel tracks. Allow room for all existing fixed decorations
# before adding slack to the margins and the inter-panel spacing.
fit_tracks <- function(tracks, panels, start, end, extent, convert) {
  stopifnot(length(panels) == 2L, all(end > start))
  spaces <- c(start[1], start[2] - end[1], extent - end[2])
  groups <- list(seq_len(panels[1] - 1L), seq(panels[1] + 1L, panels[2] - 1L),
                 seq(panels[2] + 1L, length(tracks)))
  stopifnot(diff(panels) > 1L, panels[1] > 1L, panels[2] < length(tracks))
  tracks[panels] <- unit(end - start, "mm")
  for (i in seq_along(groups)) {
    ix <- groups[[i]]
    extra <- spaces[i] - convert(sum(tracks[ix]), "mm", valueOnly = TRUE)
    if (extra < -1e-6) stop("Insufficient space for the ggplot decorations.")
    # Extra horizontal/vertical space moves the next panel as a whole.
    pad <- if (i == 1L) ix[1] else ix[length(ix)]
    tracks[pad] <- tracks[pad] + unit(max(0, extra), "mm")
  }
  tracks
}

fit_facets <- function(plot, target, width, height) {
  table <- ggplotGrob(plot)
  entries <- table$layout[grepl("^panel-[0-9]+-[0-9]+$", table$layout$name), ]
  cols <- sort(unique(entries$l))
  rows <- sort(unique(entries$t))
  stopifnot(nrow(entries) == 4L, all(entries$l == entries$r), all(entries$t == entries$b),
            length(cols) == 2L, length(rows) == 2L, !any(table$respect != 0))
  # The trellis has top-to-bottom row order. Grid page y grows upwards.
  stopifnot(max(abs(target[1:2, 1:2] - target[3:4, 1:2])) < 1e-6,
            max(abs(target[c(1, 3), 3:4] - target[c(2, 4), 3:4])) < 1e-6)
  table$widths <- fit_tracks(table$widths, cols, target[1:2, 1], target[1:2, 2],
                             width, convertWidth)
  table$heights <- fit_tracks(table$heights, rows, height - target[c(1, 3), 4],
                              height - target[c(1, 3), 3], height, convertHeight)
  table
}

render_pair <- function(path, width, height, keys, order, labels, fills) {
  svglite(path, width = 2 * width / 25.4, height = height / 25.4)
  on.exit(dev.off())
  grid.newpage()
  data <- expand.grid(x = seq_len(8), key = keys, stringsAsFactors = FALSE)
  data$y <- (data$x * match(data$key, keys)) %% 9
  data$key <- factor(data$key, levels = keys)
  target <- matrix(NA_real_, 4, 4, dimnames = list(keys, c("left", "right", "bottom", "top")))
  left <- xyplot(y ~ x | key, data = data, layout = c(2, 2), as.table = TRUE,
                 xlim = c(0, 9), ylim = c(-1, 9), xlab = "Week", ylab = "Count",
                 between = list(x = 2, y = 3), subscripts = TRUE,
                 strip = strip.custom(factor.levels = unname(labels[keys])),
                 panel = function(x, y, subscripts, ...) {
                   key <- as.character(unique(data$key[subscripts]))
                   stopifnot(length(key) == 1L)
                   low <- deviceLoc(unit(0, "npc"), unit(0, "npc"), valueOnly = TRUE)
                   high <- deviceLoc(unit(1, "npc"), unit(1, "npc"), valueOnly = TRUE)
                   target[key, ] <<- c(low$x, high$x, low$y, high$y) * 25.4
                   grid.rect(gp = gpar(fill = fills[[key]], col = NA))
                   panel.xyplot(x, y, col = "black", pch = 16)
                 })
  pushViewport(viewport(x = 0.25, width = unit(width - 24, "mm"),
                        height = unit(height - 24, "mm")))
  print(left, newpage = FALSE, panel.error = NULL)
  popViewport()
  stopifnot(all(is.finite(target)))

  # Independent input order. Resolve original keys before translating strips.
  other <- data[rev(seq_len(nrow(data))), ]
  other$key <- factor(as.character(other$key), levels = order)
  present <- levels(droplevels(other$key))
  matched <- match_panels(rownames(target), present)
  other$key <- factor(as.character(other$key), levels = present[matched])
  panels <- unique(other["key"])
  right <- ggplot(other, aes(x, y)) +
    geom_rect(data = panels, aes(fill = key), inherit.aes = FALSE,
              xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf) +
    geom_point() +
    scale_fill_manual(values = fills, guide = "none") +
    coord_cartesian(xlim = c(0, 9), ylim = c(-1, 9), expand = FALSE) +
    facet_wrap(vars(key), ncol = 2, labeller = as_labeller(labels)) +
    labs(x = "Week", y = "Count") +
    theme_bw() + theme(panel.grid = element_blank())
  pushViewport(viewport(x = 0.75, width = 0.5))
  grid.draw(fit_facets(right, target, width, height))
  popViewport()
  target
}

# Independent readback of the two coloured data rectangles for each key.
read_pair <- function(path, width, height, keys, fills, labels, target) {
  doc <- read_xml(path)
  strips <- xml_text(xml_find_all(doc, "//*[local-name()='text']"))
  points <- xml_find_all(doc, "//*[local-name()='circle']")
  stopifnot(identical(sort(strips[strips %in% labels]), sort(rep(labels, 2L))),
            length(points) == 64L)
  px <- as.numeric(xml_attr(points, "cx")) * 25.4 / 72
  py <- height - as.numeric(xml_attr(points, "cy")) * 25.4 / 72
  result <- lapply(keys, function(key) {
    query <- sprintf("//*[local-name()='rect' and contains(@style,'%s')]", fills[[key]])
    rect <- xml_find_all(doc, query)
    stopifnot(length(rect) == 2L)
    attr_mm <- function(name) as.numeric(xml_attr(rect, name)) * 25.4 / 72
    x <- attr_mm("x")
    y <- height - attr_mm("y")
    edges <- cbind(left = x, right = x + attr_mm("width"),
                   bottom = y - attr_mm("height"), top = y)
    for (i in seq_len(2L)) {
      inside <- px > edges[i, 1] & px < edges[i, 2] &
        py > edges[i, 3] & py < edges[i, 4]
      stopifnot(sum(inside) == 8L)
    }
    edges <- edges[order(x), ]
    edges[2, 1:2] <- edges[2, 1:2] - width
    stopifnot(all(is.finite(edges)), all(edges[, 1] >= 0), all(edges[, 2] <= width),
              all(edges[, 2] > edges[, 1]), all(edges[, 4] > edges[, 3]))
    data.frame(key, edge = colnames(edges), lattice_mm = edges[1, ],
               ggplot_mm = edges[2, ], measured_mm = target[key, ],
               error_mm = abs(edges[2, ] - edges[1, ]), row.names = NULL)
  })
  do.call(rbind, result)
}

run_prototype <- function(out) {
  if (!dir.exists(out) || length(list.files(out, all.files = TRUE, no.. = TRUE))) {
    stop("Supply an existing empty output directory.")
  }
  keys <- c("A01", "B02", "C03", "D04")
  permuted <- keys[c(4, 2, 1, 3)]
  stopifnot(identical(match_panels(keys, permuted), c(3L, 2L, 4L, 1L)))
  rejected <- list(keys[-1], c(keys[-1], "X"), c(keys[-1], "D04"),
                   c(keys[-1], NA_character_), c(keys[-1], ""))
  for (bad in rejected) {
    stopifnot(inherits(try(match_panels(keys, bad), silent = TRUE), "try-error"))
  }
  labels <- list(c("North", "East", "South", "West"), c("Nord", "Est", "Sud", "Ouest"),
                 rep("Site", 4))
  fills <- setNames(toupper(hcl.colors(6, "Viridis")[3:6]), keys)
  sizes <- list(c(160, 130), c(195, 150))
  results <- list()
  for (size in sizes) {
    for (i in seq_along(labels)) {
      order <- if (i == 1L) keys else permuted
      path <- file.path(out, sprintf("facets-%d-%d.svg", size[1], i))
      target <- render_pair(path, size[1], size[2], keys, order,
                            setNames(labels[[i]], keys), fills)
      rows <- read_pair(path, size[1], size[2], keys, fills, labels[[i]], target)
      rows$file <- basename(path)
      results[[length(results) + 1L]] <- rows
    }
  }
  results <- do.call(rbind, results)
  write.csv(results, file.path(out, "facet-edges.csv"), row.names = FALSE)
  print(aggregate(error_mm ~ file, results, max))
  stopifnot(nrow(results) == 96L, max(results$error_mm) <= 0.02,
            max(abs(results$measured_mm - results$lattice_mm)) <= 0.02)
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Supply one output directory.")
run_prototype(args[[1]])
