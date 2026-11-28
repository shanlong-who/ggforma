test_that("ggplus aligns actual SVG panel edges at two output sizes", {
  skip_if_not_installed("gridGraphics")
  skip_if_not_installed("lattice")
  skip_if_not_installed("svglite")
  calls <- 0L
  fills <- c("#E4F0EA", "#E7EDF7", "#FBF0D9", "#EDE2F2")
  base <- function() {
    calls <<- calls + 1L
    graphics::plot(women, type = "n", bty = "n")
    region <- graphics::par("usr")
    graphics::rect(region[1], region[3], region[2], region[4], col = fills[1], border = NA)
    graphics::points(women)
  }
  trellis <- lattice::xyplot(weight ~ height, women, panel = function(...) {
    grid::grid.rect(gp = grid::gpar(fill = fills[2], col = NA))
    lattice::panel.xyplot(...)
  })
  scatter <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
  panel_fill <- function(colour) {
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = colour, colour = NA))
  }
  figure <- ggplus(base, trellis, scatter + panel_fill(fills[3]),
                   scatter + theme_forma() + panel_fill(fills[4]), ncol = 2, align = "panel")
  expect_identical(calls, 0L)
  panel_heights <- vapply(list(c(169, 135), c(190, 150)), function(size) {
    path <- tempfile(fileext = ".svg")
    on.exit(unlink(path))
    ggplot2::ggsave(path, figure, device = svglite::svglite,
                    width = size[1], height = size[2], units = "mm")
    doc <- xml2::read_xml(path)
    edges <- t(vapply(fills, function(fill) {
      query <- sprintf("//*[local-name()='rect' and contains(@style,'%s')]", fill)
      node <- xml2::xml_find_all(doc, query)
      expect_length(node, 1L)
      values <- as.numeric(vapply(c("x", "width", "y", "height"),
                                   function(key) xml2::xml_attr(node, key), ""))
      c(values[1], sum(values[1:2]), values[3], sum(values[3:4])) * 25.4 / 72
    }, numeric(4)))
    expect_lt(max(abs(edges[1, 3:4] - edges[2, 3:4]),
                  abs(edges[3, 3:4] - edges[4, 3:4]),
                  abs(edges[1, 1:2] - edges[3, 1:2]),
                  abs(edges[2, 1:2] - edges[4, 1:2])), 0.1)
    min(edges[, 4] - edges[, 3])
  }, numeric(1))
  expect_identical(calls, 1L)
  expect_gt(panel_heights[2], panel_heights[1] + 5)
})

test_that("ggplus supports cell layout and native patchwork operators", {
  p <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
  expect_s3_class(ggplus(list(p, p), ncol = 2), "patchwork")
  expect_error(ggplus(p, ncol = 0), "positive integer")
  expect_error(ggplus(p, ncol = 1.5), "positive integer")
  expect_error(ggplus(p, nrow = Inf), "nrow must be a positive integer")
  expect_error(ggplus(p, p, nrow = 1, ncol = 1), "one cell per graphic")
  expect_error(ggplus(p, gap = -1), "non-negative")
  expect_error(ggplus(p, gap = c(1, NA_real_)), "finite")
  expect_error(ggplus(p, gap = c(x = 1, x = 2)), "contain x and y")
  expect_error(ggplus(p, align = "other"), "arg")

  figure <- ggplus(p, p + theme_forma(), ncol = 2, align = "panel")
  combinations <- list(figure + patchwork::plot_annotation(title = "Two panels"),
                       figure + p, figure | p, figure / p)
  for (item in combinations) {
    expect_s3_class(item, "patchwork")
    path <- tempfile(fileext = ".pdf")
    ggplot2::ggsave(path, item, device = grDevices::pdf,
                    width = 250, height = 180, units = "mm")
    expect_gt(file.info(path)$size, 1000)
    unlink(path)
  }
})

test_that("ggplus inserts physical gaps and infers columns from nrow", {
  skip_if_not_installed("svglite")
  fills <- c("#E4F0EA", "#E7EDF7", "#FBF0D9", "#EDE2F2")
  plots <- lapply(fills, function(fill) {
    ggplot2::ggplot(women, ggplot2::aes(height, weight)) +
      ggplot2::geom_point() + ggplot2::theme_void() +
      ggplot2::theme(panel.background = ggplot2::element_rect(fill = fill, colour = NA),
                     plot.margin = ggplot2::margin(0, 0, 0, 0))
  })
  for (align in c("cell", "panel")) {
    for (gap in list(c(y = 6, x = 4), 4, c(x = 0, y = 6))) {
      path <- tempfile(fileext = ".svg")
      figure <- ggplus(plots, nrow = 2, align = align, gap = gap)
      ggplot2::ggsave(path, figure, device = svglite::svglite,
                      width = 169, height = 135, units = "mm")
      doc <- xml2::read_xml(path)
      unlink(path)
      boxes <- vapply(fills, function(fill) {
        query <- sprintf("//*[local-name()='rect' and contains(@style,'%s')]", fill)
        nodes <- xml2::xml_find_all(doc, query)
        expect_length(nodes, 1L)
        as.numeric(vapply(c("x", "y", "width", "height"), function(key) {
          xml2::xml_attr(nodes, key)
        }, ""))
      }, numeric(4)) * 25.4 / 72
      measured <- c(
        x = unname(boxes[1L, 2L] - sum(boxes[c(1L, 3L), 1L])),
        y = unname(boxes[2L, 3L] - sum(boxes[c(2L, 4L), 1L]))
      )
      expected <- if (length(gap) == 1L) rep(gap, 2) else unname(gap[c("x", "y")])
      expect_lt(max(abs(measured - expected)), 0.1)
    }
  }
})

test_that("ggplus cell gaps preserve radar circles and align panel edges", {
  skip_if_not_installed("svglite")
  fills <- c("#EEF6F4", "#F1F5FA")
  profiles <- data.frame(group = c("North", "South"), a = c(70, 60),
                         b = c(60, 80), c = c(80, 65), d = c(75, 70))
  radar <- ggradar(profiles, vars = c(a, b, c, d), group = group,
                  limits = c(0, 100), grid = "circle")
  scatter <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
  plots <- Map(function(plot, fill) {
    plot + ggplot2::theme(panel.background = ggplot2::element_rect(fill = fill, colour = NA))
  }, list(radar, scatter), fills)
  render <- function(gap) {
    path <- tempfile(fileext = ".svg")
    on.exit(unlink(path))
    ggplot2::ggsave(path, ggplus(plots, nrow = 1, align = "cell", gap = gap),
                    device = svglite::svglite, width = 150, height = 110, units = "mm")
    xml2::read_xml(path)
  }
  panel_edges <- function(doc) {
    vapply(fills, function(fill) {
      query <- sprintf("//*[local-name()='rect' and contains(@style,'%s')]", fill)
      rect <- xml2::xml_find_all(doc, query)
      expect_length(rect, 1L)
      xy <- as.numeric(xml2::xml_attrs(rect)[[1L]][c("x", "y", "width", "height")])
      c(xy[1L], xy[1L] + xy[3L], xy[2L], xy[2L] + xy[4L]) * 25.4 / 72
    }, numeric(4))
  }

  doc <- render(4)
  before <- panel_edges(render(NULL))
  after <- panel_edges(doc)
  expect_lt(max(abs(after[3:4, 1L] - after[3:4, 2L])), 0.1)
  added_space <- (after[1L, 2L] - after[2L, 1L]) - (before[1L, 2L] - before[2L, 1L])
  expect_lt(abs(added_space - 4), 0.1)

  rings <- xml2::xml_find_all(doc, "//*[local-name()='polyline' and contains(@style,'#CEDADC')]")
  expect_length(rings, 4L)
  points <- unlist(strsplit(xml2::xml_attr(rings, "points"), "[,[:space:]]+"))
  xy <- matrix(as.numeric(points[nzchar(points)]), ncol = 2, byrow = TRUE)
  diameter <- apply(xy, 2L, function(axis) diff(range(axis))) * 25.4 / 72
  expect_lt(abs(diff(diameter)), 0.1)
})

test_that("ggplus aligns a fixed-aspect radar with Base R or Lattice", {
  skip_if_not_installed("gridGraphics")
  skip_if_not_installed("lattice")
  skip_if_not_installed("svglite")
  fills <- c(radar = "#EEF6F4", scatter = "#F1F5FA")
  scores <- data.frame(a = 70, b = 60, c = 80, d = 75)
  radar <- ggradar(scores, vars = c(a, b, c, d), limits = c(0, 100), grid = "circle") +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = fills["radar"], colour = NA))
  base <- function() {
    graphics::plot(women, type = "n")
    region <- graphics::par("usr")
    graphics::rect(region[1L], region[3L], region[2L], region[4L],
                   col = fills["scatter"], border = NA)
    graphics::points(women)
  }
  trellis <- lattice::xyplot(weight ~ height, women, aspect = "fill", panel = function(...) {
    grid::grid.rect(gp = grid::gpar(fill = fills["scatter"], col = NA))
    lattice::panel.xyplot(...)
  })

  panel_edges <- function(figure) {
    path <- tempfile(fileext = ".svg")
    on.exit(unlink(path))
    ggplot2::ggsave(path, figure, device = svglite::svglite,
                    width = 150, height = 110, units = "mm")
    doc <- xml2::read_xml(path)
    vapply(fills, function(fill) {
      query <- sprintf("//*[local-name()='rect' and contains(@style,'%s')]", fill)
      rect <- xml2::xml_find_all(doc, query)
      expect_length(rect, 1L)
      xy <- as.numeric(xml2::xml_attrs(rect)[[1L]][c("x", "y", "width", "height")])
      c(xy[1L], xy[1L] + xy[3L], xy[2L], xy[2L] + xy[4L]) * 25.4 / 72
    }, numeric(4))
  }

  for (companion in list(base, trellis)) {
    natural <- panel_edges(ggplus(radar, companion, nrow = 1, align = "panel"))
    spaced <- panel_edges(ggplus(radar, companion, nrow = 1, align = "panel", gap = 4))
    expect_lt(max(abs(spaced[3:4, "radar"] - spaced[3:4, "scatter"])), 0.1)
    added <- diff(c(natural[1L, "scatter"] - natural[2L, "radar"],
                    spaced[1L, "scatter"] - spaced[2L, "radar"]))
    expect_lt(abs(added - 4), 0.1)
  }

  slot <- c(75, 110)
  fixed_pair <- alignment_inputs(list(radar, radar), list(NULL, NULL), slot, NULL)
  expect_error(alignment_parts(fixed_pair, slot, list(1:2, c(1L, 1L)), fixed_pair = TRUE),
               "one unconstrained companion")
})

test_that("ggplus reports a panel that is too narrow on the output device", {
  p <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
  figure <- ggplus(p, p, ncol = 2, align = "panel")
  path <- tempfile(fileext = ".pdf")
  on.exit(unlink(path))
  expect_warning(
    ggplot2::ggsave(path, figure, device = grDevices::pdf,
                    width = 52, height = 80, units = "mm"),
    "Small data panel: width .* mm \\(graphic 1\\)"
  )
})
