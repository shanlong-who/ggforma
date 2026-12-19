# Read each panel independently from the exported SVG. The fixtures use one
# fill per input and no legends. The same input can occur more than once.
rendered_svg_panels <- function(figure, width, height, fills) {
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path))
  report <- save_forma(path, figure, width, height, details = TRUE)
  expect_s3_class(report, "forma_layout_report")
  layout <- forma_layout(report, stage = "rendered")
  expect_identical(layout, report$layout)
  expect_equal(nrow(layout), length(fills))
  expect_false(anyNA(layout$occurrence_id))
  expect_identical(anyDuplicated(layout$occurrence_id), 0L)
  expect_true(all(layout$coordinate_space == "page" & layout$stage == "rendered"))
  expect_true(all(layout$status == "rendered" & layout$role == "panel"))
  expect_equal(layout$width_mm, layout$right_mm - layout$left_mm)
  expect_equal(layout$height_mm, layout$top_mm - layout$bottom_mm)

  doc <- xml2::read_xml(path)
  box <- xml2::xml_attr(xml2::xml_root(doc), "viewBox")
  page_height <- as.numeric(strsplit(box, "[[:space:]]+")[[1L]][4L])
  fields <- c("left_mm", "right_mm", "bottom_mm", "top_mm")
  actual <- as.matrix(layout[, fields])
  matched <- integer()
  for (fill in unique(fills)) {
    query <- sprintf("//*[local-name()='rect' and contains(@style,'%s')]", fill)
    nodes <- xml2::xml_find_all(doc, query)
    expect_length(nodes, sum(fills == fill))
    for (node in nodes) {
      xy <- as.numeric(xml2::xml_attrs(node)[c("x", "y", "width", "height")])
      # SVG points start at the top left. Reported millimetres start at the bottom left.
      edges <- c(xy[1], xy[1] + xy[3], page_height - xy[2] - xy[4],
                 page_height - xy[2]) * 25.4 / 72
      delta <- abs(sweep(actual, 2L, edges, "-"))
      hits <- unname(which(apply(delta, 1L, max) <= 0.02))
      expect_length(hits, 1L)
      matched <- c(matched, hits)
    }
  }
  # A duplicate rectangle must not hide an absent occurrence.
  expect_identical(sort(matched), seq_len(nrow(layout)))
  layout[matched, , drop = FALSE]
}

rendered_scatter <- function(fill) {
  ggplot2::ggplot(women, ggplot2::aes(height, weight)) +
    ggplot2::geom_point() +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = fill, colour = NA))
}

test_that("repeated fixed slots retain their size and report distinct page locations", {
  skip_if_not_installed("svglite")
  fills <- c("#E4F0EA", "#E7EDF7")
  a <- rendered_scatter(fills[1]) + ggplot2::labs(title = "Height and weight")
  b <- rendered_scatter(fills[2]) + ggplot2::labs(x = "Altura", y = "Peso")
  plan <- align_forma(a, b, slot = c(85, 68), device = svglite::svglite)
  planned <- forma_layout(plan)
  expect_true(all(planned$coordinate_space == "slot"))
  pair <- plan$plots[[1]] | plan$plots[[2]]
  figure <- (pair / pair) + patchwork::plot_layout(heights = c(1, 1.3)) +
    patchwork::plot_annotation(title = "Two copies of the same pair", tag_levels = "A")
  panels <- rendered_svg_panels(figure, 245, 235, rep(fills, 2))
  expect_gt(diff(range(panels$bottom_mm)), 68)
  expect_gt(diff(range(panels$left_mm)), 85)
  expect_lte(max(abs(panels$width_mm - rep(planned$width_mm, each = 2))), 0.02)
  expect_lte(max(abs(panels$height_mm - rep(planned$height_mm, each = 2))), 0.02)
  expect_identical(forma_layout(plan), planned)
})

test_that("reused mixed grids remeasure each placement and keep earlier reports intact", {
  skip_if_not_installed("svglite")
  skip_if_not_installed("gridGraphics")
  skip_if_not_installed("lattice")
  fills <- c("#E4F0EA", "#E7EDF7", "#FBF0D9")
  calls <- 0L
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
  scatter <- rendered_scatter(fills[3]) + ggplot2::labs(title = "Two lines\nof title")
  mixed <- ggplus(base, trellis, scatter, nrow = 1, gap = 4, align = "panel")
  expect_identical(calls, 0L)
  early <- check_forma(mixed, 290, 110, device = svglite::svglite, details = TRUE)
  original <- forma_layout(early)
  expect_equal(nrow(original), 3L)
  expect_identical(calls, 1L)
  repeated <- (mixed / mixed) + patchwork::plot_layout(heights = c(1, 1.5))
  panels <- rendered_svg_panels(repeated, 340, 250, rep(fills, 2))
  expect_equal(panels$engine, rep(c("base", "lattice", "ggplot2"), each = 2))
  expect_gt(diff(range(panels$height_mm)), 20)
  expect_identical(forma_layout(early), original)
  expect_identical(calls, 1L)
})

test_that("reported row and column indices account for named gaps and an empty cell", {
  skip_if_not_installed("svglite")
  fills <- c("#E4F0EA", "#E7EDF7", "#FBF0D9")
  plots <- lapply(fills, function(fill) {
    rendered_scatter(fill) + ggplot2::theme_void() +
      ggplot2::theme(panel.background = ggplot2::element_rect(fill = fill, colour = NA),
                     plot.margin = ggplot2::margin(0, 0, 0, 0))
  })
  for (gap in list(c(y = 6, x = 4), c(x = 9, y = 2))) {
    figure <- ggplus(plots, ncol = 2, gap = gap, align = "panel")
    panels <- rendered_svg_panels(figure, 190, 150, fills)
    expect_equal(panels$row, c(1, 1, 2))
    expect_equal(panels$col, c(1, 2, 1))
    dx <- panels$left_mm[2] - panels$right_mm[1]
    dy <- panels$bottom_mm[1] - panels$top_mm[3]
    expect_lte(abs(dx - gap[["x"]]), 0.02)
    expect_lte(abs(dy - gap[["y"]]), 0.02)
  }
})

test_that("fixed aspect reports include padding in either position of a pair", {
  skip_if_not_installed("svglite")
  fills <- c("#E4F0EA", "#E7EDF7")
  fixed <- rendered_scatter(fills[1]) + ggplot2::coord_fixed(ratio = 1)
  free <- rendered_scatter(fills[2])
  expected <- diff(range(women$height)) / diff(range(women$weight))
  for (plots in list(list(fixed, free), list(free, fixed))) {
    figure <- ggplus(plots, nrow = 1, gap = 7, align = "panel")
    panels <- rendered_svg_panels(figure, 250, 145, fills)
    # The first fill always identifies the fixed plot, regardless of column.
    expect_equal(panels$width_mm[1] / panels$height_mm[1], expected, tolerance = 0.001)
    expect_lte(abs(diff(panels$bottom_mm)), 0.1)
    expect_lte(abs(diff(panels$top_mm)), 0.1)
  }
})

test_that("a failed preparation retains only successful Base recordings for retry", {
  skip_if_not_installed("gridGraphics")
  first <- second <- 0L
  left <- function() {
    first <<- first + 1L
    graphics::plot(women)
  }
  right <- function() {
    second <<- second + 1L
    if (second == 1L) stop("Retry the second plot")
    graphics::plot(women)
  }
  figure <- ggplus(left, right, nrow = 1, align = "panel")
  devices <- grDevices::dev.list()
  expect_error(check_forma(figure, 220, 105, details = TRUE), "Retry the second plot")
  expect_identical(grDevices::dev.list(), devices)
  report <- check_forma(figure, 240, 115, details = TRUE)
  expect_equal(nrow(forma_layout(report)), 2L)
  expect_true(all(forma_layout(report)$status == "rendered"))
  expect_identical(first, 1L)
  expect_identical(second, 2L)
  expect_identical(grDevices::dev.list(), devices)
})
