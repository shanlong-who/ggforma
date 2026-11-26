pie_fixture <- function() {
  data.frame(
    slice_id = factor(c("B", "A", "B", "A", "C"), levels = c("C", "B", "A")),
    w = c(2, 3, 3, 1, 1)
  )
}

test_that("raw frequencies and repeated summarized rows share one sector calculation", {
  df <- pie_fixture()
  raw <- df[rep(seq_len(nrow(df)), df$w), ]
  p <- function(data, weight) {
    mapping <- if (weight) ggplot2::aes(slice = slice_id, fill = slice_id, weight = w) else {
      ggplot2::aes(slice = slice_id, fill = slice_id)
    }
    ggplot2::layer_data(ggplot2::ggplot(data, mapping) + geom_pie())
  }
  result <- p(df, TRUE)
  fields <- c("slice", "count", "prop", "total", "percent", "start", "end", "mid")
  expect_equal(result[fields], p(raw, FALSE)[fields])
  expect_identical(as.character(result$slice), c("C", "B", "A"))
  expect_equal(result$count, c(1, 5, 4))
  expect_equal(sum(result$prop), 1)
  expect_equal(sum(result$end - result$start), 2 * pi)
  expect_equal(result$percent, result$prop * 100)
  expect_equal(result$label_x, 0.5 * sin(result$mid))
  expect_equal(result$label_y, 0.5 * cos(result$mid))
})

test_that("sector totals are per panel and per centre, independent of fill groups", {
  data <- expand.grid(id = c("A", "B"), x = c(-3, 3), f = c("east", "west"))
  data$w <- c(1, 3, 6, 2, 7, 3, 5, 15)
  mapping <- ggplot2::aes(fill = id, x0 = x, weight = w)
  plot <- ggplot2::ggplot(data, mapping) + geom_pie(r = 0.8) +
    ggplot2::facet_wrap(ggplot2::vars(f))
  result <- ggplot2::layer_data(plot)
  groups <- split(result, interaction(result$PANEL, result$x0))
  expect_equal(sort(unname(vapply(groups, function(d) unique(d$total), 0))),
               c(4, 8, 10, 20))
  for (d in groups) {
    expect_equal(sum(d$prop), 1)
    expect_equal(sum(abs(d$end - d$start)), 2 * pi)
  }
  # A shared centre can hold two pies only when their distinct IDs are mapped.
  data$pie <- data$x
  explicit <- ggplot2::ggplot(data, ggplot2::aes(slice = id, pie_id = pie, weight = w)) +
    geom_pie() + ggplot2::facet_wrap(ggplot2::vars(f))
  groups2 <- split(ggplot2::layer_data(explicit), result$PANEL)
  expect_equal(sort(unique(groups2[[1]]$total)), c(4, 8))
  conflict <- ggplot2::ggplot(data, ggplot2::aes(fill = id, pie_id = f, x0 = x)) + geom_pie()
  expect_error(ggplot2::ggplot_build(conflict), "one centre")
})

test_that("the stat can feed native geoms and after_stat labels independently", {
  p <- ggplot2::ggplot(pie_fixture(), ggplot2::aes(slice = slice_id, weight = w)) +
    stat_pie(ggplot2::aes(label = ggplot2::after_stat(percent_label)), geom = "text")
  d <- ggplot2::layer_data(p)
  expect_identical(d$label, d$percent_label)
  expect_equal(d$x, d$label_x)
  expect_equal(d$y, d$label_y)
  fields <- c("count", "total", "prop", "percent", "percent_label", "start", "end",
              "mid", "label_x", "label_y", "r", "r0")
  expect_true(all(fields %in% names(d)))
  p2 <- ggplot2::ggplot(pie_fixture(), ggplot2::aes(slice = slice_id, weight = w)) +
    stat_pie(ggplot2::aes(x = ggplot2::after_stat(label_x),
                          y = ggplot2::after_stat(label_y),
                          size = ggplot2::after_stat(count)), geom = "point")
  expect_equal(nrow(ggplot2::layer_data(p2)), 3L)
})

test_that("data identities control ordering, angular direction and panel composition", {
  df <- pie_fixture()
  p <- ggplot2::ggplot(df, ggplot2::aes(fill = slice_id, weight = w))
  d <- ggplot2::layer_data(p + geom_pie(start = pi / 4, direction = -1, order = c("A", "C", "B")))
  expect_equal(d$start[1], pi / 4)
  expect_equal(sum(d$end - d$start), -2 * pi)
  expect_equal(as.character(d$slice), c("A", "C", "B"))
  expect_equal(d$mid, (d$start + d$end) / 2)
  expect_equal(as.character(ggplot2::layer_data(p + geom_pie(order = "data"))$slice), c("B", "A", "C"))
  expect_error(ggplot2::ggplot_build(p + geom_pie(order = c("B", "C"))), "every observed")
  with_point <- p + geom_pie() +
    ggplot2::geom_point(data = data.frame(x = 2, y = 5), ggplot2::aes(x, y),
                        inherit.aes = FALSE) + ggplot2::coord_fixed()
  expect_equal(nrow(ggplot2::layer_data(with_point, 2)), 1L)
})

test_that("invalid weights, missing categories and zero-total panels are diagnosed", {
  for (w in list(c(1, -1), c(1, NA_real_), c(1, NaN), c(1, Inf), c(1, -Inf))) {
    df <- data.frame(id = c("A", "B"), w = w)
    expect_error(ggpie(df, "id", "w"), "finite, non-negative")
    expect_error(ggplot2::ggplot_build(
      ggplot2::ggplot(df, ggplot2::aes(fill = id, weight = w)) + geom_pie(na.rm = TRUE)
    ), "finite, non-negative")
  }
  df <- data.frame(id = c("A", "B"), w = c(0, 5), panel = c("zero", "positive"))
  zero <- ggplot2::layer_data(ggpie(df, "id", "w", order = "data"))
  expect_equal(zero$start[1], zero$end[1])
  expect_identical(zero$display_label[1], "")
  expect_error(ggplot2::ggplot_build(ggpie(df, "id", "w", facet = "panel")), "positive total")
  expect_error(ggpie(df[FALSE, ], "id", "w"), "nonempty")
  expect_error(ggpie(transform(df, w = 0), "id", "w"), "positive total")
  expect_error(ggpie(transform(df, id = NA_character_), "id", "w"), "missing categories")
  expect_error(ggpie(df, "missing"), "columns")
  expect_error(geom_pie(direction = 0), "direction")
  expect_error(ggpie(df, "id", hole = 1), "hole")
  expect_error(geom_pie(position = "stack"), "identity position")
})

test_that("identity sectors bind Cartesian radii, translations, styles and gaps", {
  arc <- data.frame(a = c(0, pi), b = c(pi, 2 * pi), centre = c(2, 8),
                    outer = c(2, 1), inner = c(1, 0), displace = c(0.5, 0))
  p <- ggplot2::ggplot(arc, ggplot2::aes(start = a, end = b, x0 = centre,
                                          r = outer, r0 = inner, explode = displace)) +
    geom_pie(stat = "identity", gap = 0.1, colour = "black", linewidth = 1) +
    ggplot2::coord_fixed()
  d <- ggplot2::layer_data(p)
  expect_equal(d$cx, c(2.5, 8))
  expect_equal(d$xmin, c(0.5, 7))
  expect_equal(d$xmax, c(4.5, 9))
  expect_equal(d$r0, c(1, 0))
  expect_equal(d$colour, rep("black", 2))
  expect_s3_class(ggplot2::ggplotGrob(p), "gtable")
  poly <- pie_polygon(d[1, ], resolution = 100, gap = 0.1)
  radii <- sqrt((poly$x - d$cx[1]) ^ 2 + (poly$y - d$cy[1]) ^ 2)
  expect_equal(range(radii), c(1, 2))
  expect_equal(poly$x[1], d$cx[1] + 2 * sin(0.05))
  expect_error(ggplot2::ggplot_build(p + ggplot2::scale_y_reverse()), "identity position scales")
  q <- ggplot2::ggplot(arc, ggplot2::aes(start = a, end = b)) + geom_pie(stat = "identity", r0 = 2)
  expect_error(ggplot2::ggplot_build(q), "r0 < r")
  q <- ggplot2::ggplot(transform(arc, b = a + 9), ggplot2::aes(start = a, end = b)) +
    geom_pie(stat = "identity")
  expect_error(ggplot2::ggplot_build(q), "at most one turn")
})

test_that("translated names and label functions are applied after aggregation", {
  df <- data.frame(id = factor(c("one", "two", "one")), n = c(1, 9, 10))
  dict <- data.frame(variable = "id", id = c("one", "two"), lang = "zh-Hans",
                     label = c("\u540c", "\u540c"))
  source <- ggplot2::layer_data(ggpie(df, "id", "n", .legend = TRUE))
  lang <- ggpie(df, "id", "n", label = "category", .legend = TRUE, lang = "zh-Hans",
                dictionary = dict)
  projected <- ggplot2::layer_data(lang)
  expect_equal(projected[c("count", "prop", "start", "end", "fill")],
               source[c("count", "prop", "start", "end", "fill")])
  expect_equal(length(unique(projected$slice)), 2L)
  expect_equal(length(unique(projected$fill)), 2L)
  expect_equal(ggplot2::layer_data(lang, 2)$label, rep("\u540c", 2))
  custom <- ggpie(df, "id", "n", label_position = "outside", min_fraction = 0.5,
                  label = function(d) paste(d$category_label, d$count_label))
  details <- ggplot2::layer_data(custom, 2)
  expect_equal(sum(details$label != ""), 1L)
  expect_true(all(sqrt(details$x ^ 2 + details$y ^ 2) > 1))
})

test_that("valid legacy calls and subsequent native facets work", {
  df <- data.frame(.dsir_label = c(1, 3), series = c("A", "B"), f = c("a", "b"))
  p <- ggpie(df, "series", ".dsir_label", 1, "white", FALSE, TRUE, 3.5)
  expect_s3_class(p, "ggplot")
  expect_equal(ggplot2::layer_data(p)$count, c(3, 1))
  native <- ggplot2::layer_data(p + ggplot2::facet_wrap(ggplot2::vars(f)), 2)
  expect_equal(native$prop, c(1, 1))
  ring <- ggplot2::layer_data(ggpie(df, "series", hole = 0.4))
  expect_equal(ring$r0, rep(0.4, 2))
  expect_equal(ring$count, c(1, 1))
})
