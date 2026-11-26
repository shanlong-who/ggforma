test_that("ggplotly sectors use the same trained colours, endpoints, totals and label anchors", {
  skip_if_not_installed("plotly")
  d <- data.frame(id = c("A", "B", "A"), amount = c(2, 4, 5))
  chart <- ggpie(d, "id", "amount", order = "data", hole = .45, start = pi/4,
                 direction = -1, gap = .04, explode = .12, .legend = TRUE,
                 center_label = "total", palette = c(A = "#0072B2", B = "#D55E00"))
  widget <- plotly::ggplotly(chart, width = 640, height = 420)
  expect_s3_class(widget, "htmlwidget")
  traces <- plotly::plotly_build(widget)$x$data
  sectors <- ggplot2::layer_data(chart)
  lines <- Filter(function(tr) identical(tr$mode, "lines"), traces)
  expect_length(lines, nrow(sectors))
  for (i in seq_len(nrow(sectors))) {
    row <- sectors[i, ]
    tr <- Filter(function(tr) identical(tr$name, as.character(row$slice)), lines)[[1]]
    first <- row$start - .02
    expect_equal(tr$x[1], row$cx + row$r * sin(first))
    expect_equal(tr$y[1], row$cy + row$r * cos(first))
    distances <- sqrt((tr$x-row$cx)^2 + (tr$y-row$cy)^2)
    expect_equal(range(distances), c(row$r0, row$r))
    expect_identical(tr$fillcolor, plotly::toRGB(row$fill))
    expect_match(tr$text, paste0(row$count, " / 11"), fixed = TRUE)
    expect_identical(tr$hoveron, "fills")
  }
  texts <- Filter(function(tr) identical(tr$mode, "text"), traces)
  expect_true(any(vapply(texts, function(tr) identical(as.character(tr$text), "11") &&
                                      tr$x == 0 && tr$y == 0, logical(1))))
  expect_identical(widget$x$layout$yaxis$scaleanchor, "x")
  by_weight <- plotly::ggplotly(chart, tooltip = "weight", width = 640, height = 420)
  aggregate <- Filter(function(tr) identical(tr$name, "A") && identical(tr$mode, "lines"),
                      by_weight$x$data)[[1]]
  expect_identical(aggregate$text, "amount: 7")
})

test_that("browser ring traces preserve a compound hole, zero sectors and independent panels", {
  skip_if_not_installed("plotly")
  d <- expand.grid(kind = c("a", "b"), site = c(0, 3), time = c("x", "y"))
  d$amount <- c(0, 2, 3, 7, 4, 1, 5, 6)
  p <- ggplot2::ggplot(d, ggplot2::aes(slice = kind, fill = kind, x0 = site, weight = amount)) +
    geom_pie(r0 = .4, colour = "black") + geom_pie_label(placement = "center", r0 = .4) +
    ggplot2::facet_wrap(~time) + ggplot2::coord_fixed()
  traces <- plotly::ggplotly(p, width = 720, height = 400)$x$data
  lines <- Filter(function(tr) identical(tr$fill, "toself"), traces)
  expect_length(lines, 7)
  expect_setequal(vapply(lines, "[[", "", "xaxis"), c("x", "x2"))
  full <- Filter(function(tr) anyNA(tr$x), lines)
  expect_length(full, 1)
  full <- full[[1]]
  split <- which(is.na(full$x))
  expect_length(split, 1)
  radii <- sqrt(full$x^2 + full$y^2)
  expect_equal(range(radii[seq_len(split-1L)]), c(1, 1))
  expect_equal(range(radii[(split+1L):length(radii)]), c(.4, .4))
  labels <- Filter(function(tr) identical(tr$mode, "text"), traces)
  expect_setequal(unlist(lapply(labels, "[[", "text"), use.names = FALSE), c("2", "10", "5", "11"))
  identity <- ggplot2::ggplot(data.frame(a = 0, b = -pi, x0 = 4),
                              ggplot2::aes(start = a, end = b, x0 = x0)) +
    geom_pie(stat = "identity", r = 2, r0 = 1) + ggplot2::coord_fixed()
  trace <- plotly::ggplotly(identity, width = 600, height = 400)$x$data[[1]]
  expect_equal(range(trace$x), c(2, 4), tolerance = 1e-10)
  expect_equal(range(sqrt((trace$x - 4)^2 + trace$y^2)), c(1, 2))
  hidden <- ggpie(data.frame(id = c("a", "b")), "id", gap = 2*pi)
  blank <- plotly::ggplotly(hidden, width = 600, height = 400)$x$data
  expect_true(all(vapply(blank, function(tr) identical(tr$visible, FALSE), logical(1))))
})

test_that("localized Pie hovers and text distinguish translated keys and safely display labels", {
  skip_if_not_installed("plotly")
  d <- data.frame(kind = c("walk", "bus"), n = c(7, 3))
  dict <- forma_dictionary(c(walk = "<route>", bus = "<route>"), lang = "en", context = "kind")
  p <- ggpie(d, "kind", "n", .legend = TRUE, label = "category", hole = .4,
             center_label = function(s) paste0("**Total**\n", s$total_label[1]),
             center_format = "markdown") + locale_forma("en", dictionary = dict)
  traces <- plotly::ggplotly(p, width = 600, height = 400)$x$data
  sectors <- Filter(function(tr) identical(tr$fill, "toself"), traces)
  expect_length(sectors, 2)
  expect_setequal(vapply(sectors, "[[", "", "name"), c("&lt;route&gt; [walk]", "&lt;route&gt; [bus]"))
  expect_equal(length(unique(vapply(sectors, "[[", "", "fillcolor"))), 2)
  for (tr in sectors) expect_match(tr$text, tr$name, fixed = TRUE)
  displays <- unlist(lapply(Filter(function(tr) identical(tr$mode, "text"), traces), "[[", "text"))
  expect_true(all(c("&lt;route&gt;", "<b>Total</b><br>10") %in% displays))
  mixed <- "<i>A</i><u>B</u><sup>C</sup><sub>D</sub> &amp; &lt;x&gt;"
  expect_identical(plotly_forma_label(mixed, "markdown"),
                   "<i>A</i><span style='text-decoration:underline'>B</span><sup>C</sup><sub>D</sub> &amp; &lt;x&gt;")
  plain <- "\u0628\u064a\u0627\u0646\u0627\u062a"
  painted <- "<span style='color:#113399'>\u0628</span>\u064a\u0627\u0646\u0627\u062a"
  expect_identical(plotly_forma_label(painted, "markdown"), plain)
})
