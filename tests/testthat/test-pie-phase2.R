test_that("summary labels have one row per pie even across centres and native facets", {
  d <- expand.grid(kind = c("A", "B"), centre = c(0, 4), visit = c("a", "b"))
  d$count <- c(1, 2, 4, 5, 3, 4, 2, 9)
  p <- ggplot2::ggplot(d, ggplot2::aes(slice = kind, fill = kind, weight = count, x0 = centre)) +
    geom_pie(r0 = 0.7) + geom_pie_label(placement = "center", r0 = 0.7) +
    geom_pie_label(placement = "outside", label = function(d) paste(d$category_label, d$count_label),
                   r0 = 0.7) + ggplot2::facet_wrap(~visit)
  sectors <- ggplot2::layer_data(p)
  centres <- ggplot2::layer_data(p, 2)
  outside <- ggplot2::layer_data(p, 3)
  expect_equal(centres[, c("PANEL", "x", "total")],
               unique(data.frame(PANEL = sectors$PANEL, x = sectors$x0, total = sectors$total)),
               ignore_attr = TRUE)
  expect_equal(centres$total, c(3, 9, 7, 11))
  expect_identical(centres$label, as.character(centres$total))
  expect_equal(sqrt((outside$x - outside$x0)^2 + (outside$y - outside$y0)^2), rep(1.14, 8))
  expect_equal(outside$label, paste(outside$slice, outside$count))
  q <- ggplot2::ggplot(d, ggplot2::aes(slice = kind, weight = count, pie_id = centre)) +
    geom_pie_label(placement = "center", label = function(d) paste0("n=", d$total_label[1])) +
    ggplot2::facet_wrap(~visit)
  keyed <- ggplot2::layer_data(q)
  expect_equal(keyed$total, centres$total)
  expect_equal(keyed$x, rep(0, 4))
  expect_equal(keyed$label, paste0("n=", centres$total))
  expect_error(ggplot2::ggplot_build(q + geom_pie_label(placement = "center",
               label = function(d) c("wrong", "length"))), "one non-missing string")
})

test_that("sector closure preserves zeros, finite independent totals and small angular spans", {
  d <- data.frame(id = c("tiny", "large", "zero"), w = c(1e-12, 1, 0))
  for (direction in c(-1, 1)) {
    p <- ggpie(d, "id", "w", order = "data", direction = direction)
    a <- ggplot2::layer_data(p)
    expect_gt(abs(a$end[1] - a$start[1]), 0)
    expect_equal(abs(a$end[1] - a$start[1]), 2*pi*1e-12 / (1+1e-12), tolerance = 1e-15)
    expect_identical(a$end[3], a$start[3])
    expect_identical(a$end[3], direction * 2*pi)
    expect_equal(sum(a$prop), 1)
    expect_false(any(a$full_turn))
  }
  accept <- transform(d, w = c(1e-20, 1, 0))
  expect_gt(ggplot2::layer_data(ggpie(accept, "id", "w", order = "data"))$end[1], 0)
  fail <- transform(d, w = c(1, 1e-20, 0))
  expect_error(ggplot2::ggplot_build(ggpie(fail, "id", "w", order = "data")), "too small")
  expect_error(geom_pie(start = 2^54), "modulo")
  large <- data.frame(f = c("P", "Q"), id = c("A", "B"), w = c(1e308, 1e308))
  expect_equal(ggplot2::layer_data(ggpie(large, "id", "w", facet = "f"))$prop, c(1, 1))
  expect_error(ggplot2::ggplot_build(ggpie(large, "id", "w")), "finite, positive total")
})

test_that("panel and pie shares agree with a contingency table conditional on both IDs", {
  d <- expand.grid(f = c("a", "b"), site = c("x", "y", "z"), id = c("m", "n", "p"))
  d$w <- (seq_len(nrow(d))^2 + 3) %% 10
  p <- ggplot2::ggplot(d, ggplot2::aes(slice = id, weight = w, pie_id = site,
                                         label = ggplot2::after_stat(total_label))) +
    geom_pie_label() + ggplot2::facet_wrap(~f)
  s <- ggplot2::layer_data(p)
  counts <- stats::xtabs(w ~ f + site + id, d)
  shares <- proportions(counts, margin = c(1L, 2L))
  keys <- cbind(as.integer(s$PANEL), match(s$pie_id, dimnames(counts)$site),
                match(s$slice, dimnames(counts)$id))
  expect_equal(s$count, as.numeric(counts[keys]))
  expect_equal(s$prop, as.numeric(shares[keys]), tolerance = 1e-14)
  expect_identical(s$label, s$total_label)
  # A layer-level after_stat() mapping overrides the inherited label.
  q <- p + geom_pie_label(ggplot2::aes(label = ggplot2::after_stat(count_label)))
  expect_identical(ggplot2::layer_data(q, 2)$label, s$count_label)
  formula <- ggplot2::ggplot(d, ggplot2::aes(slice = id, weight = w,
                label = ggplot2::after_stat(paste0("n==", count)))) +
    geom_pie_label(label_format = "formula")
  expect_s3_class(ggplot2::ggplotGrob(formula), "gtable")
})

test_that("complete bordered disks and annuli have continuous ink across the radial seam", {
  # Fixed limits and no margins place the centre of each 240 px panel at (120,120).
  draw <- function(hole, identity) {
    d <- data.frame(id = c("A", "B"), w = c(0, 8), first = c(0, 0), last = c(0, 2*pi))
    p <- if (identity) {
      ggplot2::ggplot(d, ggplot2::aes(start = first, end = last)) +
        geom_pie(stat = "identity", r0 = hole, colour = "black", fill = "orange", linewidth = 2)
    } else {
      ggplot2::ggplot(d, ggplot2::aes(slice = id, weight = w)) +
        geom_pie(r0 = hole, colour = "black", fill = "orange", linewidth = 2)
    }
    file <- tempfile(fileext = ".png")
    ragg::agg_png(file, width = 240, height = 240, units = "px", res = 96,
                  background = "white")
    tryCatch(print(p + ggplot2::coord_fixed(xlim = c(-1.1,1.1), ylim = c(-1.1,1.1),
                                             expand = FALSE) + ggplot2::theme_void()),
             finally = grDevices::dev.off())
    png::readPNG(file)[, , 1:3]
  }
  for (hole in c(0, 0.45)) {
    for (identity in c(FALSE, TRUE)) {
      rgb <- draw(hole, identity)
      # Across 12 o'clock, midway between the two borders, including the seam itself.
      expect_equal(min(rgb[35:45, 119:122, 1]), 1)
      expect_equal(max(rgb[35:45, 119:122, 3]), 0)
      expect_equal(rgb[120, 120, 3], if (hole == 0) 0 else 1)
    }
  }
})

test_that("formulas and styled centre text keep their source and localize quantities independently", {
  d <- data.frame(kind = c("bus", "walk", "other"), n = c(900, 99, 1))
  p <- ggpie(d, "kind", "n", hole = 0.5, min_fraction = 0.01,
             label = function(d) paste0("n==", d$count), label_format = "formula",
             center_label = function(d) paste0("**n** = ", d$total_label[1]),
             center_format = "markdown")
  dict <- forma_dictionary(c(bus = "same", walk = "same", other = "same"),
                           lang = "ar", context = "kind")
  q <- p + locale_forma("ar", dictionary = dict, number_locale = "ar-u-nu-arab")
  numeric_fields <- c("slice", "count", "total", "prop", "start", "end", "mid",
                      "fill", "x0", "y0", "r", "r0", "label_x", "label_y")
  expect_identical(ggplot2::layer_data(p)[numeric_fields], ggplot2::layer_data(q)[numeric_fields])
  expect_identical(unique(ggplot2::layer_data(q)$category_label), "same")
  expect_identical(ggplot2::layer_data(p, 2)$label, ggplot2::layer_data(q, 2)$label)
  expect_true(any(!nzchar(ggplot2::layer_data(q, 2)$label)))
  expect_identical(ggplot2::layer_data(q, 3)$label,
                   paste0("**n** = ", forma_format(1000, lang = "ar-u-nu-arab")))
  inventory <- extract_plot_text(q, "annotations")
  expect_setequal(inventory$type, c("markup", "formula"))
  expect_s3_class(ggplot2::ggplotGrob(q), "gtable")
  math <- ggpie(d, "kind", "n", .label = FALSE, center_label = "frac(n, N)",
                center_format = "formula", hole = 0.6)
  expect_identical(ggplot2::layer_data(math, 2)$label, "frac(n, N)")
  expect_error(ggplot2::ggplotGrob(ggpie(d, "kind", .label = FALSE, center_label = "print(1)",
                                         center_format = "formula")), "plotmath grammar")
  expect_error(ggpie(d, "kind", label_format = "formula"), "formula callback")
  expect_error(ggpie(d, "kind", check_overlap = 1), "TRUE or FALSE")
})

test_that("rich centre callbacks follow contextual dictionary and independent number locale", {
  d <- data.frame(route = c("A", "B", "A"), n = c(900, 99, 1), note = c("1", "2", "3"))
  p <- ggpie(d, "route", "n", center_label = function(s) paste(s$total_term[1], s$total_label[1]))
  terms <- forma_dictionary(c(total = "All routes"), lang = "ar", context = "stat")
  q <- p + locale_forma("ar", dictionary = terms, number_locale = "ar-u-nu-arab")
  expect_equal(ggplot2::layer_data(p, 3)$label, "Total 1,000")
  expect_equal(ggplot2::layer_data(q, 3)$label, paste("All routes", forma_format(1000, lang = "ar-u-nu-arab")))
  # A text mapping for another layer has no effect on sector aggregation.
  native <- ggplot2::ggplot(d, ggplot2::aes(slice = route, weight = n, label = note)) + geom_pie()
  expect_equal(ggplot2::layer_data(native)$count, c(901, 99))
})

test_that("device overlap filtering prefers larger slices and adapts to physical panel size", {
  d <- data.frame(id = c("small", "large"), n = c(1, 2))
  p <- ggplot2::ggplot(d, ggplot2::aes(slice = id, weight = n)) +
    geom_pie(r0 = 0.2) + geom_pie_label(label = function(d) paste("Label for", d$slice),
                                        check_overlap = TRUE, size = 4) +
    ggplot2::coord_fixed()
  tree <- ggplot2::ggplotGrob(p)
  panel <- tree$grobs[[which(tree$layout$name == "panel")]]
  text <- Filter(function(child) inherits(child, "forma_pie_labels"), panel$children)[[1L]]
  file <- tempfile(fileext = ".png")
  ragg::agg_png(file, width = 600, height = 600, units = "px", res = 96)
  on.exit(grDevices::dev.off(), add = TRUE)
  measure <- function(mm) {
    grid::pushViewport(grid::viewport(width = grid::unit(mm, "mm"), height = grid::unit(mm, "mm")))
    on.exit(grid::popViewport())
    grid::makeContent(text)$children
  }
  small <- measure(5)
  expect_length(small, 1)
  expect_equal(small[[1L]]$runs$text, "Label for large")
  expect_length(measure(125), 2)
  expect_equal(nrow(ggplot2::layer_data(p, 2)), 2)
})
