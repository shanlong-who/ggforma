test_that("pie locale additions preserve data, statistical geometry and edited components", {
  d <- data.frame(site = factor(c("S", "N", "S", "N"), levels = c("N", "S")),
                  period = c("p1", "p1", "p2", "p2"), n = c(5, 7, 2, 8))
  dict <- data.frame(variable = c("site", "site", "period", "period", "plot.title"),
                     id = c("S", "N", "p1", "p2", "visits"), lang = "ar",
                     label = c("same", "same", "period", "period", "Arabic title"))
  p <- ggpie(d, "site", "n", .legend = TRUE, facet = "period") +
    ggplot2::labs(subtitle = "Author's text") +
    ggplot2::theme(plot.subtitle = ggplot2::element_text(colour = "tomato")) +
    ggplot2::annotate("point", x = 0, y = 0)
  q <- p + locale_forma("ar", dictionary = dict, number_locale = "de-DE",
                        percent_locale = "ar", labels = c(title = "visits"))
  before <- ggplot2::layer_data(p, 1L)
  after <- ggplot2::layer_data(q, 1L)
  fields <- c("PANEL", "slice", "count", "total", "prop", "percent", "start", "end",
              "mid", "label_x", "label_y", "fill", "x0", "y0", "r0", "r")
  expect_identical(after[fields], before[fields])
  expect_identical(ggplot2::layer_data(p, 1L), before)
  expect_identical(unique(after$category_label), "same")
  expect_setequal(before$category_label, c("N", "S"))
  expect_identical(after$percent_label, forma_format(after$prop, "percent", lang = "ar", digits = 1))
  expect_identical(q@labels$title, "Arabic title")
  expect_identical(q@labels$subtitle, p@labels$subtitle)
  expect_identical(q@theme$plot.subtitle, p@theme$plot.subtitle)
  expect_identical(q@layers[[3]], p@layers[[3]])
  expect_identical(q@coordinates, p@coordinates)
  expect_identical(q@facet$params$labeller(data.frame(period = c("p1", "p2")))[[1]],
                   c("period", "period"))
  expect_identical(p@facet$params$labeller(data.frame(period = "p1"))[[1]], "p1")
  expect_identical(ggplot2::get_guide_data(q, "fill")$.label, c("same", "same"))
  expect_identical(ggplot2::get_guide_data(p, "fill")$.label, c("N", "S"))
  expect_no_error(ggplot2::ggplotGrob(q))
  r <- q + ggplot2::labs(title = "Revised title") + locale_forma("en")
  expect_identical(r@labels$title, "Revised title")
  expect_identical(ggplot2::layer_data(r, 1L)[fields], before[fields])
  expect_identical(ggplot2::layer_data(q, 1L), after)
  expect_identical((r + locale_forma("ar", labels = c(title = "visits")))@labels$title,
                   "Arabic title")
})

test_that("Mosaic switches display language while keeping models, bins and facets", {
  counts <- as.data.frame(HairEyeColor)
  dict <- data.frame(variable = c("Eye", "Eye", "Hair"), id = c("Brown", "Blue", "Black"),
                     lang = "ja", label = c("same", "same", "dark"))
  p <- ggmosaic(~ Hair + Eye, data = counts, weight = Freq, facet = Sex,
                shade = "bands", label = "{level} {percent}", hierarchy = TRUE)
  q <- p + locale_forma("ja", dictionary = dict)
  a <- ggplot2::layer_data(p)
  b <- ggplot2::layer_data(q)
  fields <- c("PANEL", ".mosaic_keys", "observed", "expected", "residual", "node", "parent",
              "proportion", "conditional_proportion", ".mosaic_band", "fill", "xmin", "xmax",
              "ymin", "ymax", "label_x", "label_y", "structural")
  expect_identical(a[fields], b[fields])
  expect_true(any(startsWith(b$.mosaic_label, "same ")))
  expect_false(any(startsWith(a$.mosaic_label, "same ")))
  expect_true(any(vapply(b$.mosaic_nodes, function(x) any(x$.mosaic_label == "dark"), logical(1))))
  expect_identical(q@labels$fill, forma_translate("pearson_residual", "ja"))
  expect_identical(p@labels$fill, "Pearson residual")
  expect_identical(ggplot2::layer_data(p), a)
  different <- p + ggplot2::facet_wrap(ggplot2::vars(Sex), nrow = 2)
  localized <- different + locale_forma("ja", dictionary = dict)
  expect_identical(localized@facet, different@facet)
  expect_identical(ggplot2::layer_data(localized)[fields], ggplot2::layer_data(different)[fields])
  expect_no_error(ggplot2::ggplotGrob(q))
})

test_that("replacement scales and arbitrary chart text remain under author control", {
  d <- data.frame(k = c("a", "b"))
  dict <- data.frame(variable = c("k", "plot.title", "plot.x"), id = c("a", "display", "axis"),
                     lang = "en", label = c("Translated A", "Display title", "Axis title"))
  p <- ggpie(d, "k", .legend = TRUE)
  expect_message(p <- p + ggplot2::scale_fill_manual(values = c(a = "red", b = "navy"),
                                                     labels = c("Author A", "Author B")), "scale")
  q <- p + locale_forma("en", dictionary = dict)
  expect_identical(ggplot2::get_guide_data(q, "fill")$.label, c("Author A", "Author B"))
  expect_identical(ggplot2::layer_data(q)$fill, ggplot2::layer_data(p)$fill)
  arbitrary <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() +
    ggplot2::labs(title = "Author title", caption = expression(sqrt(x)))
  localized <- arbitrary + locale_forma("en", dictionary = dict, labels = c(title = "display", x = "axis"))
  expect_identical(localized@labels$title, "Display title")
  expect_identical(localized@labels$x, "Axis title")
  expect_identical(localized@labels$caption, arbitrary@labels$caption)
  expect_identical(ggplot2::layer_data(localized), ggplot2::layer_data(arbitrary))
  expect_identical(arbitrary@labels$title, "Author title")
  expect_identical((localized + locale_forma("en", dictionary = NULL))@labels$title, "display")
  expect_error(locale_forma("en", labels = "not named"), "must name")
  expect_error(locale_forma("en", labels = c(foo = "id")), "supported")
})
