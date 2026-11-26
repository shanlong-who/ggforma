test_that("parser preserves literal characters and style inheritance", {
  raw <- type_style("sans", 12, "black", "plain")
  plain <- type_runs("**x**\n<y>", raw, "plain")
  expect_identical(plain$text, "**x**\n<y>")
  runs <- type_runs("**one** <span style='font-family:serif; font-size:15pt; color:#336699; font-style:italic'>two</span> H<sub>2</sub>O", raw, "markdown")
  expect_true(runs$bold[runs$text == "one"])
  expect_true(runs$italic[runs$text == "two"])
  expect_equal(runs$size[runs$text == "two"], 15)
  expect_identical(runs$family[runs$text == "two"], "serif")
  expect_true(runs$shift[runs$text == "2"] < 0)
  expect_identical(runs$colour[runs$text == "two"], "#336699")
  expect_error(type_runs("<img src='file.png'/>", raw, "markdown"), "tag|attribute")
  expect_error(type_runs("<span style='font-size:-4pt'>x</span>", raw, "markdown"), "positive size")
  expect_error(type_runs("<span style='padding:5pt'>x</span>", raw, "markdown"), "Unsupported")
  expect_error(markup_grob(NA_character_), "non-missing")
  expect_error(markup_grob("x", hjust = Inf), "anchors")
})

test_that("paint changes preserve joining, geometry, and bidi runs", {
  # Greek and Arabic escapes keep the package tests portable across locales.
  a <- "\u0628"
  rest <- "\u064a\u0627\u0646\u0627\u062a 2026 (ABC)"
  raw <- type_style("sans", 14, "black", "plain")
  reference <- type_layout(type_runs(paste0(a, rest), raw, "plain"))
  split <- type_layout(type_runs(paste0("<span style='color:#113399'>", a, "</span>", rest),
                                 raw, "markdown"))
  fields <- c("index", "x_offset", "y_offset", "font_path", "font_index")
  expect_identical(reference$glyphs[fields], split$glyphs[fields])
  expect_false(split$ltr)
  expect_equal(split$glyphs$colour[split$glyphs$glyph == 1L], "#113399")
  p <- split$glyphs$x_offset[match(seq_len(nchar(split$lines)), split$glyphs$glyph)]
  expect_true(p[1L] > p[5L])
  expect_true(all(diff(p[8:11]) > 0))
  expect_true(all(diff(p[14:16]) > 0))
  math <- type_layout(type_runs(paste0(a, rest, " x<sup>2</sup> = 9"), raw, "markdown"))
  expect_identical(math$lines, paste0(a, rest, " x2 = 9"))
  expect_false(math$ltr)
  sub.index <- nchar(rest) + 4L
  expect_gt(math$glyphs$y_offset[math$glyphs$glyph == sub.index],
            math$glyphs$y_offset[math$glyphs$glyph == sub.index - 1L])
})

test_that("wrapping preserves ICU boundaries, the text, and each underlined line", {
  raw <- type_style("sans", 12, "black", "plain")
  runs <- type_runs("<u>one two three four five six seven</u>", raw, "markdown")
  g <- type_layout(runs, width = 50)
  expect_identical(gsub("\n", "", g$lines, fixed = TRUE), runs$text)
  expect_gt(length(unique(g$glyphs$line)), 1L)
  expect_true(all(g$glyphs$underline))
  expect_true(all(tapply(g$glyphs$advance, g$glyphs$line, sum) <= 50.25))
  for (tag in c("lo", "th", "zh")) {
    text <- switch(tag, lo = "\u0e82\u0ecd\u0ec9\u0ea1\u0eb9\u0e99\u0eaa\u0eb0\u0e96\u0eb4\u0e95\u0eb4",
                   th = "\u0e02\u0e49\u0e2d\u0e21\u0e39\u0e25\u0e2a\u0e16\u0e34\u0e15\u0e34",
                   zh = "\u7edf\u8ba1\u6570\u636e")
    # Test the break policy with known physical advances even on hosts where
    # an optional script font is unavailable.
    sample <- strrep(text, 4)
    chars <- strsplit(sample, "", fixed = TRUE)[[1]]
    rule <- if (tag %in% c("lo", "th")) "root" else tag
    legal <- stringi::stri_locate_all_boundaries(sample, type = "line", locale = rule)[[1]][, 2]
    cuts <- type_wrap_breaks(chars, rep(5, length(chars)), 70, tag)
    expect_gt(length(cuts), 0L)
    expect_true(all(cuts %in% legal))
  }
})

test_that("grid measurement includes padding and rotated dimensions", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  mm <- function(x) grid::convertUnit(x, "mm", valueOnly = TRUE)
  plain <- markup_grob("Measured label", format = "plain")
  box <- markup_grob("Measured label", padding = grid::unit(2, "mm"))
  rotated <- markup_grob("Measured label", angle = 90, padding = grid::unit(2, "mm"))
  expect_equal(mm(grid::grobWidth(box)), mm(grid::grobWidth(plain)) + 4)
  expect_equal(mm(grid::grobHeight(box)), mm(grid::grobHeight(plain)) + 4)
  expect_equal(mm(grid::grobWidth(rotated)), mm(grid::grobHeight(box)))
  expect_equal(mm(grid::grobHeight(rotated)), mm(grid::grobWidth(box)))
  expect_warning(markup_grob("sample", family = "ggforma absent family 4321"), "font substitution")
  expect_error(markup_grob("x", width = -1), "grid unit")
  expect_warning(type_layout(type_runs("unbreakable", type_style("sans", 12, "black", "plain"),
                                      "plain"), width = 3), "unbreakable")
})

test_that("formula parser uses a documented unevaluated grammar", {
  fixtures <- c("frac(x[i]-mu, sigma)", "sqrt(sigma^2)", "sum(x[i],i==1,n)",
                "integral(x^2*dx,0,1)", "hat(beta) %+-% 2")
  for (label in fixtures) expect_true(is.expression(formula_grob(label)$label))
  expect_error(formula_grob("x; y"), "one plotmath")
  expect_error(formula_grob("unknown(x)"), "grammar")
  expect_error(formula_grob("sqrt()"), "grammar")
})

test_that("theme elements and geometry use the shared rendering path", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  p <- ggplot2::ggplot(iris, ggplot2::aes(Sepal.Length, Petal.Length, colour = Species)) +
    ggplot2::geom_point() + ggplot2::facet_wrap(ggplot2::vars(Species)) +
    annotate_markup(6, 3, "**label**") + annotate_formula(5, 3, "sqrt(x[i])") +
    ggplot2::labs(title = "<u>Flower</u> samples", x = "**Width**") +
    ggplot2::theme(plot.title = element_markup(), strip.text.x = element_markup(),
                   axis.title.x = element_markup(), legend.text = element_markup())
  expect_s3_class(ggplot2::ggplotGrob(p), "gtable")
  element <- ggplot2::calc_element("plot.title", p$theme)
  group <- ggplot2::element_grob(element, label = "<u>one</u>")
  expect_s3_class(group$children[[1]], "forma_markup")
  formula <- ggplot2::element_grob(element_formula(), label = "x^2")
  expect_true(is.expression(formula$children[[1]]$label))
  axis <- ggplot2::element_grob(element_markup(angle = 90, hjust = 0.5, vjust = 1),
                                label = "Count")
  expect_equal(grid::convertY(axis$children[[1]]$y, "npc", valueOnly = TRUE), 0.5)
  expect_equal(nrow(ggplot2::ggplot_build(p)$data[[2]]), 3)
})
