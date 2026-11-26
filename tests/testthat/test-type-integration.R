test_that("ordinary ggplot slots, layers and facets accept the opt-in grammar", {
  dat <- data.frame(x = factor(c("a", "b")), y = 1:2, group = c("i", "ii"))
  p <- ggplot2::ggplot(dat, ggplot2::aes(x, y, colour = group)) +
    ggplot2::geom_point() + ggplot2::facet_wrap(~group) +
    geom_markup_label(ggplot2::aes(label = paste0("**n** $", y, "^2$"), fill = group),
                      format = "mixed", angle = 15, padding = grid::unit(1, "mm")) +
    annotate_markup(1, 1, "label $sqrt(x)$", format = "mixed") +
    ggplot2::scale_x_discrete(labels = c(a = "$alpha$", b = "$beta$")) +
    ggplot2::labs(title = "**A** $hat(mu)$", subtitle = "SE $sigma$",
                  caption = "Sample $n$", x = "$x[i]$", y = "$y[i]$",
                  colour = "**Group**", fill = "ID") +
    ggplot2::theme(plot.title = element_markup(format = "mixed"),
                   plot.subtitle = element_markup(format = "mixed"),
                   plot.caption = element_markup(format = "mixed"),
                   axis.title = element_markup(format = "mixed"),
                   axis.text = element_markup(format = "mixed"),
                   legend.title = element_markup(format = "mixed"),
                   legend.text = element_markup(), strip.text = element_markup())
  expect_length(unique(ggplot2::get_layer_data(p, 2)$fill), 2L)
  rendered <- tempfile(fileext = ".png")
  ragg::agg_png(rendered, width = 880, height = 550, res = 120)
  tryCatch(print(p), finally = grDevices::dev.off())
  pixels <- png::readPNG(rendered)
  expect_equal(dim(pixels)[1:2], c(550, 880))
  expect_gt(sum(pixels[, , 1L] < 0.3), 500)
  children <- ggplot2::element_grob(element_markup(format = "mixed"), label = "A $x^2$")$children
  expect_equal(sum(lengths(children[[1L]]$runs$math)), 1)
})

test_that("boxed labels and web conversion preserve content and literal dollars", {
  style <- type_style("sans", 14, "black", "plain")
  runs <- type_runs("<s>A <b>B</b></s> <span style='text-decoration:underline line-through'>C</span>", style, "markdown")
  expect_true(all(runs$strike[runs$text %in% c("A ", "B", "C")]))
  expect_true(runs$underline[runs$text == "C"])
  expect_true(runs$bold[runs$text == "B"])
  expect_false(type_runs("<s><span style='text-decoration:none'>D</span></s>", style, "markdown")$strike)
  expect_identical(markup_grob("Price $5")$runs$text, "Price $5")
  expect_identical(plotly_forma_label("A **fit** $beta^2$", "mixed"),
                   "A <b>fit</b> \u03b2<sup>2</sup>")
})
