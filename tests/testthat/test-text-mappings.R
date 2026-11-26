test_that("data-mapped markup and formulas keep their source strings and panels", {
  rows <- data.frame(x = c(1, 2), y = c(4, 3), site = c("A", "B"),
                     markup = c("**North**", "<u>South</u>"), math = c("x[1]", "frac(x, n)"))
  p <- ggplot2::ggplot(rows, ggplot2::aes(x, y)) +
    geom_markup(ggplot2::aes(label = markup)) +
    geom_formula(ggplot2::aes(label = math)) +
    ggplot2::facet_wrap(ggplot2::vars(site))
  text <- ggplot2::layer_data(p, 1L)
  math <- ggplot2::layer_data(p, 2L)
  expect_identical(text$label, rows$markup)
  expect_identical(math$label, rows$math)
  expect_equal(as.integer(text$PANEL), c(1L, 2L))
  expect_identical(math$PANEL, text$PANEL)
  inventory <- extract_plot_text(p, "annotations")
  expect_setequal(inventory$text[inventory$type == "markup"], rows$markup)
  expect_setequal(inventory$text[inventory$type == "formula"], rows$math)
})
