test_that("browser formulas use the same checked grammar and escape literal input", {
  expect_identical(plotly_forma_math("frac(x[i]-mu, sigma)"), "(x<sub>i</sub>\u2212\u03bc)/(\u03c3)")
  expect_identical(plotly_forma_math("sqrt(alpha^2)"), "\u221a(\u03b1<sup>2</sup>)")
  expect_identical(plotly_forma_math('plain("<test>")'), "&lt;test&gt;")
  expect_error(plotly_forma_math("system('test')"), "supported plotmath grammar")
})

test_that("ggplotly keeps annotation rows and ordinary geoms in their original panels", {
  skip_if_not_installed("plotly")
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() +
    annotate_markup(3, 20, "**Station**\nA") + annotate_formula(4, 30, "alpha[i]^2")
  w <- plotly::ggplotly(p)
  traces <- w$x$data
  modes <- vapply(traces, function(trace) trace$mode, "")
  expect_true("markers" %in% modes)
  text <- unlist(lapply(traces[modes == "text"], function(trace) as.character(trace$text)), use.names = FALSE)
  expect_true(any(grepl("Station", text)) && any(grepl("<br>", text, fixed = TRUE)))
  expect_true("\u03b1<sub>i</sub><sup>2</sup>" %in% text)
})
