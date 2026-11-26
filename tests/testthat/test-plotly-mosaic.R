test_that("ggplotly converts each positive Mosaic cell with its colours and facet axes", {
  skip_if_not_installed("plotly")
  d <- as.data.frame(Titanic)
  p <- ggplot2::ggplot(d) +
    geom_mosaic(ggplot2::aes(weight = Freq, fill = ggplot2::after_stat(residual)),
                vars = c(Class, Sex, Age), model = "conditional", given = "Sex",
                residual = "deviance") +
    ggplot2::facet_wrap(~ Survived)
  static <- ggplot2::layer_data(p)
  cells <- static[static$observed > 0, ]
  traces <- Filter(function(tr) identical(tr$fill, "toself"), plotly::ggplotly(p)$x$data)
  expect_length(traces, nrow(cells))
  axis <- function(panel) if (as.integer(panel) == 1L) "x" else paste0("x", panel)
  for (i in seq_len(nrow(cells))) {
    cell <- cells[i, ]
    found <- Filter(function(tr) {
      identical(tr$xaxis, axis(cell$PANEL)) &&
        isTRUE(all.equal(range(tr$x), c(cell$xmin, cell$xmax), check.attributes = FALSE)) &&
        isTRUE(all.equal(range(tr$y), c(cell$ymin, cell$ymax), check.attributes = FALSE))
    }, traces)
    expect_length(found, 1L)
    trace <- found[[1L]]
    expect_identical(trace$fillcolor, plotly::toRGB(cell$fill))
    expect_identical(trace$hoveron, "fills")
    expect_match(trace$text, paste0("Observed: ", forma_format(cell$observed)), fixed = TRUE)
    expect_match(trace$text, paste0("Deviance residual: ", forma_format(cell$residual)), fixed = TRUE)
  }
})

test_that("translated Mosaic hover preserves IDs, escapes user content and distinguishes zeros", {
  skip_if_not_installed("plotly")
  tab <- array(c(0, 3, 0, 5), c(2, 2), list(site = c("<North>", "S"), result = c("a", "b")))
  structural <- tab == 0
  structural[1, 1] <- FALSE
  dict <- data.frame(variable = "result", id = c("a", "b"), lang = "en", label = "Equal")
  p <- ggmosaic(tab, model = "custom", expected = tab, structural = structural,
                shade = "category", category = "result", mark_zero = TRUE,
                label = "**{level}**", label_format = "markdown",
                hierarchy_label = "Heading {level}", lang = "en", dictionary = dict)
  traces <- plotly::ggplotly(p)$x$data
  rect <- Filter(function(tr) identical(tr$fill, "toself"), traces)
  expect_length(rect, 2L)
  expect_setequal(vapply(rect, "[[", character(1), "name"), c("Equal [a]", "Equal [b]"))
  expect_true(all(vapply(rect, function(tr) {
    grepl("Heading S<br><b>Equal</b>", tr$text, fixed = TRUE) && !grepl("**", tr$text, fixed = TRUE)
  }, logical(1))))
  marks <- Filter(function(tr) identical(tr$mode, "markers"), traces)
  expect_length(marks, 1L)
  expect_length(marks[[1L]]$x, 1L)
  expect_match(marks[[1L]]$text, "&lt;North&gt;", fixed = TRUE)
  expect_match(marks[[1L]]$text, "Observed: 0", fixed = TRUE)
})

test_that("precomputed Mosaic bounds remain available to ggplotly", {
  skip_if_not_installed("plotly")
  d <- data.frame(left = c(2, 3), right = c(3, 8), low = c(-2, 0), high = c(0, 1),
                  id = c("a", "b"))
  plot <- ggplot2::ggplot(d, ggplot2::aes(xmin = left, xmax = right, ymin = low, ymax = high,
                                         fill = id)) + geom_mosaic(stat = "identity")
  traces <- Filter(function(tr) identical(tr$fill, "toself"), plotly::ggplotly(plot)$x$data)
  expect_length(traces, 2L)
  expect_equal(range(traces[[2L]]$x), c(3, 8))
  expect_equal(range(traces[[2L]]$y), c(0, 1))
  d$right <- d$left
  empty <- ggplot2::ggplot(d, ggplot2::aes(xmin = left, xmax = right, ymin = low, ymax = high)) +
    geom_mosaic(stat = "identity")
  blank <- plotly::ggplotly(empty)
  expect_s3_class(blank, "plotly")
  expect_false(any(vapply(blank$x$data, function(tr) identical(tr$fill, "toself"), logical(1))))
})
