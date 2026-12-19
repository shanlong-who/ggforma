adapter_scatter <- function() {
  ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
}

expect_adapter_contract <- function(adapter, size, engine, source = "measured") {
  expect_s3_class(adapter, "forma_adapter")
  expect_s3_class(adapter, paste0("forma_adapter_", engine))
  capabilities <- adapter_capabilities(adapter)
  expect_identical(capabilities$engine, engine)
  expect_identical(capabilities$panel_measurement, source)
  expect_true(capabilities$resize)
  expect_false(capabilities$multiple_panels)
  expect_false(capabilities$semantic_parts)
  expect_identical(capabilities$fixed_aspect, engine %in% c("ggplot2", "gtable"))

  previous <- grDevices::dev.cur()
  devices <- grDevices::dev.list()
  probe <- alignment_measure(adapter, size, NULL, capture = FALSE)
  capture <- alignment_measure(adapter, size, NULL, capture = TRUE)
  expect_false(probe$fixed_aspect)
  expect_false(capture$fixed_aspect)
  expect_null(probe$picture)
  expect_true(grid::is.grob(capture$picture))
  expect_identical(names(probe$edges), c("left", "right", "bottom", "top"))
  expect_true(all(is.finite(probe$edges)))
  expect_gt(probe$edges[2], probe$edges[1])
  expect_gt(probe$edges[4], probe$edges[3])
  expect_equal(probe$edges, capture$edges, tolerance = 0.001)
  expect_identical(capture$device, "pdf")
  expect_identical(probe$device, capture$device)
  expect_true(is.na(capture$dpi))
  expect_identical(grDevices::dev.cur(), previous)
  expect_identical(grDevices::dev.list(), devices)
  invisible(capture)
}

test_that("ggplot2 and gtable adapters use the same unit and boundary convention", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  plot <- adapter_scatter()
  table <- ggplot2::ggplotGrob(plot)
  size <- c(width = 120, height = 95)
  inputs <- alignment_inputs(list(source = plot, built = table), list(NULL, NULL), size, NULL)
  expect_identical(names(inputs), c("source", "built"))
  expect_identical(inputs$source$plot, plot)
  expect_identical(inputs$built$plot, table)
  source <- expect_adapter_contract(inputs$source, size, "ggplot2")
  built <- expect_adapter_contract(inputs$built, size, "gtable")
  expect_equal(source$edges, built$edges, tolerance = 0.001)
  expect_false("forma-panel-probe" %in% source$picture$layout$name)
  expect_identical(built$picture, table)
})

test_that("manual Grid measurements keep inset order and respond to resizing", {
  insets <- c(left = 9, right = 12, bottom = 14, top = 6)
  plot <- grid::rectGrob()
  adapter <- forma_adapter(plot, insets)
  capture <- expect_adapter_contract(adapter, c(100, 80), "grid", "manual")
  expect_identical(capture$picture, plot)
  expect_equal(unname(capture$edges), c(9, 88, 14, 74))
  large <- alignment_measure(adapter, c(160, 120), NULL, capture = FALSE)
  expect_equal(unname(large$edges), c(9, 148, 14, 114))
  expect_error(alignment_measure(adapter, c(21, 80), NULL, capture = FALSE),
               class = "ggforma_panel_missing")
})

test_that("Lattice adapters measure and capture a single filling panel", {
  skip_if_not_installed("lattice")
  size <- c(115, 95)
  plot <- lattice::xyplot(weight ~ height, women)
  adapter <- alignment_inputs(list(plot), list(NULL), size, NULL)[[1L]]
  expect_adapter_contract(adapter, size, "lattice")
  larger <- alignment_measure(adapter, size + 20, NULL, capture = FALSE)
  smaller <- alignment_measure(adapter, size, NULL, capture = FALSE)
  expect_gt(larger$edges["right"], smaller$edges["right"])
  multi <- lattice::xyplot(mpg ~ wt | factor(cyl), mtcars)
  expect_error(adapter_prepare(forma_adapter(multi), list()), class = "ggforma_panel_ambiguous")
  fixed <- lattice::xyplot(weight ~ height, women, aspect = 1)
  expect_error(adapter_prepare(forma_adapter(fixed), list()), class = "ggforma_aspect_conflict")
})

test_that("Base preparation survives a later failed input and a resized retry", {
  skip_if_not_installed("gridGraphics")
  calls <- integer(2)
  first <- function() {
    calls[1] <<- calls[1] + 1L
    graphics::plot(women)
  }
  second <- function() {
    calls[2] <<- calls[2] + 1L
    if (calls[2] == 1L) stop("Failed second recording")
    graphics::plot(women)
  }
  inputs <- list(first, second)
  state <- new.env(parent = emptyenv())
  prepare <- function(size) alignment_inputs(inputs, list(NULL, NULL), size, NULL, state)
  before <- grDevices::dev.list()
  expect_error(prepare(c(100, 80)), "Graphic 2: Failed second recording")
  expect_identical(calls, c(1L, 1L))
  prepared <- prepare(c(115, 85))
  expect_identical(calls, c(1L, 2L))
  expect_s3_class(prepared[[1]]$plot, "recordedplot")
  expect_adapter_contract(prepared[[1]], c(120, 90), "base")
  expect_identical(prepare(c(150, 100)), prepared)
  expect_identical(calls, c(1L, 2L))
  expect_identical(before, grDevices::dev.list())
})

test_that("fixed tables provide explicit aspect constraints without synthetic edges", {
  plot <- adapter_scatter()
  fixed <- forma_adapter(plot + ggplot2::coord_fixed())
  size <- c(130, 100)
  expect_error(alignment_measure(fixed, size, NULL, FALSE), class = "ggforma_aspect_conflict")
  measurement <- alignment_measure(fixed, size, NULL, FALSE, allow_fixed = TRUE)
  expect_true(measurement$fixed_aspect)
  expect_null(measurement$edges)
  expect_true(grid::is.grob(measurement$picture))
  expect_identical(names(measurement$insets), c("left", "right", "bottom", "top"))
  expect_true(all(is.finite(measurement$insets)))
  expect_equal(measurement$aspect, diff(range(women$weight)) / diff(range(women$height)),
               tolerance = 0.001)
  expect_identical(measurement$device, "pdf")
  multiple <- forma_adapter(plot + ggplot2::facet_wrap(~ height))
  expect_error(alignment_measure(multiple, size, NULL, FALSE, allow_fixed = TRUE),
               class = "ggforma_panel_ambiguous")
})

test_that("unsupported inputs and broken measurement contracts have typed errors", {
  expect_error(forma_adapter(NULL), class = "ggforma_unsupported_graphic")
  expect_error(forma_adapter(grid::rectGrob()), class = "ggforma_panel_missing")
  expect_error(forma_adapter(as_forma(grid::rectGrob())), class = "ggforma_unsupported_graphic")
  expect_error(forma_adapter(grid::rectGrob(), c(0, -1, 2, 3)), class = "ggforma_unsupported_graphic")
  expect_error(validate_adapter_measurement(list(), FALSE), class = "ggforma_alignment_failed")
  expect_error(validate_adapter_measurement(list(fixed_aspect = TRUE, aspect = 0), FALSE),
               class = "ggforma_aspect_conflict")
  for (invalid in list(c(0, 1, 2), c(0, NA, 0, 5), c(1, 0, 0, 5), c(0, 1, 2, 2))) {
    result <- list(fixed_aspect = FALSE, edges = invalid)
    expect_error(validate_adapter_measurement(result, FALSE), class = "ggforma_panel_missing")
  }
  no_picture <- list(fixed_aspect = FALSE, edges = c(0, 100, 0, 70))
  expect_error(validate_adapter_measurement(no_picture, TRUE), class = "ggforma_panel_missing")
})
