test_that("device warnings retain their own metadata without changing the draw", {
  grob <- grid::rectGrob()
  before <- grDevices::dev.list()
  conditions <- list(
    warningCondition("Device note", class = "custom_device_warning",
                     required = c("width", "height"), index = 87L),
    warningCondition("Device note", class = "custom_device_warning",
                     required = c(12, 10), available = c(9, 8), index = 1),
    warningCondition("Device note", class = "custom_device_warning",
                     required_units = c("cm", "px"), available_units = list(1, 2))
  )
  for (note in conditions) {
    opener <- function(...) {
      warning(note)
      grDevices::pdf(...)
    }
    expect_warning(ok <- check_forma(grob, 90, 60, opener), class = "custom_device_warning")
    expect_true(ok)
    expect_warning(report <- check_forma(grob, 90, 60, opener, details = TRUE),
                   class = "custom_device_warning")
    expect_true(report$summary$success)
    expect_identical(report$summary$warnings, 1L)
    row <- report$diagnostics
    expect_identical(row$type, "custom_device_warning")
    expect_identical(row$message, "Device note")
    expect_true(is.na(row$source_index))
    expect_true(all(is.na(row[endsWith(names(row), "_mm")])))
    expect_identical(grDevices::dev.list(), before)
  }
})

test_that("device errors remain recoverable by class when checking and saving", {
  grob <- grid::rectGrob()
  path <- tempfile(fileext = ".pdf")
  on.exit(unlink(path))
  original <- errorCondition("Closed", class = "custom_device_error", code = 11L,
                             required = c("mode", "path"), index = 57L)
  opener <- function(...) stop(original)
  for (details in c(FALSE, TRUE)) {
    checked <- tryCatch(check_forma(grob, 100, 75, device = opener, details = details),
                        custom_device_error = identity)
    saved <- tryCatch(save_forma(path, grob, 100, 75, device = opener, details = details),
                      custom_device_error = identity)
    for (e in list(checked, saved)) {
      expect_identical(conditionMessage(e), "Closed")
      expect_identical(e$code, 11L)
      if (details) {
        expect_s3_class(e, "ggforma_export_failed")
        expect_false(e$report$summary$success)
        expect_true(is.na(e$report$diagnostics$source_index))
        expect_true(is.na(e$report$diagnostics$required_width_mm))
      } else {
        expect_identical(e, original)
      }
    }
    expect_false(file.exists(path))
  }
})

test_that("failed reports cannot mask a primary drawing error", {
  local_mocked_bindings(layout_report = function(...) stop("Secondary failure"))
  opener <- function(...) stop(errorCondition("Original error", class = "custom_device_error"))
  e <- tryCatch(check_forma(grid::rectGrob(), 100, 75, opener, details = TRUE),
                custom_device_error = identity)
  expect_identical(conditionMessage(e), "Original error")
})

test_that("diagnostic schemas survive failures before and after opening the device", {
  grob <- grid::rectGrob()
  reference <- check_forma(grob, 90, 60, details = TRUE)
  failures <- list(
    tryCatch(check_forma(grob, 0, 60, details = TRUE), error = identity),
    tryCatch(check_forma(grob, 90, 60, function(...) NULL, details = TRUE), error = identity),
    tryCatch(check_forma("bad input", 90, 60, details = TRUE), error = identity),
    tryCatch(check_forma(grid::recordGrob(stop("Drawing error"), list()), 90, 60,
                         details = TRUE), error = identity)
  )
  for (failure in failures) {
    expect_s3_class(failure$report, "forma_layout_report")
    expect_false(failure$report$summary$success)
    for (key in c("layout", "devices", "solver", "diagnostics")) {
      expect_identical(vapply(failure$report[[key]], typeof, ""),
                       vapply(reference[[key]], typeof, ""))
    }
  }
})

test_that("legacy Base caches require a rebuild before a callback can run again", {
  calls <- 0L
  callback <- function() {
    calls <<- calls + 1L
    graphics::plot(1:3)
  }
  p <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
  state <- new.env(parent = emptyenv())
  state$adapted <- list(list(kind = "gtable", plot = p), list(kind = "base"))
  prepare <- function() {
    alignment_inputs(list(p, callback), list(NULL, NULL), c(120, 90), NULL, state)
  }
  for (i in 1:2) {
    e <- tryCatch(prepare(), ggforma_legacy_recording = identity)
    expect_identical(e$index, 2L)
    expect_match(conditionMessage(e), "Rebuild")
    expect_identical(calls, 0L)
  }
  state$adapted <- state$adapted[1]
  prepared <- alignment_inputs(list(p), list(NULL), c(120, 90), NULL, state)
  expect_s3_class(prepared[[1]], "forma_adapter_ggplot2")
})

test_that("legacy four-value matrix insets preserve their linear order", {
  grob <- grid::rectGrob()
  for (n in c(1L, 2L, 4L)) {
    old <- matrix(1:4, nrow = n)
    plan <- align_forma(grob, slot = c(90, 60), insets = list(old))
    expect_equal(unname(plan$after[1, ]), c(1, 88, 3, 56))
  }
})
