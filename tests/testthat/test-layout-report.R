layout_scatter <- function() {
  ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
}

test_that("plan tables keep names separate from identities and require no drawing", {
  plot <- layout_scatter()
  plan <- align_forma(plots = list(a = plot, a = plot + ggplot2::labs(title = "Height")),
                      slot = c(100, 80), axis = "y")
  expect_identical(names(plan), c("plots", "before", "after", "slot", "axis", "tolerance"))
  devices <- grDevices::dev.list()
  for (stage in c("original", "planned")) {
    table <- forma_layout(plan, stage)
    expect_identical(table$input_name, c("a", "a"))
    expect_identical(table$source_index, 1:2)
    expect_identical(anyDuplicated(table$graphic_id), 0L)
    expect_identical(table$stage, rep(stage, 2))
    expect_identical(table$coordinate_space, rep("slot", 2))
    edges <- if (stage == "original") plan$before else plan$after
    expect_equal(unname(as.matrix(table[, c("left_mm", "right_mm", "bottom_mm", "top_mm")])),
                 unname(edges))
    expect_true(all(table$width_mm > 0 & table$height_mm > 0))
  }
  expect_identical(forma_layout(plan), forma_layout(plan, "planned"))
  expect_error(forma_layout(plan, "rendered"), "Available")
  expect_error(forma_layout(plot), "plan")
  expect_identical(grDevices::dev.list(), devices)
})

test_that("empty coverage is a valid report and does not claim native plots", {
  plot <- layout_scatter()
  for (graphic in list(plot, plot | plot, ggplus(plot, plot), grid::rectGrob())) {
    report <- check_forma(graphic, 160, 90, details = TRUE)
    expect_s3_class(report, "forma_layout_report")
    expect_identical(names(report), c("summary", "layout", "devices", "solver", "diagnostics"))
    expect_true(report$summary$success)
    expect_identical(report$summary$managed_panels, 0L)
    expect_equal(nrow(forma_layout(report)), 0)
    expect_equal(nrow(report$solver), 0)
    expect_equal(nrow(report$devices), 0)
    expect_equal(nrow(report$diagnostics), 0)
    expect_error(forma_layout(report, "planned"), "Available")
    expect_output(print(report), "Managed panels drawn: 0 of 0")
  }
  expect_error(check_forma(plot, 160, 90, details = NA), "details")
  expect_error(check_forma(plot, 160, 90, details = 1), "details")
  expect_identical(withVisible(check_forma(plot, 160, 90)), list(value = TRUE, visible = FALSE))
})

test_that("detailed errors describe shortages without claiming unfinished panels", {
  p <- layout_scatter()
  plan <- align_forma(p, p, p, slot = c(85, 65))
  figure <- (plan$plots[[1]] | plan$plots[[2]] | plan$plots[[3]]) +
    patchwork::plot_layout(widths = c(2, 1, 2))
  path <- tempfile(fileext = ".pdf")
  on.exit(unlink(path))
  devices <- grDevices::dev.list()
  e <- tryCatch(save_forma(path, figure, 300, 95, details = TRUE),
                ggforma_insufficient_space = identity)
  expect_s3_class(e, "ggforma_insufficient_space")
  expect_s3_class(e$report, "forma_layout_report")
  expect_false(e$report$summary$success)
  expect_identical(e$index, 2L)
  expect_equal(e$required, c(85, 65))
  expect_lt(e$available[1], 85)
  expect_gt(e$available[2], 65)
  table <- forma_layout(e$report)
  expect_identical(table$status, c("rendered", "failed", "unmeasured"))
  expect_true(is.finite(table$top_mm[1]))
  expect_true(all(is.na(table$top_mm[2:3])))
  diagnostics <- e$report$diagnostics
  expect_identical(diagnostics$type, "ggforma_insufficient_space")
  expect_identical(diagnostics$occurrence_id, table$occurrence_id[2])
  expect_equal(diagnostics$width_shortage_mm, 85 - e$available[1])
  expect_equal(diagnostics$height_shortage_mm, 0)
  expect_false(file.exists(path))
  expect_identical(grDevices::dev.list(), devices)
  saved <- save_forma(path, figure, 480, 105, details = TRUE)
  expect_true(file.exists(path))
  expect_identical(saved$summary$filename, path)
  expect_identical(saved$summary$rendered_panels, 3L)
  expect_equal(nrow(saved$diagnostics), 0)
  expect_identical(forma_layout(e$report), table)
})

test_that("a failed check preserves typed conditions, the input index and device state", {
  p <- layout_scatter()
  devices <- grDevices::dev.list()
  bad <- ggplus(p, p + ggplot2::facet_wrap(~ height), nrow = 1, align = "panel")
  failure <- tryCatch(check_forma(bad, 220, 90, details = TRUE),
                      ggforma_panel_ambiguous = identity)
  expect_identical(failure$index, 2L)
  expect_identical(forma_layout(failure$report)$status, c("unmeasured", "failed"))
  expect_identical(failure$report$diagnostics$type, "ggforma_panel_ambiguous")
  expect_identical(grDevices::dev.list(), devices)
  expect_error(check_forma(bad, 220, 90), class = "ggforma_panel_ambiguous")
  error <- tryCatch(check_forma(p, 120, 80, device = function(...) NULL, details = TRUE),
                    ggforma_export_failed = identity)
  expect_false(error$report$summary$success)
  expect_equal(nrow(error$report$layout), 0)
  expect_match(conditionMessage(error), "exactly one")
})

test_that("fixed manual insets use the centred slot and preserve provenance", {
  plan <- align_forma(grid::rectGrob(), slot = c(90, 70), insets = list(c(8, 12, 5, 10)))
  expect_identical(forma_layout(plan)$measurement_source, "manual")
  report <- check_forma(plan$plots[[1]], 150, 120, details = TRUE)
  expect_equal(report$layout$width_mm, 70, tolerance = 0.001)
  expect_equal(report$layout$height_mm, 55, tolerance = 0.001)
  expect_identical(report$layout$measurement_source, "manual")
  expect_identical(report$devices$measured_on, "pdf")
  expect_true(is.na(report$devices$measured_dpi))
  expect_true(report$solver$converged)
  expect_equal(report$solver$iterations, 0L)
  expect_equal(report$solver$residual_mm, 0)
})

test_that("reports describe fixed pairs, limits and real device changes", {
  p <- layout_scatter()
  fixed <- p + ggplot2::coord_fixed()
  figure <- ggplus(fixed, p, nrow = 1, align = "panel")
  report <- check_forma(figure, 260, 140, details = TRUE)
  expect_identical(report$solver$constraint, c("fixed_aspect", "flexible"))
  expect_true(is.na(report$solver$residual_mm[1]))
  expect_lte(report$solver$residual_mm[2], 0.1)
  expect_identical(report$solver$occurrence_id, report$layout$occurrence_id)
  expect_identical(report$layout$measurement_source, rep("viewport", 2L))
  expect_true(all(!report$devices$fallback))
  expect_identical(report$summary$device$output_device, "pdf")
  expect_error(check_forma(ggplus(fixed, fixed, nrow = 1, align = "panel"),
                           260, 140, details = TRUE), class = "ggforma_aspect_conflict")
  expect_warning(small <- check_forma(ggplus(p, p, nrow = 1, align = "panel"),
                                      52, 80, details = TRUE), "Small data panel")
  expect_identical(small$diagnostics$severity, "warning")
  expect_true(small$summary$success)
})

test_that("DPI changes are visible even on the same backend", {
  skip_if_not_installed("ragg")
  open_png <- function(res) {
    function(file, width, height) ragg::agg_png(file, width, height, units = "in", res = res)
  }
  p <- layout_scatter()
  plan <- align_forma(p, slot = c(100, 80), device = open_png(144))
  expect_warning(report <- check_forma(plan$plots[[1L]], 120, 90, device = open_png(300),
                                       details = TRUE), class = "ggforma_device_mismatch")
  expect_identical(report$diagnostics$type, "ggforma_device_mismatch")
  expect_equal(report$devices$measured_dpi, 144)
  expect_equal(report$devices$output_dpi, 300)
  expect_true(report$summary$success)
  expect_equal(report$summary$warnings, 1)
})

test_that("an incomplete detailed draw cannot replace a good file", {
  path <- tempfile(fileext = ".pdf")
  on.exit(unlink(path))
  p <- layout_scatter()
  save_forma(path, p, 140, 95)
  bytes <- readBin(path, "raw", file.size(path))
  figure <- ggplus(p, p, align = "panel", nrow = 1)
  original <- layout_report
  local_mocked_bindings(layout_report = function(session, success, filename = NULL) {
    if (success) stop("Simulated report failure")
    original(session, success, filename)
  })
  expect_error(save_forma(path, figure, 220, 105, details = TRUE, overwrite = TRUE),
               "Simulated report failure")
  expect_identical(readBin(path, "raw", file.size(path)), bytes)
})

test_that("a non-responsive panel records the solver limit and final residual", {
  edges <- c(left = 0, right = 60, bottom = 0, top = 40)
  measure <- function(i, size, capture) {
    list(edges = edges, device = "pdf", dpi = NA_real_, fixed_aspect = FALSE)
  }
  e <- tryCatch(alignment_fit_panel(1L, measure, c(110, 95), edges,
                                    edges + c(0, -1, 0, 0), 1:2, 0.1),
                ggforma_alignment_failed = identity)
  expect_identical(e$metrics$iterations, 12L)
  expect_equal(e$metrics$residual_mm, 1)
  expect_false(e$metrics$converged)
})

test_that("reports record the PDF fallback for an unmatched scratch backend", {
  skip_if_not(capabilities("cairo"))
  p <- layout_scatter()
  open_png <- function(file, width, height) {
    grDevices::png(file, width, height, units = "in", res = 144, type = "cairo")
  }
  report <- check_forma(ggplus(p, p, nrow = 1, align = "panel"), 240, 110,
                        device = open_png, details = TRUE)
  expect_true(all(report$devices$fallback))
  expect_true(all(report$devices$measured_on == "pdf"))
  expect_true(all(report$devices$output_device != "pdf"))
})

test_that("a managed grid keeps input IDs across language and display label changes", {
  p <- layout_scatter()
  inspect <- function(title) {
    named <- list(PHL = p + ggplot2::labs(title = title), CHN = p + ggplot2::labs(title = title))
    figure <- ggplus(named, nrow = 1, align = "panel")
    forma_layout(check_forma(figure, 250, 120, details = TRUE))
  }
  english <- inspect("Height")
  french <- inspect("Taille")
  expect_identical(english$input_name, c("PHL", "CHN"))
  fields <- c("graphic_id", "input_name", "source_index", "panel_id", "occurrence_id")
  expect_identical(english[fields], french[fields])
})
