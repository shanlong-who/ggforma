# Independent reference calculations used only by tests and the review report.

mosaic_vcd_reference <- function(counts) {
  captured <- new.env(parent = emptyenv())
  inspect_panel <- function(residuals, observed, expected, index, gp, name) {
    if (is.null(captured$expected)) {
      captured$observed <- observed
      captured$expected <- expected
      captured$residual <- residuals
    }
  }
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  vcd::mosaic(counts, expected = as.list(seq_along(dim(counts))),
              shade = TRUE, legend = FALSE, panel = inspect_panel)
  stopifnot(identical(dimnames(captured$observed), dimnames(counts)),
            all(captured$observed == counts))
  as.list(captured)
}

mosaic_reference_tables <- function() {
  list(HairEye = marginSums(datasets::HairEyeColor, 1:2),
       HairEyeColor = datasets::HairEyeColor,
       UCBAdmissions = datasets::UCBAdmissions,
       Titanic = datasets::Titanic,
       Arthritis = stats::xtabs(~ Treatment + Improved + Sex, data = vcd::Arthritis))
}

mosaic_compare_references <- function(counts, name) {
  cells <- mosaic_layout(counts)$cells
  ref <- mosaic_vcd_reference(counts)
  fit <- stats::loglin(counts, margin = as.list(seq_along(dim(counts))),
                       fit = TRUE, eps = 1e-10, print = FALSE)$fit
  chi_expected <- chi_residual <- NA_real_
  if (length(dim(counts)) == 2L) {
    chi <- stats::chisq.test(counts, correct = FALSE)
    chi_expected <- max(abs(cells$expected - as.vector(chi$expected)))
    chi_residual <- max(abs(cells$residual - as.vector(chi$residuals)))
  }
  area <- (cells$xmax - cells$xmin) * (cells$ymax - cells$ymin)
  data.frame(dataset = name, dimensions = length(dim(counts)), cells = length(counts),
             total = sum(counts), max_area_error = max(abs(area - cells$proportion)),
             max_loglin_expected_error = max(abs(cells$expected - as.vector(fit))),
             max_vcd_expected_error = max(abs(cells$expected - as.vector(ref$expected))),
             max_vcd_residual_error = max(abs(cells$residual - as.vector(ref$residual))),
             max_chisq_expected_error = chi_expected, max_chisq_residual_error = chi_residual)
}

area_of <- function(d) (d$xmax - d$xmin) * (d$ymax - d$ymin)

test_that("frequency, area and statistics agree across published tables", {
  tables <- mosaic_reference_tables()
  for (nm in names(tables)) {
    tab <- tables[[nm]]
    ref <- mosaic_compare_references(tab, nm)
    errors <- unlist(ref[startsWith(names(ref), "max_")])
    expect_true(all(errors[!is.na(errors)] < 1e-9), info = nm)
    cells <- mosaic_layout(tab)$cells
    expect_equal(cells$observed, as.vector(tab))
    expect_equal(sum(area_of(cells)), 1)
    expect_identical(cells[names(dimnames(tab))],
                     as.data.frame(tab, stringsAsFactors = TRUE)[names(dimnames(tab))])
  }
})

test_that("siblings stay inside each parent and interiors never overlap", {
  for (gap in list(0, c(0.07, 0.04, 0, 0.1))) {
    layout <- mosaic_layout(Titanic, gap = gap, direction = c("y", "x", "x", "y"),
                            sort = c("decreasing", "level", "level", "decreasing"))
    n <- layout$nodes
    expect_true(all(n$xmin >= -1e-14 & n$xmax <= 1 + 1e-14 &
                    n$ymin >= -1e-14 & n$ymax <= 1 + 1e-14))
    expect_true(all(n$xmax >= n$xmin & n$ymax >= n$ymin))
    expect_equal(n$label_x, (n$xmin + n$xmax) / 2)
    expect_equal(n$label_y, (n$ymin + n$ymax) / 2)
    for (id in unique(n$parent[n$parent > 0])) {
      parent <- n[n$node == id, ]
      child <- n[n$parent == id, ]
      expect_true(all(child$xmin >= parent$xmin - 1e-14 & child$xmax <= parent$xmax + 1e-14 &
                      child$ymin >= parent$ymin - 1e-14 & child$ymax <= parent$ymax + 1e-14))
      expect_equal(sum(child$observed), parent$observed)
      if (parent$observed > 0) {
        expect_equal(child$conditional_proportion, child$observed / parent$observed)
      } else {
        expect_true(all(is.na(child$conditional_proportion)))
      }
      positive <- which(child$observed > 0)
      if (length(positive) < 2L) next
      for (pair in utils::combn(positive, 2L, simplify = FALSE)) {
        a <- child[pair[1L], ]
        b <- child[pair[2L], ]
        dx <- min(a$xmax, b$xmax) - max(a$xmin, b$xmin)
        dy <- min(a$ymax, b$ymax) - max(a$ymin, b$ymin)
        expect_true(dx < 1e-13 || dy < 1e-13)
      }
    }
    expect_equal(area_of(layout$cells)[layout$cells$observed == 0],
                 rep(0, sum(layout$cells$observed == 0)))
  }
})

test_that("axis, gap budget and conditional ordering have explicit geometry", {
  tab <- matrix(c(3, 2, 1, 4), 2L, dimnames = list(A = c("a", "b"), B = c("c", "d")))
  x <- mosaic_layout(tab, gap = c(0.1, 0.2), sort = c("level", "decreasing"))
  expect_equal(x$nodes$xmax[1:2], c(0.36, 1))
  expect_equal(x$nodes$xmin[1:2], c(0, 0.46))
  expect_equal(x$cells$ymin, c(0, 0.2 + 0.8 * 4 / 6, 0.8, 0))
  expect_equal(area_of(x$cells), x$cells$proportion * 0.9 * 0.8)
  y <- mosaic_layout(tab, direction = c("y", "x"), gap = c(0.1, 0.2),
                     sort = c("level", "decreasing"))
  expect_equal(y$cells$ymin, x$cells$xmin)
  expect_equal(y$cells$xmin, x$cells$ymin)
  # One parent has a single positive child and spends no gap budget.
  tab[1, 2] <- 0
  z <- mosaic_layout(tab, gap = c(0.1, 0.2))
  expect_equal(area_of(z$cells)[1], z$cells$proportion[1] * 0.9)
  expect_equal(area_of(z$cells)[2], z$cells$proportion[2] * 0.9 * 0.8)
})

test_that("empty, singleton and higher-dimensional levels keep their identity", {
  tab <- array(seq_len(16), c(2, 1, 2, 2, 1, 2))
  a <- mosaic_layout(tab)
  expect_equal(a$variables, paste0("Dim", seq_len(6)))
  expect_equal(area_of(a$cells), a$cells$proportion)
  d <- data.frame(A = factor(c("b", "a", "b"), levels = c("c", "b", "a")),
                  B = c("x", "x", "y"), w = c(3, 2, 1))
  b <- mosaic_counts(d, c("A", "B"), "w")
  expect_identical(dimnames(b), list(A = c("c", "b", "a"), B = c("x", "y")))
  cells <- mosaic_layout(b)$cells
  empty <- cells$A == "c"
  expect_true(all(is.na(cells$residual[empty]) & cells$expected[empty] == 0))
  expect_true(all(is.na(cells$conditional_proportion[empty])))
  sampling_zero <- cells$A == "a" & cells$B == "y"
  expect_lt(cells$residual[sampling_zero], 0)
  expect_equal(cells$conditional_proportion[sampling_zero], 0)
  freq <- mosaic_counts(d[rep(seq_len(nrow(d)), d$w), ], c("A", "B"))
  expect_identical(freq, b)
  expect_identical(mosaic_counts(structure(d, class = c("tbl_df", "tbl", "data.frame")),
                                 c("A", "B"), "w"), b)
})

test_that("custom fits are keyed and structural zeros are explicit", {
  tab <- matrix(c(0, 35, 45, 20), 2, dimnames = list(A = c("b", "a"), B = c("x", "y")))
  expected <- matrix(c(0, 30, 45, 25), 2, dimnames = dimnames(tab))
  structural <- tab == 0
  cells <- mosaic_layout(tab, model = "custom", expected = expected, structural = structural)$cells
  expect_equal(cells$residual, c(NA, 5/sqrt(30), 0, -1))
  expect_true(cells$structural[1])
  expect_error(mosaic_layout(tab, structural = structural), "custom")
  expect_error(mosaic_layout(tab, model = "custom", expected = expected[2:1, ]), "level order")
  expect_error(mosaic_layout(tab, model = "custom", expected = expected + 1), "totals")
  bad <- expected
  bad[1:2] <- c(30, 0)
  expect_error(mosaic_layout(tab, model = "custom", expected = bad), "positive observation")
  expect_error(mosaic_layout(tab, model = "custom", expected = bad, structural = structural),
               "structural zero")
  expect_error(mosaic_layout(tab + 1, structural = structural), "cannot contain")
})

test_that("statistical and resource guardrails fail with actionable messages", {
  bad <- matrix(c(1, 2, 0, 4), 2)
  for (v in c(NA_real_, NaN, Inf, -Inf, -2)) {
    bad[1] <- v
    expect_error(mosaic_layout(bad), "finite, non-negative")
  }
  expect_error(mosaic_layout(matrix(0, 2, 2)), "positive")
  expect_error(mosaic_layout(Titanic, gap = c(0, 2)), "gap")
  expect_error(mosaic_layout(Titanic, direction = c("x", "y")), "per dimension")
  expect_error(mosaic_layout(Titanic, max_cells = 12), "budget")
  d <- data.frame(A = c("x", "y"), B = c("x", "y"), w = c(0.5, 2))
  expect_error(mosaic_counts(d, c("A", "B"), "w"), "integer counts")
  survey <- mosaic_counts(d, c("A", "B"), "w", weight_type = "survey")
  expect_error(mosaic_layout(survey), "Survey weights")
  expect_error(mosaic_layout(survey, weight_type = "frequency"), "conflicts")
  z <- mosaic_layout(survey, model = "none")
  expect_equal(sum(area_of(z$cells)), 1)
  expect_true(all(is.na(z$cells$residual)))
  expect_error(ggmosaic(survey, model = "none", weight_type = "survey", shade = "pearson"),
               "requires a frequency model")
  d$A[1] <- NA
  expect_error(mosaic_counts(d, c("A", "B")), "missing categories")
  expect_error(mosaic_counts(d[0, ], c("A", "B")), "positive")
})

test_that("edge cases retain the Phase 0 precision and table alignment guarantees", {
  tab <- matrix(c(0, 2, 1, 5), 2)
  fitted <- mosaic_layout(tab, model = "custom", expected = tab, structural = tab == 0)
  expect_equal(fitted$cells$expected, as.vector(tab))
  expect_true(fitted$cells$structural[1])
  dimnames(tab) <- list(.band = c("a", "b"), B = c("c", "d"))
  plotted <- ggmosaic(tab, shade = "bands", label = function(d) d[[".band"]])
  expect_equal(ggplot2::layer_data(plotted)$.mosaic_label, c("a", "b", "a", "b"))
  d <- data.frame(A = c("a", "b"), B = c("c", "d"))
  d$nested <- matrix(1:4, 2, 2)
  expect_error(mosaic_counts(d, c("A", "B"), "nested"), "one-dimensional")
  expect_error(mosaic_counts(d, c("A", "nested")), "one-dimensional")
  huge <- array(c(1e300, 1, 1, 1), c(2, 2))
  expect_error(mosaic_layout(huge, model = "none", weight_type = "survey", direction = "x"),
               "too small to resolve")
  expect_error(mosaic_layout(array(1, rep(1L, 10)), max_cells = 1), "budget")
})
