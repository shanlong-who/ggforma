test_that("formula roles keep conditioning margins and highlight original responses", {
  p <- ggmosaic(Admit ~ Gender | Dept, data = UCBAdmissions)
  result <- ggplot2::layer_data(p)
  expect_identical(names(result$.mosaic_keys), c("Dept", "Gender", "Admit"))
  reference <- aperm(UCBAdmissions, c(3, 2, 1))
  expect_equal(result$observed, as.double(reference))
  fitted <- vapply(seq_len(dim(reference)[1]), function(i) {
    as.double(stats::chisq.test(reference[i, , ], correct = FALSE)$expected)
  }, numeric(4))
  expect_equal(result$expected, as.double(t(fitted)))
  expect_identical(as.character(result$.mosaic_category), as.character(result$.mosaic_keys$Admit))
  raw <- as.data.frame(UCBAdmissions)
  from_raw <- ggplot2::layer_data(ggmosaic(Admit ~ . | Dept, data = raw, weight = Freq))
  expect_equal(from_raw$observed, result$observed)
  expect_equal(from_raw$expected, result$expected)
  expect_equal(ggplot2::layer_data(ggmosaic(~ Dept + Gender, data = UCBAdmissions))$observed,
               as.double(marginSums(UCBAdmissions, c("Dept", "Gender"))))
  expect_equal(ggplot2::layer_data(ggmosaic(~ Dept + Gender, data = ftable(UCBAdmissions)))$observed,
               as.double(marginSums(UCBAdmissions, c("Dept", "Gender"))))
})

test_that("explicit numeric categories, filtering and missing-data handling are panel-local", {
  d <- data.frame(A = c(3, NA, 1, 3, 2), B = letters[c(1, 1, 2, 1, 2)], batch = 1:5)
  expect_error(ggmosaic(~ A + B, data = d), "missing")
  p <- ggmosaic(~ A + B, data = d, subset = batch <= 4, na.action = stats::na.omit)
  z <- ggplot2::layer_data(p)
  expect_equal(sum(z$observed), 3)
  expect_equal(z$observed[z$.mosaic_keys$A == "3" & z$.mosaic_keys$B == "a"], 2)
  expect_error(ggmosaic(~ A + B, data = d, subset = c(TRUE, FALSE)), "subset")
  expect_error(ggmosaic(~ A + B | A, data = d), "distinct")
  expect_error(ggmosaic(Admit ~ ., data = UCBAdmissions, condvars = "Admit"), "response")
  expect_error(ggmosaic(UCBAdmissions, condvars = "Dept", given = "Admit"), "different")
})

test_that("generating margins, supplied means and a permuted support stay aligned", {
  z <- ggplot2::layer_data(ggmosaic(HairEyeColor, expected = list(c(1,2),3)))
  exp <- stats::loglin(HairEyeColor, list(c(1,2),3), fit = TRUE, print = FALSE)$fit
  expect_equal(z$expected, as.double(exp), tolerance = 1e-7)
  p <- ggmosaic(Sex ~ Eye + Hair, data = HairEyeColor, expected = exp, type = "expected")
  y <- ggplot2::layer_data(p)
  expect_equal(y$expected, as.double(aperm(exp, c(2,1,3))))
  expect_equal(y$observed, as.double(aperm(HairEyeColor, c(2,1,3))))
  expect_equal(ggplot2::layer_data(ggmosaic(HairEyeColor, expected = ~ Hair * Eye + Sex))$expected,
               z$expected)
})

test_that("double-decker widths encode group sizes and heights encode survival", {
  p <- ggmosaic(Survived ~ ., data = Titanic, view = "doubledecker", gap = 0,
                highlighting_fill = c(No = "grey85", Yes = "steelblue"))
  z <- ggplot2::layer_data(p)
  idx <- with(z$.mosaic_keys, Class == "1st" & Sex == "Female" & Age == "Adult")
  counts <- as.double(Titanic["1st", "Female", "Adult", ])
  expect_equal(z$xmax[idx] - z$xmin[idx], rep(sum(counts) / sum(Titanic), 2))
  expect_equal(z$ymax[idx] - z$ymin[idx], counts / sum(counts))
  expect_equal(z$fill[idx], c("grey85","steelblue"))
  expect_true(inherits(p + ggplot2::labs(title = "Titanic"), "ggplot"))
  inward <- ggplot2::layer_data(ggmosaic(Titanic, highlighting = "Survived",
                  highlighting_direction = "left", highlighting_fill = grDevices::gray.colors))
  expect_true(inward$label_x[idx][1] > inward$label_x[idx][2])
})

test_that("custom tile grobs receive observed zeros with positive expected area", {
  tab <- as.table(matrix(c(0, 2, 3, 6), 2, dimnames = list(A = letters[1:2], B = LETTERS[1:2])))
  seen <- list()
  panel <- function(cell) {
    seen[[length(seen) + 1L]] <<- cell$.mosaic_keys
    grid::circleGrob(r = .1)
  }
  ggplot2::ggplotGrob(ggmosaic(tab, type = "expected", labeling = "none", panel = panel))
  expect_length(seen, 4L)
  seen <- list()
  ggplot2::ggplotGrob(ggmosaic(tab, labeling = "none", panel = panel))
  expect_length(seen, 3L)
  expect_error(ggplot2::ggplotGrob(ggmosaic(tab, panel = function(cell) 42)), "grob or NULL")
})

test_that("Freeman-Tukey matches vcd's public tile callback keyed by table indices", {
  skip_if_not_installed("vcd")
  tab <- marginSums(HairEyeColor, c("Hair", "Eye"))
  ref <- NULL
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  vcd::mosaic(tab, shade = TRUE, residuals_type = "FT",
    panel = function(residuals, observed, expected, index, gp, name) ref <<- residuals)
  actual <- ggplot2::layer_data(ggmosaic(tab, shade = "residual", residual = "FT"))
  expect_equal(actual$residual, as.double(ref))
  expect_equal(actual$FT, actual$residual)
})

test_that("structable inputs recover the underlying table by named dimensions", {
  skip_if_not_installed("vcd")
  st <- vcd::structable(~ Class + Age + Survived, data = Titanic)
  p <- ggmosaic(~ Class + Age + Survived, data = st)
  expect_equal(ggplot2::layer_data(p)$observed,
               as.double(marginSums(Titanic, c("Class", "Age", "Survived"))))
})
