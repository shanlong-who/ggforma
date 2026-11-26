test_that("triangles aggregate or retain the full support for their distinct hypotheses", {
  p <- ggmosaic_pairs(Titanic, upper = "pairwise", lower = "conditional", gap = 0)
  d <- p$data
  marginal <- d[d$matrix_row == "Class" & d$matrix_col == "Sex", ]
  conditional <- d[d$matrix_row == "Sex" & d$matrix_col == "Class", ]
  expected <- as.vector(stats::chisq.test(marginSums(Titanic, c("Sex", "Class")))$expected)
  expect_equal(marginal$observed, as.vector(marginSums(Titanic, c("Sex", "Class"))))
  expect_equal(marginal$expected, expected)
  expect_true(all(is.na(marginal$.mosaic_keys$Age)))
  expect_equal(nrow(conditional), length(Titanic))
  ref <- mosaic_layout(aperm(Titanic, c(3, 4, 1, 2)), model = "conditional", given = c("Age", "Survived"))
  expect_equal(conditional$expected, ref$cells$expected)
  expect_identical(conditional$.mosaic_keys$Age, as.character(ref$cells$Age))
  expect_equal(with(d, (xmax - xmin) * (ymax - ymin)), d$proportion)
  bars <- p@layers[[2L]]$data
  expect_equal(bars$observed[bars$matrix_row == "Age"], as.vector(marginSums(Titanic, "Age")))
  expect_equal(as.numeric(tapply(bars$proportion, bars$matrix_row, sum)), rep(1, 4))
  expect_equal(length(unique(ggplot2::ggplot_build(p)$layout$layout$PANEL)), 16)
})

test_that("joint pair model keeps both generating margins and the proper leverage", {
  tab <- HairEyeColor
  p <- ggmosaic_pairs(tab, upper = "joint", lower = "none", residual = "standardized", type = "expected", gap = 0)
  d <- p$data[p$data$matrix_row == "Hair" & p$data$matrix_col == "Eye", ]
  reordered <- aperm(tab, c(2, 1, 3))
  input <- as.data.frame(reordered)
  glm <- stats::glm(Freq ~ Eye * Hair + Sex, data = input, family = stats::poisson(),
                    control = stats::glm.control(epsilon = 1e-14))
  expect_equal(d$expected, unname(stats::fitted(glm)), tolerance = 2e-8)
  expect_equal(d$leverage, unname(stats::hatvalues(glm)), tolerance = 2e-8)
  expect_equal(d$residual, unname(stats::rstandard(glm, type = "pearson")), tolerance = 2e-8)
  expect_equal(with(d, (xmax - xmin) * (ymax - ymin)), d$expected / sum(tab))
  expect_equal(nrow(d), length(tab))
  expect_error(ggmosaic_pairs(marginSums(tab, 1:2), upper = "joint"), "complementary dimension")
  expect_error(ggmosaic_pairs(tab, upper = "none", lower = "none"), "at least one triangle")
  expect_error(ggmosaic_pairs(Titanic, upper = "total", max_cells = 100), "combined")
  expect_error(ggmosaic_pairs(array(1, rep(1L, 100)), max_cells = 100L), "combined")
  expect_error(ggmosaic_pairs(tab, gap = grid::unit(1, "mm")), "relative gaps")
})

test_that("all four off-diagonal models reproduce vcd public panel inputs and fit", {
  skip_if_not_installed("vcd")
  labels <- list(A = c("a", "b"), B = c("m", "n", "o"), C = c("1", "2"), D = c("x", "y"))
  tab <- as.table(array((seq_len(24) * 23L) %% 37L + 4L, lengths(labels), dimnames = labels))
  for (hypothesis in c("pairwise", "total", "conditional", "joint")) {
    captured <- NULL
    callback <- function(x, expected, ...) {
      captured <<- list(x = x, margins = expected)
      grid::nullGrob()
    }
    vcd::pairs_strucplot(panel = callback, type = hypothesis)(tab, 1L, 2L)
    ref <- captured$x
    margins <- captured$margins
    vars <- names(dimnames(ref))
    pair <- if (hypothesis == "conditional") utils::tail(vars, 2) else vars[1:2]
    fitted <- if (is.null(margins)) stats::chisq.test(ref)$expected else {
      stats::loglin(ref, margins, fit = TRUE, print = FALSE)$fit
    }
    p <- ggmosaic_pairs(tab, upper = hypothesis)
    d <- p$data[p$data$matrix_col == pair[1] & p$data$matrix_row == pair[2], ]
    expect_equal(d$observed, as.vector(ref))
    expect_equal(d$expected, as.vector(fitted), tolerance = 1e-7)
    for (name in vars) {
      raw <- as.data.frame(as.table(ref), stringsAsFactors = FALSE)
      expect_identical(d$.mosaic_keys[[name]], as.character(raw[[name]]))
    }
  }
})

test_that("the matrix retains original facet and level IDs after translation or data conversion", {
  raw <- as.data.frame(HairEyeColor)
  p <- ggmosaic_pairs(raw, vars = c(Hair, Eye, Sex), weight = Freq, lower = "total")
  t <- ggmosaic_pairs(HairEyeColor, lower = "total")
  expect_equal(p$data, t$data)
  ids <- c("Hair", "Eye", "Sex")
  dictionary <- data.frame(id = c(ids, "Black", "Brown"), lang = "fr",
                           context = c(rep("variable", 3), "Hair", "Hair"),
                           label = c("Variable", "Variable", "Sexe", "Brun", "Brun"))
  dict <- forma_dictionary(dictionary)
  translated <- p + locale_forma("fr", dictionary = dict) + ggplot2::labs(title = "A")
  expect_identical(translated$data, p$data)
  b <- ggplot2::ggplot_build(translated)
  expect_identical(ggplot2::layer_data(p)$fill, b$data[[1]]$fill)
  expect_length(unique(b$layout$layout$PANEL), 9)
  labels <- translated@layers[[3]]$data
  hair <- labels[labels$matrix_row == "Hair", ]
  expect_identical(hair$label[1:2], c("Brun", "Brun"))
  expect_identical(hair$level[1:2], c("Black", "Brown"))
  names <- ggmosaic_pairs(HairEyeColor, diagonal = "names", lang = "fr", dictionary = dict)
  expect_identical(names@layers[[2L]]$data$label, c("Variable", "Variable", "Sexe"))
  reset <- translated + locale_forma("en")
  expect_identical(reset@labels$title, "A")
  expect_equal(ggplot2::layer_data(reset)$fill, ggplot2::layer_data(t)$fill)
})

test_that("matrix widgets identify every off-diagonal model and its original source cell", {
  skip_if_not_installed("plotly")
  dictionary <- forma_dictionary(data.frame(
    id = c("model", "observed", "expected", "pearson_residual", "pairwise", "conditional",
           "Hair", "Black", "Brown"),
    lang = "fr", context = c(rep("stat", 4), rep("mosaic.model", 2), "variable", "Hair", "Hair"),
    label = c("Modele", "Observe", "Attendu", "Residu", "Paire", "Conditionnel",
              "Cheveux", "Brun", "Brun")))
  base <- ggmosaic_pairs(HairEyeColor, upper = "pairwise", lower = "conditional")
  extra <- ggplot2::geom_point(data = data.frame(matrix_row = "Hair", matrix_col = "Hair"),
                               x = .5, y = .9, inherit.aes = FALSE)
  p <- base + extra + locale_forma("fr", dictionary = dictionary)
  expect_identical(p@data, base@data)
  expect_true(any(vapply(p@layers, identical, logical(1), y = extra)))
  # Both strip directions remain measurable by the widget adapter. Static
  # strips in every facet position retain ggforma's shaping on locale changes.
  switch_locale <- p + locale_forma("ar")
  sides <- c("strip.text.x.top", "strip.text.x.bottom", "strip.text.y.left", "strip.text.y.right")
  for (side in sides) {
    strip <- ggplot2::calc_element(side, switch_locale@theme)
    expect_true(S7::S7_inherits(strip, type_element))
    expect_identical(strip$forma_options$lang, "ar")
  }
  expect_no_warning(widget <- plotly::ggplotly(p, width = 850, height = 700))
  all_text <- unlist(lapply(widget$x$data, function(t) as.character(t$text)), use.names = FALSE)
  tips <- all_text[startsWith(all_text, "Modele: ")]
  ids <- p$data$.mosaic_keys
  visible <- with(p$data, xmax > xmin & ymax > ymin)
  expect_length(tips, sum(visible))
  expect_true(all(grepl("<br>Observe: ", tips, fixed = TRUE) &
                  grepl("<br>Attendu: ", tips, fixed = TRUE) &
                  grepl("<br>Residu: ", tips, fixed = TRUE)))
  at <- which(p$data$matrix_row == "Hair" & p$data$matrix_col == "Eye" &
                ids$Hair == "Black" & ids$Eye == "Brown")
  row <- p$data[at, ]
  reference <- paste0("Modele: Paire [pairwise]<br>Cheveux [Hair]: Brun [Black]<br>Eye: Brown",
                      "<br>Observe: ", forma_format(row$observed, "number", "fr"),
                      "<br>Attendu: ", forma_format(row$expected, "number", "fr"),
                      "<br>Residu: ", forma_format(row$residual, "number", "fr"))
  expect_true(any(startsWith(tips, reference)))
  expect_true(any(grepl("Brun [Brown]", tips, fixed = TRUE)))
  expect_true(any(startsWith(tips, "Modele: Conditionnel [conditional]")))
})
