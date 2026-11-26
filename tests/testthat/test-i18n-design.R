test_that("dictionary keys, fallback per tag and duplicate translations stay independent", {
  d <- data.frame(variable = "a", id = c("N", "S", "N"),
                  lang = c("zh", "zh", "zh-Hans"), label = c("same", "same", "specific"))
  expect_identical(forma_labels(c("S", "N", "U"), "a", "zh-Hans-CN", d),
                   c("same", "specific", "U"))
  expect_identical(forma_labels(c("N", "S"), "a", "zh-Hant", d), c("same", "same"))
  expect_identical(forma_labels(c("N","S"), "a", NULL, d), c("N","S"))
  expect_error(forma_labels("S","a","zh", rbind(d, d[1, ])), "Duplicate")
  expect_error(forma_labels("N","a","",d), "language tag")
  expect_identical(forma_labels(factor(c("b","a")), "a"), c("b","a"))
  expect_identical(forma_labels("count", "stat", "ja", d), "count")
})

test_that("numeric profiles and ICU dates use local formatting only", {
  before <- Sys.getlocale()
  expect_identical(forma_format(c(0.125, NA), "percent","en"), c("12.5%", NA_character_))
  expect_identical(forma_format(0.125, "percent", "ar", 1), "\u0661\u0662\u066b\u0665\u066a")
  expect_identical(forma_format(0.125, "percent", "ar-u-nu-latn"), "12.5%")
  expect_identical(forma_format(1234567, lang = "hi"), "12,34,567")
  expect_identical(forma_format(-12345.2, lang = "fr", digits = 2), "-12\u202f345,20")
  expect_identical(forma_format(as.Date("2026-11-26"), "date", "en", date_format = "yyyy-MM-dd"), "2026-11-26")
  expect_error(forma_format(1, digits = -1), "digits")
  expect_error(forma_format(Inf), "finite")
  expect_identical(before, Sys.getlocale())
})

test_that("font diagnostics report actual shaped glyphs and unavailable families", {
  resolved <- font_check("A1", "sans")
  expect_true(all(resolved$family_available))
  expect_true(all(!resolved$missing & resolved$glyph > 0))
  expect_true(all(file.exists(resolved$path)))
  expect_warning(failed <- font_check("A", "ggforma-unavailable-face-1742"), "local font")
  expect_false(any(failed$family_available))
})

test_that("palette capacity, scale replacement and theme options are explicit", {
  expect_identical(forma_palette(3, reverse = TRUE), rev(forma_palette(3)))
  expect_error(forma_palette(20), "categories")
  expect_length(forma_palette(20, "sequential"), 20)
  expect_error(theme_forma(-1), "base_size")
  p <- ggplot2::ggplot(iris, ggplot2::aes(Sepal.Width, Petal.Width, colour = Species)) +
    ggplot2::geom_point() + theme_forma(panel = "framed", mode = "dark", grid = "y") +
    scale_colour_forma()
  expect_equal(length(unique(ggplot2::layer_data(p)$colour)), 3L)
  gradient <- scale_fill_forma("diverging")
  gradient$train(c(-2, 2))
  expect_length(unique(gradient$map(c(-2, 0, 2))), 3L)
})
