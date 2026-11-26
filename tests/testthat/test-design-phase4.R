test_that("publication settings retain explicit user controls", {
  sizes <- c(report = 12, journal = 10, editorial = 13, presentation = 18, dashboard = 10)
  for (name in names(sizes)) {
    theme <- theme_forma(preset = name)
    expect_equal(ggplot2::calc_element("text", theme)$size, unname(sizes[name]))
    expect_gt(ggplot2::calc_element("plot.title", theme)$size,
              ggplot2::calc_element("plot.caption", theme)$size)
    expect_equal(ggplot2::calc_element("text", theme_forma(15, preset = name))$size, 15)
  }
  expect_identical(theme_forma(), theme_forma(preset = "report"))
  compact <- theme_forma(preset = "dashboard")
  expect_true(inherits(ggplot2::calc_element("strip.background", compact), "element_rect"))
  overridden <- theme_forma(preset = "dashboard", grid = "none", panel = "open")
  expect_true(inherits(ggplot2::calc_element("panel.grid.major.y", overridden), "element_blank"))
  expect_true(inherits(ggplot2::calc_element("strip.background", overridden), "element_blank"))
  expect_lt(as.numeric(compact$panel.spacing), as.numeric(theme_forma()$panel.spacing))
  dark <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() +
    theme_forma(mode = "dark", preset = "presentation")
  ink <- grDevices::col2rgb(ggplot2::get_layer_data(dark)$colour[1])
  bg <- grDevices::col2rgb(ggplot2::calc_element("panel.background", dark$theme)$fill)
  expect_gt(min(ink - bg), 150)
})

test_that("light, dark and greyscale palettes preserve limits, signs and missing values", {
  original <- unname(grDevices::palette.colors(palette = "Okabe-Ito"))
  expect_identical(forma_palette(length(original)), original)
  expect_identical(forma_palette(7, "sequential"), grDevices::hcl.colors(7, "Viridis"))
  expect_identical(forma_palette(7, "diverging"), grDevices::hcl.colors(7, "Blue-Red 3"))
  for (mode in c("light", "dark")) {
    grey <- forma_palette(5, medium = "greyscale", mode = mode)
    rgb <- grDevices::col2rgb(grey)
    expect_equal(length(unique(grey)), 5L)
    expect_equal(unname(rgb[1, ]), unname(rgb[3, ]))
    # All selected neutral shades are above the linear branch of sRGB.
    luminance <- ((rgb[1, ] / 255 + 0.055) / 1.055)^2.4
    backdrop <- if (mode == "dark") ((31 / 255 + 0.055) / 1.055)^2.4 else 1
    contrast <- (pmax(luminance, backdrop) + 0.05) / (pmin(luminance, backdrop) + 0.05)
    expect_gte(min(contrast), 3)
    expect_error(forma_palette(6, medium = "greyscale", mode = mode), "maximum 5")
    for (medium in c("colour", "greyscale")) {
      for (type in c("sequential", "diverging")) {
        scale <- scale_fill_forma(type, medium = medium, mode = mode, limits = c(-3, 5),
                                  midpoint = 1, na.value = "#BDBDBD")
        palette <- forma_palette(if (type == "diverging") 3L else 64L, type,
                                 medium = medium, mode = mode)
        endpoints <- grDevices::col2rgb(scale$map(c(-3, 5)))
        expect_equal(endpoints, grDevices::col2rgb(palette[c(1, length(palette))]))
        if (type == "diverging") {
          expect_equal(grDevices::col2rgb(scale$map(1)), grDevices::col2rgb(palette[2]))
        }
        expect_identical(scale$map(c(NA_real_, -4, 6)), rep("#BDBDBD", 3))
        expect_identical(forma_palette(5, type, TRUE, mode, medium),
                         rev(forma_palette(5, type, FALSE, mode, medium)))
      }
    }
  }
  expect_error(scale_fill_forma("diverging", midpoint = Inf), "midpoint")
})

test_that("trained category keys determine design colours throughout translation", {
  keys <- c("A", "B", "C")
  dat <- data.frame(key = factor(c("B", "C", "A"), levels = rev(keys)), n = 1:3)
  local <- data.frame(variable = "key", id = keys, lang = "fr", label = rep("Groupe", 3))
  plot <- ggplot2::ggplot(dat, ggplot2::aes(key, n, fill = key)) + ggplot2::geom_col() +
    scale_fill_forma(limits = keys, medium = "greyscale", na.value = "grey60")
  expect_identical(ggplot2::get_layer_data(plot)$fill, forma_palette(3, medium = "greyscale")[c(2, 3, 1)])
  expect_identical(ggplot2::get_layer_data(plot + locale_forma("fr", local))$fill,
                   ggplot2::get_layer_data(plot)$fill)
  ring <- ggpie(dat, "key", "n", palette = stats::setNames(forma_palette(3, medium = "greyscale"), keys))
  translated <- ring + locale_forma("fr", local)
  labels <- ggplot2::get_layer_data(translated, 1)
  expect_setequal(as.character(labels$slice), keys)
  expect_identical(unique(labels$category_label), "Groupe")
  fields <- c("slice", "count", "prop", "start", "end", "fill")
  expect_identical(labels[fields], ggplot2::get_layer_data(ring, 1)[fields])
  scale <- scale_colour_forma(limits = keys, na.value = "grey60")
  expect_equal(scale$map(c("C", NA, "unknown", "A")), c(forma_palette(3)[3], "grey60",
                                                       "grey60", forma_palette(3)[1]))
})
