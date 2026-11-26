test_that("input interfaces resolve the same cells and protect variable identities", {
  df <- as.data.frame(Titanic)
  dims <- names(dimnames(Titanic))
  wt <- "Freq"
  objs <- list(ggmosaic(Titanic), ggmosaic(df, vars = c(Class, Sex, Age, Survived), weight = Freq),
               ggmosaic(~ Class + Sex + Age + Survived, data = df, weight = "Freq"),
               ggmosaic(data = df, vars = all_of(dims), weight = all_of(wt)))
  cells <- lapply(objs, ggplot2::layer_data)
  for (obj in cells[-1]) {
    expect_equal(obj$.mosaic_keys, cells[[1L]]$.mosaic_keys)
    expect_equal(obj$observed, cells[[1L]]$observed)
    expect_equal(obj$residual, cells[[1L]]$residual)
  }
  raw <- as.data.frame(df[rep(seq_len(nrow(df)), df$Freq), seq_len(4)])
  observed <- ggplot2::layer_data(ggmosaic(raw, vars = all_of(dims)))$observed
  expect_equal(observed, cells[[1L]]$observed)
  expect_error(ggmosaic(~ Class * Sex, data = df), "one-sided")
  expect_error(ggmosaic(Titanic, weight = Freq), "supplies all")
  expect_error(ggmosaic(df, vars = c(Class, Class)), "distinct")
  tab <- matrix(c(1, 2, 3, 4), 2, dimnames = list(observed = c("b", "a"), xmin = c("c", "d")))
  layout <- mosaic_layout(tab)
  expect_identical(names(layout$key_names), c("observed", "xmin"))
  expect_false(anyDuplicated(names(layout$cells)) > 0L)
  expect_equal(as.character(layout$cells[[layout$key_names[["observed"]]]]), c("b", "a", "b", "a"))
  expect_identical(names(ggplot2::layer_data(ggmosaic(tab))$.mosaic_keys), c("observed", "xmin"))
})

test_that("native and constructor facets each compute their own model, labels and geometry", {
  df <- as.data.frame(Titanic)
  args <- c("observed", "expected", "residual", "xmin", "xmax", "ymin", "ymax")
  explicit <- ggmosaic(~ Class + Sex + Age, data = df, weight = Freq, facet = Survived)
  native <- ggmosaic(df, vars = c(Class, Sex, Age), weight = Freq) + ggplot2::facet_grid(~ Survived)
  out <- ggplot2::layer_data(native)
  expect_equal(out[args], ggplot2::layer_data(explicit)[args])
  totals <- tapply(out$observed, out$PANEL, sum)
  expect_equal(as.numeric(totals), c(1490, 711))
  for (i in seq_along(totals)) {
    per <- mosaic_layout(Titanic[, , , i])
    expect_equal(out[out$PANEL == i, args], per$cells[args], ignore_attr = TRUE)
  }
  custom <- ggmosaic(df, vars = c(Class, Sex), weight = Freq, facet = Survived,
                     model = "custom", expected = function(n) n)
  fitted <- ggplot2::layer_data(custom)
  expect_equal(fitted$expected, fitted$observed)
  expect_true(all(fitted$residual[fitted$expected > 0] == 0))
  df$Freq[df$Survived == "Yes"] <- 0
  invalid <- ggmosaic(df, vars = c(Class, Age), weight = Freq) + ggplot2::facet_wrap(~ Survived)
  expect_error(ggplot2::layer_data(invalid), "Mosaic panel 2.*positive")
})

test_that("duplicate display labels preserve stable fills and original statistical values", {
  d <- data.frame(region = c("a", "b", "a", "b"), type = c("x", "x", "y", "y"), n = c(3, 2, 1, 4))
  dict <- data.frame(variable = "type", id = c("x", "y"), lang = "fr", label = "identique")
  base <- ggmosaic(d, vars = c(region, type), weight = n, category = "type", shade = "category",
                   label = "{level} {percent}")
  translated <- ggmosaic(d, vars = c(region, type), weight = n, category = "type", shade = "category",
                         label = "{level} {percent}", lang = "fr", dictionary = dict)
  a <- ggplot2::layer_data(base)
  b <- ggplot2::layer_data(translated)
  expect_equal(a[c("observed", "expected", "residual", "xmin", "xmax", "fill", "group")],
               b[c("observed", "expected", "residual", "xmin", "xmax", "fill", "group")])
  expect_equal(unique(as.character(b$.mosaic_category)), c("x", "y"))
  expect_equal(length(unique(b$fill)), 2L)
  expect_true(all(startsWith(b$.mosaic_label, "identique ")))
  guide <- ggplot2::ggplot_build(translated)$plot$scales$get_scales("fill")
  expect_equal(as.character(guide$get_labels()), rep("identique", 2))
  relabelled <- translated + ggplot2::labs(fill = "Transport")
  expect_equal(ggplot2::get_labs(relabelled)$fill, "Transport")
  expect_equal(as.integer(mosaic_residual_bands(c(-4, -2, -1, 0, 1, 2, 4, NA))),
               c(1, 2, 3, 3, 3, 4, 5, NA))
  expect_error(ggmosaic(Titanic, shade = "bands", cuts = c(4, 4)), "increasing")
  expect_error(ggmosaic(Titanic, hierarchy = 4), "internal")
  z <- matrix(c(0, 4, 2, 1), 2)
  obs <- ggplot2::layer_data(ggmosaic(z, model = "custom", expected = z, structural = z == 0,
                                      mark_zero = TRUE))
  expect_true(obs$structural[1L])
  expect_true(is.na(obs$residual[1L]))
})

test_that("small label boxes respond to actual device dimensions, angle and hierarchy", {
  rows <- data.frame(xmin = 0, xmax = 1, ymin = 0, ymax = 1, node = 1L, parent = 0L,
                     .mosaic_label = "Mosaic label", heading = FALSE, ink = "black")
  display <- list(padding = grid::unit(1, "mm"), format = "plain", size = 12, angle = 0,
                  family = "sans", lang = NULL)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  count_labels <- function(width, height, rows, display) {
    grid::pushViewport(grid::viewport(width = grid::unit(width, "mm"),
                                      height = grid::unit(height, "mm")))
    on.exit(grid::popViewport())
    tree <- grid::gTree(rows = rows, display = display, cl = "forma_mosaic_labels")
    length(grid::makeContent(tree)$children)
  }
  expect_equal(count_labels(7, 7, rows, display), 0L)
  expect_equal(count_labels(80, 12, rows, display), 1L)
  display$angle <- 90
  expect_equal(count_labels(80, 12, rows, display), 0L)
  display$angle <- 0
  nodes <- rows[rep(1L, 3L), ]
  nodes$heading <- c(TRUE, TRUE, FALSE)
  nodes$node <- 1:3
  nodes$parent <- 0:2
  nodes$.mosaic_label <- c("Group", "", "Mosaic label")
  # The invisible middle node still transmits the upper heading's space.
  expect_equal(count_labels(80, 9, nodes, display), 1L)
  expect_equal(count_labels(80, 45, nodes, display), 2L)
})
