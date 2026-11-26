test_that("local strip labels preserve per-panel totals in complete charts", {
  d <- data.frame(id = rep(c("walk", "ride"), 2), site = rep(c("north", "south"), each = 2),
                  type = rep(c("a", "b"), 2), year = 2026, count = c(2, 3, 6, 4))
  dictionary <- data.frame(
    variable = c("site", "site", "id", "id"), id = c("north", "south", "walk", "ride"),
    lang = "ar", label = c("\u0641\u0631\u0639", "\u0641\u0631\u0639",
                           "\u0645\u0634\u064a", "\u0646\u0642\u0644")
  )
  pie <- ggpie(d, "id", "count", facet = c("site", "year"), lang = "ar",
               dictionary = dictionary, .label = FALSE, .legend = TRUE)
  mosaic <- ggmosaic(d, vars = c(id, type), weight = count, facet = c(site, year),
                     lang = "ar", dictionary = dictionary, label = NULL, hierarchy = FALSE)
  for (chart in list(pie, mosaic)) {
    strips <- ggplot2::get_strip_labels(chart)$facets
    expect_identical(strips$site, dictionary$label[1:2])
    expect_identical(strips$year, c("2026", "2026"))
  }
  pie.data <- ggplot2::layer_data(pie)
  mosaic.data <- ggplot2::layer_data(mosaic)
  expect_equal(as.numeric(tapply(pie.data$count, pie.data$PANEL, sum)), c(5, 10))
  expect_equal(as.numeric(tapply(mosaic.data$observed, mosaic.data$PANEL, sum)), c(5, 10))
  expect_equal(as.numeric(tapply(pie.data$prop, pie.data$PANEL, sum)), c(1, 1))

  # Inspect the actual legend labels emitted by the guide, including the text
  # and language passed to the whole-paragraph shaper for each separate key.
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  table <- ggplot2::ggplotGrob(pie)
  guides <- table$grobs[startsWith(table$layout$name, "guide-box")]
  find_labels <- function(grob) {
    if (inherits(grob, "forma_markup")) return(list(grob))
    children <- c(grob$grobs, as.list(grob$children))
    unlist(lapply(children, find_labels), recursive = FALSE, use.names = FALSE)
  }
  labels <- unlist(lapply(guides, find_labels), recursive = FALSE, use.names = FALSE)
  expect_length(labels, 2)
  expect_true(all(vapply(labels, function(g) identical(g$lang, "ar"), logical(1))))
  expect_setequal(vapply(labels, function(g) paste0(g$runs$text, collapse = ""), character(1)),
                  dictionary$label[3:4])
})
