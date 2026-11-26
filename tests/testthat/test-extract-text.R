test_that("review inventory uses actual guide labels and keeps markup and formulas protected", {
  rows <- data.frame(id = factor(c("a", "b")), count = c(2, 5), site = c("east", "west"))
  p <- ggplot2::ggplot(rows, ggplot2::aes(id, count, fill = id)) +
    ggplot2::geom_col() +
    ggplot2::scale_fill_discrete(labels = c("Shared", "Shared")) +
    ggplot2::labs(title = "First quarter", subtitle = "Visits", fill = "Travel",
                  caption = expression(alpha + beta)) +
    ggplot2::facet_wrap(ggplot2::vars(site),
                        labeller = ggplot2::as_labeller(c(east = "East wing", west = "West wing"))) +
    annotate_markup(1, 0, "<b>Keep</b>") + annotate_formula(1, 5, "sqrt(x)")
  tab <- extract_plot_text(p)
  expect_true(all(c("First quarter", "Visits", "Travel") %in% tab$text))
  expect_true(all(is.na(tab$id[tab$context == "plot.title"])))
  expect_equal(tab$type[tab$context == "plot.caption"], "formula")
  keys <- tab[tab$role == "guide_key" & tab$context == "fill", ]
  expect_equal(keys$text, rep("Shared", 2))
  expect_identical(keys$id, c("a", "b"))
  facet <- tab[tab$role == "facet", ]
  expect_identical(facet$id, c("east", "west"))
  expect_identical(facet$text, c("East wing", "West wing"))
  expect_true(all(facet$status == "display"))
  expect_true(any(tab$text == "<b>Keep</b>" & tab$type == "markup"))
  expect_true(any(tab$text == "sqrt(x)" & tab$type == "formula"))
  expect_error(extract_plot_text(1), "ggplot")
})

test_that("a combined custom facet line cannot inherit an invented translation ID", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() +
    ggplot2::facet_wrap(ggplot2::vars(cyl),
      labeller = function(df) list(description = paste("Group", df$cyl)))
  tab <- extract_plot_text(p, "facets")
  expect_true(all(is.na(tab$id[tab$status == "display"])))
  expect_setequal(tab$text[tab$status == "display"], paste("Group", c(4, 6, 8)))
  expect_setequal(tab$id[tab$status == "source_only"], c("4", "6", "8"))
})

test_that("localized category and facet inventories retain distinct keys", {
  rows <- data.frame(mode = c("walk", "bus"), site = c("a", "b"), visits = c(2, 3))
  d <- data.frame(variable = c("mode", "mode", "site", "site"), id = c("walk", "bus", "a", "b"),
                  lang = "en", label = c("Same", "Same", "Branch", "Branch"))
  p <- ggpie(rows, "mode", "visits", facet = "site", lang = "en", dictionary = d)
  keys <- extract_plot_text(p, c("facets", "categories"))
  expect_setequal(keys$id[keys$role == "category"], c("walk", "bus"))
  expect_setequal(keys$text[keys$role == "category"], "Same")
  expect_setequal(keys$id[keys$role == "facet"], c("a", "b"))
  expect_setequal(keys$text[keys$role == "facet"], "Branch")
  expect_setequal(keys$panel[keys$role == "facet"], 1:2)
})
