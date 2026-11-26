test_that("border assignments follow split direction and allow named overrides", {
  variables <- c("Class", "Sex", "Age", "Survived")
  defaults <- mosaic_margin_spec(NULL, variables)
  expect_identical(defaults$side, c("top", "left", "bottom", "right"))
  sides <- mosaic_margin_spec(NULL, variables, c(Age = "top", Sex = "none"), c(Survived = 25))
  expect_identical(sides$side, c("top", "none", "top", "right"))
  expect_identical(sides$angle, c(0, 0, 0, 25))
  expect_identical(sides$automatic, c(TRUE, TRUE, TRUE, FALSE))
  expect_identical(mosaic_margin_limits(NULL), list(x = c(0, 1), y = c(0, 1)))
  expect_lt(mosaic_margin_limits(sides)$x[2L], 1.6)
  expect_identical(mosaic_margin_spec("x", variables)$side, rep(c("top", "bottom"), 2L))
  expect_error(mosaic_margin_spec(NULL, variables, c(Class = "right")), "top/bottom")
  expect_error(mosaic_margin_spec(NULL, variables, c(Unknown = "top")), "dimension names")
  expect_error(mosaic_margin_spec(NULL, variables, rotate = Inf), "finite angles")
})

test_that("the marginal labels identify conditional nodes on the chosen edge", {
  table <- array(seq_len(8L), c(2, 2, 2), dimnames = list(
    site = c("East", "West"), period = c("Early", "Late"), group = c("A", "B")))
  layout <- mosaic_layout(table, gap = c(.05, .03, .01))
  spec <- list(lang = "ar", dictionary = forma_dictionary(c(A = "Equal", B = "Equal"),
                                                           "ar", context = "group"))
  margins <- mosaic_margin_spec(NULL, layout$variables)
  nodes <- mosaic_margin_nodes(layout, spec, margins)
  bottom <- nodes[nodes$side == "bottom", ]
  expect_equal(nrow(bottom), 4)
  expect_setequal(bottom$level, c("A", "B"))
  expect_identical(unique(bottom$label), "Equal")
  expect_true(all(bottom$ymin == 0))
  parents <- layout$nodes[match(bottom$parent, layout$nodes$node), ]
  expect_identical(unique(parents$level), "Early")
  # Changing side directs the labels to a different set of conditional cuts.
  margins <- mosaic_margin_spec(NULL, layout$variables, c(group = "top"))
  top <- mosaic_margin_nodes(layout, spec, margins)
  top <- top[top$variable == "group", ]
  parents <- layout$nodes[match(top$parent, layout$nodes$node), ]
  expect_identical(unique(parents$level), "Late")
  expect_false(isTRUE(all.equal(top$xmax, bottom$xmax)))
})

test_that("border placement retains anchor order and enforces a physical gap", {
  widths <- c(10, 9, 11, 13)
  anchors <- c(1, 5, 12, 53)
  positions <- mosaic_margin_positions(anchors, widths, c(4, 3, 10, 31), 0, 65)
  expect_true(all(is.finite(positions)))
  expect_true(all(positions - widths / 2 >= 0))
  expect_true(all(positions + widths / 2 <= 65))
  expect_true(all(diff(positions) >= (widths[-1] + widths[-4]) / 2 + 1 - 1e-9))
  dense <- mosaic_margin_positions(c(1, 5, 12, 16), widths, c(4, 3, 10, 31), 0, 17)
  expect_identical(which(!is.na(dense)), 4L)
})

test_that("labels follow actual border ancestry even next to an extremely thin cell", {
  tab <- array(c(1, 1e14, 1, 1e14, 1, 1e14, 1, 1e14), c(2, 2, 2))
  # Dim3's tiny right-hand child inside the first column does not reach x=0.
  z <- mosaic_layout(tab, direction = c("x", "x", "y"))
  m <- mosaic_margin_spec(z$direction, z$variables, c(Dim3 = "left"))
  on_left <- mosaic_margin_nodes(z, list(lang = NULL, dictionary = NULL), m)
  selected <- on_left[on_left$variable == "Dim3", ]
  expect_equal(nrow(selected), 2L)
  expect_true(all(selected$xmin == 0))
  off <- mosaic_margin_spec(z$direction, z$variables, "none")
  expect_equal(nrow(mosaic_margin_nodes(z, list(), off)), 0L)
})

test_that("repetition and grapheme abbreviation preserve original display anchors", {
  tab <- array(c(1, 3, 2, 6, 3, 9, 2, 6), c(2, 2, 2),
               dimnames = list(place = c("A", "B"), sex = c("M", "F"),
                               time = c("first", "second")))
  z <- mosaic_layout(tab, direction = c("x", "x", "y"))
  translations <- c(M = "e\u0301tiquette", F = "e\u0301tiage")
  spec <- list(lang = "fr", dictionary = forma_dictionary(translations, "fr", context = "sex"))
  setting <- mosaic_margin_spec(z$direction, z$variables, c("bottom", "bottom", "left"),
                                repeat_labels = c(sex = FALSE), abbrev = c(sex = 2))
  nodes <- mosaic_margin_nodes(z, spec, setting)
  subset <- nodes[nodes$variable == "sex", ]
  expect_equal(sort(subset$level), c("F", "M"))
  expect_identical(unique(subset$label), "e\u0301\u2026")
  expect_true(all(z$nodes$level[match(subset$parent, z$nodes$node)] == "B"))
  expect_error(mosaic_margin_spec(NULL, names(dimnames(tab)), abbrev = 1), "at least two")
  expect_error(mosaic_margin_spec(NULL, names(dimnames(tab)), repeat_labels = "yes"), "TRUE or FALSE")
})

test_that("doubledeckers reserve distinct room for all predictor names and levels", {
  p <- ggmosaic(Titanic, view = "doubledecker", label_abbrev = c(Age = 3))
  grDevices::pdf(NULL, width = 8, height = 6)
  on.exit(grDevices::dev.off(), add = TRUE)
  built <- ggplot2::ggplot_build(p)
  d <- ggplot2::layer_data(p)
  settings <- list(size = 8, family = "", lang = NULL)
  rails <- mosaic_margin_grob(d, settings, built$layout$panel_params[[1L]], built$layout$coord)
  grid::pushViewport(grid::viewport(width = grid::unit(135, "mm"), height = grid::unit(135, "mm")))
  on.exit(grid::popViewport(), add = TRUE, after = FALSE)
  g <- grid::makeContent(rails)
  text <- Filter(function(item) inherits(item, "forma_markup"), g$children)
  titles <- text[startsWith(names(text), "mosaic-margin-title-")]
  names(titles) <- sub("mosaic-margin-title-", "", names(titles))
  expect_setequal(names(titles), as.character(seq_len(4)))
  predicted <- vapply(titles[as.character(seq_len(3))], function(g) as.numeric(g$y), 0)
  expect_true(all(diff(predicted) > 2))
  # Titles sit in their shared column to the left of the bottom tracks.
  left <- rails$box[["left"]] * 135
  for (i in seq_len(3)) {
    expect_lt(as.numeric(titles[[as.character(i)]]$x), left)
    ids <- d$.mosaic_margin[[1L]]$node[d$.mosaic_margin[[1L]]$depth == i]
    expect_true(any(paste0("mosaic-margin-level-", ids) %in% names(text)))
  }
})

test_that("small panels retain names and a readable set of levels on both axes", {
  p <- ggmosaic(marginSums(HairEyeColor, 1:2))
  b <- ggplot2::ggplot_build(p)
  d <- b$data[[1L]]
  settings <- list(size = 9, family = "sans", lang = NULL)
  axes <- mosaic_margin_grob(d, settings, b$layout$panel_params[[1L]], b$layout$coord)
  grDevices::pdf(NULL, width = 4, height = 4)
  on.exit(grDevices::dev.off(), add = TRUE)
  grid::pushViewport(grid::viewport(width = grid::unit(66, "mm"), height = grid::unit(66, "mm")))
  on.exit(grid::popViewport(), add = TRUE, after = FALSE)
  children <- grid::makeContent(axes)$children
  for (depth in 1:2) {
    expect_true(paste0("mosaic-margin-title-", depth) %in% names(children))
    ids <- axes$nodes$node[axes$nodes$depth == depth]
    expect_gte(sum(paste0("mosaic-margin-level-", ids) %in% names(children)), 2L)
  }
})

test_that("the plotted margin axes stay inside their own physical tracks", {
  p <- ggmosaic(Titanic, labeling = "border", label_rotation = c(Age = 90))
  data <- ggplot2::layer_data(p)
  expect_equal(length(unique(data$.mosaic_margin[[1L]]$variable)), 4)
  grDevices::pdf(NULL, width = 8, height = 7)
  on.exit(grDevices::dev.off(), add = TRUE)
  gt <- ggplot2::ggplotGrob(p)
  panel <- gt$grobs[[which(gt$layout$name == "panel")]]
  find_margin <- function(g) {
    if (inherits(g, "forma_mosaic_margins")) return(g)
    for (child in g$children) {
      found <- find_margin(child)
      if (!is.null(found)) return(found)
    }
    NULL
  }
  g <- find_margin(panel)
  expect_s3_class(g, "forma_mosaic_margins")
  grid::pushViewport(grid::viewport(width = grid::unit(155, "mm"), height = grid::unit(145, "mm")))
  axis <- grid::makeContent(g)
  text <- Filter(function(item) inherits(item, "forma_markup"), axis$children)
  names <- vapply(text, function(item) item$name, "")
  titles <- names[startsWith(names, "mosaic-margin-title-")]
  expect_setequal(unname(titles), paste0("mosaic-margin-title-", seq_len(4L)))
  expect_gt(length(names), 12)
  for (item in text) {
    cx <- as.numeric(item$x)
    cy <- as.numeric(item$y)
    w <- grid::convertWidth(grid::grobWidth(item), "mm", valueOnly = TRUE)
    h <- grid::convertHeight(grid::grobHeight(item), "mm", valueOnly = TRUE)
    expect_true(cx - w / 2 >= -1e-7 && cx + w / 2 <= 155 + 1e-7)
    expect_true(cy - h / 2 >= -1e-7 && cy + h / 2 <= 145 + 1e-7)
  }
  grid::popViewport()
  grid::pushViewport(grid::viewport(width = grid::unit(25, "mm"), height = grid::unit(20, "mm")))
  tiny <- grid::makeContent(g)
  grid::popViewport()
  expect_lt(length(tiny$children), length(axis$children))
})

test_that("rail callbacks see device measurements and may change style, text and visibility", {
  tab <- marginSums(HairEyeColor, 1:2)
  seen <- NULL
  renderer <- function(layout, margins) {
    expect_equal(layout$cells$observed, as.vector(tab))
    seen <<- margins
    out <- margins[margins$variable == "Hair", c("node", "label", "title")]
    out$label <- toupper(out$label)
    out$title <- "HAIR"
    out
  }
  p <- ggmosaic(tab, labeling = renderer, label_style = c(Hair = "boxed_left"))
  b <- ggplot2::ggplot_build(p)
  d <- b$data[[1L]]
  style <- plot_locale_recipe(p)$recipe$display
  make <- function(settings) mosaic_margin_grob(d, settings, b$layout$panel_params[[1L]], b$layout$coord)
  g <- make(style)
  grDevices::pdf(NULL, width = 8, height = 7)
  on.exit(grDevices::dev.off(), add = TRUE)
  grid::pushViewport(grid::viewport(width = grid::unit(166, "mm"), height = grid::unit(150, "mm")))
  on.exit(grid::popViewport(), add = TRUE, after = FALSE)
  result <- grid::makeContent(g)
  expect_true(all(seen$panel_width_mm == 166))
  expect_true(all(seen$span_mm > 0 & seen$text_width_mm > 0 & seen$text_height_mm > 0))
  expect_equal(sum(startsWith(names(result$children), "mosaic-margin-box-")), 4)
  expect_false("mosaic-margin-title-2" %in% names(result$children))
  first <- seen[seen$variable == "Hair", ][1L, ]
  box <- result$children[[paste0("mosaic-margin-box-", first$node)]]
  expect_lt(as.numeric(box$x), first$anchor_mm)
  expect_equal(as.numeric(box$x) - as.numeric(box$width) / 2, first$xmin_mm)
  style$label_fn <- function(layout, margins) {
    margins$level <- "replacement key"
    margins
  }
  expect_error(grid::makeContent(make(style)), "original keys")
  style$label_fn <- function(layout, margins) margins[c(1L, 1L), ]
  expect_error(grid::makeContent(make(style)), "unique original node")
  style$label_fn <- function(layout, margins) {
    margins$title[2L] <- "second title"
    margins
  }
  expect_error(grid::makeContent(make(style)), "one title")
  expect_error(ggmosaic(tab, label_style = c(Sex = "boxed")), "dimension names")
})
