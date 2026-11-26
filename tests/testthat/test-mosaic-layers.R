test_that("public Mosaic layers train one model per facet and expose computed aesthetics", {
  d <- as.data.frame(Titanic)
  p <- ggplot2::ggplot(d, ggplot2::aes(weight = Freq, group = Class)) +
    geom_mosaic(ggplot2::aes(fill = ggplot2::after_stat(.mosaic_keys$Sex)),
                vars = c(Class, Sex, Age), model = "conditional", given = "Sex",
                residual = "deviance") +
    stat_mosaic(ggplot2::aes(x = ggplot2::after_stat(label_x),
                             y = ggplot2::after_stat(label_y),
                             label = ggplot2::after_stat(observed)), vars = c(Class, Sex, Age),
                geom = "text", model = "conditional", given = "Sex", residual = "deviance") +
    ggplot2::facet_grid(~ Survived)
  a <- ggplot2::layer_data(p, 1)
  text <- ggplot2::layer_data(p, 2)
  expect_identical(text$label, a$observed)
  expect_equal(text$x, a$label_x)
  expect_equal(text$y, a$label_y)
  expect_length(unique(a$fill), 2L)
  expect_equal(as.numeric(tapply(a$observed, a$PANEL, sum)), c(1490, 711))
  for (i in 1:2) {
    part <- a[a$PANEL == i, ]
    ref <- mosaic_layout(Titanic[, , , i], model = "conditional", given = "Sex", residual = "deviance")
    check <- c("expected", "observed", "residual", "xmin", "ymax", "xmax", "ymin")
    expect_equal(part[check], ref$cells[check], ignore_attr = TRUE)
    expect_equal(part$.mosaic_diagnostics[[1L]], ref$diagnostics)
    expect_equal(sum((part$xmax - part$xmin) * (part$ymax - part$ymin)), 1)
  }
})

test_that("Mosaic raw, weighted and identity entries preserve keys and geometry", {
  d <- data.frame(a = c("Y", "X", "Y"), b = c("z", "w", "w"), n = c(5L, 2L, 3L))
  dims <- c("a", "b")
  raw <- d[rep(seq_len(nrow(d)), d$n), ]
  g <- ggplot2::ggplot(raw, ggplot2::aes(fill = b)) + geom_mosaic(vars = all_of(dims))
  a <- ggplot2::layer_data(g)
  b <- ggplot2::layer_data(ggmosaic(d, vars = all_of(dims), weight = n))
  expect_identical(a$.mosaic_keys, b$.mosaic_keys)
  expect_equal(a[c("observed", "xmin", "ymax", "residual")], b[c("observed", "xmin", "ymax", "residual")])
  expect_equal(length(unique(a$fill[a$observed > 0])), 2L)
  geom <- geom_mosaic(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                      stat = "identity")
  by_hand <- ggplot2::ggplot(b) + geom
  expect_equal(ggplot2::layer_data(by_hand)[c("xmin", "xmax", "ymin", "ymax")],
               a[c("xmin", "xmax", "ymin", "ymax")])
  b$xmin[1L] <- b$xmax[1L] + 0.1
  expect_error(ggplot2::layer_data(ggplot2::ggplot(b) + geom), "ordered Mosaic")
  expect_error(geom_mosaic(position = "stack"), "identity position")
  expect_error(ggplot2::layer_data(g + ggplot2::scale_x_sqrt()), "identity position scales")
  invalid <- ggplot2::ggplot(raw, ggplot2::aes(colour = seq_along(n))) + geom_mosaic(vars = c(a, b))
  expect_error(ggplot2::layer_data(invalid), "varies within a Mosaic cell")
  raw$n[1L] <- NA_real_
  p <- ggplot2::ggplot(raw, ggplot2::aes(weight = n)) + geom_mosaic(vars = c(a, b))
  expect_error(ggplot2::layer_data(p), "finite")
  d$bad <- NA_character_
  expect_error(ggplot2::layer_data(ggplot2::ggplot(d) + geom_mosaic(vars = c(bad, a))),
               "missing categories")
})

test_that("translated labels and guides retain fitted models and geometry", {
  tab <- as.table(array(1:8, c(2, 2, 2), list(site = c("n", "s"), kind = c("h", "j"),
                                               response = c("x", "y"))))
  base <- ggmosaic(tab, model = ~ site * kind + response, residual = "standardized",
                   shade = "bands", cuts = c(1, 2), label = "{level} {percent}",
                   hierarchy_label = "{variable} = {level} ({observed})",
                   colours = c("navy", "blue", "grey95", "orange", "red"))
  dictionary <- data.frame(context = c("response", "response", "variable", "stat"),
                           id = c("x", "y", "site", "standardized_residual"), lang = "ar",
                           label = c("\u0646 12", "\u0646 12", "\u062c", "\u062a"))
  p <- base + locale_forma("ar", dictionary = dictionary)
  a <- ggplot2::layer_data(base)
  b <- ggplot2::layer_data(p)
  fields <- c(".mosaic_keys", "observed", "expected", "residual", "fill", "proportion",
              "xmin", "xmax", "ymin", "ymax", "parent", "node", ".mosaic_diagnostics")
  expect_identical(a[fields], b[fields])
  expect_true(all(startsWith(b$.mosaic_label, "\u0646 12")))
  headings <- b$.mosaic_nodes[[1]]$.mosaic_label
  expect_true(any(startsWith(headings, "\u062c = n (")))
  expect_equal(ggplot2::get_labs(p)$fill, "\u062a")
  expect_error(ggmosaic(tab, residual = "deviance", shade = "pearson"), "shade = 'residual'")
  expect_error(ggmosaic(tab, shade = "bands", colours = "red"), "per residual band")
})

test_that("rotated formula label bounds and free-space alignment use the open device", {
  rows <- data.frame(xmin = 0, xmax = 1, ymin = 0, ymax = 1, node = 1L, parent = 0L,
                     .mosaic_label = "frac(observed[i], sqrt(expected[i]))",
                     heading = FALSE, ink = "black")
  format <- list(size = 11, padding = grid::unit(1, "mm"), family = "sans",
                 format = "formula", angle = 0, hjust = 0, vjust = 1)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  measured <- function(w, h, angle) {
    grid::pushViewport(grid::viewport(width = grid::unit(w, "mm"), height = grid::unit(h, "mm")))
    on.exit(grid::popViewport())
    format$angle <- angle
    tree <- grid::gTree(rows = rows, display = format, cl = "forma_mosaic_labels")
    grid::makeContent(tree)$children
  }
  expect_length(measured(3, 3, 0), 0L)
  visible <- measured(75, 28, 0)
  expect_length(visible, 1L)
  viewport <- visible[[1L]]$vp
  expect_equal(as.numeric(viewport$x - viewport$width / 2), 1)
  expect_equal(as.numeric(viewport$y + viewport$height / 2), 27)
  expect_length(measured(75, 12, 90), 0L)
})

test_that("the standard five-band residual legend fits at gallery width", {
  plot <- ggmosaic(HairEyeColor, residual = "standardized", shade = "bands",
                   hierarchy = FALSE, label = NULL)
  grDevices::pdf(NULL, width = 8.4, height = 6)
  on.exit(grDevices::dev.off(), add = TRUE)
  table <- ggplot2::ggplotGrob(plot)
  slot <- match("guide-box-bottom", table$layout$name)
  guide <- table$grobs[[slot]]
  width <- grid::convertWidth(grid::grobWidth(guide), "inches", valueOnly = TRUE)
  expect_gt(width, 1)
  expect_lt(width, 8)
})
