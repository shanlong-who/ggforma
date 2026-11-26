test_that("shaped axis and strip elements retain the native theme's typography", {
  shaped <- theme_forma(base_size = 15, text_engine = "shaped", lang = "en")
  native <- theme_forma(base_size = 15)
  sides <- c("x.bottom", "x.top", "y.left", "y.right")
  slots <- unlist(lapply(c("axis.text", "axis.title", "strip.text"), paste,
                         sides, sep = "."))
  fields <- c("family", "face", "colour", "size", "lineheight", "angle",
              "margin", "hjust", "vjust")
  for (slot in slots) {
    element <- ggplot2::calc_element(slot, shaped)
    reference <- ggplot2::calc_element(slot, native)
    expect_true(S7::S7_inherits(element, type_element))
    expect_identical(element$forma_options$lang, "en")
    expect_identical(lapply(fields, function(field) element[[field]]),
                     lapply(fields, function(field) reference[[field]]),
                     info = slot)
  }
})

test_that("blank parents hide shaped descendants and a translated Mosaic has no ticks", {
  theme <- theme_forma(text_engine = "shaped", lang = "en") +
    ggplot2::theme(axis.text = ggplot2::element_blank(),
                   axis.title = ggplot2::element_blank(),
                   strip.text = ggplot2::element_blank())
  for (parent in c("axis.text", "axis.title", "strip.text")) {
    for (side in c("x.bottom", "x.top", "y.left", "y.right")) {
      slot <- paste(parent, side, sep = ".")
      expect_true(inherits(ggplot2::calc_element(slot, theme), "element_blank"), info = slot)
    }
  }
  file <- tempfile(fileext = ".pdf")
  grDevices::pdf(file, width = 6, height = 4)
  on.exit(grDevices::dev.off(), add = TRUE)
  tab <- ggplot2::ggplotGrob(ggmosaic(marginSums(HairEyeColor, 1:2), lang = "zh-Hans"))
  has_text <- function(grob) {
    inherits(grob, c("glyphgrob", "text")) ||
      any(vapply(grob$children, has_text, logical(1)))
  }
  axes <- tab$grobs[startsWith(tab$layout$name, "axis-")]
  expect_gt(length(axes), 0L)
  for (axis in axes) expect_false(has_text(grid::forceGrob(axis)))
  panel <- tab$grobs[[match("panel", tab$layout$name)]]
  expect_true(has_text(grid::forceGrob(panel)))
  expect_no_error(grid::grid.draw(tab))
})

test_that("all four axes and both vertical strip positions draw positioned glyphs", {
  file <- tempfile(fileext = ".pdf")
  grDevices::pdf(file, width = 6, height = 4)
  on.exit(grDevices::dev.off(), add = TRUE)
  has_glyph <- function(grob) {
    inherits(grob, "glyphgrob") || any(vapply(grob$children, has_glyph, logical(1)))
  }
  base <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    ggplot2::scale_x_continuous(breaks = c(2, 4), sec.axis = ggplot2::dup_axis()) +
    ggplot2::scale_y_continuous(breaks = c(15, 25), sec.axis = ggplot2::dup_axis()) +
    theme_forma(text_engine = "shaped", lang = "en")
  for (side in c("left", "right")) {
    swap <- if (side == "left") "y" else NULL
    plot <- base + ggplot2::facet_grid(rows = ggplot2::vars(am), switch = swap)
    table <- ggplot2::ggplotGrob(plot)
    slots <- table$layout$name
    prefixes <- c("axis-t", "axis-b", "axis-l", "axis-r", "xlab-t", "xlab-b",
                  "ylab-l", "ylab-r", if (side == "left") "strip-l" else "strip-r")
    for (prefix in prefixes) {
      grobs <- table$grobs[startsWith(slots, prefix)]
      expect_gt(length(grobs), 0L)
      for (grob in grobs) expect_true(has_glyph(grid::forceGrob(grob)), info = prefix)
    }
    grid::grid.newpage()
    expect_no_error(grid::grid.draw(table))
  }
})
