test_that("repeated metric runs retain their own source clusters after cache reuse", {
  spans <- rep(c("A|B", " 26| "), 4L)
  lengths <- nchar(spans)
  ids <- rep(c(1L, 2L), 4L)
  runs <- data.frame(family = "sans", size = 12, bold = c(TRUE, FALSE), italic = FALSE)
  chars <- strsplit(paste0(spans, collapse = ""), "", fixed = TRUE)[[1L]]
  glyphs <- type_shape(chars, rep(ids, lengths), runs, "left", "ltr", 1.15)$shape
  ends <- cumsum(lengths)
  starts <- ends - lengths + 1L
  expect_true(all(glyphs$glyph >= starts[glyphs$string_id] & glyphs$glyph <= ends[glyphs$string_id]))
  expect_setequal(glyphs$glyph[chars[glyphs$glyph] == "|"], which(chars == "|"))

  # Reuse the same normal-weight substring on its own with a new origin.
  one <- strsplit(spans[2L], "", fixed = TRUE)[[1L]]
  next_plot <- type_shape(one, rep(2L, length(one)), runs, "left", "ltr", 1.15)$shape
  expect_true(all(next_plot$string_id == 1L & next_plot$glyph %in% seq_along(one)))
  expect_true(which(one == "|") %in% next_plot$glyph)
})

test_that("a wrapped RTL paragraph retains every repeated formula on its measured line", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  phrase <- "**\u05e9\u05dc\u05d5\u05dd** $x[i]$ 2026."
  tree <- markup_grob(paste(rep(phrase, 4L), collapse = " "), format = "mixed", family = "sans")
  natural <- type_measure(tree)
  tree$width <- grid::unit(natural$width * 0.58, "bigpts")
  wrapped <- type_measure(tree)
  boxes <- wrapped$objects
  expect_false(wrapped$ltr)
  expect_length(boxes, 4L)
  expect_identical(sort(vapply(boxes, "[[", 0L, "style")), which(lengths(tree$runs$math) > 0L))
  lines <- vapply(boxes, "[[", 0L, "line")
  expect_gt(length(unique(lines)), 1L)
  expect_true(all(vapply(boxes, function(b) is.finite(b$baseline) && b$x >= -0.01 &&
                           b$x + b$width <= wrapped$width + 0.01, TRUE)))
})
