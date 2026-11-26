test_that("inline formulas occupy their measured width on the text baseline", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  tree <- markup_grob("A$frac(x[i], y^2)$B", format = "mixed")
  layout <- type_measure(tree)
  box <- layout$objects[[1L]]
  glyphs <- layout$glyphs
  b <- glyphs[glyphs$glyph == 3L, , drop = FALSE]
  expect_equal(box$baseline, b$y_offset)
  expect_equal(box$x + box$width, b$x_offset)
  expect_equal(grid::convertWidth(grid::grobWidth(box$grob), "bigpts", TRUE), box$width)
  expect_equal(grid::convertHeight(grid::grobHeight(box$grob), "bigpts", TRUE),
               box$ascent + box$descent)
  expect_gte(box$baseline - box$descent, 0)
  expect_lte(box$baseline + box$ascent, layout$height)
  expect_equal(layout$width, b$x_offset + b$advance)
})

test_that("wrap measures a wide formula and grows adjacent line boxes", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  formula <- "$frac(frac(alpha + beta, gamma), frac(delta, sigma))$"
  object <- type_measure(markup_grob(formula, format = "mixed"))$objects[[1]]
  width <- grid::unit(object$width + 5, "bigpts")
  sample <- paste("A", formula, formula, "Z")
  result <- type_measure(markup_grob(sample, width = width, format = "mixed"))
  boxes <- result$objects
  expect_length(boxes, 2L)
  expect_lt(boxes[[1]]$line, boxes[[2]]$line)
  expect_gte(boxes[[1]]$baseline - boxes[[1]]$descent,
             boxes[[2]]$baseline + boxes[[2]]$ascent)
  expect_lte(max(vapply(boxes, function(x) x$x + x$width, 0)), result$width)
  small <- markup_grob(formula, format = "mixed", width = grid::unit(1, "bigpts"))
  expect_warning(too_wide <- type_measure(small), "unbreakable")
  expect_equal(too_wide$width, object$width)
})

test_that("each paragraph chooses its own base direction and moves as a box", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  text <- "First\n\n\u05d0\u05d1 $frac(x,y)$ 123 ABC"
  layout <- function(space) type_measure(markup_grob(text, format = "mixed",
                                                     paragraph_spacing = space))
  normal <- layout(0)
  wide <- layout(11)
  expect_identical(normal$paragraph_ltr, c(TRUE, FALSE))
  positions <- function(s) {
    i <- stringi::stri_locate_first_fixed(normal$lines, s)[1]
    normal$glyphs$x_offset[match(seq.int(i, length.out = nchar(s)), normal$glyphs$glyph)]
  }
  hebrew <- positions("\u05d0\u05d1")
  digits <- positions("123")
  box <- normal$objects[[1L]]
  expect_gt(hebrew[1], hebrew[2])
  expect_true(all(diff(digits) > 0))
  expect_lt(max(digits), box$x)
  expect_gt(min(hebrew), box$x + box$width)
  expect_equal(wide$height - normal$height, 11)
  expect_equal(wide$objects[[1]]$baseline, box$baseline)
  expect_equal(wide$glyphs$y_offset[1] - normal$glyphs$y_offset[1], 11)
})

test_that("wrapping never cuts a combining sequence or an emoji grapheme", {
  text <- paste(rep("A\u0301 \U0001f469\u200d\U0001f4bb", 5L), collapse = " ")
  chars <- strsplit(text, "", fixed = TRUE)[[1L]]
  cuts <- type_wrap_breaks(chars, rep(5, length(chars)), 38, "en")
  graphemes <- stringi::stri_locate_all_boundaries(text, type = "character")[[1L]]
  expect_gt(length(cuts), 1L)
  expect_true(all(cuts %in% graphemes[, 2L]))
})

test_that("adjacent inline objects keep separate boxes when the wrap touches a marker", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  layout <- function(text, width = NULL) {
    type_measure(markup_grob(text, format = "mixed", width = width))
  }
  pair <- layout("$frac(x,y)$$frac(z,t)$")$objects
  expect_length(pair, 2L)
  expect_equal(pair[[2L]]$x, pair[[1L]]$x + pair[[1L]]$width)
  # No intervening space needs to acquire the soft break. A following
  # replacement character still gets its own style and original math object.
  narrow <- grid::unit(max(pair[[1L]]$width, pair[[2L]]$width) + 0.1, "bigpts")
  wrapped <- layout("$frac(x,y)$$frac(z,t)$", narrow)
  expect_identical(wrapped$lines, "\uFFFC\n\uFFFC")
  expect_length(wrapped$objects, 2L)
  expect_equal(vapply(wrapped$objects, "[[", integer(1), "line"), c(1L, 2L))
})

test_that("a zero-width font marker gets a distinct position for each formula", {
  original <- type_shape
  zero_width <- function(chars, ...) {
    result <- original(chars, ...)
    object <- result$shape$glyph %in% which(chars == "\uFFFC")
    result$shape$advance[object] <- 0
    result
  }
  local_mocked_bindings(type_shape = zero_width, .package = "ggforma")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  chart <- markup_grob("\u05d0 $frac(x,y)$$frac(z,t)$ 123", format = "mixed")
  data <- type_measure(chart)
  # Inspect by input identity: the logical first expression is visually right.
  by_formula <- vapply(data$objects, function(x) deparse(x$grob$label[[1L]]), "")
  first <- data$objects[[match("frac(x, y)", by_formula)]]
  second <- data$objects[[match("frac(z, t)", by_formula)]]
  expect_equal(first$x, second$x + second$width)
})

test_that("a colour boundary inside a Devanagari conjunct preserves shaping", {
  first <- "\u0915"
  rest <- "\u094d\u0937"
  sample <- paste0(first, rest)
  # The reference and styled variants use the same locally available font.
  # A machine without script coverage must still report the missing glyphs.
  face <- type_style("sans", 14, "black", "plain")
  native <- textshaping::shape_text(sample, family = "sans", size = 14)$shape
  if (any(native$index == 0L)) {
    expect_warning(type_layout(type_runs(sample, face, "plain")), "No available font")
  } else {
    marked <- paste0("<span style='color:#336699'>", first, "</span>", rest)
    reference <- type_layout(type_runs(sample, face, "plain"))
    styled <- type_layout(type_runs(marked, face, "markdown"))
    geometry <- c("glyph", "index", "x_offset", "y_offset", "advance", "font_path")
    expect_identical(styled$glyphs[geometry], reference$glyphs[geometry])
    expect_true(all(styled$glyphs$colour[styled$glyphs$glyph == 1L] == "#336699"))
  }
})

test_that("underlining and striking include formulas and cross wrapped lines", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  text <- "<u><s>AB CD $frac(x,y)$ EF GH</s></u>"
  data <- type_measure(markup_grob(text, format = "mixed", width = grid::unit(34, "bigpts")))
  expect_true(all(data$glyphs$underline & data$glyphs$strike))
  expect_gt(length(unique(data$glyphs$line)), 1L)
  object <- data$objects[[1L]]
  expect_true(object$underline && object$strike)
  expect_gt(object$baseline - object$descent, 0)
})

test_that("a reused grob refreshes plotmath metrics on the active device", {
  use_device <- function(open, grob) {
    open()
    on.exit(grDevices::dev.off(), add = TRUE)
    measured <- type_measure(grob)
    box <- measured$objects[[1L]]
    gp <- grid::gpar(fontsize = 13, fontfamily = "sans")
    reference <- grid::textGrob(expression(frac(alpha, sigma[i])), gp = gp)
    expect_equal(box$width, grid::convertWidth(grid::grobWidth(reference), "bigpts", TRUE))
    expect_equal(box$descent, grid::convertHeight(grid::grobDescent(reference), "bigpts", TRUE))
  }
  tree <- markup_grob("A $frac(alpha,sigma[i])$", format = "mixed", size = 13)
  use_device(function() grDevices::pdf(NULL), tree)
  use_device(function() grDevices::png(tempfile(fileext = ".png"), width = 800,
                                       height = 250, res = 144), tree)
})

test_that("reusing an ordinary grob consults the current text shaping backend", {
  original <- type_shape
  calls <- 0L
  count_calls <- function(...) {
    calls <<- calls + 1L
    original(...)
  }
  local_mocked_bindings(type_shape = count_calls, .package = "ggforma")
  tree <- markup_grob("AB")
  type_measure(tree)
  type_measure(tree)
  expect_identical(calls, 2L)
})
