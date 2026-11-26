test_that("math objects preserve style, currency and adjacent Markdown", {
  style <- type_style("sans", 12, "black", "plain")
  input <- paste0("Cost \\$5. **", "<span style='color:#113399'>$frac(x[i]*2, n)$",
                  "</span>** and $plain(\"$\")$.")
  runs <- type_math_runs(input, style)
  is.math <- lengths(runs$math) > 0L
  expect_identical(runs$text[is.math], rep("\uFFFC", 2))
  expect_identical(runs$math[[which(is.math)[1L]]], expression(frac(x[i]*2, n)))
  expect_identical(runs$math[[which(is.math)[2L]]], expression(plain("$")))
  expect_true(runs$bold[which(is.math)[1L]])
  expect_identical(runs$colour[which(is.math)[1L]], "#113399")
  expect_match(paste0(runs$text, collapse = ""), "Cost $5.", fixed = TRUE)
  expect_identical(type_math_runs("A<span>FormaInlineMath1Q</span>$pi$", style)$text,
                   c("A", "FormaInlineMath1Q", "\uFFFC"))
  expect_identical(lengths(type_math_runs("plain", style)$math), 0L)
  expect_error(type_math_runs("A $pi", style), "Unclosed")
  expect_error(type_math_runs("A $$pi$$ B", style), "own line")
})

test_that("block formulas are atomic and use their own line", {
  style <- type_style("sans", 12, "black", "plain")
  input <- "Start\n$$\nlim(frac(1, n),\n n %->% infinity)\n$$\nEnd"
  runs <- type_math_runs(input, style)
  expect_identical(paste0(runs$text, collapse = ""), "Start\n\uFFFC\nEnd")
  expect_identical(runs$math[[which(lengths(runs$math) > 0L)]],
                   expression(lim(frac(1, n), n %->% infinity)))
  expect_equal(type_math_runs("$$x$$", style)$math, list(expression(x)))
  expect_error(type_math_runs("before\n$$\nfrac(x,n)", style), "Unclosed block")
  expect_error(type_math_runs("$$\n$$", style), "needs an expression")
  expect_error(type_math_runs("$matrix(x)$", style), "grammar")
})

test_that("code and markup attributes protect literal dollars", {
  style <- type_style("sans", 12, "black", "plain")
  runs <- type_math_runs("`$alpha$` <code>$beta$</code> <span style='font-family:A$B'>x</span> $mu$", style)
  expect_equal(runs$family[runs$text == "x"], "A$B")
  expect_true(all(c("$alpha$", "$beta$") %in% runs$text))
  expect_equal(sum(lengths(runs$math)), 1L)
  continued <- type_math_runs("before `cost\n$5` then $pi$", style)
  expect_true("cost $5" %in% continued$text)
  expect_equal(sum(lengths(continued$math)), 1L)
  html <- type_math_runs("cost <code >$5</code > beside $pi$", style)
  expect_true("$5" %in% html$text)
  expect_equal(sum(lengths(html$math)), 1L)
  paragraphs <- type_math_runs("unmatched `\n\n$pi$ outside code `", style)
  expect_equal(sum(lengths(paragraphs$math)), 1L)
  expect_equal(markup_grob("Cost $5 and $10.")$runs$text, "Cost $5 and $10.")
})

test_that("accepted statistical expressions have measurable device boxes", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  style <- type_style("sans", 12, "black", "plain")
  examples <- c("alpha %+-% beta", "hat(theta)[i]^2", "sqrt(frac(x, frac(y, z)), 3)",
                "sum(x[i], i == 1, n)", "integral(exp(-x^2)*dx, 0, infinity)",
                "lim(frac(1, n), n %->% infinity)", "P(X <= x) == F(x)",
                "Var(X) == E(X^2) - E(X)^2", "bold(plain('SE')) %.% bar(x)")
  for (source in examples) {
    box <- type_math_box(type_formula(source), style)
    expect_gt(box$width, 0, label = source)
    expect_gt(box$ascent, 0, label = source)
    expect_gte(box$descent, 0, label = source)
    expect_equal(box$ascent + box$descent,
                 grid::convertHeight(grid::grobHeight(box$grob), "bigpts", TRUE),
                 tolerance = 1e-6, label = source)
    expect_silent(grid::grid.draw(box$grob))
  }
  expect_error(type_formula("lim(x)"), "grammar")
  expect_error(type_formula("x <- 1"), "grammar")
  expect_error(type_formula("frac(x = 2, y = 3)"), "grammar")
  expect_error(type_formula("matrix(list(1, 2))"), "grammar")
  expect_identical(plotly_forma_math("P(X < 2)"), "P(X &lt; 2)")
  bold <- style
  bold$bold <- TRUE
  expect_gt(type_math_box(expression(iii), bold)$width,
            type_math_box(expression(iii), style)$width)
})

test_that("descent adjustment aligns rendered capital letters with and without a subscript", {
  skip_if_not_installed("ragg")
  skip_if_not_installed("png")
  path <- tempfile(fileext = ".png")
  ragg::agg_png(path, width = 400, height = 160, units = "px", res = 144,
                background = "white")
  tryCatch({
    grid::grid.newpage()
    style <- type_style("sans", 28, "black", "plain")
    point <- function(z) grid::unit(z, "bigpts")
    for (item in list(list(x = 20, text = "plain(H)"), list(x = 100, text = "plain(H)[j]"))) {
      box <- type_math_box(type_formula(item$text), style)
      grid::grid.draw(grid::editGrob(box$grob, x = point(item$x), y = point(35 - box$descent)))
    }
  }, finally = grDevices::dev.off())
  ink <- png::readPNG(path)[, , 1L] < 0.25
  # The first 24 pixels contain only the stems/bar of each matching H.
  rows <- function(first) which(rowSums(ink[, first + seq_len(24L), drop = FALSE]) > 0L)
  left <- range(rows(40L))
  right <- range(rows(200L))
  expect_true(all(is.finite(c(left, right))))
  expect_lte(max(abs(left - right)), 1)
})
