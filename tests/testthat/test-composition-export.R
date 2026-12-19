export_scatter <- function(fill) {
  ggplot2::ggplot(women, ggplot2::aes(height, weight)) +
    ggplot2::geom_point() +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = fill, colour = NA))
}

# Some patchwork versions return normally after catching a Grid error.
# Either way the user must receive the original reason for the failure.
export_diagnostics <- function(expr) {
  messages <- character()
  tryCatch(withCallingHandlers(expr, warning = function(w) {
    if (inherits(w, "ggforma_incomplete_output")) {
      messages <<- c(messages, conditionMessage(w))
    }
    invokeRestart("muffleWarning")
  }), error = function(e) NULL)
  expect_length(messages, 1L)
  messages
}

test_that("ordinary printing and ggsave signal incomplete panel draws", {
  plot <- export_scatter("#E4F0EA")
  parts <- align_forma(plot, plot, slot = c(90, 60))$plots
  figure <- (parts[[1]] | parts[[2]]) / plot
  grDevices::pdf(NULL, width = 5, height = 5)
  caller <- grDevices::dev.cur()
  on.exit(suppressWarnings(grDevices::dev.off(caller)))
  messages <- export_diagnostics(print(figure))
  expect_match(messages, "Output may be incomplete.*90 x 60 mm cell.*Graphic 1.*available")
  path <- tempfile(fileext = ".pdf")
  on.exit(unlink(path), add = TRUE)
  messages <- export_diagnostics(ggplot2::ggsave(path, figure, width = 130, height = 180,
                                                 units = "mm", device = grDevices::pdf))
  expect_match(messages, "90 x 60 mm cell.*save_forma")
  invalid <- ggplus(plot + ggplot2::facet_wrap(~ height), plot, align = "panel") / plot
  messages <- export_diagnostics(ggplot2::ggsave(path, invalid, width = 220, height = 180,
                                                 units = "mm", device = grDevices::pdf))
  expect_match(messages, "Graphic 1.*one unconstrained")
  expect_error(check_forma(invalid, 220, 180), "Graphic 1.*one unconstrained")
})

test_that("a later slot failure cannot replace a complete file", {
  dir <- tempfile()
  dir.create(dir)
  path <- file.path(dir, "figure.pdf")
  on.exit(unlink(c(path, dir)))
  plot <- export_scatter("#E4F0EA")
  parts <- align_forma(plot, plot, slot = c(90, 60))$plots
  # The first slot fits. The second has only one third of the row width.
  figure <- (parts[[1]] | parts[[2]]) + patchwork::plot_layout(widths = c(2, 1))
  expect_error(check_forma(figure, 210, 100), "Graphic 2.*available")
  # Simulate an inner printer that catches the draw error and returns normally.
  caught <- grid::recordGrob(
    tryCatch(grid::grid.draw(patchwork::patchworkGrob(child)), error = function(e) NULL),
    list(child = figure)
  )
  expect_error(save_forma(path, caught, 210, 100), "Graphic 2.*available")
  expect_false(file.exists(path))
  expect_error(save_forma(path, figure, 210, 100), "Graphic 2.*available")
  expect_false(file.exists(path))
  expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0L)
  expect_true(check_forma(figure, 330, 100))
  expect_identical(save_forma(path, figure, 330, 100), path)
  original <- readBin(path, "raw", file.size(path))
  expect_identical(rawToChar(original[1:4]), "%PDF")
  expect_error(save_forma(path, figure, 330, 100), "already exists")
  expect_error(save_forma(path, figure, 210, 100, overwrite = TRUE), "Graphic 2")
  expect_identical(readBin(path, "raw", file.size(path)), original)
  expect_identical(save_forma(path, plot, 120, 100, overwrite = TRUE), path)
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "figure.pdf")
})

test_that("a device close warning cannot replace a good file", {
  path <- tempfile(fileext = ".pdf")
  on.exit(unlink(path))
  save_forma(path, grid::rectGrob(), 100, 80)
  original <- readBin(path, "raw", file.size(path))
  before <- grDevices::dev.list()
  local_mocked_bindings(close_export_device = function(id) {
    grDevices::dev.off(id)
    warning("Simulated write failure")
  })
  expect_error(save_forma(path, grid::circleGrob(), 120, 90, overwrite = TRUE),
               "finish writing.*Simulated write failure")
  expect_identical(readBin(path, "raw", file.size(path)), original)
  expect_identical(grDevices::dev.list(), before)
})

test_that("checked exports reject a design that drops plots", {
  plot <- export_scatter("#E4F0EA")
  too_few <- ggassemble(plot, plot, design = "A")
  path <- tempfile(fileext = ".pdf")
  on.exit(unlink(path))
  expect_error(save_forma(path, too_few, 160, 100), "Dropping plots")
  expect_false(file.exists(path))
})

test_that("failed openers and draws restore the active device and leave no file", {
  path <- tempfile(fileext = ".pdf")
  grDevices::pdf(NULL)
  caller <- grDevices::dev.cur()
  before <- grDevices::dev.list()
  on.exit(grDevices::dev.off(caller))
  plot <- grid::rectGrob()
  faulty <- function(file, width, height) {
    grDevices::pdf(file, width, height)
    stop("Opener failed")
  }
  multiple <- function(file, width, height) {
    grDevices::pdf(file, width, height)
    grDevices::pdf(NULL)
  }
  silent <- function(file, width, height) grDevices::pdf(NULL)
  expect_error(save_forma(path, plot, 100, 80, faulty), "Opener failed")
  expect_error(save_forma(path, plot, 100, 80, multiple), "exactly one")
  expect_error(save_forma(path, plot, 100, 80, silent), "no output file")
  expect_error(save_forma(path, plot, 100, 80, function(...) NULL), "exactly one")
  p <- export_scatter("#E4F0EA")
  bad <- ggplus(p, p, nrow = 1, gap = 150, align = "panel")
  expect_error(save_forma(path, bad, 100, 80), "smaller gap")
  expect_false(file.exists(path))
  expect_identical(grDevices::dev.cur(), caller)
  expect_identical(grDevices::dev.list(), before)
})

test_that("checked SVG export draws every mixed panel and preserves alignment", {
  skip_if_not_installed("svglite")
  skip_if_not_installed("gridGraphics")
  skip_if_not_installed("lattice")
  fills <- c("#E4F0EA", "#E7EDF7", "#FBF0D9", "#EDE2F2")
  calls <- 0L
  base <- function() {
    calls <<- calls + 1L
    graphics::plot(women, type = "n")
    limits <- graphics::par("usr")
    graphics::rect(limits[1], limits[3], limits[2], limits[4], col = fills[1], border = NA)
    graphics::points(women)
  }
  trellis <- lattice::xyplot(weight ~ height, women, panel = function(...) {
    grid::grid.rect(gp = grid::gpar(fill = fills[2], col = NA))
    lattice::panel.xyplot(...)
  })
  scatter <- export_scatter(fills[3])
  side <- export_scatter(fills[4])
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path))
  inspect <- function(figure, width, height, n) {
    save_forma(path, figure, width, height, overwrite = TRUE)
    doc <- xml2::read_xml(path)
    edges <- vapply(fills[seq_len(n)], function(fill) {
      query <- sprintf("//*[local-name()='rect' and contains(@style,'%s')]", fill)
      rect <- xml2::xml_find_all(doc, query)
      expect_length(rect, 1L)
      y <- as.numeric(xml2::xml_attr(rect, "y"))
      c(y, y + as.numeric(xml2::xml_attr(rect, "height")))
    }, numeric(2)) * 25.4 / 72
    expect_lte(max(apply(edges[, 1:3], 1, function(x) diff(range(x)))), 0.1)
  }
  parts <- align_forma(base, trellis, scatter, slot = c(115, 85), axis = "both",
                       device = svglite::svglite)$plots
  nested <- (parts[[1]] | parts[[2]] | parts[[3]]) / side
  expect_error(save_forma(path, nested, 300, 80), "115 x 85 mm cell")
  expect_false(file.exists(path))
  inspect(nested, 430, 270, 4)
  expect_identical(calls, 1L)
  fluid <- ggplus(base, trellis, scatter, nrow = 1, align = "panel")
  inspect(fluid, 353, 93, 3)
  inspect(fluid / side, 353, 186, 4)
  expect_identical(calls, 2L)
})

test_that("device diagnostics distinguish successful draws from failure", {
  skip_if_not_installed("svglite")
  plot <- export_scatter("#E4F0EA")
  part <- align_forma(plot, slot = c(90, 60))$plots[[1]]
  expect_silent(check_forma(part, 130, 90))
  expect_warning(check_forma(part, 130, 90, svglite::svglite), "measured on pdf.*drawn on")
  small <- ggplus(plot, plot, nrow = 1, align = "panel")
  expect_warning(check_forma(small, 52, 80), "Small data panel")
})

test_that("checked PNG output carries visible panels at the selected resolution", {
  skip_if_not_installed("ragg")
  skip_if_not_installed("png")
  path <- tempfile(fileext = ".png")
  on.exit(unlink(path))
  fills <- c("#E4F0EA", "#E7EDF7")
  figure <- ggplus(lapply(fills, export_scatter), nrow = 1, align = "panel")
  save_forma(path, figure, 203.2, 101.6, dpi = 100)
  pixels <- png::readPNG(path)
  expect_lte(max(abs(dim(pixels)[1:2] - c(400, 800))), 1)
  for (fill in fills) {
    rgb <- grDevices::col2rgb(fill)[, 1] / 255
    mask <- abs(pixels[, , 1] - rgb[1]) < 0.01 & abs(pixels[, , 2] - rgb[2]) < 0.01 &
      abs(pixels[, , 3] - rgb[3]) < 0.01
    expect_gt(sum(mask), 1000)
  }
})

test_that("checked export validates paths, sizes and device arguments", {
  expect_error(check_forma(NULL, 100, 80), "ggplot")
  plot <- grid::rectGrob()
  expect_error(check_forma(plot, NA, 80), "positive")
  expect_error(check_forma(plot, 100, 0), "positive")
  expect_error(check_forma(plot, 100, 80, "pdf"), "device function")
  expect_error(save_forma(tempdir(), plot, 100, 80), "existing directory")
  expect_error(save_forma(tempfile(), plot, 100, 80), "filename")
  expect_error(save_forma(tempfile(fileext = ".png"), plot, 100, 80, dpi = 0), "dpi")
  expect_error(save_forma(tempfile(), plot, 100, 80, overwrite = NA), "overwrite")
})
