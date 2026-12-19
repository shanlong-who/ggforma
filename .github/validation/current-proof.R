# Run against the package installed by R CMD check. Keep the generated figures
# with the check logs so a failing placement can be inspected independently.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L, !file.exists(args[2L]))
check <- normalizePath(args[1L], mustWork = TRUE)
out <- args[2L]
stopifnot(dir.create(out, recursive = TRUE))

library(ggforma, lib.loc = check)
library(ggplot2)
library(grid)
library(xml2)

status <- readLines(file.path(check, "00check.log"), warn = FALSE)
test.log <- readLines(file.path(check, "tests", "testthat.Rout"), warn = FALSE)
summary.line <- grep("FAIL [0-9]+ .*PASS [0-9]+", test.log, value = TRUE)
print(summary.line)
expected <- read.dcf("DESCRIPTION", fields = "Version")[[1L]]
stopifnot(as.character(packageVersion("ggforma", lib.loc = check)) == expected)
stopifnot(any(trimws(status) == "Status: OK"), length(summary.line) == 1L,
          grepl("FAIL 0 .*WARN 0 .*SKIP 0 .*PASS [1-9][0-9]*", summary.line),
          as.integer(sub(".*PASS ([0-9]+).*", "\\1", summary.line)) >= 2700L)

required <- c("gridGraphics", "lattice", "ragg", "svglite", "png")
stopifnot(all(vapply(required, requireNamespace, logical(1), quietly = TRUE)),
          capabilities("cairo"))
writeLines(capture.output(sessionInfo()), file.path(out, "session.txt"))

fills <- c("#E4F0EA", "#E7EDF7", "#FBF0D9")
base <- function() {
  graphics::plot(women, type = "n", bty = "n")
  limits <- graphics::par("usr")
  graphics::rect(limits[1L], limits[3L], limits[2L], limits[4L], col = fills[1L], border = NA)
  graphics::points(women)
}
trellis <- lattice::xyplot(weight ~ height, women, panel = function(...) {
  grid.rect(gp = gpar(fill = fills[2L], col = NA))
  lattice::panel.xyplot(...)
})
scatter <- ggplot(women, aes(height, weight)) + geom_point() +
  labs(title = "Height and weight") +
  theme(panel.background = element_rect(fill = fills[3L], colour = NA))
figure <- ggplus(base, trellis, scatter, nrow = 1, gap = 4, align = "panel")

# Check the requested constraints as well as the report-to-file correspondence.
devices <- list(pdf = grDevices::pdf, cairo_pdf = grDevices::cairo_pdf,
                svg = svglite::svglite, png = function(file, width, height) {
                  ragg::agg_png(file, width = width, height = height, units = "in", res = 144)
                })
before <- dev.list()
for (key in names(devices)) {
  ext <- if (key == "cairo_pdf") "pdf" else key
  path <- file.path(out, paste0(key, "-mixed.", ext))
  report <- save_forma(path, figure, width = 320, height = 110,
                       device = devices[[key]], details = TRUE)
  panels <- forma_layout(report)
  write.csv(panels, paste0(path, ".csv"), row.names = FALSE)
  stopifnot(identical(before, dev.list()), report$summary$success,
            identical(panels$engine, c("base", "lattice", "ggplot2")),
            all(panels$status == "rendered"), all(panels$width_mm > 0),
            all(panels$height_mm > 0), all(panels$left_mm >= 0),
            all(panels$right_mm <= 320), all(panels$bottom_mm >= 0),
            all(panels$top_mm <= 110), diff(range(panels$bottom_mm)) <= 0.1,
            diff(range(panels$top_mm)) <= 0.1,
            all(panels$left_mm[-1L] - panels$right_mm[-3L] >= 3.9))
  if (ext == "svg") {
    doc <- read_xml(path)
    height <- as.numeric(strsplit(xml_attr(xml_root(doc), "viewBox"), " +")[[1L]][4L])
    edges <- t(vapply(fills, function(fill) {
      query <- sprintf("//*[local-name()='rect' and contains(@style,'%s')]", fill)
      node <- xml_find_all(doc, query)
      stopifnot(length(node) == 1L)
      xy <- as.numeric(xml_attrs(node[[1L]])[c("x", "y", "width", "height")])
      c(xy[1L], xy[1L] + xy[3L], height - xy[2L] - xy[4L], height - xy[2L]) * 25.4 / 72
    }, numeric(4L)))
    fields <- c("left_mm", "right_mm", "bottom_mm", "top_mm")
    stopifnot(max(abs(edges - as.matrix(panels[fields]))) <= 0.02)
  } else if (ext == "png") {
    img <- png::readPNG(path)
    for (fill in fills) {
      rgb <- col2rgb(fill)[, 1L] / 255
      hits <- abs(img[, , 1L] - rgb[1L]) < 0.01 &
        abs(img[, , 2L] - rgb[2L]) < 0.01 & abs(img[, , 3L] - rgb[3L]) < 0.01
      stopifnot(sum(hits) > 1000L)
    }
  } else {
    stopifnot(file.size(path) > 1024L, rawToChar(readBin(path, "raw", 4L)) == "%PDF")
  }
}
