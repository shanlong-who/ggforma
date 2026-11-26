# Run against the installed candidate and save evidence in the supplied directory.
library(ggforma)
library(ggplot2)
library(grid)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, as.character(packageVersion("ggforma")) == "0.1.0")
dir.create(args[1L], recursive = TRUE, showWarnings = FALSE)
out <- normalizePath(args[1L], winslash = "/")
fonts <- systemfonts::system_fonts()$family
first_face <- function(choices) {
  candidates <- intersect(choices, fonts)
  if (!length(candidates)) stop("Install an appropriate test font from the documented set.")
  candidates[1L]
}
face <- first_face(c("Arial", "DejaVu Sans", "Liberation Sans", "Noto Sans Arabic"))
label <- "\u0627\u0644\u0645\u062a\u0648\u0633\u0637 (Series A) 2026 $bar(x)$"
diag <- font_check("\u0627\u0644\u0645\u062a\u0648\u0633\u0637", family = face, warn = FALSE)
utils::write.csv(diag, file.path(out, "font-coverage.csv"), row.names = FALSE)
stopifnot(!any(diag$missing))
scene <- function() {
  grid.newpage()
  grid.draw(markup_grob("**Observed** and <u>expected</u> $frac(hat(beta),sigma)$",
                        format = "mixed", family = face, size = 15, x = .07, y = .78, hjust = 0))
  grid.draw(markup_grob(label, format = "mixed", family = face, size = 15, lang = "ar",
                        text_direction = "rtl", x = .93, y = .53, hjust = 1))
  grid.draw(formula_grob("sum(x[i], i == 1, n) == integral(f(x) * dx, a, b)",
                         x = .5, y = .22, gp = grid::gpar(fontsize = 18)))
}
files <- c(png = "shaping-and-math.png", svg = "shaping-and-math.svg", pdf = "shaping-and-math.pdf")
open <- list(png = function(p) ragg::agg_png(p, width = 840, height = 420, res = 120),
             svg = function(p) grDevices::svg(p, width = 7, height = 3.5),
             pdf = function(p) grDevices::cairo_pdf(p, width = 7, height = 3.5))
for (device in names(files)) {
  path <- file.path(out, files[device])
  open[[device]](path)
  tryCatch({
    caps <- forma_device_info()
    stopifnot(isTRUE(caps$positioned_glyphs))
    scene()
    grid.force()
  }, finally = grDevices::dev.off())
  stopifnot(file.size(path) > 1024L)
}
img <- png::readPNG(file.path(out, files["png"]))
ink <- apply(img[, , 1:3, drop = FALSE], c(1L, 2L), min) < .5
rows <- apply(ink, 1L, sum)
bands <- split(rows, cut(seq_along(rows), breaks = c(0, 150, 255, nrow(img))))
stopifnot(all(vapply(bands, sum, 0) > 150))
writeLines(c(R.version.string, paste("Requested face", face),
             paste("PNG ink per line band", paste(vapply(bands, sum, 0), collapse = ", "))),
           file.path(out, "device-status.txt"))
