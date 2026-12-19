library(ggforma)
library(ggplot2)
library(lattice)
library(patchwork)

# Install gridGraphics for Base R capture.
p1 <- ~plot(women)
p2 <- xyplot(weight ~ height, data = women)
p3 <- ggplot(women, aes(height, weight)) + geom_point()
p4 <- p3 + theme_forma()
figure <- ggplus(p1, p2, p3, p4, nrow = 2, align = "panel",
                 gap = c(x = 4, y = 6))

# Enter figure in the R console to preview it.

render_example <- function(file, device = NULL, overwrite = FALSE) {
  save_forma(file, figure, width = 190, height = 150,
             device = device, dpi = 144, overwrite = overwrite, details = TRUE)
}

png.file <- tempfile("composition-alignment-", fileext = ".png")
report <- render_example(png.file)
stopifnot(report$summary$rendered_panels == 4L)
png.file
