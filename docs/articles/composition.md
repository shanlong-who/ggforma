# Align plots from three graphics systems

Base R, Lattice and ggplot2 show the same road-test data. The three shaded plotting regions share their top and bottom edges.

![Align plots from three graphics systems](../gallery/figures/composition-alignment.png)

## Try the example

Install gridGraphics for Base R capture. Pass the original plots to align_forma() and use axis = "y" for a row. The slot argument is in millimetres. The returned plots can be combined with patchwork's | operator. Give the exported figure enough room for all three slots and remeasure on the output device.

```r
library(ggforma)
library(ggplot2)
library(lattice)
library(patchwork)

# Install the optional gridGraphics package for Base R capture.
base.plot <- ~ {
  par(mar = c(4, 4.2, 2.4, 1))
  plot(mpg ~ wt, mtcars, type = "n", main = "Base R",
       xlab = "Weight (1,000 lb)", ylab = "Miles per gallon")
  region <- par("usr")
  rect(region[1], region[3], region[2], region[4], col = "#E4F0EA", border = NA)
  points(mpg ~ wt, mtcars, pch = 19, col = "#235641")
}
lattice.plot <- xyplot(
  mpg ~ wt, mtcars, main = "Lattice", xlab = "Weight (1,000 lb)",
  ylab = "Miles per gallon", col = "#0072B2", pch = 16,
  par.settings = list(panel.background = list(col = "#E7EDF7"))
)
ggplot.panel <- ggplot(mtcars, aes(wt, mpg)) +
  geom_point(colour = "#874E00", size = 2) +
  scale_y_continuous(labels = function(x) sprintf("%05.1f", x)) +
  labs(title = "ggplot2", x = "Weight (1,000 lb)", y = "Miles per gallon") +
  theme_forma() + theme(panel.background = element_rect(fill = "#FBF0D9", colour = NA))

png_device <- function(filename, width, height, bg = "white", ...) {
  ragg::agg_png(filename, width = width, height = height, units = "in",
                res = 144, background = bg)
}

render_example <- function(file, device = png_device) {
  plan <- align_forma(base.plot, lattice.plot, ggplot.panel,
                      slot = c(86, 68), axis = "y", device = device)
  panels <- plan$plots
  figure <- (panels[[1]] | panels[[2]] | panels[[3]]) +
    annotation_forma(title = "**Vehicle weight and fuel economy**",
                     caption = "**Source**: Motor Trend road tests (mtcars).")
  ggsave(file, figure, width = 11.4, height = 3.65, units = "in",
         device = device, bg = "white")
}

png.file <- file.path(tempdir(), "composition-alignment.png")
render_example(png.file)
png.file
```

For a vertical stack use axis = "x" and patchwork's / operator. This aligns the left and right edges. The individual axes retain their own labels and breaks.
