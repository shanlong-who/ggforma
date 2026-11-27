# Align a 2 × 2 grid with ggplus()

Base R, Lattice and two ggplot2 styles show the same height and weight data. In each row the top and bottom edges line up. In each column the left and right edges line up.

![Align a 2 × 2 grid with ggplus()](../gallery/figures/composition-alignment.png)

## Try the example

Install gridGraphics to capture Base R plots. Pass the four original plots to ggplus() and set ncol = 2 and align = "panel". The script saves a PNG and leaves the figure available for preview and export.

```r
library(ggforma)
library(ggplot2)
library(lattice)
library(patchwork)

# Install gridGraphics for Base R capture.
p1 <- ~plot(women)
p2 <- xyplot(weight ~ height, data = women)
p3 <- ggplot(women, aes(height, weight)) + geom_point()
p4 <- p3 + theme_forma()
figure <- ggplus(p1, p2, p3, p4, ncol = 2, align = "panel")

# Enter figure in the R console to preview it.

render_example <- function(file, device = ragg::agg_png) {
  ggsave(file, figure, width = 190, height = 150, units = "mm",
         device = device, dpi = 144, bg = "white")
}

png.file <- file.path(tempdir(), "composition-alignment.png")
render_example(png.file)
png.file
```

Base R drawings start with compact margins. Any par() settings in your drawing code take precedence. A panel narrower or shorter than 15 mm triggers a warning with its size and the limiting plots.

## Preview and export the same figure

Enter this line in the R console. The panels are measured again when the Plots pane changes size.

```r
figure
```

Export the same object with the overall figure dimensions. No per-panel slot is needed.

```r
ggsave("women-aligned.png", figure, width = 190, height = 150,
       units = "mm", dpi = 144, device = ragg::agg_png)
ggsave("women-aligned.svg", figure, width = 190, height = 150,
       units = "mm", device = svglite::svglite)
ggsave("women-aligned.pdf", figure, width = 190, height = 150,
       units = "mm", device = grDevices::cairo_pdf)
```

## Keep a fixed size or use patchwork operators

Use `align_forma()` when each child needs a fixed physical width and height or when you want to inspect the measured edges. Use `|` for a row, `/` for a stack and `+` to add an annotation. You can also combine an entire `ggplus()` grid with another plot.

```r
plan <- align_forma(p1, p2, p3, p4, axis = "both", slot = c(80, 65))
p <- plan$plots
fixed <- ((p[[1]] | p[[2]]) / (p[[3]] | p[[4]])) +
  plot_annotation(title = "Height and weight")
ggsave("women-fixed.pdf", fixed, width = 174, height = 148,
       units = "mm", device = grDevices::pdf)
```
