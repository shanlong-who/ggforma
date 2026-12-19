# Compose and align plots with ggplus()

## Align a 2 × 2 grid with ggplus()

Base R, Lattice and two ggplot2 styles show the same height and weight data. Set nrow to 2 and use gap to add 4 mm between columns and 6 mm between rows. The data panels align in both directions.

![Align a 2 × 2 grid with ggplus()](../gallery/figures/composition-alignment.png)

Install gridGraphics for Base R capture. Pass the four original plots to ggplus(). With nrow = 2, ggplus() works out the number of columns. Set gap = c(x = 4, y = 6) for 4 mm between columns and 6 mm between rows.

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
```

Base R drawings start with compact margins. Any par() settings in your drawing code take precedence. A panel narrower or shorter than 15 mm triggers a warning with its size and the limiting plots.

## Check a layout at its final size

Run the four-plot example above. Enter `figure` in the R console to preview it. The panel grid measures again when you resize the Plots pane. Try [check_forma()](../reference/save_forma.html) to test a 190 × 150 mm PDF page without keeping a file.

```r
check <- check_forma(figure, width = 190, height = 150,
                     device = grDevices::cairo_pdf, details = TRUE)
positions <- forma_layout(check)
positions[c("occurrence_id", "engine", "row", "col", "width_mm", "height_mm")]
check$diagnostics
```

Read [forma_layout()](../reference/forma_layout.html) in millimetres from the lower left of the page. Each managed placement has its own `occurrence_id`. Use that ID to join the device and solver tables within this report. Captured panels use projected edges. Ordinary plots outside the managed grid can draw without appearing in the table.

## Save the figure

[save_forma()](../reference/save_forma.html) checks the drawing during export, so a separate check is optional. The PDF example uses the same device as the check. PNG uses ragg and SVG uses svglite.

```r
saved <- save_forma("women-aligned.pdf", figure, width = 190, height = 150,
                    device = grDevices::cairo_pdf, details = TRUE)
saved$summary
saved$devices
save_forma("women-aligned.png", figure, width = 190, height = 150, dpi = 144)
save_forma("women-aligned.svg", figure, width = 190, height = 150)
```

Choose new filenames when repeating this example. Set `overwrite = TRUE` only if you intend to replace a file. Open each export and check the labels, glyphs and any clipping.

## Give each plot a fixed slot

Use [align_forma()](../reference/align_forma.html) for fixed physical dimensions. Its original and planned edges start at each slot’s lower left. Leave room for the outer title and margins. Use the same device for measurement and export. This example uses the default PDF device for both.

```r
plan <- align_forma(p1, p2, p3, p4, axis = "both", slot = c(80, 65))
forma_layout(plan, "original")
forma_layout(plan, "planned")
p <- plan$plots
fixed <- ((p[[1]] | p[[2]]) / (p[[3]] | p[[4]])) +
  plot_annotation(title = "Height and weight")
save_forma("women-fixed.pdf", fixed, width = 220, height = 200)
```

### Diagnose a page that is too narrow

Here the page is too narrow for two 80 mm slots. Catch the size error and compare the requested and available cell widths. Increase the page width or rebuild the plan with smaller slots.

```r
result <- tryCatch(
  check_forma(fixed, width = 120, height = 200, details = TRUE),
  ggforma_insufficient_space = function(e) e$report
)
result$diagnostics[c("message", "required_width_mm", "available_width_mm")]
```

When upgrading from an earlier version, rebuild saved plans and grids from their original inputs. Keep Base recordings in the same R session.

## Align a radar chart with a Base R scatter plot

The radar compares average scores for two clinic networks. The Base R scatter plot shows scores by clinic. The radar stays circular, and the shaded data panels line up at the top and bottom.

![Align a radar chart with a Base R scatter plot](../gallery/figures/composition-radar-base.png)

Use a one-sided formula for the Base R scatter plot. Install gridGraphics for Base R capture.

```r
library(ggforma)
library(ggplot2)

clinics <- data.frame(
  Network = rep(c("North", "South"), each = 8),
  Coverage = c(69, 78, 85, 79, 89, 85, 82, 91, 53, 62, 64, 69, 72, 75, 77, 78),
  Testing = c(60, 62, 65, 70, 73, 65, 72, 75, 68, 70, 74, 75, 74, 82, 83, 89),
  Outreach = c(77, 83, 86, 82, 89, 88, 78, 85, 70, 76, 78, 72, 81, 77, 83, 81),
  Followup = c(62, 77, 75, 63, 85, 80, 73, 88, 54, 61, 58, 69, 67, 72, 70, 73)
)
profiles <- aggregate(. ~ Network, clinics, mean)
colours <- setNames(forma_palette(9)[c(6, 7)], c("North", "South"))
radar <- ggradar(profiles, vars = c(Coverage, Testing, Outreach, Followup),
                 group = Network, limits = c(0, 100), grid = "circle") +
  labs(title = "Average clinic profiles") +
  theme(panel.background = element_rect(fill = "#EEF6F4", colour = NA))

# Install gridGraphics for Base R capture.
scatter <- ~{
  par(mar = c(3.6, 3.8, 2.5, 0.8), mgp = c(2.15, 0.65, 0),
      las = 1, cex = 0.85, tcl = -0.2)
  plot(Followup ~ Coverage, data = clinics, type = "n", bty = "n",
       main = "Clinic scores · Base R", xlab = "Coverage score", ylab = "Follow-up score")
  region <- par("usr")
  rect(region[1], region[3], region[2], region[4], col = "#F1F5FA", border = NA)
  points(Followup ~ Coverage, data = clinics, pch = 16, col = colours[clinics$Network])
}

figure <- ggplus(radar, scatter, nrow = 1, align = "panel", gap = 4)

# Enter figure in the R console to preview it.
render_example <- function(file, device = NULL, overwrite = FALSE) {
  save_forma(file, figure, width = 150, height = 110,
             device = device, dpi = 144, overwrite = overwrite, details = TRUE)
}

png.file <- tempfile("composition-radar-base-", fileext = ".png")
report <- render_example(png.file)
stopifnot(report$summary$rendered_panels == 2L)
png.file
```

Use nrow = 1, align = "panel" and gap = 4. This layout pairs one single-panel fixed-aspect ggplot with one flexible plot. The two plots can swap places. The 4 mm gap adds space between the cells, alongside room for axes and margins.


## Align a radar chart with a Lattice scatter plot

The radar compares average scores for two clinic networks. The Lattice scatter plot shows scores by clinic. The radar stays circular, and the shaded data panels line up at the top and bottom.

![Align a radar chart with a Lattice scatter plot](../gallery/figures/composition-radar-lattice.png)

Pass the original xyplot() object and set aspect = "fill" so the scatter panel can adjust its height.

```r
library(ggforma)
library(ggplot2)
library(lattice)
library(grid)

clinics <- data.frame(
  Network = rep(c("North", "South"), each = 8),
  Coverage = c(69, 78, 85, 79, 89, 85, 82, 91, 53, 62, 64, 69, 72, 75, 77, 78),
  Testing = c(60, 62, 65, 70, 73, 65, 72, 75, 68, 70, 74, 75, 74, 82, 83, 89),
  Outreach = c(77, 83, 86, 82, 89, 88, 78, 85, 70, 76, 78, 72, 81, 77, 83, 81),
  Followup = c(62, 77, 75, 63, 85, 80, 73, 88, 54, 61, 58, 69, 67, 72, 70, 73)
)
profiles <- aggregate(. ~ Network, clinics, mean)
colours <- setNames(forma_palette(9)[c(6, 7)], c("North", "South"))
radar <- ggradar(profiles, vars = c(Coverage, Testing, Outreach, Followup),
                 group = Network, limits = c(0, 100), grid = "circle") +
  labs(title = "Average clinic profiles") +
  theme(panel.background = element_rect(fill = "#EEF6F4", colour = NA))

scatter <- xyplot(Followup ~ Coverage, data = clinics, aspect = "fill",
                  main = "Clinic scores · Lattice",
                  xlab = "Coverage score", ylab = "Follow-up score",
                  panel = function(x, y, subscripts, ...) {
                    grid.rect(gp = gpar(fill = "#F1F5FA", col = NA))
                    panel.xyplot(x, y, pch = 16, col = colours[clinics$Network[subscripts]], ...)
                  }, par.settings = list(axis.line = list(col = "transparent")))

figure <- ggplus(radar, scatter, nrow = 1, align = "panel", gap = 4)

# Enter figure in the R console to preview it.
render_example <- function(file, device = NULL, overwrite = FALSE) {
  save_forma(file, figure, width = 150, height = 110,
             device = device, dpi = 144, overwrite = overwrite, details = TRUE)
}

png.file <- tempfile("composition-radar-lattice-", fileext = ".png")
report <- render_example(png.file)
stopifnot(report$summary$rendered_panels == 2L)
png.file
```

Use nrow = 1, align = "panel" and gap = 4. This layout pairs one single-panel fixed-aspect ggplot with one flexible plot. The two plots can swap places. The 4 mm gap adds space between the cells, alongside room for axes and margins.


