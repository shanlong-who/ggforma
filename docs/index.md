# ggforma

[![CRAN
0.1.0](https://img.shields.io/badge/CRAN-0.1.0-087F83)](https://CRAN.R-project.org/package=ggforma)
[![GitHub
0.3.1](https://img.shields.io/badge/GitHub-0.3.1-27649B)](https://github.com/shanlong-who/ggforma/releases/tag/v0.3.1)

Draw mosaic, pie and donut charts with multilingual labels and equations
in ggplot2. The GitHub release also aligns plots from Base R, lattice
and ggplot2.

[Gallery](https://shanlong-who.github.io/ggforma/gallery/index.html) ·
[中文图廊](https://shanlong-who.github.io/ggforma/zh/gallery/index.html)
· [Getting
started](https://shanlong-who.github.io/ggforma/articles/ggforma.html) ·
[Function
reference](https://shanlong-who.github.io/ggforma/reference/index.html)

![Three ggforma examples: a signed residual Mosaic, a donut showing
frequencies, and styled text with a vector
equation.](reference/figures/overview.png)

Three ggforma examples: a signed residual Mosaic, a donut showing
frequencies, and styled text with a vector equation.

## Installation

Use R 4.3.0 or later. Choose one version.

### CRAN 0.1.0

Install [ggforma from CRAN](https://CRAN.R-project.org/package=ggforma) for mosaic,
pie and donut charts, themes, translations and mathematical annotations.

```r
install.packages("ggforma")
```

### GitHub 0.3.1

For radar charts, cross-system alignment, layout reports and checked exports,
install [ggforma 0.3.1](https://github.com/shanlong-who/ggforma/releases/tag/v0.3.1).
Choose this version on macOS for date labels. It uses the native formatter
directly to avoid a crash on Apple silicon.
The full website and the examples below cover this version.

```r
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("shanlong-who/ggforma@v0.3.1", upgrade = "never")
packageVersion("ggforma")
```

For the mixed graphics and export examples, also install the optional
packages used for Base R capture, Lattice, PNG and SVG.

```r
install.packages(c("gridGraphics", "lattice", "ragg", "svglite"))
```

For the prebuilt vignettes, download the checked [R source package](https://github.com/shanlong-who/ggforma/releases/download/v0.3.1/ggforma_0.3.1.tar.gz)
and compare its SHA-256 with [SHA256SUMS.txt](https://github.com/shanlong-who/ggforma/releases/download/v0.3.1/SHA256SUMS.txt).
With the dependencies installed, run this in the download directory.

```r
install.packages("ggforma_0.3.1.tar.gz", repos = NULL, type = "source")
```

## Start with an ordinary ggplot

``` r

library(ggplot2)
library(ggforma)

cars <- transform(mtcars, cylinders = factor(cyl))
ggplot(cars, aes(wt, mpg, colour = cylinders, shape = cylinders)) +
  geom_point(size = 2.5) + scale_colour_forma() +
  labs(title = "Fuel economy by engine size",
       x = "Weight (1,000 lb)", y = "Miles per gallon") +
  theme_forma(preset = "report", grid = "y")
```

## One dataset, three graphics systems

The same 32 cars appear in each panel. Compare the vertical extent of
the plotting regions even though the titles, ticks and margins differ.

![Three aligned scatter plots of fuel economy against car weight, drawn
with Base R, Lattice and
ggplot2.](reference/figures/readme-graphics.png)

Three aligned scatter plots of fuel economy against car weight, drawn
with Base R, Lattice and ggplot2.

For Base R capture, install the optional `gridGraphics` package. Pass
the **formula directly** to [`ggplus()`](reference/ggplus.md) and set
`align = "panel"`. The gap is in millimetres.

``` r

# install.packages("gridGraphics")
library(ggplot2)
library(ggforma)
library(lattice)

base <- ~ plot(mtcars$wt, mtcars$mpg, pch = 16, col = "#0072B2",
               main = "Base R", xlab = "Weight (1,000 lb)", ylab = "Miles per gallon")
trellis <- lattice::xyplot(mpg ~ wt, mtcars, pch = 16, col = "#009E73",
                           main = "Lattice", xlab = "Weight (1,000 lb)", ylab = "Miles per gallon")
scatter <- ggplot(mtcars, aes(wt, mpg)) +
  geom_point(colour = "#D55E00", size = 2) +
  labs(title = "ggplot2", x = "Weight (1,000 lb)", y = "Miles per gallon") +
  theme_forma(preset = "report", grid = "y")
figure <- ggplus(base, trellis, scatter, ncol = 3, align = "panel", gap = 5)
figure
```

The preview uses an 11.5 × 3.65 inch canvas. Use `nrow` or `ncol` to
change the layout. Keep a radar chart in a flexible cell so its grid
stays circular.

### Using patchwork instead

Use [`as_forma()`](reference/as_forma.md) to bring a Base R or Lattice
plot into a patchwork. `|` makes a row, `/` makes a column and `+` adds
layouts and annotations.

``` r

scatter <- ggplot(mtcars, aes(wt, mpg)) + geom_point()
base <- as_forma(~ hist(mtcars$mpg, main = "Fuel economy"))
(base | scatter) + annotation_forma(
  title = "**Motor Trend** road tests", tag_levels = "A"
)
```

Use [`align_forma()`](reference/align_forma.md) to match the actual
data-panel edges of supported single-panel plots. Choose the target size
and device before measuring. The [composition
vignette](https://shanlong-who.github.io/ggforma/articles/composition.html)
shows the full workflow, including bilingual titles, a formula, subplot
tags and a rich-text footnote.

[Composition
guide](https://shanlong-who.github.io/ggforma/articles/composition.html)
·
[中文指南](https://shanlong-who.github.io/ggforma/zh/articles/composition.html)

## Inspect a layout before publication

Inspect a plan without redrawing it, then check the positions on a PDF
page. Dimensions and edge positions are in millimetres.

``` r

scatter <- ggplot(mtcars, aes(wt, mpg)) + geom_point()
plan <- align_forma(scatter, scatter + labs(title = "Fuel economy"),
                    slot = c(90, 65), axis = "y")
forma_layout(plan, stage = "original")
forma_layout(plan)
figure <- plan$plots[[1]] | plan$plots[[2]]
report <- check_forma(figure, width = 210, height = 90, details = TRUE)
forma_layout(report)
report$solver
save_forma(tempfile(fileext = ".pdf"), figure, width = 210, height = 90)
```

Plans use the lower left of each slot. Reports use the lower left of the
page. A native plot beside an aligned group stays outside the report.
Use `details = TRUE` in [`save_forma()`](reference/save_forma.md) to get
the report from the export itself. A separate check is optional. The
default protects existing files.

Fixed panel widths and heights must fit the actual cells. Increase the
page size or remove a fixed dimension if space runs out. A successful
check covers managed panel geometry. Inspect the exported text and marks
for clipping and font coverage. Rebuild older layouts from their
original graphics to enable full reporting and avoid reusing
session-bound recordings.

## Mosaic and Pie

[`ggmosaic()`](reference/ggmosaic.md) divides a contingency table into
areas. With zero gaps each tile’s area equals its observed share. Model
residuals add a signed measure of departure from the expected counts.
[`ggpie()`](reference/ggpie.md) accepts raw rows or a frequency column.
A named palette or fixed scale limits preserve the same category colours
across views.

``` r

eyes <- marginSums(HairEyeColor, c("Hair", "Eye"))
ggmosaic(eyes, shade = "hcl", cuts = c(2, 4), labeling = "border", label = NULL)

visits <- data.frame(site = c("N", "S"), count = c(60, 40))
ggforma::ggpie(visits, "site", "count", hole = 0.5, center_label = "100",
      .legend = TRUE, label = "percent")
```

## Radar profiles

Use [`ggradar()`](reference/ggradar.md) to compare profiles measured in
the same units. An explicit range makes separate figures comparable.

``` r

scores <- data.frame(site = c("A", "B"), detection = c(84, 66),
                     laboratory = c(63, 83), response = c(90, 62))
ggradar(scores, vars = c(detection, laboratory, response),
        group = site, limits = c(0, 100), grid = "circle")
```

For long data, use `axis` and `value` instead of `vars`. Choose
`missing = "gap"` to draw breaks where a measurement is unavailable. Use
the values along individual spokes to compare indicators. Use `facet` to
split panels with the same scale and `label = TRUE` to display the raw
values. For indicators measured in different units, pass a limits table
with `axis`, `lower` and `upper` columns. Add a `breaks` list-column to
set ticks on individual spokes. The same axis bounds and ticks apply in
every facet. For a layered ggplot, share a
[`radar_spec()`](reference/radar_spec.md) across
[`geom_radar()`](reference/geom_radar.md),
[`geom_radar_grid()`](reference/geom_radar_grid.md) and
[`geom_radar_label()`](reference/geom_radar.md). Use `reference` for
target values and `intervals` for an axis-keyed range that repeats in
every facet. Use [`geom_radar_band()`](reference/geom_radar_band.md)
with the shared specification to draw intervals that vary across panels
or series.

See the [radar
guide](https://shanlong-who.github.io/ggforma/articles/radar-plots.html).
Use [`ggassemble()`](reference/ggassemble.md) or patchwork `|`, `/` and
`+` to combine Radar with other plots. Keep Radar in a flexible layout
cell so its grid keeps its shape.

## Text, equations and language

Opt in to inline plotmath with `format = "mixed"`. The renderer measures
each equation on the drawing device and places it on the paragraph
baseline. Markdown remains the default for styled labels without inline
equations.

``` r

ggplot(mtcars, aes(wt, mpg)) + geom_point() +
  labs(title = "**Fuel economy** and $hat(beta)$") +
  theme(plot.title = element_markup(format = "mixed"))

visits <- data.frame(site = c("N", "S"), count = c(60, 40))
terms <- data.frame(variable = "site", id = c("N", "S"),
                    lang = "fr", label = c("Nord", "Sud"))
ggforma::ggpie(visits, "site", "count", .legend = TRUE) +
  locale_forma("fr", dictionary = terms)
```

Choose `theme_forma(preset = "journal")` for compact print figures or
match `mode = "dark"` on both theme and scale for slides. Use
[`font_check()`](reference/font_check.md) for the actual text and local
family and [`forma_device_info()`](reference/forma_device_info.md) for
the active device. Windows RStudio users can select the AGG graphics
backend for positioned glyphs.

Mosaic and Pie retain the original category identifiers when the
displayed language changes.

## Scope and acknowledgements

The package uses a documented subset of Markdown, inline HTML/CSS and
plotmath. Complex scripts require suitable installed fonts. Glyph
searchability and font embedding vary by device and document reader.
Native-reader review of the language samples is pending. The optional
ggplotly conversion exposes a smaller set of layout and typography
controls.

The MIT-licensed package builds on ggplot2, grid, systemfonts and
textshaping and uses vcd’s public conditional simulation interface for
optional calibrated shading. vcd informed the Mosaic design. ggtext and
ggtypst informed the review of rich text and mathematical graphics.
Included Unicode locale data have separate attribution and terms in the
installed COPYRIGHTS and UNICODE-LICENSE files. The maintainer supplied
the double-cat logo.

## Guides and support

Browse the [online
articles](https://shanlong-who.github.io/ggforma/articles/index.html)
for typography, languages, charts and graphics devices. If you built the
vignettes locally, use
[`vignette("ggforma", package = "ggforma")`](articles/ggforma.md).

Use `citation("ggforma")` to cite the package. For
[issues](https://github.com/shanlong-who/ggforma/issues), include the
example, device, fonts and
[`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html).
