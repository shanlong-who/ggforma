# Add multilingual labels or mathematical formulas to a plot

Both layers understand x, y and label. Size uses millimetres, as in
ggplot2 text layers. Family, colour, alpha, fontface, hjust, vjust and
angle are aesthetics. Markup also supports lineheight. Reading direction
affects text alone. Data positions pass through the panel coordinates.
Use `geom_markup_label()` for a measured, padded box with a mapped fill.
The border is a fixed colour. Box width, padding and radius use grid
units. Line alignment is independent of the hjust and vjust anchor
aesthetics.

## Usage

``` r
geom_markup(
  mapping = NULL,
  data = NULL,
  stat = "identity",
  position = "identity",
  ...,
  format = "markdown",
  width = NULL,
  lang = NULL,
  text_direction = "auto",
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE,
  align = "left",
  paragraph_spacing = 0
)

geom_markup_label(
  mapping = NULL,
  data = NULL,
  stat = "identity",
  position = "identity",
  ...,
  format = "markdown",
  width = NULL,
  lang = NULL,
  text_direction = "auto",
  padding = grid::unit(1.5, "mm"),
  radius = grid::unit(1, "mm"),
  border = "grey50",
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
)

geom_formula(
  mapping = NULL,
  data = NULL,
  stat = "identity",
  position = "identity",
  ...,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
)

annotate_markup(
  x,
  y,
  label,
  ...,
  format = "markdown",
  width = NULL,
  lang = NULL,
  text_direction = "auto"
)

annotate_formula(x, y, label, ...)
```

## Arguments

- mapping:

  Set of aesthetic mappings created by
  [`aes()`](https://ggplot2.tidyverse.org/reference/aes.html). If
  specified and `inherit.aes = TRUE` (the default), it is combined with
  the default mapping at the top level of the plot. You must supply
  `mapping` if there is no plot mapping.

- data:

  The data to be displayed in this layer. There are three options:

  If `NULL`, the default, the data is inherited from the plot data as
  specified in the call to
  [`ggplot()`](https://ggplot2.tidyverse.org/reference/ggplot.html).

  A `data.frame`, or other object, will override the plot data. All
  objects will be fortified to produce a data frame. See
  [`fortify()`](https://ggplot2.tidyverse.org/reference/fortify.html)
  for which variables will be created.

  A `function` will be called with a single argument, the plot data. The
  return value must be a `data.frame`, and will be used as the layer
  data. A `function` can be created from a `formula` (e.g.
  `~ head(.x, 10)`).

- stat:

  The statistical transformation to use on the data for this layer. When
  using a `geom_*()` function to construct a layer, the `stat` argument
  can be used to override the default coupling between geoms and stats.
  The `stat` argument accepts the following:

  - A `Stat` ggproto subclass, for example `StatCount`.

  - A string naming the stat. To give the stat as a string, strip the
    function name of the `stat_` prefix. For example, to use
    [`stat_count()`](https://ggplot2.tidyverse.org/reference/geom_bar.html),
    give the stat as `"count"`.

  - For more information and other ways to specify the stat, see the
    [layer
    stat](https://ggplot2.tidyverse.org/reference/layer_stats.html)
    documentation.

- position:

  A position adjustment to use on the data for this layer. This can be
  used in various ways, including to prevent overplotting and improving
  the display. The `position` argument accepts the following:

  - The result of calling a position function, such as
    [`position_jitter()`](https://ggplot2.tidyverse.org/reference/position_jitter.html).
    This method allows for passing extra arguments to the position.

  - A string naming the position adjustment. To give the position as a
    string, strip the function name of the `position_` prefix. For
    example, to use
    [`position_jitter()`](https://ggplot2.tidyverse.org/reference/position_jitter.html),
    give the position as `"jitter"`.

  - For more information and other ways to specify the position, see the
    [layer
    position](https://ggplot2.tidyverse.org/reference/layer_positions.html)
    documentation.

- ...:

  Additional layer parameters or fixed aesthetics.

- format:

  Input grammar. Use `"plain"` for literal text, `"markdown"` for the
  documented markup subset, or `"mixed"` for markup with plotmath. In
  mixed mode a matched pair of single dollar signs encloses an inline
  expression. A display expression occupies its own block.

- width:

  Optional scalar grid unit for language-aware line wrapping.

- lang:

  Optional ICU locale or BCP 47 language tag for line breaks.

- text_direction:

  Base reading direction, auto, ltr or rtl.

- na.rm:

  If `FALSE`, the default, missing values are removed with a warning. If
  `TRUE`, missing values are silently removed.

- show.legend:

  logical. Should this layer be included in the legends? `NA`, the
  default, includes if any aesthetics are mapped. `FALSE` never
  includes, and `TRUE` always includes. It can also be a named logical
  vector to finely select the aesthetics to display. To include legend
  keys for all levels, even when no data exists, use `TRUE`. If `NA`,
  all levels are shown in legend, but unobserved levels are omitted.

- inherit.aes:

  If `FALSE`, overrides the default aesthetics, rather than combining
  with them. This is most useful for helper functions that define both
  data and aesthetics and shouldn't inherit behaviour from the default
  plot specification, e.g.
  [`annotation_borders()`](https://ggplot2.tidyverse.org/reference/annotation_borders.html).

- align:

  Alignment of lines, one of left, center and right.

- paragraph_spacing:

  Additional space between paragraphs, in big points.

- padding:

  A scalar grid unit or four units in top, right, bottom, left order.

- radius:

  A scalar nonnegative grid unit for corner rounding.

- border:

  Fixed outline colour of a boxed label. Set to NA for a transparent
  outline.

- x, y:

  Position in grid units, or a number in normalized parent units.

- label:

  One character string. For formulas use one plotmath string or a
  length-one expression.

## Value

A ggplot2 layer.

## See also

[`markup_grob()`](markup_grob.md), [`formula_grob()`](formula_grob.md),
[`element_markup()`](element_markup.md).

## Examples

``` r
ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
  ggplot2::geom_point() + annotate_formula(4, 30, "frac(x[i], sigma)")

labels <- data.frame(x = 1:2, y = 1, site = c("**North**", "**South**"),
                     expression = c("x[1]", "x[2]"))
p <- ggplot2::ggplot(labels, ggplot2::aes(x, y)) +
  geom_markup(ggplot2::aes(label = site)) +
  geom_markup_label(ggplot2::aes(y = y + 1, label = site), fill = "grey95") +
  geom_formula(ggplot2::aes(y = y - 1, label = expression)) +
  annotate_markup(1.5, 2.5, "Two **sites**")
ggplot2::layer_data(p, 1L)[c("x", "y", "label")]
#>   x y     label
#> 1 1 1 **North**
#> 2 2 1 **South**
```
