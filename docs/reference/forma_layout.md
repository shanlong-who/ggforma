# Inspect the geometry of managed data panels

Read the measurements from a fixed alignment plan or one checked draw.
This function does not open a device or redraw the figure.

## Usage

``` r
forma_layout(x, stage = NULL)
```

## Arguments

- x:

  A result from [`align_forma()`](align_forma.md) or a detailed report
  from [`check_forma()`](save_forma.md) or
  [`save_forma()`](save_forma.md).

- stage:

  For a plan use `"original"` or `"planned"` (the default). For a report
  the only stage is `"rendered"` (the default).

## Value

A data frame with one row per managed panel occurrence. All lengths are
in millimetres from the lower left of the slot (plans) or page
(reports). Use `occurrence_id` within a report. The graphic index
identifies an input within its own group. Names are labels and can
repeat. Unavailable coordinates are missing.

## Details

Only fixed alignment slots and adaptive panel grids managed by ggforma
contribute rows. Native plots outside them may draw successfully with no
rows. A report records the panel viewport where available or projects
the measured or manual edges from the actual slot on the page. These are
physical layout coordinates, not independent file readback. A failed
draw can have rendered, failed and unmeasured rows. A rotated placement
reports the axis-aligned bounding box of its four corners on the page.
Clipping and visibility are separate. Static managed children of a
ggplot are included. Children created dynamically by other drawing code
can be outside this report. Recreate older plans to include their
metadata. A pre-0.3.0 fixed slot without metadata draws with a warning
during a detailed check.

The `measurement_source` is `measured` or `manual` in a plan. In a
report, `viewport` uses the output table's panel viewport, `projected`
places captured edges in the actual slot and `manual` uses supplied
insets. `parent_id` is a local path, not a key across devices or changes
in the composition.

Join a report's `solver` and `devices` tables by `occurrence_id`. The
residual is the maximum discrepancy from the target edges along
constrained dimensions, measured before export. Iterations count size
adjustments. Analytical fixed-aspect fits have no iterative residual or
convergence flag. A missing DPI means that it was unavailable or not
applicable. Device names cannot identify every font setting.

## Examples

``` r
p <- ggplot2::ggplot(women, ggplot2::aes(height, weight)) + ggplot2::geom_point()
plan <- align_forma(p, p, slot = c(90, 65), axis = "y")
forma_layout(plan, "original")
#>   graphic_id source_index input_name occurrence_id panel_id parent_id  engine
#> 1         g1            1       <NA>            o1       p1      plan ggplot2
#> 2         g2            2       <NA>            o2       p1      plan ggplot2
#>      stage  role row col  left_mm right_mm bottom_mm   top_mm width_mm
#> 1 original panel  NA  NA 13.57513 88.06697  11.25738 63.06697 74.49184
#> 2 original panel  NA  NA 13.57513 88.06697  11.25738 63.06697 74.49184
#>   height_mm coordinate_space measurement_source   status
#> 1  51.80959             slot           measured original
#> 2  51.80959             slot           measured original
forma_layout(plan)
#>   graphic_id source_index input_name occurrence_id panel_id parent_id  engine
#> 1         g1            1       <NA>            o1       p1      plan ggplot2
#> 2         g2            2       <NA>            o2       p1      plan ggplot2
#>     stage  role row col  left_mm right_mm bottom_mm   top_mm width_mm height_mm
#> 1 planned panel  NA  NA 13.57513 88.06697  11.25738 63.06697 74.49184  51.80959
#> 2 planned panel  NA  NA 13.57513 88.06697  11.25738 63.06697 74.49184  51.80959
#>   coordinate_space measurement_source  status
#> 1             slot           measured planned
#> 2             slot           measured planned
figure <- plan$plots[[1]] | plan$plots[[2]]
report <- check_forma(figure, 210, 90, details = TRUE)
forma_layout(report)
#>   graphic_id source_index input_name occurrence_id panel_id parent_id  engine
#> 1         g1            1       <NA>            o1       p1    page/3 ggplot2
#> 2         g2            2       <NA>            o2       p1   page/10 ggplot2
#>      stage  role row col   left_mm  right_mm bottom_mm   top_mm width_mm
#> 1 rendered panel  NA  NA  22.04164  96.53349  23.75738 75.56697 74.49184
#> 2 rendered panel  NA  NA 125.10862 199.60046  23.75738 75.56697 74.49184
#>   height_mm coordinate_space measurement_source   status
#> 1  51.80959             page           viewport rendered
#> 2  51.80959             page           viewport rendered
```
