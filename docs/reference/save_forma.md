# Check or save a figure at its final size

Draw a composition on the target device. Use `check_forma()` to try a
layout without keeping a file. `save_forma()` performs its own checked
draw, so a separate check is optional.

## Usage

``` r
save_forma(
  filename,
  plot,
  width,
  height,
  device = NULL,
  dpi = 300,
  overwrite = FALSE,
  details = FALSE
)

check_forma(plot, width, height, device = grDevices::pdf, details = FALSE)
```

## Arguments

- filename:

  A single output path in an existing directory.

- plot:

  A patchwork, a wrapped element, a ggplot or a Grid grob.

- width, height:

  Positive output dimensions in millimetres.

- device:

  A function accepting named `file`, `width` and `height` arguments in
  inches, as in [`align_forma()`](align_forma.md). Open exactly one file
  device and leave it active. By default, checks use standard PDF and
  saves select standard PDF, svglite SVG or ragg PNG from the extension.
  Use the same opener and settings as for alignment.

- dpi:

  Resolution for the default PNG opener. Custom openers control their
  own resolution.

- overwrite:

  Allow replacement of an existing file after a successful render. If
  the file system cannot rename over it, the save fails.

- details:

  If true, collect the geometry of managed panels during this draw. No
  second draw is required.

## Value

Invisibly, `TRUE` for a successful check or the supplied filename for a
successful save. With `details = TRUE`, both return a
`forma_layout_report` containing `summary`, `layout`, `devices`,
`solver` and `diagnostics`. See [`forma_layout()`](forma_layout.md) for
coordinate conventions. A failed render still signals an error. Its
`report` field includes any completed measurements and the reason for
failure.

## Details

Fixed slots must fit their actual cells, including in nested layouts. A
printer can catch drawing errors and leave an empty or partial page.
These functions build the figure on the open device and draw its grob
directly. A save renders once to a temporary file in the destination
directory. Only a non-empty file from a successful draw and device close
is moved into place.

Errors, device close warnings and patchwork's "Dropping plots" warning
stop the check or save. Ordinary warnings such as small panels and
device changes remain warnings. Inspect the final figure for clipping,
font coverage and content omitted without an error. Custom openers and
plot callbacks must leave other devices untouched. Errors from a custom
opener retain their classes so an existing handler can recover. Detailed
reports use dimensions only from ggforma's own conditions. A failure
before the device opens has no measured page. The device table keeps its
usual columns even when it has zero rows.

## See also

[`align_forma()`](align_forma.md), [`ggplus()`](ggplus.md),
[`forma_device_info()`](forma_device_info.md)

## Examples

``` r
p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
figure <- ggplus(p, p, nrow = 1, align = "panel")
check_forma(figure, width = 180, height = 90)
save_forma(tempfile(fileext = ".pdf"), figure, width = 180, height = 90)
```
