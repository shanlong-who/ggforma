# Inspect the active R graphics device

Call this while the target device is active. With no device open, the
capability is unknown. The query leaves the current device unchanged.
The capability comes from `grDevices::dev.capabilities("glyphs")`. Font
coverage, font embedding and text search require additional checks.
Standalone plotmath and statistical geometry use separate device
facilities.

## Usage

``` r
forma_device_info()
```

## Value

A one-row data frame with the device name, device number, active state,
positioned-glyph capability (TRUE, FALSE or NA) and advice.

## See also

[`font_check()`](font_check.md), [`markup_grob()`](markup_grob.md).

## Examples

``` r
forma_device_info()
#>                    device number active positioned_glyphs
#> 1 agg_record_8c9419374b4d      2   TRUE              TRUE
#>                                                                                    advice
#> 1 The device reports positioned glyph support. Use font_check() to inspect font coverage.
```
