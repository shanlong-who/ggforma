# Inspect the actual fonts and glyphs selected for a label

Shapes each complete string with the installed textshaping backend.
Compare the selected file and collection index for each glyph with the
primary matched face. Glyph ID zero indicates an unresolved glyph. A
result concerns this host and shaping backend. Device support and
reading quality require a rendered sample.

## Usage

``` r
font_check(text, family = "sans", warn = TRUE)
```

## Arguments

- text:

  Non-missing character strings.

- family:

  Requested local font family, or a generic family such as sans.

- warn:

  Issue an actionable warning for an absent family or missing glyph.

## Value

A data frame with glyph IDs, source clusters, actual font path and face
index, primary font, family availability, fallback and missing-glyph
flags. `resolved_family` names the physical family that supplied each
glyph and `primary_index` identifies the primary face in a font
collection. A registered family alias can select a face with a different
physical name. Query installed faces with
[`systemfonts::system_fonts()`](https://systemfonts.r-lib.org/reference/system_fonts.html)
and registered families with
[`systemfonts::registry_fonts()`](https://systemfonts.r-lib.org/reference/register_font.html).

## See also

[`forma_device_info()`](forma_device_info.md),
[`markup_grob()`](markup_grob.md).

## Examples

``` r
font_check("Quarter 1", "sans")
#>       label cluster glyph                          path index
#> 1 Quarter 1       1    52 C:\\WINDOWS\\Fonts\\arial.ttf     0
#> 2 Quarter 1       2    88 C:\\WINDOWS\\Fonts\\arial.ttf     0
#> 3 Quarter 1       3    68 C:\\WINDOWS\\Fonts\\arial.ttf     0
#> 4 Quarter 1       4    85 C:\\WINDOWS\\Fonts\\arial.ttf     0
#> 5 Quarter 1       5    87 C:\\WINDOWS\\Fonts\\arial.ttf     0
#> 6 Quarter 1       6    72 C:\\WINDOWS\\Fonts\\arial.ttf     0
#> 7 Quarter 1       7    85 C:\\WINDOWS\\Fonts\\arial.ttf     0
#> 8 Quarter 1       8     3 C:\\WINDOWS\\Fonts\\arial.ttf     0
#> 9 Quarter 1       9    20 C:\\WINDOWS\\Fonts\\arial.ttf     0
#>                         primary family_available fallback missing primary_index
#> 1 C:\\WINDOWS\\Fonts\\arial.ttf             TRUE    FALSE   FALSE             0
#> 2 C:\\WINDOWS\\Fonts\\arial.ttf             TRUE    FALSE   FALSE             0
#> 3 C:\\WINDOWS\\Fonts\\arial.ttf             TRUE    FALSE   FALSE             0
#> 4 C:\\WINDOWS\\Fonts\\arial.ttf             TRUE    FALSE   FALSE             0
#> 5 C:\\WINDOWS\\Fonts\\arial.ttf             TRUE    FALSE   FALSE             0
#> 6 C:\\WINDOWS\\Fonts\\arial.ttf             TRUE    FALSE   FALSE             0
#> 7 C:\\WINDOWS\\Fonts\\arial.ttf             TRUE    FALSE   FALSE             0
#> 8 C:\\WINDOWS\\Fonts\\arial.ttf             TRUE    FALSE   FALSE             0
#> 9 C:\\WINDOWS\\Fonts\\arial.ttf             TRUE    FALSE   FALSE             0
#>   resolved_family
#> 1           Arial
#> 2           Arial
#> 3           Arial
#> 4           Arial
#> 5           Arial
#> 6           Arial
#> 7           Arial
#> 8           Arial
#> 9           Arial
```
