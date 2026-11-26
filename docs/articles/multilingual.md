# Multilingual visualization

A language tag controls display and formatting. Category IDs continue to
control colours, grouping and ordering. The runtime uses local
dictionaries and local fonts. A match in a translation dictionary does
not establish font coverage or linguistic correctness.

``` r

library(ggplot2)
library(ggforma)
trips <- data.frame(site = c("N", "S"), n = c(60, 40))
words <- data.frame(variable = "site", id = rep(c("N", "S"), 2),
                    lang = rep(c("en", "fr"), each = 2),
                    label = c("North", "South", "Nord", "Sud"))
base <- ggpie(trips, "site", "n", .legend = TRUE, label = "percent")
english <- base + locale_forma("en", dictionary = words)
french <- base + locale_forma("fr", dictionary = words)
french
```

![](multilingual_files/figure-html/unnamed-chunk-1-1.png)

``` r

fields <- c("slice", "count", "prop", "start", "end", "fill")
stopifnot(identical(get_layer_data(english, 1)[fields], get_layer_data(french, 1)[fields]))
```

## Locale, format and font

``` r

forma_format(12345.6, "number", lang = "fr")
```

    [1] "12 345,6"

``` r

forma_format(0.125, "percent", lang = "ar")
```

    [1] "١٢٫٥٪"

``` r

forma_format(as.Date("2026-11-26"), "date", lang = "en", date_format = "yyyy-MM-dd")
```

    [1] "2026-11-26"

``` r

diagnosis <- font_check("ABC 2026", family = "sans")
head(diagnosis[c("path", "index", "fallback", "missing")])
```

                               path index fallback missing
    1 C:\\WINDOWS\\Fonts\\arial.ttf     0    FALSE   FALSE
    2 C:\\WINDOWS\\Fonts\\arial.ttf     0    FALSE   FALSE
    3 C:\\WINDOWS\\Fonts\\arial.ttf     0    FALSE   FALSE
    4 C:\\WINDOWS\\Fonts\\arial.ttf     0    FALSE   FALSE
    5 C:\\WINDOWS\\Fonts\\arial.ttf     0    FALSE   FALSE
    6 C:\\WINDOWS\\Fonts\\arial.ttf     0    FALSE   FALSE

For a mixed-language label, pass the actual string to
[`font_check()`](../reference/font_check.md). Its output identifies the
face file used, its collection index and glyph coverage. A generic
family such as sans resolves differently across machines. A regional CJK
family may be necessary for the desired traditional or simplified
letterforms. No fonts are bundled.

Arabic, Hebrew and mixed numbers rely on paragraph-level bidi
resolution. `text_direction` sets the base direction. It never reverses
an axis by itself. Paint-only changes preserve joined clusters in the
tested Arabic and Devanagari examples. Lao and Thai use ICU dictionary
break opportunities. The final appearance depends on face, script, width
and device. Native-reader review remains pending for the multilingual
release fixtures.

Dictionary authors can supply contextual tables or named vectors.
Missing translations use the configured fallback; repeated translated
names can represent different IDs. The bundled five-language statistical
glossary has limited coverage and still needs specialist review. There
is no automatic translation service.
