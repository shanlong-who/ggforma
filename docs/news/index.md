# Changelog

## ggforma 0.3.1

* On macOS, date labels now use the Core Foundation formatter directly.
  This avoids a preliminary ICU date call that could terminate R on
  Apple silicon. Other platforms continue to use stringi.

## ggforma 0.3.0

* Fixed tables with their own viewport or graphical parameters require
  cell layout. Measurement failures preserve the original drawing error
  even when warnings are errors. Two-element matrix slots retain their
  shape and report both dimensions on failure.

* Both fixed and adaptive layouts check that data panels fit their cells
  in both directions. Increasing the alignment tolerance cannot bypass
  the slot size check. Fixed-aspect pairs verify the final panel tracks
  and reject unsupported flexible rows and columns.
* Static managed children of native ggplots and gtables have the same
  coverage. Rotated placements report the enclosing page rectangle.
  External device conditions retain their classes and failure reports
  have stable table schemas even when the device cannot open.
* Rebuild old layouts from their inputs. Detailed checks warn about
  metadata-free fixed slots. Incompatible Base caches stop before any
  callback is repeated. Numeric grid indices and matrix insets from
  earlier versions remain supported.

* `forma_layout()` reads original and planned panel edges from a fixed
  alignment plan and page coordinates from a detailed draw report.
* `check_forma()` and `save_forma()` accept `details = TRUE`. Each managed
  panel placement has its own ID, dimensions, device information and
  solver metrics. Default return values are unchanged.
* Failed detailed draws carry a partial report. In particular,
  `ggforma_insufficient_space` identifies the requested and available
  dimensions of an undersized fixed slot. Known raster DPI changes warn.
* Base R, Lattice, ggplot2, gtable and manual Grid panels now share a
  measurement contract. A successful Base recording survives a failed
  grid preparation and is reused on retry. The adapters are internal.

## ggforma 0.2.3

* `check_forma()` tests a composition at its intended output size.
  `save_forma()` draws once and closes the device before moving the file
  into place. Existing files are protected by default.
* Failed panel draws now warn about incomplete output, even when a plot
  printer catches the error. Fixed slots report available dimensions and
  warn if the drawing device differs from the measurement device.

## ggforma 0.2.2

* `ggplus()` accepts `nrow` and optional fixed gaps between adjacent cells.
  Horizontal and vertical gaps can be specified separately in millimetres.
* Cell layouts with a gap allow patchwork to adapt rows and columns to
  fixed-aspect plots, including radar charts beside ordinary ggplots.
* Panel alignment supports a two-plot row with one fixed-aspect single-panel
  ggplot beside an unconstrained Base R, Lattice or ggplot graphic.

## ggforma 0.2.1

* `ggplus(align = "panel")` aligns regular grids of mixed graphics using the
  space available when the figure is drawn.
* Exact panel alignment starts Base R formulas and callbacks with compact
  margins. Explicit graphics settings take precedence. Small panels report
  their dimensions and the inputs that limit the available space.
* The composition guide shows how to preview and export the same aligned
  two-by-two grid and how to set fixed physical sizes when needed.

## ggforma 0.2.0

## Composition

* `as_forma()` and `ggassemble()` combine Base R, Lattice, ggplot2, Grid and
  patchwork graphics in cell layouts with native patchwork operators. Base R
  capture uses the optional 'gridGraphics' package.
* `align_forma()` matches physical data-panel edges for supported single-panel
  plots and returns the measured positions alongside the patchwork elements.
* `annotation_forma()` adds multilingual titles, plotmath, styled captions and
  native patchwork subplot tags. Its rich-text defaults work without supplying
  a theme.
* The composition guide includes examples for aligned PNG, SVG and PDF output.

## Radar

* `ggradar()` draws long or wide data with circular or polygonal grids and
  optional data labels. Axes can share a scale or have their own bounds and
  ticks. Each indicator keeps the same scale across facets.
* `radar_spec()` shares the scales and spoke order with `geom_radar()`,
  `stat_radar()`, `geom_radar_grid()` and `geom_radar_label()`.
* `ggradar()` supports per-indicator reference values and a shared interval band.
  Use `geom_radar_band()` for panel- or group-specific bounds. Missing data can
  leave gaps without closing across missing spokes.
* The Radar guide includes fixed-aspect composition and export examples.

## ggforma 0.1.0

* Initial release candidate for local review.
* Added shared statistical and layout engines for Mosaic plots, conditional and pairwise views, and Cartesian pies and rings. Optional fixed-margin simulations calibrate residual colours for supported frequency tables.
* Added rich-text and vector plotmath annotations, theme elements and measured text boxes, including opt-in mixed paragraphs.
* Added local dictionaries, locale-aware display formats, font and graphics-device diagnostics, and publication themes with categorical, sequential, diverging and greyscale options.
* Added seven user articles, a curated example gallery and a complete offline reference site for review.
