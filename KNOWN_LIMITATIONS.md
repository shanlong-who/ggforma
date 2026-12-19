# Composition limits

- Data panels must fit the assigned cell along both axes. The fixed-pair
  solver accepts one flexible row and column with full aspect respect.
  Use cell mode for other fixed tables and for fixed tables with their own viewport or graphical parameters. The 0.1 mm allowance for device
  rounding is independent of the requested alignment tolerance.
- Rotated page coordinates describe a bounding box. Grid can warn about
  clipping on rotated viewports. No placement report can verify the
  visibility of all labels, marks or dynamically drawn children.
- A cached Base recording from before 0.3.0 triggers a rebuild request
  before any callback runs. Detailed checks warn about older fixed slots
  without metadata. Ordinary drawing of these slots remains available.

- Layout reports describe managed fixed slots and adaptive panel grids
  found in the assembled Grid tree. External plots, custom drawing callbacks
  and elements generated later by other packages can be outside this scope.
  Rebuild plans from original inputs to inspect compositions made before 0.3.0.
- The position of a captured Base or Lattice panel is projected from its
  measured edges. The visible raster boundary can differ by several pixels.
  Check final files for clipping, glyph coverage and expected content.
- Single-panel alignment accepts a fixed-aspect ggplot in a two-plot
  adaptive row with a flexible companion. General facet alignment remains
  experimental and has no public API.

The package exports `as_forma()` and `ggassemble()` for cell layout and `align_forma()` for single-panel alignment. Base capture uses a same-session display list. The capture callback should draw one Base page and leave device management to the caller. Fonts and page-dependent labels should be reviewed at the final output size.

- The precise mode uses explicitly sized slots and an explicit device backend. A figure resized after planning must be generated again. Native paste-up through patchwork remains available for unequal layouts and nesting.
- Automatic alignment is scoped to single Base panels, filling Lattice panels and unconstrained ggplot panels. The two-plot exception above applies to fixed-aspect panels. A Base `asp = 1` fixture preserved equal units through replay. Other Base drawing operations, multiple pages and unusual figures depend on gridGraphics translation. The echoed Base panel locator depends on a viewport naming convention. The gtable adapter likewise expects a recognizable panel entry. Both report a missing or ambiguous panel.
- Plain Grid graphics may have no data rectangle. Explicit insets require edge positions that the caller knows. The solver rejects unrecognized or infeasible requests.
- Wrapped axes, legends and other internal items stay with the original object. Native collection and theme propagation apply only where the source structure permits them. Aligned wrappers freeze the graphic at the chosen viewport size.
- The device safety tests cover ordinary drawing functions and ordinary failures. Callbacks that themselves open or close devices or alter global options can have external side effects. Treat Base recordings as same-session inputs.
- Charts that originally include raster layers may retain them in vector containers. CJK and RTL output depends on local fonts and devices. The SVG and PDF proof is limited to the identified fixtures. See the [validation report](validation/layout-0.3.0/final-review.md) for platform and RStudio status.
- Publication annotation belongs to the top-level patchwork and requires room for the annotation rows and tags outside aligned children. Captions support ggforma's documented markup and plotmath subset. Availability of the installed text fonts and glyph support in the output device still apply.
- svglite 2.1.3 cannot paint positioned glyphs. In the R 4.3.0 fixture it wrote panels and tags and omitted shaped patchwork annotations. Use Cairo SVG or svglite 2.2.0 or newer for these figures. Rerun alignment for the replacement device and reopen the new export.
