# ggforma 0.3.0 pre-release review

The source integrates the README and figure at `7cc9a97e265e50468b68ff4dfed8b0bfa6f9d9f0`.
This record covers the local review and the follow-up to the first hosted checks.
It supersedes the [local candidate results](hardening.md).

## Defects reproduced and corrected

The [additional regression tests](../../tests/testthat/test-release-guardrails.R)
originally produced 12 failed expectations and one error.

* A half-size viewport on a fixed table produced panel heights of 45.4 and
  90.8 mm. Fixed tables with a custom viewport or graphical parameters
  now require cell layout. A flexible table with the same viewport
  remains supported.
* With warnings treated as errors, closing a locked scratch device could
  hide the original failure and leave a device open. Cleanup now preserves
  the drawing error and restores the previous device.
* A two-element matrix was accepted as a slot but its shortage was missing
  from diagnostic tables. Internal sizes now use numeric vectors while
  the returned plan preserves the original slot.

## Package checks

Windows 11 x64, R 4.6.2, ggplot2 4.0.4 and patchwork 1.3.2.
Both testthat runs passed 2,787 expectations without failures, errors,
warnings or skips. Regenerating help left all 176 package inputs unchanged.
The source archive built with nine vignettes. The installed package passed
`R CMD check --no-manual` with status OK and the four-device CI proof.

The 44 public functions from 0.2.2 retain their arguments and defaults.
New exports are `check_forma()`, `save_forma()` and `forma_layout()`.
Three stored 0.2.3 objects demonstrated ordinary reuse, explicit rejection
of incompatible Base recordings and a missing-metadata warning, respectively.

The 16 independent edge tables agreed with the 0.2.3 baseline. The nested
export matrix accepted all 16 valid cases and rejected all 12 undersized
cases. The largest vector discrepancy between a report and a measured edge
was below 0.003436 mm. The PNG alignment spread of up to 0.338667 mm
at 300 dpi remains a limitation of this fixture. The experimental facet
reader compared 96 edges. Facet alignment remains outside the public API.

Local pre-release build SHA-256
`650E0EE5679425C4F3A5B53B5880E8C2DCCC0A49EFEC8674D0203A49E7D4798D`.
Rebuilding the archive can change its metadata.

## Published package

Tag `v0.3.0` points to `e380f39727d1785a4b5a53e190e0f225e20109fe`.
The [Release](https://github.com/shanlong-who/ggforma/releases/tag/v0.3.0)
uses the shared source package from the [four CI checks](https://github.com/shanlong-who/ggforma/actions/runs/50451678341).
The SHA-256 of `ggforma_0.3.0.tar.gz` is
`ff9249d77854631d2f0244b143c3520c1bfa1ca50e405f25e7ed4d1be0618b38`.
It matches all four check artifacts and the public download.
The downloaded package installed with nine vignettes. Both the archive
and tag installations rendered a three-engine SVG with matching edges.

## Website checks

The pre-release site used installation from main. The public installation
guide now uses the [v0.3.0 tag](https://github.com/shanlong-who/ggforma/releases/tag/v0.3.0).
The [website check](site-check.R) validates the generated site with
`Rscript --vanilla validation/layout-0.3.0/site-check.R docs`.
It checked 110 pages, 4,621 local references including 862 fragments,
the search index, Markdown topic links, 36 topics per language and
22 examples. Both languages share the same downloadable figures.

The README examples, both homepage downloads, all 22 gallery scripts,
all three output formats for the four updated examples and the rendered
English and Chinese composition tutorials ran successfully. Chrome tested
both languages at 390 and 1,280 CSS pixels, including the comparison,
filtering, function lookup and the manual fallback for copying code.
The site build emitted a Fontconfig initialization message. The package
check did not report a warning.

## Hosted follow-up

In the [first run](https://github.com/shanlong-who/ggforma/actions/runs/50441271710)
Windows and Ubuntu passed with release R. On macOS, FreeType could not
open a system-reported PingFang face during vignette rebuilding. The
composition example and homepage download now probe readable glyphs
before selecting Chinese. The [font selection test](font-probe.R)
simulates an unreadable face, substitution, missing glyphs and a valid
font. The fallback uses English when no candidate qualifies.

Ubuntu R 4.3.0 passed all 2,786 expectations but reported a 5.5 MB
installation. The strict CI gate rejected this size note. The repository
README and its three figures now stay out of the installed package while
remaining in the repository and available to the website builder.
The local source archive decreased from 3,976,766 to 1,980,160 bytes.
The gate still requires a clean package check and zero skipped tests.

The local checks exclude physical phones, RStudio pane interactions,
the PDF reference manual, CRAN submission checks and hosted runners.
Consult the workflow run for the exact pushed revision for platform results.
