# ggforma 0.3.0 after independent review

This local candidate is based on `b36834f7b8412ab81834fdf0e0d6db187900133f`
with uncommitted changes. The [previous record](README.md) retains the
pre-review results and explains the fixtures. The development version
remains 0.3.0. The public site and release history are unchanged.

## Regression coverage

| Test file | Failure the test must detect |
| --- | --- |
| [Geometry](../../tests/testthat/test-geometry-safety.R) | An absolute panel overflows a cell on either axis, a flexible track changes the fixed aspect, or a large tolerance permits overlap. Verify the previous output byte for byte after a rejected overwrite. |
| [Conditions and compatibility](../../tests/testthat/test-condition-compatibility.R) | A custom device field masks the original condition, an early failure changes the schema, a legacy callback runs again, or matrix insets change order. |
| [Placement](../../tests/testthat/test-placement-bounds.R) | A native parent hides a managed child, rotation loses a corner, old numeric indices break reports, or stored slots silently evade coverage checks. |

The added tests exposed failures on the pre-review implementation.
On Windows 11 x64, R 4.6.2, both the source and installed suites passed
2,769 expectations, up from 2,577. Both had zero failures, errors,
warnings and skips. The package built with all nine vignettes.
`R CMD check --no-manual` completed with status OK. All 174 staged
package files matched the checkout. Regenerating help left the package
inputs unchanged.

The saved 0.2.3 grid with numeric indices returned two placements.
A legacy Base recording raised `ggforma_legacy_recording` with rebuild
instructions. A fixed slot without metadata drew with a
`ggforma_untracked_slot` warning in detailed mode and no invented coordinates.

## Output and timing

All 16 independent edge tables matched their 0.2.3 counterparts byte
for byte. The largest vector report-to-file difference was below
0.003436 mm. The largest 300 dpi PNG alignment spread was 0.338667 mm,
unchanged from the baseline. The nested matrix accepted 16 valid
layouts with four panels each and rejected 12 insufficient allocations.
The separate facet experiment checked 96 edges across six SVG files.
It does not enable general facet alignment in the package.

Four fresh processes ran the [benchmark](benchmark.R) in order 0.3.0,
0.2.3, 0.2.3, 0.3.0. Each case ran once to warm up, then seven times
per process. The 48 planned rows had identical hashes across all runs.

| Case | 0.2.3 median (s) | 0.3.0 median (s) | Change |
| --- | ---: | ---: | ---: |
| Plan | 0.280 | 0.295 | +5.4% |
| Check a fixed composition | 0.140 | 0.145 | +3.6% |
| Check an adaptive composition | 0.335 | 0.345 | +3.0% |
| Include details for the adaptive composition | n/a | 0.330 | n/a |

All three comparable paths met the 15% target in this run. Small
differences between timings can reflect normal runtime variation.

## Bilingual preview

Build a fresh English pkgdown site with the candidate installed. From a
staged project root run the following commands using absolute paths to
the site and the checked source archive. Keep the site outside the
published directory. The overlay uses the reviewed gallery inputs and
the existing language evidence.

```sh
Rscript --vanilla pkgdown/site-bilingual/build.R SITE ARCHIVE
Rscript --vanilla validation/layout-0.3.0/site-check.R SITE ARCHIVE
```

[Site validation](site-check.R) passed for 110 pages, 4,654 local
references including 921 fragments, 36 topics per language and 22 shared
gallery examples. Each page links to its counterpart. All images have an
alt attribute. Decorative thumbnails use empty alt text next to a label.
The first preview exposed two links to the source vignette. The final
preview points both to the rendered guide.

Both composition guides ran from the rendered code blocks. Each produced
the three adaptive formats and the fixed PDF. Both diagnosed the narrow
example with 80 mm required and 58.07 mm available. Headless Chrome
checked the homepage comparison, gallery filters, manual copy fallback
and function finder at 390 and 1,280 CSS pixels in both languages.
The tests deliberately avoided writing to the system clipboard.

All 22 downloadable R scripts produced PNG output with the installed
candidate. The gallery retains the 18 previously reviewed sets of
artifacts with their software version records. The four composition
and radar sets were regenerated with 0.3.0. Unpacking the preview ZIP
reproduced all 377 site files with identical checksums.

## Scope and evidence

The current-source workflow builds a shared archive, verifies its digest
and checks it on Windows, macOS and Ubuntu, with an additional Ubuntu
job for R 4.3.0. The frozen 0.1.0 job is manual. Both YAML files parsed
locally and the installed-package proof ran on Windows with PDF, Cairo
PDF, svglite and ragg. Hosted jobs, other platforms, R 4.3.0, physical
phones, the RStudio plotting pane, PDF reference manual and CRAN checks
remain unverified. The local site check covers local links only.

| Local artifact | SHA-256 |
| --- | --- |
| Package input manifest | `DABB51CB3BA6A5594B39AE53E5D569DB7406DBAB5DE3516190915725670659C8` |
| Checked source archive | `ED7E6094B2CC4DF305A431FD8B7075BBC3A833331BD2F798C468B51E7133219F` |
| Local bilingual website ZIP | `0973E117BC0FFE7DD0F68B708AB1F9FEAB2C96C1EEB68494EC77EBF90EBB4806` |
