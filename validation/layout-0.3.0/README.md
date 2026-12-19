# Layout validation for ggforma 0.3.0

See the [final review](final-review.md) for the checked source and public
site. The [hardening record](hardening.md) describes an earlier local
candidate. The results below document the implementation before review.

This is a local development record. The checkout is based on
`b36834f7b8412ab81834fdf0e0d6db187900133f` with uncommitted changes.
The comparison uses the preserved 0.2.3 inputs, including its local fixes.
The files in this directory are excluded from the source package.

See the [internal design](architecture.md) and the [scope of the facet
experiment](facet-prototype.md). The user guide is in
[composition.qmd](../../vignettes/composition.qmd).

## Package checks

Windows 11 x64, R 4.6.2, UTF-8, ggplot2 4.0.4, patchwork 1.3.2,
svglite 2.2.2. The package has no new runtime dependencies.

| Check | Observed result |
| --- | --- |
| 0.2.3 source tests | 2,171 expectations passed |
| 0.3.0 source tests | 2,577 passed, 0 failures, errors, warnings or skips |
| Installed package tests | 2,577 passed, 0 failures, warnings or skips |
| roxygen2 | Regeneration left the staged source unchanged |
| R CMD build --no-manual | Passed with all nine vignettes |
| R CMD check --no-manual | OK, 0 errors, warnings or notes, including examples and rebuilt vignettes |

The source and build copies matched all 171 manifest entries. All 50
pre-existing files under tests retained their baseline hashes. Only
`forma_layout` was added to the list of exported functions since 0.2.3.
The checks exclude the PDF reference manual, RStudio pane interactions,
Linux, macOS and CRAN submission checks.

## Independent file measurements

The readback uses distinct filled rectangles for Base, Lattice and
ggplot2. Each device draws a row and a stack, once with one constrained
axis and once with both. The latter check includes differences in panel
width and height. Every one of the 16 files returned the same panel
coordinates as its 0.2.3 counterpart. Each version also produced the
same 48 planned rows in the separate benchmark.

| Device | Maximum alignment difference (mm) | Maximum absolute report-to-file edge difference (mm) |
| --- | ---: | ---: |
| PDF | < 0.000001 | 0.003436 |
| Cairo PDF | < 0.000001 | 0.001194 |
| svglite | < 0.000001 | 0.002381 |
| ragg PNG, 300 dpi | 0.338667 | 0.213334 |

Bounds are rounded up. All twelve vector cases met both 0.02 mm limits.
For PNG, the comparison uses the baseline. A size spread includes both
edges. Rasterization and the colour reader can affect the location of
each boundary. No pixel compensation was added. These measurements apply
only to these fixtures. Avoid reusing a panel fill in a legend key.

## Nested export matrix

The upper group holds three aligned slots of 115 × 85 mm. The lower
plot is an ordinary ggplot. All 16 combinations of four measurement
devices and four output devices succeeded at 430 × 270 mm. Each file
contained all four panels and each report covered the three managed
slots. Each SVG had 60 points. PNG used 144 dpi in this test.
The 12 cross-device exports each warned for all three fixed slots.
No same-device export warned.

The three smaller page sizes were 353 × 186, 353 × 270 and 430 × 186 mm.
All 12 same-device checks failed with `ggforma_insufficient_space`,
retained a partial report and left no destination file. Additional tests
cover device closure, the preservation of existing files, failed
reporting, non-convergence, repeated input names, reuse of a grid after
a failed callback, changed DPI and device fallback.

## Timings

A first comparison during package checks showed 0.24, 0.12 and 0.28 s
for the baseline versus 0.31, 0.14 and 0.35 s for the candidate. That
run exceeded the 15% target and overlapped with other work. After checks
finished, four fresh processes ran in order 0.3.0, 0.2.3, 0.2.3, 0.3.0.
Each case had a warmup followed by seven timed calls per process. The
table pools those 14 observations per version and reports medians.

| Case | 0.2.3 (s) | 0.3.0 (s) | Change |
| --- | ---: | ---: | ---: |
| Plan three mixed panels | 0.260 | 0.275 | +5.8% |
| Check fixed composition | 0.125 | 0.120 | −4.0% |
| Check adaptive grid | 0.300 | 0.335 | +11.7% |
| Check adaptive grid with details | n/a | 0.330 | n/a |

All three default paths met the 15% target in the isolated comparison.
Treat small differences as timing noise. The detailed check returned a
13,568-byte report for this example. The plan's estimated object size
grew from 1,982,320 to 1,998,280 bytes. Peak memory usage was not measured. All four processes produced identical geometry CSVs.

## Reproduction

Use isolated working directories, separate R processes and matching
libraries. Use a fresh staged source directory per version. With R 4.6.2
and the local Quarto executable available, run `testthat::test_local()`
in a source copy. Build from its parent with `R CMD build --no-manual ggforma`.
Run `R CMD check --no-manual ggforma_0.3.0.tar.gz` on the resulting archive.

Run the following scripts by absolute path with `Rscript --vanilla`.
Each output directory must be new, except for the empty directory required
by the facet prototype. Use the reviewed external audit file
`audit/ggforma/experiments/R/helpers.R` for the two readback scripts.
They use the audit fixtures and file readers. No external audit files
are needed for the package tests.

| Script | Positional arguments | Output |
| --- | --- | --- |
| `benchmark.R` | staged package, output directory, 7 | Geometry, elapsed times, object sizes and session details |
| `readback.R` | staged package, output directory, audit helper | Figures, per-file edges and a summary table |
| `device-matrix.R` | staged 0.3.0 package, output directory, audit helper | 28 results and successful files with panel tables |
| `facet-prototype.R` | empty output directory | Six SVG pages and 96 edge comparisons |

Run the first two scripts on both versions. Compare the two
`geometry.csv` files and the 16 pairs of individual edge tables.
The facet prototype also rejects five invalid key sets. The largest
edge discrepancy in the six SVGs was below 0.00237 mm.

## Evidence identifiers

All hashes use SHA-256. A fresh build can change archive metadata.

| Artifact | Hash |
| --- | --- |
| Preserved 0.2.3 input ZIP | `FF9C1BF88FE5F94B0F6A72B0D526EA2543A48A0E45172DEF3C975E90AC789C94` |
| 0.3.0 source manifest CSV | `03F5C729D1098F072FA1904460729893E4C9F3BF6E51B8D81EBB39CF505EE574` |
| Tested 0.3.0 source tarball | `D82A6843DADC2B6CA7674BAD1040A6A51B73F52D72BA40D1F8A56CB89E2550D8` |
| Benchmark geometry CSV | `A9C13A786BF13A747E12F97FAE621B8B74C18A35BDA4BC2DA2868EAF444A5181` |
| External audit helper | `1971E5825DD442F39A052DE34B2DE69D5B25C07A0654FDECC8553D06EBFD942D` |
