## Resubmission

This package was archived on CRAN on 2015-06-09 (last CRAN version 1.3). It has
since been completely rewritten and is actively maintained; all check errors
that led to archival have been resolved.

This submission (v1.16.1) consolidates the interface:

* Analyses go through four gateway functions (`genetic_diversity()`,
  `genetic_structure()`, `genetic_distance()`, `genetic_relatedness()`); the
  former standalone estimators are internal.
* Tests return standard `htest` objects, and result tables follow one column
  convention (`Stratum`, `from`/`to`, `statistic`, `p.value`), so output works
  with `broom::tidy()` and dplyr pipelines, including `group_by()`.
* New genetic-gravity tools for inferring the direction of gene flow from a
  Population Graph (`gravity_field()`, `source_sink_test()`, `ibgd()`,
  `genetic_distance(mode = "dcGD")`), with a new vignette and example data.
* `plot()` methods for Population Graphs and gravity fields return ggplot
  objects, and the source-sink surface can be exported as a grid or raster
  (`gravity_surface()`).
* Design diagnostics and a design-matched null for the directional tests
  (`popgraph_diagnostics()`, `popgraph_null()`), with per-stratum effective
  sizes fitted to observed diversity (`tune_Ne()`), and a much faster
  individual-based simulator (`simulate_pop()`).
* The Wright-Fisher generator behind `popgraph_null()` is exported
  (`wf_frequencies()`, `wf_genotypes()`) for simulating from a chosen
  migration matrix.
* Bandwidth-sensitivity tools: `neighbourhood_weights(bandwidth = )` and
  `neighbourhood_weights(perplexity = )`, with a `weights =` argument to
  `gravity_edges()`, `source_sink_scores()` and `source_sink_test()`.

The interface changes are listed in NEWS as [BREAKING] entries.

## Test environments

* macOS (aarch64-apple-darwin20), R 4.6.0: `devtools::check(cran = TRUE)` and
  `R CMD check --as-cran` with the remote incoming checks
* win-builder, R-release (R 4.6.2 ucrt, Windows Server 2022): 0 errors,
  0 warnings, 1 NOTE (CRAN incoming feasibility, see below)
* win-builder, R-devel (2026-11-17 r90926 ucrt, Windows Server 2022):
  0 errors, 0 warnings, 1 NOTE (CRAN incoming feasibility, see below)

## R CMD check results

0 errors | 0 warnings | 0 notes (local), apart from a local NOTE that HTML
Tidy is too old to validate the HTML manual.

Expected on CRAN incoming checks:

* checking CRAN incoming feasibility ... NOTE
  New submission. Package was archived on CRAN.
  "Nason" flagged as possibly misspelled in DESCRIPTION is an author surname
  in the cited reference (Dyer & Nason 2004).

## Reverse dependencies

There are no reverse dependencies: the package is not currently on CRAN, and
`tools::package_dependencies("gstudio", reverse = TRUE)` returns none.
