# TODO — test coverage work (2026-12-01)

## Status

Line coverage (`covr::package_coverage()`) went from **89.9% → 99.3%**.
138 of 162 files in `R/` are at 100% (was 34); only 2 files are below 90%.
`devtools::test()`: 2,625 expectations, 0 failures.

To re-measure on another machine:

```r
cov <- covr::package_coverage( "." )
covr::percent_coverage( cov )
covr::zero_coverage( cov )   # remaining uncovered lines
covr::report( cov )          # interactive line-by-line HTML
```

## Done in this pass (uncommitted at time of writing)

### Bugs found by the new tests and fixed in `R/`

- [x] `read_population()` CDPOP reader (`.read_cdpop()`):
  - failed with only one non-locus column (`drop = FALSE` missing);
  - column regex `L[[:digit:]]A…` missed locus numbers ≥ 10
    (now `^L[[:digit:]]+A[[:digit:]]+$`);
  - unanchored `grep("L1")` also took `L10A*`, `L11A*`, … columns
    (now `^L<i>A`).
- [x] `.read_structure()`: "more than 1 row" check could never fire — a single
  data row collapsed to a one-column frame (`drop = FALSE`).
- [x] `multilocus_assignment()`: a missing genotype crashed
  (`object 'f' not found`) on the first locus, or reused the previous locus's
  probability on later ones. Missing loci now contribute a factor of 1.
- [x] `directional_test()`: unnamed graphs were named only *after*
  `graph_asymmetries()`, which fails on unnamed graphs; naming moved first.
- [x] `distance_to_covariance()`, `lag_matrix()`: `|` → `||`, so non-square
  input gets the intended error rather than "non-conformable arrays".
- [x] `write_popgraph()`: deprecated `igraph::write.graph()` →
  `igraph::write_graph()`; `NAMESPACE` regenerated with `devtools::document()`.
- [x] Removed dead internal `.relatedness_kronecker()` from
  `R/genetic_relatedness.R` (no callers anywhere).

### Tests

- New tests appended to the existing `tests/testthat/test-<function>.R` files.
- New files: `test-hes.R`, `test-hos.R`, `test-asymmetry_network.R`,
  `test-centroid.R`, `test-gravity_internals.R`,
  `test-locus_subsample_null.R`.
- Shared fixtures in `tests/testthat/helper-coverage.R`
  (`small_pops()`, `geo_popgraph()`, `chain_graph()`, `null_design_data()`).
- Failure paths forced with `testthat::local_mocked_bindings()`
  (`asymmetry_ci()` bootstraps, `asymmetry_network()` rewiring,
  `locus_subsample_null()` graph failures).

## Still to do

### Small bugs noticed, not yet fixed

- [x] `read_population()` "Big Column Import" progress (> 499 loci):
  `ctr` starts at 0 and only increments when `> 0`, so the counter never
  advances and the closing `]` is never printed.
- [x] `to_kml()` with no `file` returns the placeholder string
  `"the graph contents"` instead of the KML text.
- [x] `popgraph()`: `pcfit$x[, pcfit$sdev > tol]` drops to a vector when only
  one rotated variable survives (needs `drop = FALSE`). Also needed
  `drop = FALSE` on `pop.means[groups, ]`, both `X.s$v[, 1:rank]`, and in
  `centroid_variance()`.

### Dead / unreachable branches (remove, or leave and accept < 100%)

- [x] `Hes()`: the `is.null(stratum)` branches (stratum is always set by
  `.detect_stratum()` with a default).
- [x] `genetic_diversity()`: final "not recognized" `stop()` — modes are
  validated earlier ("Unrecognized mode passed to genetic_diversity()").
- [x] `partition()`: `grouped_df` branch (`.plain_df()` already ungroups).
- [x] `frequency_matrix()`: `missing(x)` check after `x` is already used
  (moved to the top rather than removed).
- [x] `to_geojson()`: no-properties branch (`name` is always a property).
  Rewritten 2026-12-02: features are built as separate node / edge lists
  and joined with `paste( collapse = ",\n" )`, so the output is always
  valid JSON. Fixed a zero-edge graph (`1:nrow(dfe)` ran on rows 1 and 0,
  writing NA / empty features), string escaping and NA -> `null` via
  `jsonlite`; edges keep lowercase `from` / `to` as properties.
- [x] Same zero-length `1:n` pattern elsewhere (2026-12-02): `to_json()`
  (also rewritten with `jsonlite`), `decorate_graph()`
  matrix branch, `edge_contortion()` (vectorized), `spiderplot_data()`
  (vectorized with `match()`), and a `bins` length check in
  `genetic_autocorrelation()`. `to_html()` never passed
  `forJS = TRUE`, so its page had no `myjson` to parse; removed it (and
  `write_popgraph( format = "html" )`, `to_json( forJS = )` and the D3
  templates). The other `1:K`
  loops count strata / loci / individuals and are never zero there.
- [x] `mutate_loci()`: `any(is.na(locus_cols))` — `column_class()` never
  returns `NA` now.

### Remaining coverage gaps

- [ ] `msr_null()` / `.mem_basis()` (84%): branch for more than one null
  eigenvalue is not reached by the current disconnected-graph test.
- [ ] "Package not installed" `stop()`s (gifski, ggraph, terra, leaflet,
  leaflet.minicharts, kinship2) — only reachable when the package is
  missing; probably leave as is.

### Before committing

- [x] Run `devtools::check( cran = TRUE )`: 0 errors | 0 warnings | 0 notes
  (after adding `withr` to Suggests).
- [x] Consider a NEWS entry for the bug fixes above.
- [ ] Delete this file (or move items to issues) once done.
