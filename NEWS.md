# ProjSubnacional 0.1.0

## Initial release

### New functions

* `exponential_model()` — exponential growth model with optional Jan-1
  temporal shift of census populations.
* `linear_model()` — linear (arithmetic) growth model.
* `logistic_model()` — logistic S-curve model with configurable carrying
  capacity (`k_factor` or explicit `k_value`).
* `constant_share()` — constant-share distributional method. Shares are
  computed directly from `sub_pop` (no `major_pop_ref` argument needed).
  Integer raking via Hamilton method.
* `share_of_growth()` — share-of-growth distributional method. Major-area
  totals derived internally from `sum(sub_pop1)` / `sum(sub_pop2)`.
  Integer raking via Hamilton method.
* `methods_application()` — unified batch function applying all projection
  methods with hierarchical constraints. Includes:
  - `Exponential` — exponential growth on absolute populations.
  - `Linear_abs`  — linear growth on absolute populations.
  - `Linear_shr`  — linear growth on population shares, back-transformed
    to absolute via the major-area projection.
  - `ShareOfGrowth` — share-of-growth distributed by inter-censal growth
    proportions (`include_share_of_growth = TRUE`).
  - `Logistic_abs_L{lo}_U{hi}` — logistic on absolute populations with
    asymmetric bounds as multipliers of each sub-area's `pop2`.
  - `Logistic_shr_L{lo}_U{hi}` — logistic on population shares with
    asymmetric bounds as multipliers of each sub-area's share at `year2`.
  Replaces the original `methods_application()` + `methods_application_n()`.
* `diagnostic()` — summary statistics and cross-method comparison.
* `export_pop_html()` — filterable HTML population table.
* `export_pop_analysis()` — interactive HTML analytics dashboard with 5 tabs
  (Overview, Method Comparison, Growth Analysis, Distribution, Data Table),
  built with Plotly.js, DT, and jsonlite. New interface uses `df`, `area_vars`,
  `census_data`, `path`, `file_name`, `title` arguments.
* `export_diagnostic_html()` — HTML diagnostic report with ggplot2 charts
  (requires `base64enc` for embedded images).

### Built-in data

* `Panama_Provincias_Proj` — Panama provincial projections 2023-2038.
* `Panama_Distrito_Census` — Panama district census counts 2010 & 2023.
* `Panama_Corregimento_Census` — Panama corregimiento census counts 2010 & 2023.

### Bug fixes

* `.rake_round()`: fixed `NAs not allowed in subscript assignment` error
  when input vector contained `NA`, `Inf`, or `-Inf` values.

### Other

* Full Roxygen2 documentation for all exported functions.
* Comprehensive unit tests via `testthat` (>= 3.0.0).
* `globalVariables()` declarations to suppress R CMD check NOTEs for
  dplyr/ggplot2 bare column names.
* GitHub Actions CI (R CMD check on Ubuntu, Windows, macOS).
* pkgdown documentation website configuration.
* Spanish translation infrastructure in `inst/es/`.
