# ProjSubnacional <img src="man/figures/logo.png" align="right" height="139" alt="" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/youruser/ProjSubnacional/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/youruser/ProjSubnacional/actions/workflows/R-CMD-check.yaml)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html)
<!-- badges: end -->

> **Subnational Population Projection Methods for R**

`ProjSubnacional` provides a complete, hierarchy-aware workflow for small-area
demographic projections. It implements the standard mathematical growth models
and distributional methods used in applied demography, with built-in
hierarchical constraint enforcement (sub-area totals = major-area totals),
integer raking, and one-call HTML export.

---

## Installation

```r
# From GitHub
# install.packages("remotes")
remotes::install_github("youruser/ProjSubnacional")
```

---

## Key functions

| Function | Purpose |
|---|---|
| `exponential_model()` | Exponential growth model + Jan-1 temporal shift |
| `linear_model()` | Linear (arithmetic) growth model |
| `logistic_model()` | Logistic S-curve model with configurable K |
| `constant_share()` | Constant share distributional method |
| `share_of_growth()` | Share-of-growth distributional method |
| `methods_application()` | **Unified** batch application of all methods |
| `diagnostic()` | Summary statistics and cross-method comparison |
| `export_pop_html()` | Filterable HTML population table |
| `export_pop_analysis()` | Analysis summary list + optional CSV |
| `export_diagnostic_html()` | HTML diagnostic report with charts |

---

## Quick example — Panama (2023–2038)

```r
library(ProjSubnacional)
library(dplyr)

# Load built-in Panama data
data("Panama_Provincias_Proj")
data("Panama_Distrito_Census")
data("Panama_Corregimento_Census")

# Shift census populations to January 1st and project districts
# (see inst/examples/panama_projection_example.R for the full workflow)
results <- methods_application(
  sub_data     = Panama_Distrito_Census |>
                   filter(provincia == "Panama") |>
                   transmute(area = distrito, pop1 = pop_2010, pop2 = pop_2023),
  major_proj   = Panama_Provincias_Proj |>
                   filter(provincia == "Panama", year >= 2023),
  year1        = 2010,
  year2        = 2023,
  target_years = 2023:2038,
  k_factors    = c(1.5, 2, 3)
)

# Export to HTML
export_pop_html(results, file = "panama_districts.html",
                title = "Panama District Projections 2023-2038")
```

---

## Hierarchy workflow

```
Provincia  ──(constraint)──►  methods_application()  ──►  District projections
                                                                   │
                                                     constant_share() per District
                                                                   │
                                                     Corregimiento projections
```

1. **Temporal alignment** – shift census dates to a reference day with `shift_to_date(pop1, pop2, date1, date2)`, then pass the shifted values to `exponential_model()`
2. **Sub-area correction** – linearly correct sub-area census sums to match major-area projections
3. **District projection** – `methods_application()` (exponential + linear + logistic k1.5/k2/k3)
4. **Corregimiento distribution** – `constant_share()` using 2023 census proportions
5. **Diagnostics & export** – `diagnostic()`, `export_pop_html()`, `export_diagnostic_html()`

---

## Built-in data (Panama)

| Dataset | Description |
|---|---|
| `Panama_Provincias_Proj` | Provincial projections 2023–2038 |
| `Panama_Distrito_Census` | District census counts 2010 & 2023 |
| `Panama_Corregimento_Census` | Corregimiento census counts 2010 & 2023 |

---

## Spanish version

A Spanish-language companion package (`ProjSubnacionalES`) is planned,
providing Spanish function names and documentation. See
`inst/es/README_es.md` for the internationalisation strategy.

---

## License

MIT © ProjSubnacional Authors
