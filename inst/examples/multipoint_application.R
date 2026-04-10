# =============================================================================
# Multi-Point Methods Application — Practical Example
# ProjSubnacional
# =============================================================================
#
# This script demonstrates the multi-point fitting capability of
# methods_application() using the synthetic 3-level hierarchy dataset
# (Region -> Province -> Municipality) with 5 census points:
#   1980-10-15 | 1991-06-01 | 2000-03-22 | 2010-11-07 | 2022-01-01
#
# The script compares four fitting strategies side-by-side:
#   A) 2 points  (n_points = 2):  only 2010 and 2022 (original behaviour)
#   B) 3 points  (n_points = 3):  2000, 2010, 2022
#   C) 5 points  (n_points = Inf): all 5 censuses
#
# For logistic models, both estimation methods are applied:
#   - "linear_transform" (LT): OLS on the logit-transformed data
#   - "nls":  non-linear least squares (K estimated jointly when n >= 3)
#
# Projection horizon: 2022-2037 (15 years)
# =============================================================================

library(ProjSubnacional)
library(dplyr)

cat("Multi-Point Subnational Projection — Practical Example\n")
cat(strrep("=", 60), "\n\n")

# =============================================================================
# 0.  Helper functions (self-contained dataset builder + raking)
# =============================================================================

# Robust Hamilton largest-remainder rounding.
# Uses double arithmetic throughout to avoid 32-bit integer overflow,
# which can occur when populations (integer) are multiplied by large factors.
.rake <- function(x, target) {
  target  <- round(as.numeric(target))          # double — no overflow risk
  x       <- as.numeric(x)                      # double — safe arithmetic
  x[!is.finite(x)] <- 0
  floored <- floor(x)
  deficit <- target - sum(floored)
  # Guard: deficit must be finite and positive before calling seq_len()
  if (!is.finite(deficit) || deficit <= 0)
    return(as.integer(floored))
  n_adj <- min(as.integer(round(deficit)), length(floored))
  if (n_adj > 0L) {
    idx <- order(x - floored, decreasing = TRUE)
    floored[idx[seq_len(n_adj)]] <- floored[idx[seq_len(n_adj)]] + 1
  }
  as.integer(floored)
}

# =============================================================================
# 1.  Build synthetic census dataset (5 time points)
# =============================================================================
cat("--- Step 1: Build synthetic census dataset ---\n")

set.seed(2024)
census_yrs <- c(1980L, 1991L, 2000L, 2010L, 2022L)
census_dates <- c("1980-10-15","1991-06-01","2000-03-22","2010-11-07","2022-01-01")

# Region raw populations (exponential growth with period-specific rates)
region_raw <- data.frame(
  region   = c("North",   "Central",  "South"),
  pop_1980 = c(280000L,   520000L,    190000L),
  stringsAsFactors = FALSE
)
rates <- rbind(c(0.022,0.025,0.020,0.018),
               c(0.018,0.020,0.015,0.012),
               c(0.008,0.005,0.007,0.010))
ivs <- list(c(1980,1991),c(1991,2000),c(2000,2010),c(2010,2022))
for (j in seq_along(ivs)) {
  cy_from <- ivs[[j]][1]; cy_to <- ivs[[j]][2]
  region_raw[[paste0("pop_",cy_to)]] <- as.integer(
    round(region_raw[[paste0("pop_",cy_from)]] * exp(rates[,j]*(cy_to-cy_from)))
  )
}

# Province census (3 per region)
prov_meta <- data.frame(
  region      = rep(c("North","Central","South"), each=3),
  province    = c("N-Alta","N-Costa","N-Valle",
                  "C-Metro","C-Sur","C-Norte",
                  "S-Llanos","S-Sierra","S-Costa"),
  share_base  = c(0.45,0.35,0.20, 0.55,0.28,0.17, 0.40,0.38,0.22),
  share_drift = c(+0.002,+0.001,-0.003, -0.001,+0.002,-0.001,
                  -0.001,+0.002,-0.001),
  stringsAsFactors = FALSE
)

prov_pop <- prov_meta[, c("region","province")]
for (cy in census_yrs) {
  col <- paste0("pop_",cy)
  prov_pop[[col]] <- NA_integer_
  for (rg in unique(prov_meta$region)) {
    pm   <- prov_meta[prov_meta$region == rg, ]
    rtot <- region_raw[[col]][region_raw$region == rg]
    yrs  <- cy - 1980
    shr  <- pmax(pm$share_base + pm$share_drift * yrs, 0.05)
    shr  <- shr / sum(shr)
    pops <- .rake(shr * rtot, rtot)
    prov_pop[[col]][prov_pop$region == rg] <- pops
  }
}

cat(sprintf("  Regions: 3 | Provinces: %d | Census points: %d\n\n",
            nrow(prov_pop), length(census_yrs)))

# =============================================================================
# 2.  Temporal alignment — shift all 5 census dates to January 1st
# =============================================================================
cat("--- Step 2: Temporal alignment (all censuses -> Jan-1) ---\n")

# shift_to_date() estimates the rate from the exact census dates and shifts
# pop1 to ref_day of year(date1). We use the adjacent pair for each census.
shift_to_date_fn <- function(pop_vec, date_from, date_to) {
  res <- shift_to_date(
    pop1 = pop_vec[1], pop2 = pop_vec[2],
    date1 = date_from, date2 = date_to,
    ref_day = "01/01"
  )
  res$pop1_shifted
}

# Build a wide data frame with Jan-1 shifted populations for each census year
prov_j1 <- prov_pop
for (k in seq_along(census_yrs)) {
  cy   <- census_yrs[k]
  col  <- paste0("pop_", cy)
  # Use the adjacent pair for rate estimation (forward pair when possible)
  if (k < length(census_yrs)) {
    cy2   <- census_yrs[k + 1]
    col2  <- paste0("pop_", cy2)
    d1    <- census_dates[k]
    d2    <- census_dates[k + 1]
  } else {
    # Last point: use backward pair
    cy2   <- census_yrs[k - 1]
    col2  <- paste0("pop_", cy2)
    d1    <- census_dates[k - 1]
    d2    <- census_dates[k]
  }
  for (i in seq_len(nrow(prov_pop))) {
    p1 <- prov_pop[[col]][i]
    p2 <- prov_pop[[col2]][i]
    if (k < length(census_yrs)) {
      prov_j1[[col]][i] <- as.integer(round(shift_to_date_fn(c(p1,p2), d1, d2)))
    } else {
      # Last census (2022-01-01 is already Jan-1, no shift needed)
      prov_j1[[col]][i] <- p1
    }
  }
}

cat("  Temporal alignment complete.\n\n")

# =============================================================================
# 3.  Region projections (exponential, 2010->2022)
# =============================================================================
cat("--- Step 3: Region projections 2022-2037 ---\n")

target_years <- 2022:2037
year1 <- 2010L; year2 <- 2022L

region_proj_list <- list()
for (rg in region_raw$region) {
  p1_rg <- sum(prov_j1$pop_2010[prov_j1$region == rg])
  p2_rg <- sum(prov_j1$pop_2022[prov_j1$region == rg])
  proj  <- exponential_model(p1_rg, p2_rg, 2010L, 2022L, target_years)
  proj$region <- rg
  region_proj_list[[rg]] <- proj
}
region_proj <- bind_rows(region_proj_list) |> select(region, year, population)

cat("  Region projections at 2037:\n")
region_proj |> filter(year==2037) |>
  mutate(population = format(population, big.mark=",")) |>
  print(row.names=FALSE)
cat("\n")

# =============================================================================
# 4.  Correct province census sums to match region totals at each census year
# =============================================================================
# The region total at each census year is derived from the sum of prov_j1,
# which was aligned to region_raw (which in turn drives region_proj).
# We cannot use region_proj for year 2010 because it only covers 2022-2037.
# Instead, we compute the target total per region directly from region_raw
# (shifted to Jan-1 the same way as the provinces, i.e. using the province
# sums as the shifted totals).
cat("--- Step 4: Province census correction ---\n")

for (rg in unique(prov_j1$region)) {
  for (cy in c(2010L, 2022L)) {
    col  <- paste0("pop_", cy)
    idx  <- prov_j1$region == rg

    # Current (shifted) province sum for this region and census year
    psum <- sum(prov_j1[[col]][idx])
    if (psum == 0) next

    # Target total: use region_proj for 2022 (it is the base year);
    # for 2010, use the province sum itself as the target (already
    # derived from region_raw with the same growth rates), so the
    # correction factor is 1 — but we still apply it to enforce
    # integer consistency via .rake().
    rtot <- if (cy == 2022L) {
      region_proj$population[region_proj$region == rg &
                              region_proj$year   == cy]
    } else {
      # For census years not in region_proj: use region_raw values
      # (raw, not shifted — the shift changes individual provinces but
      # the regional sum correction at 2010 ensures internal consistency)
      region_raw[[paste0("pop_", cy)]][region_raw$region == rg]
    }

    if (length(rtot) == 0 || !is.finite(rtot) || rtot == 0) next

    prov_j1[[col]][idx] <- .rake(as.numeric(prov_j1[[col]][idx]) * rtot / psum,
                                  rtot)
  }
}
cat("  Correction complete.\n\n")

# =============================================================================
# 5.  Build sub_data with HISTORY LIST-COLUMN for multi-point fitting
# =============================================================================
cat("--- Step 5: Build sub_data with history list-column ---\n")

# sub_data must have: area, pop1 (2010), pop2 (2022), history (list-column)
# history[[i]] = data frame(year, population) with all 5 Jan-1 shifted censuses

regions_vec <- unique(prov_j1$region)
sub_data_full <- prov_j1 |>
  transmute(
    region   = region,
    area     = province,
    pop1     = pop_2010,
    pop2     = pop_2022,
    # history list-column: one data frame per province with 5 census points
    history  = lapply(seq_len(nrow(prov_j1)), function(i) {
      data.frame(
        year       = census_yrs,
        population = as.numeric(c(
          prov_j1$pop_1980[i], prov_j1$pop_1991[i], prov_j1$pop_2000[i],
          prov_j1$pop_2010[i], prov_j1$pop_2022[i]
        )),
        stringsAsFactors = FALSE
      )
    })
  )

cat(sprintf("  sub_data: %d provinces with 5-point history each.\n\n",
            nrow(sub_data_full)))

# =============================================================================
# 6.  Run methods_application() with three n_points strategies
# =============================================================================
cat("--- Step 6: Running projections with 3 fitting strategies ---\n\n")

logistic_cfg <- list(
  list(lower = 0.0, upper = 1.5, bound_type = "absolute"),
  list(lower = 0.0, upper = 2.0, bound_type = "absolute"),
  list(lower = 0.8, upper = 1.2, bound_type = "absolute"),
  list(lower = 0.0, upper = 1.5, bound_type = "share"),
  list(lower = 0.0, upper = 2.0, bound_type = "share"),
  list(lower = 0.8, upper = 1.2, bound_type = "share")
)

run_for_region <- function(rg, n_pts, log_method = "both") {
  sub   <- sub_data_full |> filter(region == rg)
  major <- region_proj   |> filter(region == rg) |> select(year, population)

  methods_application(
    sub_data               = sub,
    major_proj             = major,
    year1                  = year1,
    year2                  = year2,
    target_years           = target_years,
    n_points               = n_pts,
    logistic_bounds        = logistic_cfg,
    include_exponential    = TRUE,
    include_linear         = TRUE,
    include_share_of_growth = TRUE,
    round_result           = TRUE
  ) |> mutate(region = rg, n_points_used = n_pts)
}

# Strategy A: 2 points (n_points = 2) — original behaviour
cat("  A) Fitting with 2 points (2010 + 2022)...\n")
proj_2pt <- bind_rows(lapply(regions_vec, run_for_region, n_pts = 2))
cat(sprintf("     Models: %s\n\n",
            paste(sort(unique(proj_2pt$model)), collapse=", ")))

# Strategy B: 3 most-recent points (2000, 2010, 2022)
cat("  B) Fitting with 3 points (2000 + 2010 + 2022)...\n")
proj_3pt <- bind_rows(lapply(regions_vec, run_for_region, n_pts = 3))
cat(sprintf("     Models: %d unique models\n\n", length(unique(proj_3pt$model))))

# Strategy C: all 5 points
cat("  C) Fitting with all 5 points (1980-2022)...\n")
proj_5pt <- bind_rows(lapply(regions_vec, run_for_region, n_pts = Inf))
cat(sprintf("     Models: %d unique models\n\n", length(unique(proj_5pt$model))))

# Combined results
all_proj <- bind_rows(proj_2pt, proj_3pt, proj_5pt)

# =============================================================================
# 7.  Constraint verification
# =============================================================================
cat("--- Step 7: Constraint verification (province sums = region projection) ---\n")

check <- all_proj |>
  group_by(region, model, year, n_points_used) |>
  summarise(prov_sum = sum(population), .groups = "drop") |>
  left_join(region_proj |> rename(region_total = population),
            by = c("region","year")) |>
  mutate(diff = prov_sum - region_total)

max_diff <- max(abs(check$diff))
cat(sprintf("  Maximum absolute difference across all methods/years: %d\n", max_diff))
stopifnot("All province totals must equal region projections" = max_diff <= 1L)
cat("  Constraint check PASSED.\n\n")

# =============================================================================
# 8.  Comparison: 2-point vs 5-point projections at horizon year
# =============================================================================
cat("--- Step 8: Comparison at horizon year (2037) ---\n\n")

horizon <- all_proj |>
  filter(year == 2037) |>
  group_by(region, area, n_points_used, model) |>
  summarise(population = sum(population), .groups = "drop")

# Show spread across methods for each fitting strategy
spread_summary <- horizon |>
  group_by(region, area, n_points_used) |>
  summarise(
    min_pop  = min(population),
    mean_pop = round(mean(population)),
    max_pop  = max(population),
    range    = max(population) - min(population),
    cv_pct   = round(100 * sd(population) / mean(population), 1),
    .groups  = "drop"
  ) |>
  arrange(region, area, n_points_used)

cat("  Spread across methods at 2037 (by fitting strategy):\n")
spread_summary |>
  mutate(across(c(min_pop, mean_pop, max_pop, range),
                ~ format(., big.mark=","))) |>
  select(region, area, n_points=n_points_used,
         min=min_pop, mean=mean_pop, max=max_pop,
         range, CV=cv_pct) |>
  print(row.names=FALSE)

# Show difference between 2pt and 5pt mean projection per area
cat("\n  Mean projection change: 2-point vs 5-point (Exponential model):\n")
exp_comparison <- all_proj |>
  filter(year == 2037, grepl("Exponential", model)) |>
  select(region, area, n_points_used, population) |>
  tidyr::pivot_wider(names_from = n_points_used,
                     values_from = population,
                     names_prefix = "n") |>
  mutate(diff_5v2 = `nInf` - `n2`,
         pct_diff = round(100 * diff_5v2 / `n2`, 2)) |>
  arrange(region, area)

cat("  (positive = 5pt projects MORE than 2pt)\n")
exp_comparison |>
  mutate(across(c(`n2`,`n3`,`nInf`,diff_5v2),
                ~ format(., big.mark=","))) |>
  select(region, area, `2pt`=`n2`, `3pt`=`n3`, `5pt`=`nInf`,
         `Diff 5-2`=diff_5v2, `%`=pct_diff) |>
  print(row.names=FALSE)

# =============================================================================
# 9.  Logistic: linear_transform vs nls comparison
# =============================================================================
cat("\n--- Step 9: Logistic LT vs NLS comparison at 2037 ---\n\n")

logistic_comp <- all_proj |>
  filter(year == 2037,
         n_points_used == Inf,
         grepl("Logistic", model)) |>
  mutate(
    method_type = ifelse(grepl("Logistic", model), "LT", "NLS"),
    bound_spec  = sub("Logistic_(lt|nls)_(abs|shr)_", "", model),
    bound_spec  = sub("_npt$", "", bound_spec)
  ) |>
  group_by(region, area, method_type, bound_spec) |>
  summarise(population = sum(population), .groups = "drop") |>
  tidyr::pivot_wider(names_from = method_type, values_from = population) |>
  mutate(diff_NLS_LT = NLS - LT,
         pct_diff    = round(100 * diff_NLS_LT / LT, 2)) |>
  arrange(region, area, bound_spec)

cat("  Sample: N-Alta province, all bound configurations\n")
logistic_comp |>
  filter(area == "N-Alta") |>
  mutate(across(c(LT, NLS, diff_NLS_LT), ~ format(., big.mark=","))) |>
  select(bound_spec, LT, NLS, `Diff NLS-LT`=diff_NLS_LT, `%`=pct_diff) |>
  print(row.names=FALSE)

# =============================================================================
# 10.  Diagnostic analysis
# =============================================================================
cat("\n--- Step 10: Diagnostic (5-point results) ---\n")

diag_5pt <- diagnostic(
  proj_data = proj_5pt,
  base_year = year2,
  verbose   = FALSE
)

cat("  Mean annual growth rates by model (5pt, all regions):\n")
diag_5pt$growth_rates |>
  group_by(model) |>
  summarise(mean_agr = round(mean(growth_rate_pct, na.rm=TRUE), 3),
            .groups = "drop") |>
  arrange(model) |>
  print(row.names=FALSE)

# =============================================================================
# 11.  Export
# =============================================================================
cat("\n--- Step 11: Exporting results ---\n")

# 11a. Filterable table — 2-point results (reference)
export_pop_html(
  proj_data = proj_2pt,
  file      = "multipt_2point_projections.html",
  title     = "Province Projections — 2-Point Fitting (Reference)",
  subtitle  = "Using 2010 and 2022 only"
)

# 11b. Filterable table — 5-point results
export_pop_html(
  proj_data = proj_5pt,
  file      = "multipt_5point_projections.html",
  title     = "Province Projections — 5-Point Fitting (All Censuses)",
  subtitle  = "Using 1980, 1991, 2000, 2010, 2022 | LT + NLS logistic"
)

# 11c. Diagnostic report — 5-point
export_diagnostic_html(
  proj_data    = proj_5pt,
  file         = "multipt_5point_diagnostic.html",
  title        = "Province Projection Diagnostics — 5-Point Fitting",
  base_year    = year2,
  horizon_year = max(target_years)
)

# 11d. Interactive dashboard — 5-point
proj_5pt_dash <- proj_5pt |>
  rename(date = year, method = model, area1 = region, area2 = area) |>
  select(area1, area2, date, method, population)

export_pop_analysis(
  df        = proj_5pt_dash,
  area_vars = c("area1", "area2"),
  path      = ".",
  file_name = "multipt_5point_dashboard",
  title     = "Province Projections — Multi-Point Fitting Dashboard"
)

cat("Files generated:\n")
cat("  - multipt_2point_projections.html\n")
cat("  - multipt_5point_projections.html\n")
cat("  - multipt_5point_diagnostic.html\n")
cat("  - multipt_5point_dashboard.html\n")

cat("\nScript complete.\n")
