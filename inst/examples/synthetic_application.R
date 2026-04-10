# =============================================================================
# Synthetic Data Application Script
# ProjSubnacional — 3-level hierarchy example
# =============================================================================
#
# Hierarchy : Region (3) -> Province (9) -> Municipality (27)
# Census    : 5 time points — 1980, 1991, 2000, 2010, 2022
# Projection: 2022-2037 (15 years from last census)
#
# Census dates (exact):
#   1st: 1980-10-15  |  2nd: 1991-06-01  |  3rd: 2000-03-22
#   4th: 2010-11-07  |  5th: 2022-01-01  (already Jan-1)
#
# Workflow:
#   1.  Build synthetic dataset (self-contained — no external files needed)
#   2.  Temporal alignment: shift all census dates to January 1st
#   3.  Build Region projections (constraint for level 1->2)
#   4.  Correct Province census populations (sum = Region at both census years)
#   5.  Project Provinces — all methods with logistic bound variants
#   6.  Correct Municipality census populations (sum = Province)
#   7.  Project Municipalities (Constant Share from last census proportions)
#   8.  Diagnostic analysis
#   9.  Export: population tables, diagnostic report, interactive dashboard
# =============================================================================

library(ProjSubnacional)
library(dplyr)

# =============================================================================
# 0.  Configuration
# =============================================================================
target_years   <- 2022:2037          # 15-year projection horizon
year_last      <- 2022               # last census year (Jan-1 base)
year_prev      <- 2010               # second-to-last census year (Jan-1 base)

# Raw census dates (needed for temporal shift to Jan-1)
census_dates <- list(
  "1980" = "1980-10-15",
  "1991" = "1991-06-01",
  "2000" = "2000-03-22",
  "2010" = "2010-11-07",
  "2022" = "2022-01-01"   # already Jan-1, no shift needed
)

# Logistic bound configurations (absolute + share modes, asymmetric allowed)
logistic_cfg <- list(
  list(lower = 0.0,  upper = 1.5,  bound_type = "absolute"),
  list(lower = 0.0,  upper = 2.0,  bound_type = "absolute"),
  list(lower = 0.0,  upper = 3.0,  bound_type = "absolute"),
  list(lower = 0.8,  upper = 1.1,  bound_type = "absolute"),
  list(lower = 0.75, upper = 1.2,  bound_type = "absolute"),
  list(lower = 0.0,  upper = 1.5,  bound_type = "share"),
  list(lower = 0.0,  upper = 2.0,  bound_type = "share"),
  list(lower = 0.0,  upper = 3.0,  bound_type = "share"),
  list(lower = 0.8,  upper = 1.1,  bound_type = "share"),
  list(lower = 0.75, upper = 1.2,  bound_type = "share")
)

cat("ProjSubnacional — Synthetic 3-Level Hierarchy Example\n")
cat(strrep("=", 60), "\n\n")

# =============================================================================
# 1.  Build synthetic dataset
# =============================================================================
cat("--- Step 1: Building synthetic dataset ---\n")

# Helper: Hamilton largest-remainder rounding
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

# -- 1a. Region raw census populations ----------------------------------------
set.seed(2024)
census_yrs <- c(1980L, 1991L, 2000L, 2010L, 2022L)

region_raw <- data.frame(
  region   = c("North",   "Central",  "South"),
  pop_1980 = c(280000L,   520000L,    190000L),
  stringsAsFactors = FALSE
)
rates <- rbind(
  c(0.022, 0.025, 0.020, 0.018),  # North
  c(0.018, 0.020, 0.015, 0.012),  # Central
  c(0.008, 0.005, 0.007, 0.010)   # South
)
ivs <- list(c(1980,1991), c(1991,2000), c(2000,2010), c(2010,2022))
for (j in seq_along(ivs)) {
  cy_from <- ivs[[j]][1]; cy_to <- ivs[[j]][2]
  col_from <- paste0("pop_", cy_from)
  col_to   <- paste0("pop_", cy_to)
  dt       <- cy_to - cy_from
  region_raw[[col_to]] <- as.integer(
    round(region_raw[[col_from]] * exp(rates[, j] * dt))
  )
}

# -- 1b. Province census (3 per region) ---------------------------------------
prov_meta <- data.frame(
  region       = rep(c("North","Central","South"), each = 3),
  province     = c("N-Alta","N-Costa","N-Valle",
                   "C-Metro","C-Sur","C-Norte",
                   "S-Llanos","S-Sierra","S-Costa"),
  share_base   = c(0.45,0.35,0.20, 0.55,0.28,0.17, 0.40,0.38,0.22),
  share_drift  = c(+0.002,+0.001,-0.003, -0.001,+0.002,-0.001,
                   -0.001,+0.002,-0.001),
  stringsAsFactors = FALSE
)

prov_pop <- prov_meta[, c("region","province")]
for (cy in census_yrs) {
  col <- paste0("pop_", cy)
  prov_pop[[col]] <- NA_integer_
  for (rg in unique(prov_meta$region)) {
    pm    <- prov_meta[prov_meta$region == rg, ]
    rtot  <- region_raw[[col]][region_raw$region == rg]
    yrs   <- cy - 1980
    shr   <- pmax(pm$share_base + pm$share_drift * yrs, 0.05)
    shr   <- shr / sum(shr)
    pops  <- .rake(shr * rtot, rtot)
    prov_pop[[col]][prov_pop$region == rg] <- pops
  }
}

# -- 1c. Municipality census (3 per province) ---------------------------------
mun_meta <- data.frame(
  region       = rep(prov_pop$region,   each = 3),
  province     = rep(prov_pop$province, each = 3),
  municipality = paste0(rep(prov_pop$province, each = 3),
                        "-", c("Mun1","Mun2","Mun3")),
  share_base   = rep(c(0.50, 0.32, 0.18), times = nrow(prov_pop)),
  share_drift  = rep(c(-0.001, +0.001, 0.000), times = nrow(prov_pop)),
  stringsAsFactors = FALSE
)
set.seed(42)
mun_meta$share_drift <- mun_meta$share_drift +
  round(runif(nrow(mun_meta), -0.0005, 0.0005), 5)

mun_pop <- mun_meta[, c("region","province","municipality")]
for (cy in census_yrs) {
  col <- paste0("pop_", cy)
  mun_pop[[col]] <- NA_integer_
  for (pr in unique(mun_meta$province)) {
    mm   <- mun_meta[mun_meta$province == pr, ]
    ptot <- prov_pop[[col]][prov_pop$province == pr]
    yrs  <- cy - 1980
    shr  <- pmax(mm$share_base + mm$share_drift * yrs, 0.05)
    shr  <- shr / sum(shr)
    pops <- .rake(shr * ptot, ptot)
    mun_pop[[col]][mun_pop$province == pr] <- pops
  }
}

cat(sprintf(
  "  Regions: %d | Provinces: %d | Municipalities: %d | Census years: %d\n",
  nrow(region_raw), nrow(prov_pop), nrow(mun_pop), length(census_yrs)
))

# Quick print
cat("\n  Region populations:\n")
print(region_raw[, c("region", paste0("pop_", census_yrs))], row.names = FALSE)

# =============================================================================
# 2.  Temporal alignment: shift all census counts to January 1st
# =============================================================================
cat("\n--- Step 2: Temporal alignment (shift all census dates to Jan-1) ---\n")

# For each pair of adjacent census years, shift both endpoints to Jan-1.
# shift_to_date() estimates the rate from the exact census dates and applies
# it to shift both populations to January 1st of their respective year.

# Helper: shift one census pair to Jan-1 for a single area
shift_pair <- function(p1, p2, date1, date2) {
  res <- shift_to_date(
    pop1 = p1, pop2 = p2,
    date1 = date1, date2 = date2,
    ref_day = "01/01"
  )
  list(p1_j1 = res$pop1_shifted, p2_j1 = res$pop2_shifted)
}

# Shift province census: all 5 years (applied to consecutive pairs)
# Strategy: shift 1980 using pair (1980,1991), then 1991 using pair (1991,2000), etc.
# For the last year (2022) it's already Jan-1 so it's unchanged.

# We apply row-by-row for province data
prov_shifted <- prov_pop

# Shift each census year using its adjacent pair
# Year 1980: use pair 1980-1991
for (i in seq_len(nrow(prov_pop))) {
  p1 <- prov_pop$pop_1980[i]; p2 <- prov_pop$pop_1991[i]
  s  <- shift_pair(p1, p2, census_dates[["1980"]], census_dates[["1991"]])
  prov_shifted$pop_1980[i] <- s$p1_j1
}
# Year 1991: use pair 1991-2000
for (i in seq_len(nrow(prov_pop))) {
  p1 <- prov_pop$pop_1991[i]; p2 <- prov_pop$pop_2000[i]
  s  <- shift_pair(p1, p2, census_dates[["1991"]], census_dates[["2000"]])
  prov_shifted$pop_1991[i] <- s$p1_j1
}
# Year 2000: use pair 2000-2010
for (i in seq_len(nrow(prov_pop))) {
  p1 <- prov_pop$pop_2000[i]; p2 <- prov_pop$pop_2010[i]
  s  <- shift_pair(p1, p2, census_dates[["2000"]], census_dates[["2010"]])
  prov_shifted$pop_2000[i] <- s$p1_j1
}
# Year 2010: use pair 2010-2022
for (i in seq_len(nrow(prov_pop))) {
  p1 <- prov_pop$pop_2010[i]; p2 <- prov_pop$pop_2022[i]
  s  <- shift_pair(p1, p2, census_dates[["2010"]], census_dates[["2022"]])
  prov_shifted$pop_2010[i] <- s$p1_j1
  prov_shifted$pop_2022[i] <- s$p2_j1  # 2022 already Jan-1, but keep consistent
}

# Do the same for municipalities
mun_shifted <- mun_pop
for (i in seq_len(nrow(mun_pop))) {
  # 1980
  s <- shift_pair(mun_pop$pop_1980[i], mun_pop$pop_1991[i],
                  census_dates[["1980"]], census_dates[["1991"]])
  mun_shifted$pop_1980[i] <- s$p1_j1
  # 1991
  s <- shift_pair(mun_pop$pop_1991[i], mun_pop$pop_2000[i],
                  census_dates[["1991"]], census_dates[["2000"]])
  mun_shifted$pop_1991[i] <- s$p1_j1
  # 2000
  s <- shift_pair(mun_pop$pop_2000[i], mun_pop$pop_2010[i],
                  census_dates[["2000"]], census_dates[["2010"]])
  mun_shifted$pop_2000[i] <- s$p1_j1
  # 2010
  s <- shift_pair(mun_pop$pop_2010[i], mun_pop$pop_2022[i],
                  census_dates[["2010"]], census_dates[["2022"]])
  mun_shifted$pop_2010[i] <- s$p1_j1
  mun_shifted$pop_2022[i] <- s$p2_j1
}

cat("  Temporal alignment complete (all populations shifted to Jan-1).\n")

# =============================================================================
# 3.  Region projections (exponential, using 2010 and 2022)
# =============================================================================
cat("\n--- Step 3: Region projections (2022-2037, exponential model) ---\n")

region_proj_list <- list()
for (rg in region_raw$region) {
  p1 <- prov_shifted |>
    filter(region == rg) |>
    summarise(p = sum(pop_2010)) |>
    pull(p)
  p2 <- prov_shifted |>
    filter(region == rg) |>
    summarise(p = sum(pop_2022)) |>
    pull(p)

  proj <- exponential_model(
    pop1         = p1,
    pop2         = p2,
    year1        = 2010L,
    year2        = 2022L,
    target_years = target_years
  )
  proj$region <- rg
  region_proj_list[[rg]] <- proj
}
region_proj <- bind_rows(region_proj_list) |>
  select(region, year, population)

cat("  Region projections at 2037:\n")
region_proj |>
  filter(year == 2037) |>
  arrange(region) |>
  mutate(population = format(population, big.mark = ",")) |>
  print(row.names = FALSE)

# =============================================================================
# 4.  Linear correction of Province census populations
# =============================================================================
# Province sums (after shift) must equal the region totals at each census year.
# region_proj only covers target_years (2022-2037), so for year 2010 we use
# the province sums from prov_shifted directly as the target (they already
# derive from region_raw with the same growth rates).
cat("\n--- Step 4: Linear correction of Province census sums ---\n")

# Build a lookup of region census totals for each year used in correction
region_census_totals <- data.frame(
  region = rep(region_raw$region, each = 2),
  year   = rep(c(2010L, 2022L), times = nrow(region_raw)),
  total  = c(
    rbind(
      # 2010: take the province sums (pre-correction) as target — they were
      # generated from region_raw so they are already consistent
      vapply(region_raw$region, function(rg)
        sum(prov_shifted$pop_2010[prov_shifted$region == rg]),
        numeric(1)),
      # 2022: use region_proj (this is the base year of the projection)
      vapply(region_raw$region, function(rg)
        region_proj$population[region_proj$region == rg &
                                region_proj$year   == 2022L],
        numeric(1))
    )
  ),
  stringsAsFactors = FALSE
)

for (rg in unique(prov_shifted$region)) {
  for (cy in c(2010L, 2022L)) {
    col  <- paste0("pop_", cy)
    psum <- sum(prov_shifted[[col]][prov_shifted$region == rg])
    rtot <- region_census_totals$total[
      region_census_totals$region == rg &
      region_census_totals$year   == cy]
    if (length(rtot) == 0 || !is.finite(rtot) || psum == 0) next
    cf  <- rtot / psum
    idx <- prov_shifted$region == rg
    prov_shifted[[col]][idx] <- .rake(as.numeric(prov_shifted[[col]][idx]) * cf,
                                       rtot)
  }
}

# Verify
cat("  Province sum vs target after correction:\n")
for (rg in unique(prov_shifted$region)) {
  s10 <- sum(prov_shifted$pop_2010[prov_shifted$region == rg])
  s22 <- sum(prov_shifted$pop_2022[prov_shifted$region == rg])
  t10 <- region_census_totals$total[region_census_totals$region==rg &
                                     region_census_totals$year==2010L]
  t22 <- region_census_totals$total[region_census_totals$region==rg &
                                     region_census_totals$year==2022L]
  cat(sprintf("  %s: 2010 diff=%d | 2022 diff=%d\n",
              rg, s10 - t10, s22 - t22))
}

# =============================================================================
# 5.  Project Provinces for each Region — all methods
# =============================================================================
cat("\n--- Step 5: Province projections (all methods, all logistic variants) ---\n")

regions_vec    <- unique(prov_shifted$region)
proj_provinces <- list()

for (rg in regions_vec) {

  sub <- prov_shifted |>
    filter(region == rg) |>
    transmute(area = province,
              pop1 = pop_2010,
              pop2 = pop_2022)

  major <- region_proj |>
    filter(region == rg) |>
    select(year, population)

  proj_provinces[[rg]] <- methods_application(
    sub_data               = sub,
    major_proj             = major,
    year1                  = year_prev,
    year2                  = year_last,
    target_years           = target_years,
    logistic_bounds        = logistic_cfg,
    include_exponential    = TRUE,
    include_linear         = TRUE,
    include_share_of_growth = TRUE,
    round_result           = TRUE
  ) |>
    mutate(region = rg, .before = 1)
}

proj_prov <- bind_rows(proj_provinces)

cat(sprintf(
  "  Province projections: %d rows | %d areas | %d methods | %d years\n",
  nrow(proj_prov),
  length(unique(proj_prov$area)),
  length(unique(proj_prov$model)),
  length(unique(proj_prov$year))
))
cat("  Methods produced:\n")
for (m in sort(unique(proj_prov$model))) cat(sprintf("    - %s\n", m))

# Constraint check: province totals == region projections (allow ±1 rounding)
check_prov <- proj_prov |>
  group_by(region, model, year) |>
  summarise(prov_sum = sum(population), .groups = "drop") |>
  left_join(region_proj |> rename(region_total = population),
            by = c("region", "year")) |>
  mutate(diff = prov_sum - region_total)

stopifnot("Province totals must equal region projections" =
            all(abs(check_prov$diff) <= 1))
cat("  Constraint check PASSED: province sums == region projections.\n")

# =============================================================================
# 6.  Linear correction of Municipality census populations
# =============================================================================
cat("\n--- Step 6: Linear correction of Municipality census sums ---\n")

for (pr in unique(mun_shifted$province)) {
  for (cy in c(2010, 2022)) {
    col   <- paste0("pop_", cy)
    msum  <- sum(mun_shifted[[col]][mun_shifted$province == pr])
    ptot  <- prov_shifted[[col]][prov_shifted$province == pr]
    cf    <- ptot / msum
    idx   <- mun_shifted$province == pr
    mun_shifted[[col]][idx] <- .rake(as.numeric(mun_shifted[[col]][idx]) * cf,
                                      ptot)
  }
}

cat("  Municipality correction complete.\n")

# Verify a sample
cat("  Sample check (N-Alta): mun_sum vs prov_2022 diff =",
    sum(mun_shifted$pop_2022[mun_shifted$province == "N-Alta"]) -
    prov_shifted$pop_2022[prov_shifted$province == "N-Alta"], "\n")

# =============================================================================
# 7.  Distribute Municipalities using Constant Share
# =============================================================================
# For each Province × Method combination, distribute the projected province
# total to municipalities using their 2022 census proportions (Constant Share).
cat("\n--- Step 7: Municipality projections (Constant Share from 2022 proportions) ---\n")

prov_combos    <- distinct(mun_shifted, region, province)
proj_mun_list  <- list()

for (i in seq_len(nrow(prov_combos))) {
  rg <- prov_combos$region[i]
  pr <- prov_combos$province[i]

  mun_base <- mun_shifted |>
    filter(province == pr)

  if (nrow(mun_base) == 0 || sum(mun_base$pop_2022) == 0) next

  for (mdl in unique(proj_prov$model)) {
    prov_proj_mdl <- proj_prov |>
      filter(region == rg, area == pr, model == mdl) |>
      arrange(year)

    if (nrow(prov_proj_mdl) == 0) next

    res <- constant_share(
      sub_pop        = mun_base$pop_2022,
      major_pop_proj = prov_proj_mdl$population,
      target_years   = prov_proj_mdl$year,
      sub_names      = mun_base$municipality,
      round_result   = TRUE
    )
    res$region   <- rg
    res$province <- pr
    proj_mun_list[[paste(rg, pr, mdl, sep = "|")]] <- res
  }
}

proj_mun <- bind_rows(proj_mun_list)

cat(sprintf(
  "  Municipality projections: %d rows | %d areas | %d methods | %d years\n",
  nrow(proj_mun),
  length(unique(proj_mun$area)),
  length(unique(proj_mun$model)),
  length(unique(proj_mun$year))
))

# Constraint check: municipality totals == province projections (±1)
check_mun <- proj_mun |>
  group_by(region, province, model, year) |>
  summarise(mun_sum = sum(population), .groups = "drop") |>
  left_join(
    proj_prov |> rename(province = area, prov_total = population),
    by = c("region", "province", "model", "year")
  ) |>
  mutate(diff = mun_sum - prov_total)

stopifnot("Municipality totals must equal province projections" =
            all(abs(check_mun$diff) <= 1))
cat("  Constraint check PASSED: municipality sums == province projections.\n")

# =============================================================================
# 8.  Diagnostic analysis
# =============================================================================
cat("\n--- Step 8: Diagnostic analysis ---\n")

diag_prov <- diagnostic(
  proj_data = proj_prov,
  base_year = year_last,
  verbose   = FALSE
)

cat("  Inter-method range at horizon (2037):\n")
diag_prov$summary |>
  filter(year == max(target_years)) |>
  mutate(across(c(min_pop, mean_pop, max_pop, range),
                ~ format(round(.), big.mark = ","))) |>
  print(row.names = FALSE)

cat("\n  Mean annual growth rates by method (province level):\n")
diag_prov$growth_rates |>
  group_by(model) |>
  summarise(mean_agr = round(mean(growth_rate_pct, na.rm = TRUE), 3),
            .groups = "drop") |>
  arrange(mean_agr) |>
  print(row.names = FALSE)

# =============================================================================
# 9.  Export outputs
# =============================================================================
cat("\n--- Step 9: Exporting results ---\n")

# 9a. Filterable HTML population table — Provinces
export_pop_html(
  proj_data = proj_prov,
  file      = "synthetic_provinces_projections.html",
  title     = "Synthetic Data — Province Projections 2022-2037",
  subtitle  = "All methods | Constrained to Region totals"
)

# 9b. Filterable HTML population table — Municipalities
export_pop_html(
  proj_data = proj_mun,
  file      = "synthetic_municipalities_projections.html",
  title     = "Synthetic Data — Municipality Projections 2022-2037",
  subtitle  = "Constant Share from 2022 proportions per Province x Method"
)

# 9c. Diagnostic report with charts
export_diagnostic_html(
  proj_data    = proj_prov,
  file         = "synthetic_diagnostic.html",
  title        = "Synthetic Data — Province Projection Diagnostics",
  subtitle     = "Region -> Province hierarchy",
  base_year    = year_last,
  horizon_year = max(target_years)
)

# 9d. Interactive analytics dashboard (5-tab HTML)
# Rename columns to match export_pop_analysis() interface:
#   "year"  -> "date"   |   "model" -> "method"
#   "area"  -> "area2"  |   add "area1" = region
proj_prov_dash <- proj_prov |>
  rename(date   = year,
         method = model,
         area2  = area,
         area1  = region)

export_pop_analysis(
  df        = proj_prov_dash,
  area_vars = c("area1", "area2"),   # major = Region, minor = Province
  path      = ".",
  file_name = "synthetic_analysis_dashboard",
  title     = "Synthetic Data — Province Projection Dashboard"
)

cat("\nAll outputs written successfully.\n")
cat("Files generated:\n")
cat("  - synthetic_provinces_projections.html\n")
cat("  - synthetic_municipalities_projections.html\n")
cat("  - synthetic_diagnostic.html\n")
cat("  - synthetic_analysis_dashboard.html\n")

# =============================================================================
# 10.  Quick summary tables
# =============================================================================
cat("\n--- Step 10: Summary tables ---\n")

cat("\nProvince projections at 2037 — Exponential method:\n")
proj_prov |>
  filter(year == 2037, model == "Exponential") |>
  arrange(region, area) |>
  mutate(population = format(population, big.mark = ",")) |>
  select(region, area, population) |>
  print(row.names = FALSE)

cat("\nMunicipality projections at 2037 — Exponential method:\n")
proj_mun |>
  filter(year == 2037, model == "Exponential") |>
  arrange(region, province, area) |>
  mutate(population = format(population, big.mark = ",")) |>
  select(region, province, area, population) |>
  print(row.names = FALSE)

cat("\nInter-method spread at 2037 (Province level):\n")
proj_prov |>
  filter(year == 2037) |>
  group_by(region, area) |>
  summarise(
    min_pop  = format(min(population),  big.mark = ","),
    mean_pop = format(round(mean(population)), big.mark = ","),
    max_pop  = format(max(population),  big.mark = ","),
    n_methods = n(),
    .groups = "drop"
  ) |>
  arrange(region, area) |>
  print(row.names = FALSE)
