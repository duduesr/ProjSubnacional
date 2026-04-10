# =============================================================================
# Panama — Provincia -> Distrito Projections
# =============================================================================
# Census dates:
#   1st census : 2010-05-16
#   2nd census : 2023-01-01  (already Jan-1)
#
# Target years:
#   2010-2022 : interpolation (bracketed between the two census points)
#   2023-2035 : projection horizon
# =============================================================================

library(ProjSubnacional)
library(dplyr)

# =============================================================================
# 0.  Configuration
# =============================================================================
target_years <- 2010:2035
year1        <- 2010L
year2        <- 2023L
date1_raw    <- "2010-05-16"
date2_raw    <- "2023-01-01"

logistic_cfg <- list(
  list(lower = 0.9, upper = 1.1, bound_type = "absolute"),
  list(lower = 0.8, upper = 1.2, bound_type = "absolute"),
  list(lower = 0.9, upper = 1.1, bound_type = "share"),
  list(lower = 0.8, upper = 1.2, bound_type = "share")
)

# =============================================================================
# 1.  Load data
# =============================================================================
data("Panama_Provincias_Proj")
data("Panama_Distrito_Census")

provincias <- unique(Panama_Distrito_Census$provincia)

# =============================================================================
# 2.  Temporal alignment — shift 2010 census to January 1st
# =============================================================================
Panama_Distrito_Census <- Panama_Distrito_Census |>
  rowwise() |>
  mutate(
    .s      = list(shift_to_date(
                pop1    = pop_2010,
                pop2    = pop_2023,
                date1   = date1_raw,
                date2   = date2_raw,
                ref_day = "01/01"
              )),
    pop1_j1 = .s$pop1_shifted,
    pop2_j1 = .s$pop2_shifted
  ) |>
  select(-.s) |>
  ungroup()

# =============================================================================
# 3.  Correct district sums to provincial totals
# =============================================================================
prov_2023 <- Panama_Provincias_Proj |>
  filter(year == year2) |>
  select(provincia, prov_2023 = population)

prov_2010 <- Panama_Distrito_Census |>
  group_by(provincia) |>
  summarise(prov_2010 = sum(pop1_j1), .groups = "drop")

dist_sums <- Panama_Distrito_Census |>
  group_by(provincia) |>
  summarise(ds_2010 = sum(pop1_j1), ds_2023 = sum(pop2_j1), .groups = "drop")

correction <- dist_sums |>
  left_join(prov_2010, by = "provincia") |>
  left_join(prov_2023, by = "provincia") |>
  mutate(cf_2010 = prov_2010 / ds_2010,
         cf_2023 = prov_2023 / ds_2023)

Panama_Distrito_Census <- Panama_Distrito_Census |>
  left_join(correction |> select(provincia, cf_2010, cf_2023), by = "provincia") |>
  mutate(pop1_corr = pop1_j1 * cf_2010,
         pop2_corr = pop2_j1 * cf_2023) |>
  select(-cf_2010, -cf_2023)

# =============================================================================
# 4.  Build provincial constraint for 2010-2035
# =============================================================================
# 2010-2022: linear interpolation between census totals
# 2023-2035: from Panama_Provincias_Proj
prov_constraint_list <- list()

for (prov in provincias) {
  p2010 <- prov_2010$prov_2010[prov_2010$provincia == prov]
  p2023 <- prov_2023$prov_2023[prov_2023$provincia == prov]

  prov_proj_post <- Panama_Provincias_Proj |>
    filter(provincia == prov, year %in% target_years) |>
    select(year, population)

  interp_years <- 2010:2022
  b_interp     <- (p2023 - p2010) / (year2 - year1)
  prov_interp  <- data.frame(
    year       = interp_years,
    population = round(p2010 + b_interp * (interp_years - year1))
  )

  prov_full <- bind_rows(prov_interp, prov_proj_post) |>
    filter(year %in% target_years) |>
    distinct(year, .keep_all = TRUE) |>
    arrange(year)

  prov_full$provincia        <- prov
  prov_constraint_list[[prov]] <- prov_full
}

prov_constraint <- bind_rows(prov_constraint_list)

# =============================================================================
# 5.  Project Districts — all methods, 2010-2035
# =============================================================================
results_list <- list()

for (prov in provincias) {
  sub <- Panama_Distrito_Census |>
    filter(provincia == prov) |>
    transmute(area = distrito, pop1 = pop1_corr, pop2 = pop2_corr)

  major <- prov_constraint |>
    filter(provincia == prov) |>
    select(year, population)

  prov_result <- methods_application(
    sub_data                = sub,
    major_proj              = major,
    year1                   = year1,
    year2                   = year2,
    target_years            = target_years,
    n_points                = 2,
    logistic_bounds         = logistic_cfg,
    include_exponential     = TRUE,
    include_linear          = TRUE,
    include_share_of_growth = TRUE,
    round_result            = TRUE
  )

  prov_result$provincia <- prov
  results_list[[prov]] <- prov_result
}

proj_distritos <- bind_rows(results_list)

# =============================================================================
# 6.  Constraint verification
# =============================================================================
check <- proj_distritos |>
  group_by(provincia, model, year) |>
  summarise(dist_total = sum(population), .groups = "drop") |>
  left_join(prov_constraint |> rename(prov_total = population),
            by = c("provincia", "year")) |>
  mutate(diff = dist_total - prov_total)

stopifnot("District totals must equal provincial constraint" =
            max(abs(check$diff)) <= 1L)

# =============================================================================
# 7.  Label interpolated vs projected years
# =============================================================================
proj_distritos <- proj_distritos |>
  mutate(period = ifelse(year <= year2, "interpolated", "projected"))

# =============================================================================
# 8.  Build census_data for accuracy tab in dashboard
# =============================================================================
# Observed values at the two census years (after correction)
census_obs <- Panama_Distrito_Census |>
  select(provincia, area2 = distrito, pop_2010 = pop1_corr, pop_2023 = pop2_corr) |>
  tidyr::pivot_longer(
    cols      = c(pop_2010, pop_2023),
    names_to  = "year",
    values_to = "population"
  ) |>
  mutate(
    year  = as.integer(sub("pop_", "", year)),
    area1 = provincia
  ) |>
  select(area1, area2, date = year, population)

# =============================================================================
# 9.  Export — Excel workbook
# =============================================================================
proj_excel <- proj_distritos |>
  rename(area = area) |>
  select(provincia, area, year, model, population)

export_pop_excel(
  proj_data   = proj_distritos |>
                  rename(area = area) |>
                  transmute(area = paste(provincia, area, sep = " / "),
                            year, model, population),
  census_data = census_obs |>
                  transmute(area = paste(area1, area2, sep = " / "),
                            year = date, population),
  area_vars   = "area",
  path        = ".",
  file_name   = "panama_distritos_projections",
  title       = "Panama — District Projections 2010-2035"
)

# =============================================================================
# 10.  Export — Interactive dashboard
# =============================================================================
proj_dash <- proj_distritos |>
  rename(
    date   = year,
    method = model,
    area1  = provincia,
    area2  = area
  )

export_pop_analysis(
  df          = proj_dash,
  area_vars   = c("area1", "area2"),
  census_data = census_obs,
  path        = ".",
  file_name   = "panama_distritos_dashboard",
  title       = "Panama District Projections 2010-2035"
)
