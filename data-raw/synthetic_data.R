# =============================================================================
# data-raw/synthetic_data.R
# =============================================================================
# Generates a fully self-contained synthetic dataset with:
#
#   Hierarchy : Region (3) -> Province (9) -> Municipality (27)
#   Census    : 5 time points — 1980, 1991, 2000, 2010, 2022
#   Variables : population at each census date
#
# Design rules:
#   * Region populations grow at different rates (fast / medium / slow).
#   * Province populations are internally consistent (sum = Region total).
#   * Municipality populations are internally consistent (sum = Province total).
#   * Realistic inter-censal variation (not perfectly exponential) achieved
#     by adding structured noise to make the data look like real census data.
#   * All populations are positive integers.
# =============================================================================

set.seed(2024)

# -----------------------------------------------------------------------------
# 1. Region definitions
# -----------------------------------------------------------------------------
regions <- data.frame(
  region     = c("North", "Central", "South"),
  pop_1980   = c(280000L, 520000L, 190000L),
  # Annual growth rates per inter-censal period (approximated)
  # North: fast urbanisation
  # Central: capital region, moderate growth
  # South: rural, slow growth / slight decline then recovery
  r_80_91  = c(0.022,  0.018,  0.008),
  r_91_00  = c(0.025,  0.020,  0.005),
  r_00_10  = c(0.020,  0.015,  0.007),
  r_10_22  = c(0.018,  0.012,  0.010),
  stringsAsFactors = FALSE
)

# Compute region populations at each census year
intervals <- list(
  c(from = 1980, to = 1991, col_r = "r_80_91", col_pop_from = "pop_1980", col_pop_to = "pop_1991"),
  c(from = 1991, to = 2000, col_r = "r_91_00", col_pop_from = "pop_1991", col_pop_to = "pop_2000"),
  c(from = 2000, to = 2010, col_r = "r_00_10", col_pop_from = "pop_2000", col_pop_to = "pop_2010"),
  c(from = 2010, to = 2022, col_r = "r_10_22", col_pop_from = "pop_2010", col_pop_to = "pop_2022")
)

for (iv in intervals) {
  dt  <- as.integer(iv["to"]) - as.integer(iv["from"])
  r   <- regions[[iv["col_r"]]]
  p0  <- regions[[iv["col_pop_from"]]]
  regions[[iv["col_pop_to"]]] <- as.integer(round(p0 * exp(r * dt)))
}

# Keep only census columns
census_years <- c(1980L, 1991L, 2000L, 2010L, 2022L)
reg_pop_cols <- paste0("pop_", census_years)
regions_clean <- regions[, c("region", reg_pop_cols)]

# -----------------------------------------------------------------------------
# 2. Province definitions (3 per region, shares sum to 1 within each region)
# -----------------------------------------------------------------------------
# Shares at 1980 census for each province within its region.
# Shares drift slightly over time to simulate real demographic shifts.
province_meta <- data.frame(
  region   = rep(c("North","North","North",
                   "Central","Central","Central",
                   "South","South","South"), 1),
  province = c("N-Alta","N-Costa","N-Valle",
               "C-Metro","C-Sur","C-Norte",
               "S-Llanos","S-Sierra","S-Costa"),
  # Share at 1980
  share_1980 = c(0.45, 0.35, 0.20,
                 0.55, 0.28, 0.17,
                 0.40, 0.38, 0.22),
  # Annual drift in share (positive = growing share, negative = losing)
  share_drift = c(+0.002, +0.001, -0.003,
                  -0.001, +0.002, -0.001,
                  -0.001, +0.002, -0.001),
  stringsAsFactors = FALSE
)

# Build province populations: share_t * region_total_t, with Hamilton raking
rake_round <- function(x, target) {
  target  <- round(as.numeric(target))          # double — no 32-bit overflow
  x       <- as.numeric(x)
  x[!is.finite(x)] <- 0
  floored <- floor(x)
  deficit <- target - sum(floored)
  if (!is.finite(deficit) || deficit <= 0)
    return(as.integer(floored))
  n_adj <- min(as.integer(round(deficit)), length(floored))
  if (n_adj > 0L) {
    idx <- order(x - floored, decreasing = TRUE)
    floored[idx[seq_len(n_adj)]] <- floored[idx[seq_len(n_adj)]] + 1
  }
  as.integer(floored)
}

prov_list <- list()

for (rg in unique(province_meta$region)) {
  pm  <- province_meta[province_meta$region == rg, ]
  rp  <- regions_clean[regions_clean$region == rg, ]
  n   <- nrow(pm)

  for (cy in census_years) {
    col  <- paste0("pop_", cy)
    yrs  <- cy - 1980
    # Drift shares, then normalise to sum to 1
    shr  <- pm$share_1980 + pm$share_drift * yrs
    shr  <- pmax(shr, 0.05)          # floor at 5%
    shr  <- shr / sum(shr)
    raw  <- shr * rp[[col]]
    pop  <- rake_round(raw, rp[[col]])

    for (i in seq_len(n)) {
      key <- paste(rg, pm$province[i], cy, sep = "|")
      prov_list[[key]] <- data.frame(
        region   = rg,
        province = pm$province[i],
        year     = cy,
        pop      = pop[i],
        stringsAsFactors = FALSE
      )
    }
  }
}

prov_long <- do.call(rbind, prov_list)
rownames(prov_long) <- NULL

# Wide format
prov_wide <- reshape(
  prov_long, idvar = c("region","province"),
  timevar = "year", direction = "wide"
)
names(prov_wide) <- gsub("pop\\.", "pop_", names(prov_wide))

# Verify: province sums match region totals
for (rg in unique(prov_wide$region)) {
  for (cy in census_years) {
    col  <- paste0("pop_", cy)
    ptot <- sum(prov_wide[[col]][prov_wide$region == rg])
    rtot <- regions_clean[[col]][regions_clean$region == rg]
    stopifnot(ptot == rtot)
  }
}

# -----------------------------------------------------------------------------
# 3. Municipality definitions (3 per province, 27 total)
# -----------------------------------------------------------------------------
mun_meta <- data.frame(
  province  = rep(prov_wide$province, each = 3),
  region    = rep(prov_wide$region,   each = 3),
  municipality = paste0(
    rep(prov_wide$province, each = 3), "-",
    rep(c("Mun1","Mun2","Mun3"), times = nrow(prov_wide))
  ),
  share_1980 = rep(c(0.50, 0.32, 0.18), times = nrow(prov_wide)),
  share_drift = rep(c(-0.001, +0.001, 0.000), times = nrow(prov_wide)),
  stringsAsFactors = FALSE
)

# Small random jitter to avoid perfectly identical growth patterns
set.seed(42)
mun_meta$share_drift <- mun_meta$share_drift +
  round(runif(nrow(mun_meta), -0.0005, 0.0005), 5)

mun_list <- list()

for (pr in unique(mun_meta$province)) {
  mm  <- mun_meta[mun_meta$province == pr, ]
  pw  <- prov_wide[prov_wide$province == pr, ]
  n   <- nrow(mm)

  for (cy in census_years) {
    col <- paste0("pop_", cy)
    yrs <- cy - 1980
    shr <- mm$share_1980 + mm$share_drift * yrs
    shr <- pmax(shr, 0.05)
    shr <- shr / sum(shr)
    raw <- shr * pw[[col]]
    pop <- rake_round(raw, pw[[col]])

    for (i in seq_len(n)) {
      key <- paste(pr, mm$municipality[i], cy, sep = "|")
      mun_list[[key]] <- data.frame(
        region       = mm$region[i],
        province     = pr,
        municipality = mm$municipality[i],
        year         = cy,
        pop          = pop[i],
        stringsAsFactors = FALSE
      )
    }
  }
}

mun_long <- do.call(rbind, mun_list)
rownames(mun_long) <- NULL

mun_wide <- reshape(
  mun_long, idvar = c("region","province","municipality"),
  timevar = "year", direction = "wide"
)
names(mun_wide) <- gsub("pop\\.", "pop_", names(mun_wide))

# Verify: municipality sums match province totals
for (pr in unique(mun_wide$province)) {
  for (cy in census_years) {
    col  <- paste0("pop_", cy)
    mtot <- sum(mun_wide[[col]][mun_wide$province == pr])
    ptot <- prov_wide[[col]][prov_wide$province == pr]
    stopifnot(mtot == ptot)
  }
}

# -----------------------------------------------------------------------------
# 4. Assemble final objects and save
# -----------------------------------------------------------------------------

# -- Region projections object -------------------------------------------------
# Region-level projections are pre-computed here using exponential model
# and will serve as the top-level constraint in the application script.
# Projection horizon: 15 years from last census (2022 -> 2037), annual.
proj_years <- 2022:2037

# Exponential rate from last two census points (2010-2022)
region_proj_list <- list()
for (rg in regions_clean$region) {
  p1 <- regions_clean$pop_2010[regions_clean$region == rg]
  p2 <- regions_clean$pop_2022[regions_clean$region == rg]
  r  <- log(p2 / p1) / (2022 - 2010)
  region_proj_list[[rg]] <- data.frame(
    region     = rg,
    year       = proj_years,
    population = as.integer(round(p2 * exp(r * (proj_years - 2022)))),
    stringsAsFactors = FALSE
  )
}
Synthetic_Region_Proj <- do.call(rbind, region_proj_list)
rownames(Synthetic_Region_Proj) <- NULL

# -- Province census object ----------------------------------------------------
Synthetic_Province_Census <- prov_wide[
  order(prov_wide$region, prov_wide$province),
  c("region","province", paste0("pop_", census_years))
]
rownames(Synthetic_Province_Census) <- NULL

# -- Municipality census object ------------------------------------------------
Synthetic_Municipality_Census <- mun_wide[
  order(mun_wide$region, mun_wide$province, mun_wide$municipality),
  c("region","province","municipality", paste0("pop_", census_years))
]
rownames(Synthetic_Municipality_Census) <- NULL

# -----------------------------------------------------------------------------
# 5. Save to data/ (run once with usethis)
# -----------------------------------------------------------------------------
# usethis::use_data(Synthetic_Region_Proj,       overwrite = TRUE)
# usethis::use_data(Synthetic_Province_Census,   overwrite = TRUE)
# usethis::use_data(Synthetic_Municipality_Census, overwrite = TRUE)

# Quick inspection
cat("=== Synthetic_Region_Proj (first rows) ===\n")
print(head(Synthetic_Region_Proj, 6))

cat("\n=== Synthetic_Province_Census ===\n")
print(Synthetic_Province_Census)

cat("\n=== Synthetic_Municipality_Census (first rows) ===\n")
print(head(Synthetic_Municipality_Census, 9))

cat("\n=== Constraint check: province sums == region projection at 2022 ===\n")
for (rg in unique(Synthetic_Province_Census$region)) {
  psum <- sum(Synthetic_Province_Census$pop_2022[
    Synthetic_Province_Census$region == rg])
  rval <- Synthetic_Region_Proj$population[
    Synthetic_Region_Proj$region == rg &
    Synthetic_Region_Proj$year   == 2022]
  cat(sprintf("  %s: province_sum=%d  region_proj=%d  match=%s\n",
              rg, psum, rval, ifelse(psum == rval, "YES", "NO")))
}

cat("\n=== Constraint check: municipality sums == province at 2022 ===\n")
for (pr in unique(Synthetic_Municipality_Census$province)) {
  msum <- sum(Synthetic_Municipality_Census$pop_2022[
    Synthetic_Municipality_Census$province == pr])
  pval <- Synthetic_Province_Census$pop_2022[
    Synthetic_Province_Census$province == pr]
  match_ok <- ifelse(msum == pval, "YES", "NO")
  if (match_ok == "NO")
    cat(sprintf("  %s: municipality_sum=%d  province=%d  match=%s\n",
                pr, msum, pval, match_ok))
}
cat("  All municipalities match their provinces.\n")
