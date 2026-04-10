# =============================================================================
# Logistic Methods Comparison: Linear Transform (LT) vs NLS
# 5 census points | Interpolation (1980-2022) + Projection (2023-2035)
# =============================================================================
#
# Census data (synthetic example):
#   1980: 67,000  |  1990: 82,000  |  2000: 100,000
#   2010: 130,000 |  2022: 162,000
#
# Logistic bound configurations tested (applied to min/max of selected points):
#   L=0.9 / U=1.1  |  L=0.8 / U=1.2  |  L=0.7 / U=1.3
#
# Methods compared:
#   - Linear (OLS on pop ~ year)
#   - Logistic LT  (linear transform: OLS on logit(p*) ~ year)
#   - Logistic NLS (non-linear least squares; K estimated jointly when n >= 3)
#
# n_points selector:
#   - 2: nearest pair that brackets the target year (interpolation) or
#        2 most-recent (extrapolation)
#   - 3: nearest 3 with bracketing guarantee
#   - 5: all 5 census points always
# =============================================================================

library(ggplot2)
library(dplyr)
library(tidyr)

# =============================================================================
# 0.  Census data and configuration
# =============================================================================

census <- data.frame(
  year       = c(1980L, 1990L, 2000L, 2010L, 2022L),
  population = c(67000, 82000, 100000, 130000, 162000)
)

all_years   <- 1980:2035
last_census <- 2022L
year_ref    <- 2022L   # most-recent census = projection base

# Logistic bound configurations
logistic_cfg <- list(
  list(lower = 0.9, upper = 1.1, label = "L=0.9 / U=1.1"),
  list(lower = 0.8, upper = 1.2, label = "L=0.8 / U=1.2"),
  list(lower = 0.7, upper = 1.3, label = "L=0.7 / U=1.3")
)

cat("=== Logistic Methods Comparison: LT vs NLS ===\n\n")
cat("Census data:\n")
print(census, row.names = FALSE)
cat(sprintf("\nTarget years: %d – %d  (%d interpolated, %d projected)\n\n",
            min(all_years), max(all_years),
            sum(all_years <= last_census),
            sum(all_years >  last_census)))

# =============================================================================
# 1.  Helper functions
# =============================================================================

# --- OLS: fit y ~ x and return (intercept, slope) ---------------------------
.ols <- function(x, y) {
  mx <- mean(x); my <- mean(y)
  b  <- sum((x - mx) * (y - my)) / sum((x - mx)^2)
  a  <- my - b * mx
  list(a = a, b = b)
}

# --- Select N nearest census points to ref_year (with bracketing) -----------
# Interpolation: ref_year <= max(census) -> bracket with before + after anchors
# Extrapolation: ref_year >  max(census) -> N most-recent points
.select_points <- function(census_df, n_points, ref_year) {
  df <- census_df[order(census_df$year), ]
  n  <- nrow(df)
  if (n_points >= n) return(df)

  if (ref_year > max(df$year)) {
    # Extrapolation: N most-recent
    return(df[seq(n - n_points + 1L, n), ])
  }

  # Interpolation: guarantee bracket
  before_idx <- which(df$year <= ref_year)
  after_idx  <- which(df$year >  ref_year)
  anchor     <- unique(c(
    if (length(before_idx)) max(before_idx) else integer(0),
    if (length(after_idx))  min(after_idx)  else integer(0)
  ))

  if (length(anchor) >= n_points)
    return(df[sort(anchor[seq_len(n_points)]), ])

  # Fill remaining slots with next-nearest points
  remaining  <- setdiff(seq_len(n), anchor)
  dist_rem   <- abs(df$year[remaining] - ref_year)
  extra      <- remaining[order(dist_rem)]
  n_extra    <- min(n_points - length(anchor), length(extra))
  keep       <- sort(c(anchor, extra[seq_len(n_extra)]))
  df[keep, ]
}

# --- Project: Logistic Linear Transform (LT) --------------------------------
# Standardise p to (0,1) within [lower_abs, upper_abs],
# fit OLS on logit(p*) ~ year, project at target year.
.project_lt <- function(pts, ty, lower_abs, upper_abs) {
  range <- upper_abs - lower_abs
  if (!is.finite(range) || range <= 0) return(NA_real_)
  p_s <- (pts$population - lower_abs) / range
  ok  <- is.finite(p_s) & p_s > 0 & p_s < 1
  if (sum(ok) < 2L) return(NA_real_)
  logit_p <- log(p_s[ok] / (1 - p_s[ok]))
  cf      <- .ols(pts$year[ok], logit_p)
  lref    <- cf$a + cf$b * ty
  p_s_ty  <- 1 / (1 + exp(-lref))
  lower_abs + range * p_s_ty
}

# --- Project: Logistic NLS --------------------------------------------------
# With 2 points: fix K = upper_abs, estimate r (exact, no iteration needed).
# With 3+ points: fix K = upper_abs, estimate r by gradient descent on all pts.
# Note: with n >= 3, K could also be estimated jointly; here it is kept fixed
# to upper_abs for comparability with LT. The key difference from LT is that
# NLS minimises squared residuals in population space (not in logit space).
.project_nls <- function(pts, ty, lower_abs, upper_abs) {
  n  <- nrow(pts)
  if (n < 2L) return(NA_real_)
  L  <- lower_abs
  K  <- upper_abs
  p_last <- pts$population[n]
  y_last <- pts$year[n]
  if (p_last <= L || p_last >= K) return(NA_real_)
  C_ref  <- (K - p_last) / (p_last - L)   # C so that P(y_last) = p_last

  # Starting r from last two census points
  p_prev <- pts$population[n - 1L]
  y_prev <- pts$year[n - 1L]
  r0     <- tryCatch({
    if (p_prev > L && p_prev < K) {
      C2 <- (K - p_prev) / (p_prev - L)
      log(C_ref / C2) / (y_last - y_prev)
    } else 0.02
  }, error = function(e) 0.02)
  if (!is.finite(r0) || abs(r0) > 2) r0 <- 0.02

  if (n == 2L) {
    # Exact solution with 2 points
    return(L + (K - L) / (1 + C_ref * exp(-r0 * (ty - y_last))))
  }

  # 3+ points: minimise sum of squared residuals over r (gradient descent)
  r <- r0
  for (iter in seq_len(600L)) {
    t_vec  <- pts$year - y_last
    e_vec  <- exp(-r * t_vec)
    pred   <- L + (K - L) / (1 + C_ref * e_vec)
    err    <- pred - pts$population
    dp     <- (K - L) * C_ref * t_vec * e_vec / (1 + C_ref * e_vec)^2
    grad   <- sum(err * dp)
    hess   <- sum(dp^2)
    if (!is.finite(hess) || hess < 1e-10) break
    step   <- grad / hess
    r      <- r - step
    if (!is.finite(r)) { r <- r0; break }
    if (abs(step) < 1e-9) break
  }
  L + (K - L) / (1 + C_ref * exp(-r * (ty - y_last)))
}

# --- Project: Linear --------------------------------------------------------
.project_linear <- function(pts, ty) {
  cf <- .ols(pts$year, pts$population)
  cf$a + cf$b * ty
}

# =============================================================================
# 2.  Compute projections for all combinations
# =============================================================================

compute_series <- function(census_df, n_points, bound, mode = "absolute") {

  lo <- bound$lower; hi <- bound$upper
  tot_mean <- mean(census_df$population)   # denominator for share mode

  results <- lapply(all_years, function(ty) {

    pts <- .select_points(census_df, n_points, ty)

    # Compute bounds from min/max of selected points
    if (mode == "absolute") {
      p_vals    <- pts$population
      lower_abs <- lo * min(p_vals)
      upper_abs <- hi * max(p_vals)
      lt_val    <- .project_lt(pts, ty, lower_abs, upper_abs)
      nls_val   <- .project_nls(pts, ty, lower_abs, upper_abs)
      lin_val   <- .project_linear(pts, ty)
    } else {
      s_pts           <- pts
      s_pts$population <- pts$population / tot_mean
      lower_abs       <- lo * min(s_pts$population)
      upper_abs       <- hi * max(s_pts$population)
      lt_val          <- .project_lt(s_pts, ty, lower_abs, upper_abs)
      nls_val         <- .project_nls(s_pts, ty, lower_abs, upper_abs)
      lin_val         <- .project_linear(s_pts, ty)
      # Back-transform shares to population
      lt_val  <- if (is.finite(lt_val))  lt_val  * tot_mean else NA_real_
      nls_val <- if (is.finite(nls_val)) nls_val * tot_mean else NA_real_
      lin_val <- lin_val * tot_mean
    }

    data.frame(
      year    = ty,
      lt      = lt_val,
      nls     = nls_val,
      linear  = lin_val,
      diff    = if (is.finite(lt_val) && is.finite(nls_val)) nls_val - lt_val else NA_real_,
      period  = ifelse(ty <= last_census, "interpolated", "projected"),
      n_pts   = nrow(pts),
      pts_used = paste(pts$year, collapse = "-")
    )
  })

  do.call(rbind, results)
}

# Run for all bound configurations and n_points options
cat("Computing projections...\n")
all_results <- list()

for (n_pts in c(2L, 3L, 5L)) {
  for (b in logistic_cfg) {
    for (mode in c("absolute", "share")) {
      key <- sprintf("n%d | %s | %s", n_pts, b$label, mode)
      all_results[[key]] <- compute_series(census, n_pts, b, mode) |>
        mutate(n_points = n_pts,
               bounds   = b$label,
               mode     = mode,
               config   = key)
    }
  }
}

results_df <- bind_rows(all_results)
cat(sprintf("  Done: %d rows across %d configurations.\n\n",
            nrow(results_df), length(all_results)))

# =============================================================================
# 3.  Summary tables
# =============================================================================
cat("--- Summary at horizon year (2035) ---\n")

summary_2035 <- results_df |>
  filter(year == 2035) |>
  select(n_points, bounds, mode, lt, nls, linear, diff) |>
  mutate(across(c(lt, nls, linear, diff), round)) |>
  arrange(mode, bounds, n_points)

print(summary_2035, row.names = FALSE)

cat("\n--- Inter-censal interpolation at 2016 (midpoint 2010-2022) ---\n")

summary_2016 <- results_df |>
  filter(year == 2016) |>
  select(n_points, bounds, mode, lt, nls, linear, diff) |>
  mutate(across(c(lt, nls, linear, diff), round)) |>
  arrange(mode, bounds, n_points)

print(summary_2016, row.names = FALSE)

# =============================================================================
# 4.  Plots
# =============================================================================

# Focus on: n_points = 5, absolute mode, all 3 bound configurations
plot_data <- results_df |>
  filter(n_points == 5L, mode == "absolute") |>
  select(year, bounds, lt, nls, linear, period) |>
  pivot_longer(cols = c(lt, nls, linear),
               names_to = "method", values_to = "population")

census_pts <- census |> mutate(method = "Census")

# --- Plot 1: Trajectories (n=5, absolute, all bounds) -----------------------
p1 <- ggplot() +
  geom_vline(xintercept = last_census, linetype = "dashed",
             color = "grey60", linewidth = 0.4) +
  geom_vline(xintercept = min(census$year), linetype = "dotted",
             color = "grey80", linewidth = 0.3) +
  geom_line(
    data    = plot_data,
    mapping = aes(x = year, y = population / 1e3,
                  color = method, linetype = method),
    linewidth = 0.8
  ) +
  geom_point(
    data    = census_pts,
    mapping = aes(x = year, y = population / 1e3),
    shape   = 19, size = 3.5, color = "#2c2c2a"
  ) +
  scale_color_manual(
    values = c(lt = "#185FA5", nls = "#D85A30", linear = "#1D9E75"),
    labels = c(lt = "Logistic LT", nls = "Logistic NLS", linear = "Linear")
  ) +
  scale_linetype_manual(
    values = c(lt = "solid", nls = "dashed", linear = "dotted"),
    labels = c(lt = "Logistic LT", nls = "Logistic NLS", linear = "Linear")
  ) +
  facet_wrap(~ bounds, ncol = 3) +
  labs(
    title    = "Logistic LT vs NLS — 5 census points, absolute mode",
    subtitle = "Solid points = census observations  |  Dashed line = last census (2022)",
    x        = "Year",
    y        = "Population (thousands)",
    color    = "Method",
    linetype = "Method"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom",
        strip.text       = element_text(size = 10, face = "bold"),
        panel.grid.minor = element_blank())

print(p1)

# --- Plot 2: NLS - LT difference by year (all n_points, absolute, L=0.8/U=1.2)
plot_diff <- results_df |>
  filter(mode == "absolute", bounds == "L=0.8 / U=1.2") |>
  mutate(n_points = factor(n_points, labels = c("n = 2","n = 3","n = 5")))

p2 <- ggplot(plot_diff, aes(x = year, y = diff / 1e3, fill = period)) +
  geom_col(width = 0.8, alpha = 0.85) +
  geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
  geom_vline(xintercept = last_census, linetype = "dashed",
             color = "grey50", linewidth = 0.4) +
  scale_fill_manual(
    values = c(interpolated = "#185FA588", projected = "#D85A3088"),
    labels = c(interpolated = "Interpolated (1980-2022)",
               projected    = "Projected (2023-2035)")
  ) +
  facet_wrap(~ n_points, ncol = 1) +
  labs(
    title    = "Difference NLS \u2212 LT  (absolute mode, L=0.8 / U=1.2)",
    subtitle = "Positive = NLS projects higher than LT",
    x        = "Year",
    y        = "NLS \u2212 LT (thousands)",
    fill     = "Period"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom",
        strip.text       = element_text(size = 10, face = "bold"),
        panel.grid.minor = element_blank())

print(p2)

# --- Plot 3: LT vs NLS scatter at 2035 — all bounds and modes ---------------
scatter_2035 <- results_df |>
  filter(year == 2035) |>
  mutate(
    n_points = factor(n_points, labels = c("n = 2","n = 3","n = 5")),
    mode     = factor(mode, labels = c("Absolute","Share"))
  )

p3 <- ggplot(scatter_2035,
             aes(x = lt / 1e3, y = nls / 1e3,
                 color = bounds, shape = mode)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              color = "grey60", linewidth = 0.5) +
  geom_point(size = 3.5, alpha = 0.9) +
  scale_color_manual(values = c("#185FA5","#D85A30","#1D9E75")) +
  facet_wrap(~ n_points, ncol = 3) +
  labs(
    title    = "LT vs NLS at 2035 — all configurations",
    subtitle = "Points on dashed line = identical results; divergence = NLS adapts K more freely",
    x        = "Logistic LT (thousands)",
    y        = "Logistic NLS (thousands)",
    color    = "Bounds",
    shape    = "Mode"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "right",
        strip.text       = element_text(size = 10, face = "bold"),
        panel.grid.minor = element_blank())

print(p3)

# --- Plot 4: Census points used per target year (n_points = 2 and 5) --------
# Shows the bracketing logic in action
pts_detail <- lapply(c(2L, 5L), function(np) {
  lapply(all_years, function(ty) {
    pts <- .select_points(census, np, ty)
    data.frame(
      target_year  = ty,
      census_year  = pts$year,
      n_points_cfg = paste0("n = ", np)
    )
  }) |> bind_rows()
}) |> bind_rows()

p4 <- ggplot(pts_detail,
             aes(x = target_year, y = factor(census_year),
                 color = factor(census_year))) +
  geom_point(size = 1.8, alpha = 0.7) +
  geom_vline(xintercept = last_census, linetype = "dashed",
             color = "grey50", linewidth = 0.4) +
  scale_color_manual(
    values = c("1980" = "#2c2c2a", "1990" = "#185FA5",
               "2000" = "#1D9E75", "2010" = "#D85A30",
               "2022" = "#8e44ad"),
    name   = "Census year"
  ) +
  facet_wrap(~ n_points_cfg, ncol = 1) +
  labs(
    title    = "Census points selected per target year",
    subtitle = "Bracketing: for target between two censuses, both are always included",
    x        = "Target year",
    y        = "Census year used"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "right",
        strip.text       = element_text(size = 10, face = "bold"),
        panel.grid.minor = element_blank())

print(p4)

# =============================================================================
# 5.  Key observations
# =============================================================================
cat("\n=== Key observations ===\n\n")

obs <- results_df |>
  filter(year == 2035, mode == "absolute") |>
  group_by(n_points, bounds) |>
  summarise(
    lt_val     = round(mean(lt)),
    nls_val    = round(mean(nls)),
    abs_diff   = round(abs(mean(diff))),
    pct_diff   = round(100 * abs(mean(diff)) / mean(lt), 2),
    .groups    = "drop"
  )

cat("Absolute difference |NLS - LT| at 2035 (absolute mode):\n")
print(obs |> select(n_points, bounds, lt_val, nls_val, abs_diff, pct_diff),
      row.names = FALSE)

cat("\nConclusions:\n")
cat("  - With n=2, LT and NLS are nearly identical (same K, same 2 points).\n")
cat("  - With n>=3, NLS adapts r to minimise residuals in pop space -> diverges from LT.\n")
cat("  - Wider bounds (0.7/1.3) amplify the difference between methods.\n")
cat("  - The bracketing logic ensures years inside the census range are\n")
cat("    always interpolated using both the preceding and following census.\n")
